module Fpp.Backend.WasmLin

// The DIRECT wasm-linear backend: Core IR straight to a wasm module over
// LINEAR MEMORY, with no C compiler and no emscripten in the path. The
// value model is fpprt's, at 32 bits — a tagged i32 where the low bit set
// means a 31-bit int and an even value is a byte address into the module's
// own memory. It reuses EmitBin's wasm assembly (the byte encoders, the
// function/code sections, the instruction emitters); only the LOWERING is
// new, the linear-memory counterpart of BinDriver's wasm-GC lowering.
//
// SLICE 1 (this file's current reach): integers, the arithmetic and
// comparison operators, let-bindings and top-level mutable globals,
// top-level functions and direct calls, if / while / assignment /
// sequencing, string literals, int-to-string, string concat, and
// `printfn`. Enough to run recursion, loops and formatted output under
// wasmtime with NOTHING but a wasm runtime. No GC yet: allocation bumps a
// pointer and never frees — honest for short-lived programs, and the seam
// a real collector drops into later. Anything outside the slice is
// reported, not silently mis-emitted.

open Fpp
open Fpp.Prelude
open Fpp.Analysis.Types
open Fpp.Core.Ir
open Fpp.Core.LowIR
open Fpp.Core.Link
open Fpp.Backend.WasmBinary
open Fpp.Backend.EmitBin

// ---- the linear value model -----------------------------------------------
// Every heap object carries a DESCRIPTOR pointer at offset 0 — a static
// structure baked into the data segment holding the type's class-id (and,
// later, its vtable). Linear memory has no runtime type information, so this
// word IS the type of a value: `x :? T` and interface dispatch read it. The
// object's own content (fields, tag, elements, payload) begins after it.
let private HDR = 4           // bytes: the descriptor-pointer header
// static memory map (bytes): the fd_write iovec and scratch live low, then
// string constants and descriptors, then the bump heap.
let private IOV_PTR = 0        // i32: the write buffer's address
let private IOV_LEN = 4        // i32: its length
let private NWRITTEN = 8       // i32: fd_write's out-param
// 8 bytes for the monotonic clock's out-parameter — WASI writes an i64 and
// REQUIRES 8-byte alignment, so it sits at 16, not beside the i32 slots
let private MONO_SCRATCH = 16
let private PRINTBUF = 24      // utf-8 staging for one prints
let private PRINTCAP = 262144
let private FMTBUF = PRINTBUF + PRINTCAP   // u16 staging for float formatting
let private FMTCAP = 512
let private CONST_BASE = FMTBUF + FMTCAP

// the GC nature of a value word: a RAW inline scalar (int/bool/char — never a
// pointer, skip in scan), a REF (a heap pointer — trace it), or GENERIC (a type
// parameter — unknown statically). Defined before St so St can hold a cell-kind
// map; the classifier functions that produce it live further down.
type private RefKind = RKRaw | RKRef | RKGen

type private St =
    { M : Mod
      Errors : Vec<string>
      /// per-function gap redirect (mirrors the wasm-GC driver's probe): while
      /// lowering one function body, gaps go HERE instead of Errors, so the
      /// driver can turn a body with any gap into an unreachable STUB + warning
      /// rather than a hard error. None -> gaps are real errors.
      mutable GapSink : Vec<string> option
      /// functions stubbed because their body hit an unported node — the gap
      /// text, one per stub (dead prelude/backend members that survive DCE but
      /// are never called during self-host)
      Warnings : Vec<string>
      /// init globals that are a bare top-level STATEMENT (`_it`) rather than
      /// a binding. A stubbed one must TRAP: nothing reads its value, so the
      /// only reason it exists is its effect, and answering 0 drops that
      /// effect silently (see tests/known-issues)
      StmtInits : Dict<string, bool>
      /// top-level function names (their DLet is an ELam): reached by call
      Funcs : Dict<string, int>          // "path:offset" -> arity
      /// unboxed ABI of a top-level function whose signature has any scalar
      /// param/return: (param wasm types, return wasm type). Only present for
      /// SPECIALIZED functions; a direct caller unboxes scalar args and re-boxes
      /// a scalar result. Safe because a top-level fn is only ever direct-called
      /// (first-class uses eta-expand to a lambda that itself does a direct call).
      FuncSig : Dict<string, LTy list * LTy>
      /// a top-level generic function's quantified type-var ids, in order. It
      /// receives one hidden LEADING witness-pointer param per id; the direct
      /// caller prepends the matching witnesses. Empty/absent = non-generic.
      FuncWitness : Dict<string, (int * int) list>
      /// THE SLOT WITNESS ABI. A vtable row's signature is fixed and `self`
      /// carries only the CLASS' type arguments, so a member generic beyond
      /// them (`HashSet.Map`'s `'b`, `HashNode.FoldWith`'s `'s`) had no channel
      /// for its own and fell back to a witness that says "uniform" and knows
      /// no type. Such a member now takes k hidden LEADING witness params, k
      /// being a property of the SLOT so every impl of it agrees — a virtual
      /// call passes the last k names of the instantiation the dispatch name
      /// carries, a direct call the last k of `EVarI.inst`. Keyed like
      /// FuncWitness and never set beside it.
      SlotWitness : Dict<string, (int * int) list>
      /// slot index -> its k. 0 for the identity trio (dispatched from
      /// $cmpv/$hashv at a fixed arity) and wherever the impls disagree: a
      /// slot nothing can answer consistently keeps the uniform shape rather
      /// than passing a witness some impl would read at another position.
      SlotWitN : Dict<int, int>
      /// per slot-witness param, its INDEX in the callee's quantified order —
      /// how a DIRECT call picks it out of `EVarI.inst`, which names the whole
      /// scheme. -1 is a pad the impl does not use.
      SlotWitIdx : Dict<string, int list>
      /// interned value-witness tables: a "size:align:refMask" key -> its BYTE
      /// offset in the static g_witnesses pool. Deduped, emitted at startup.
      Witnesses : Dict<string, int>
      /// A witness is a DESCRIPTOR of the representation in a slot, so each
      /// distinct one reserves a record in the type pool: (word index, size,
      /// align, refMask, cmpKind, typeId). The first four are the SITE's —
      /// what is actually in that slot — and everything else is copied from
      /// the type's own descriptor when the pool is emitted.
      TiReqData : Vec<int * int * int * int * int * int>
      /// a stable id per TYPE NAME, so a witness says WHICH type it is and not
      /// merely how it is represented. 0 is "not known here" — the residue the
      /// uniform fallbacks leave, and countable because of it.
      TypeIds : Dict<string, int>
      mutable TypeIdNext : int
      mutable TiReqNext : int
      /// top-level non-lambda bindings: a mutable global each
      Globals : Dict<string, bool>       // "path:offset" -> unit
      /// `extern` host imports (readTextRaw, preludeSourceRaw, …). WasmLin has
      /// no host env yet, so a call to one lowers to a null default rather than
      /// stubbing its callers — enough for the compiler to RUN the pipeline
      /// (readTextRaw null → None; a real host env is the self-host follow-up).
      Externs : Dict<string, bool>
      /// a user `extern let`'s wasm signature, so the call can be a real
      /// IMPORT instead of a stub that evaluates its arguments and answers 0
      ExternSig : Dict<string, string list * string>
      /// arities `(1 + argc)` used by interface dispatches (`EIfaceCall`). Each
      /// needs its `$lfn<n>` call_indirect type declared — and a dispatch can
      /// need an arity NO top-level function has (a 0-arg member like `Current`
      /// gives arity 1), so these are collected separately from `Funcs` or the
      /// type is missing and `callIndirect` emits a negative type index.
      IfaceArities : Dict<int, bool>
      /// interned string literals -> their constant address
      Consts : Dict<string, int>
      mutable ConstNext : int
      ConstData : Bytes
      /// a NESTED lambda node -> the lifted function name it became
      LamName : RefMap<Expr, string>
      /// EApp nodes in TAIL position of the function body being emitted —
      /// a full-arity SELF call there compiles to return_call (the wasm
      /// tail-call instruction), so `let rec go n acc = ... go (n-1) ...`
      /// runs at any depth like the GC backend's marked tails
      TailApp : RefMap<Expr, bool>
      /// every lifted lambda, in emission order: (name, param, body, captures)
      Lams : Vec<string * (VarId * Scheme) * Expr * (string * int * Type) list>
      /// while emitting a lifted lambda body: captured key -> its env slot
      mutable Captures : Dict<string, int>
      /// a capture's STATIC type, kept beside its index. A lifted lambda's env
      /// slot holds a type-parameter capture as RAW storage, while the USE
      /// inside the body still names the declaration's variable — so `$box`
      /// asked `refKindOfExpr`, saw a type parameter and skipped, returning the
      /// raw int (`unbox<int>` then threw). The binder IS specialized in a
      /// stamped clone, and this is where that answer survives lifting.
      mutable CaptureTys : Dict<string, Type>
      /// a BINDER's type, keyed path:offset, for the decl being lifted. The
      /// lifting reads a capture's type off the USE, which in a stamped clone
      /// still names the declaration's variable while the BINDER was
      /// specialized — so an `int` capture was recorded as `'a` and `$box`
      /// skipped it. Rebuilt per decl: stamped clones share param VarIds.
      mutable BinderTys : Dict<string, Type>
      /// per LIFTED LAMBDA, its captures' binder types. `BinderTys` is rebuilt
      /// per decl during lifting and is stale by emission, and it cannot be
      /// made cumulative: stamped clones SHARE param VarIds, so one key would
      /// answer `int` for the $int clone and `string` for its sibling.
      mutable LamCapTys : Dict<string, Dict<string, Type>>
      /// lifted lambda name -> (enclosing type-var id, env slot) list: the
      /// enclosing generic fn's witnesses captured into the closure so the
      /// lambda body's generic aggregates resolve raw-vs-ref (the closure
      /// analogue of a direct fn's witnessVars). Env slot holds a g_witnesses
      /// pointer (immortal), excluded from refoffs.
      LamWits : Dict<string, (int * int) list>
      /// record name -> its field names in DECLARED order (an offset each)
      RecFields : Dict<string, string list>
      /// a stamped subclass (Dictionary$int$int) owns no fields of its own — they
      /// belong to the base it was stamped from (Dictionary). subclass -> base,
      /// so a field access on the subclass resolves its offset THROUGH the base's
      /// RecFields rather than defaulting to index 0.
      /// every DClass name: classes compare and hash by IDENTITY
      /// (DIVERGENCES.md), unlike records' structural fold
      ClassNames : Dict<string, bool>
      RecBase : Dict<string, string>
      /// record/class name -> its fields as (name, declared-type-string), ALL
      /// records (RecFieldTys is [<Struct>]-only). Lets a `$cellget` of a
      /// class-field cell resolve the field's scalar content to RAW.
      RecFieldTypes : Dict<string, (string * string) list>
      /// stamped sub -> (field -> ref-kind), from its substituted layout; used
      /// ONLY in ERecord/ERecordExt to give a narrow-scalar stamp a precise scan
      /// map. Present only for narrow-raw stamps, so int-off is untouched.
      SubFieldKind : Dict<string, (string * RefKind) list>
      /// inline value-type layout (repr step 1): a record/struct with >=1 scalar
      /// field stores its fields RAW inline. Fields are ordered SCALARS-FIRST,
      /// REFS-LAST; a scalar rides raw (`f64`/`i64`/packed), a ref/generic field
      /// is a word (pointer or tagged). Registered FK_TAGGED with start = the
      /// first ref word, so the GC scans ONLY the ref suffix (skipping raw scalar
      /// bytes that could look like pointers) and $cmpv compares the scalar prefix
      /// raw and recurses only the refs. Maps name -> (field -> (byte offset,
      /// type string)), the total size, and that first-ref word index (= size/4
      /// when all-scalar). A one-field record still collapses (newtype) first.
      RecPod : Dict<string, Dict<string, int * string> * int * int>
      /// unions every case of which is laid out inline: name -> [case, tag].
      /// The synthetic identity trio these share switches on the tag.
      UnionFlat : Dict<string, (string * int) list>
      /// a union CASE whose declared payload is laid out INLINE: case name ->
      /// (layout incl. the tag word, size, first ref word). Only concrete
      /// payloads qualify — a `'a` slot stays a uniform word.
      CasePod : Dict<string, Dict<string, int * string> * int * int>
      /// a STRUCT record's declared fields IN ORDER, as (field, type-name).
      /// Only [<Struct>] records are listed — presence marks a value type the
      /// inline-value layout engine (`layoutOf`) lays out .NET-sequentially;
      /// absence means a reference type (one pointer word). Groundwork: written
      /// here, read only by `layoutOf`, which nothing consumes yet.
      RecFieldTys : Dict<string, (string * string) list>
      /// field name -> every record that declares it: the LAST-RESORT owner
      /// resolution for a field access whose receiver type inference lost
      /// (an un-annotated local lambda's param). Only an UNAMBIGUOUS name
      /// resolves this way; anything else is a hard gap — the old silent
      /// index-0 default compiled `sch.Body` as a Quantified read
      FieldOwnerOf : Dict<string, string list>
      /// repr(T) single-field collapse: a record with EXACTLY one field, never
      /// mutated (no EFieldSet), travels AS that field — no heap object. Maps the
      /// record name -> its sole field name. This is the general "any one-field
      /// struct is a newtype" rule; construction/access on such a record become
      /// the identity on the field value.
      Collapse : Dict<string, string>
      /// union case name -> its tag (index) and its payload arity
      UnionTag : Dict<string, int>
      UnionArity : Dict<string, int>
      /// enum case name -> its RAW integer value (an enum IS its int)
      EnumConst : Dict<string, int>
      /// the descriptor word stored at every object's offset 0: a type's
      /// class-id. type name -> class-id, and a union CASE -> its union's id
      ClassId : Dict<string, int>
      CaseClass : Dict<string, int>
      /// a Canon generic class carries a witness pointer per class type param,
      /// stored in trailing (non-scanned) instance slots after its fields and
      /// read back by its methods from `self`. name -> class-param count. A
      /// stamped subclass is concrete (empty Quantified ctor) and is absent.
      WitnessedClasses : Dict<string, int>
      /// object expressions (obj@N) close over ENCLOSING type params (their
      /// interface's `'T`, a generic capture). synth -> the enclosing type var
      /// ids, in witness-slot order. Filled from the `#id` tyParams Lower puts
      /// on the obj@ record; the construction reads their witnesses out of the
      /// enclosing ctx.Witness, and the members read them back off `self`.
      ObjWit : Dict<string, int list>
      /// interface dispatch: "bareIface|method" -> vtable slot; the row width;
      /// the base address of the flat [class-id][slot] vtable in linear memory;
      /// and, for hierarchy type tests, a class/interface name -> the set of
      /// class-ids it accepts (itself + subclasses, or its implementors)
      SlotOf : Dict<string, int>
      mutable NSlots : int
      mutable VtBase : int
      TestIds : Dict<string, int list>
      /// set when the program throws or catches, so the module declares the
      /// exception tag and asks the assembler for the tag section
      mutable UsesExn : bool
      /// keys of let-bound mutables that a closure captures: they live in a
      /// heap CELL (a 1-word box) so the capture shares the mutation. Reads
      /// dereference, writes store, the capture passes the pointer.
      CellVars : Dict<string, bool>
      /// a cell var's GC nature (the ref-kind of the value it holds), recorded
      /// when the cell is created. A `$cellget` of a raw-scalar cell (a mutable
      /// int) must classify RAW so the aggregate that stores its value keeps the
      /// scalar out of its scan map — without this a mutable int read into a
      /// record field defaulted to the tagged form and was chased as a pointer.
      CellKind : Dict<string, RefKind>
      /// GC mode only: a shape key ("rec:7", "tup:3", "case:9", "clo:2",
      /// "list", "arr", "str", "f64", "i64", "cell") -> its fpprt type-id, and
      /// the registrations to emit at startup as (tid, size-bytes, kind,
      /// first-payload-word-index). tids are numbered from TID_FIRST.
      Tids : Dict<string, int>
      TidRegs : Vec<int * int * int * int>
      /// a function whose RESULT is a by-value struct: it returns the fields
      /// as multiple values, so the caller never receives a pointer to one
      FuncRetStruct : Dict<string, string>
      /// per Core parameter of a function with a specialised signature: the
      /// BY-VALUE struct type it expands to, or None. The caller expands by
      /// the CALLEE's plan — deciding from the argument instead let the two
      /// ends disagree about how many values cross the call.
      FuncParamPlan : Dict<string, string option list>
      /// per parameter of the same function: does it cross the call as a
      /// POINTER to a caller-owned slot on the raw struct stack, rather than
      /// as its flattened leaves? The callee copies the leaves into its own
      /// registers in its preamble, so the value semantics are identical to
      /// by-value — it never holds the pointer, nothing can alias through it
      /// and no escape analysis is needed. Measured on 3M non-inlined calls
      /// with a 16-leaf struct: 25 ms flattened, 17 ms this way. The by-value
      /// cost grows with the leaf count (3/6/9/16 leaves: 12/14/18/25 ms)
      /// while a pointer is flat, because the slot stays in L1.
      FuncParamByRef : Dict<string, bool list>
      /// byref-as-stack-offset: per FUNCTION key, the byref params (by var
      /// key) whose every use is a dispatch shape or a forward to another
      /// eligible byref param — the callee dispatch grows a tagged-offset
      /// arm for these. Keyed per function because STAMPED CLONES share
      /// param VarIds: one flat dict let a canonical clone's "#r" payload
      /// overwrite its float sibling's "#f64", and the sibling then read
      /// word-sized garbage out of an f64 slot.
      BrParamPay : Dict<string, Dict<string, string>>
      /// a function whose ONE parameter is a tuple the body immediately
      /// destructures: its binders, which become the wasm parameters. A
      /// tupled member is an N-ARY method (what .NET compiles it to), so the
      /// tuple object never exists and its scalars never box.
      TupleParam : Dict<string, (VarId * Scheme) list>
      /// per-TID field descriptors: (tid, [(byte offset, kind)]). The runtime
      /// walkers ($cmpv/$eqv/$hashv) read an object as words plus a ref
      /// bitmask, which cannot say "this slot is an f64" — this is what lets
      /// them handle an INLINE layout of any shape without a per-class vtable
      /// entry, and it is what a flat tuple or generic instantiation needs.
      /// FK_STRUCT tid -> the byte offsets of its POINTER words (a `layoutOf`-
      /// derived ref-map). Concrete tuples and union payloads register this so
      /// the collector traces only real pointers and skips raw inline scalars.
      TidRefoffs : Dict<int, int list>
      mutable TidNext : int
      /// GC mode: each string constant as (root-slot, UTF-16 bytes). `Consts`
      /// maps the source literal to its slot. Constants are allocated through
      /// fpprt at startup and their pointers kept in the shim's root table.
      GcConstData : Vec<int * byte[]>
      /// CAPTURE-FREE closure singletons: a top-level function used as a
      /// VALUE (`box f`, `Effect.ofFunction f`) eta-expands to `fun x -> f x`,
      /// whose closure captures NOTHING — so one instance per function is
      /// enough, and reusing it gives the value STABLE IDENTITY (`box f`
      /// twice is reference-equal, which `ofFunction` keys on). Allocated
      /// once at startup into a root slot, like a string constant. Keyed by
      /// the LIFTED lambda name; value = (root slot, code-table name).
      GcCloData : Vec<int * int * int>
      CloSlot : Dict<string, int>
      /// GC mode: a top-level global's key ("path:offset") -> its root-table
      /// slot. Top-level bindings hold tagged values or heap pointers, so they
      /// live in the scanned root table, not in unscanned wasm globals.
      GlobalSlot : Dict<string, int>
      /// next free root-table slot (0 = scratch buffer; then globals, then
      /// string constants; the shadow stack for in-flight roots follows)
      mutable RootNext : int
      /// GC mode: (fpprt type-id, language class-id) for every type-testable
      /// shape (records, union cases), filled into the tid->cid table so `:?`
      /// and vtable dispatch recover the class-id from the tagged header
      TidCid : Vec<int * int>
      /// GC mode: the root-table slot holding the vtable array pointer (the
      /// vtable can't live in a data segment — that would land in fpprt's heap)
      mutable VtSlot : int
      /// GC mode: root slot holding the tid->shape-info array the generic $cmpv
      /// uses to structurally compare ANY shape at runtime (kind/start/nwords
      /// packed per tid). Standalone reads the same info from static memory.
      mutable CmpTblSlot : int
      /// root slot of the cid -> CANONICAL-cid table: a stamped subclass
      /// (`Base$inst`) maps to its canonical base for STRUCTURAL equality and
      /// ordering — a canonical-built HashLeaf and a stamped HashLeaf$int$int
      /// with equal contents must compare equal. Dispatch and type tests keep
      /// the exact cid.
      mutable CidEqSlot : int
      mutable WitOffSlot : int
      WitOff : Dict<int, int>
      /// root slots for the two descriptor arrays: tid -> index, and the flat
      /// `[n, off, kind, off, kind, …]` data
      }

// reserved class-ids for the built-in shapes that have no declared type name;
// declared records and unions are numbered above these
let private CID_TUPLE = 0
let private CID_ARRAY = 1
let private CID_LIST = 2
let private CID_CLOSURE = 3
let private CID_FLOAT = 4
let private CID_INT64 = 5
let private CID_STRING = 6
// the built-in list/array enumerator (`for x in (list :> seq)`): lists carry no
// IEnumerable vtable row, so GetEnumerator/MoveNext/Current on one route to these
// linear iterator helpers instead of a vtable dispatch, mirroring the GC backend.
let private CID_ITER = 7
// a built-in ARRAY enumerator: [array][index]. Distinct from the list iterator
// (CID_ITER) so MoveNext/Current route to the array path (index-based) rather
// than the cons path. GC carries it as its own tid; non-GC uses this cid.
let private CID_ARRITER = 8
/// a boxed 32-BIT SCALAR (int/bool/char/byte/…): the header then the word at
/// HDR, exactly as CID_FLOAT and CID_INT64 box their payloads. Before this an
/// `obj` holding an int was the RAW int, and the type test read its low bit as
/// a tag the raw-i32 arc had removed — so `box n :? int` answered true only
/// for ODD n, and `box true`/`box 'a'` passed by accident (1 and 97 are odd).
/// base for the boxed-scalar class ids: the kind (1..9 from scalarKindOf) is
/// ADDED, so each scalar type gets its own id and the payload stays a single
/// word at HDR. One shared id made `box true :? int` true and — worse — made
/// `1 :> obj` compare EQUAL to `true :> obj`.
let private CID_BOX_BASE = 9
let private CID_FIRST_USER = 19

let private CLO_KIND = 2

// GC mode: allocation, the header and roots go through fpprt (the F++ runtime
// over Whippet), linked as an imported reactor module and fused with a
// wasm-merge pass. Off = the standalone bump-allocator path (no collection).
// Set by the CLI (`--gc`) before emission.
let mutable gc = false
// mirrors Link.intStampNarrow: a narrow int rides a stamped clone RAW, so a
// stamped-int container slot is excluded from the scan map. Off => narrow ints
// stay tagged and type-based slots keep the tagged fallback (int-off unchanged).
let mutable intStamped = false
/// enum TYPE names of the compilation unit: an enum value IS its raw int, so
/// a field/element declared at an enum type is a SCALAR word — storLTy answers
/// (W, 4) for these, which keeps it out of every refoffs map. Left out, an
/// inline record's enum field was marked as a REFERENCE leaf and the collector
/// chased the raw stage value (fpp.base #36 — the GLSL assembler's AsmState
/// trapped mid-collection at default heap). Reset per emission.
let mutable private enumTypeSet : Dict<string, bool> = dictNew ()
/// FPP_WITSCAN=1: count sites that emit a conservative-dependent scanned slot
/// (an unwitnessed RKGen object body, or an unwitnessed generic cell) so the
/// witness-completeness surface can be scoped. Keyed by category|fn.
let private witScan : Dict<string, int> = dictNew ()
let private witBump (cat : string) (fn : string) =
    if System.Environment.GetEnvironmentVariable "FPP_WITSCAN" = "1" then
        let k = cat + "|" + fn
        dictSet witScan k ((match dictTryFind witScan k with Some n -> n | None -> 0) + 1)
// preload linking (wasmtime --preload fpprt=reactor.wasm): the mutator
// re-exports the imported memory as "memory" so WASI finds it on the main
// module. OFF under wasm-merge — the merged file would carry two exports.
let mutable gcExportMem = false
// the user prelude's source text: the compiler reaches it through the
// `preludeSourceRaw` host extern, which every other module stubs to null. Baking
// it as a string constant lets a WasmLin-hosted compiler load its prelude (a real
// end-to-end self-compile) without an external host. Empty for ordinary programs.
let mutable preludeSrc = ""

// JS interop (browser host): set when the program touches a `Js.*` primitive
// or declares a [<JsImport>] extern. Turns on the "jslin" boundary imports,
// the $cbreg/$jscall callback bridge and the lin_salloc string-in allocator.
// The ABI: JsObj = raw handle id (0 = null), int/bool raw i32, float f64,
// string = its linear pointer (len at +4, utf-16 units at +8).
let mutable private jsUsed = false
// [<JsImport>] externs: "path:offset" -> (wasm fn name, import name, param
// kinds, ret kind) with kinds as in the wasm-GC jsx ABI (e=JsObj s=string
// d=float b=bool i=int u=unit). The import NAME carries the kinds
// ("mix#di:d") so the JS glue's Proxy can wrap the user's plain function
// with the per-kind conversions.
let mutable private jsxSigs : Dict<string, string * string * string list * string> = dictNew ()
// plain `extern let` FFI (module "env", the wasm-GC backend's other import
// class): "path:offset" -> (wasm fn name, param kinds, ret kind), raw ABI —
// int/bool raw i32, float f64, string as its linear pointer, JsObj handle.
// The page supplies { env: { name: fn } } with no glue conversions.
let mutable private envSigs : Dict<string, string * string * string list * string> = dictNew ()
// GC mode: base slot of the callback root area (fixed slots the collector
// scans; $cbreg hands them out through the $cbnext global)
let mutable private cbBase = 0
/// how many callback/cleanup closures can be PENDING at once. Slots recycle
/// when a cleanup runs, so this bounds LIVE watches, not registrations. The
/// whole 2M-slot root array is registered and scanned either way, so a bigger
/// area costs nothing per collection — and 1024 was far too small the moment
/// something watched a per-VALUE object (an Index per list element) rather
/// than a handful of interop handles. Overflow used to walk silently into the
/// shadow stack: $cbreg now traps instead.
let private CB_SLOTS = 262144
/// entries in fpprt's static tid->descriptor table. MUST equal
/// FPPRT_WASM_NTIDS in runtime/fpprt-wasm-shim.c.
let private FPPRT_WASM_NTIDS = 65536

// GC: the fpprt type-ids for a heap STRING (SCALAR_ARRAY, 2 bytes/unit) and a
// raw SCALAR byte buffer, resolved by the driver before the runtime string and
// print helpers are emitted (they bake the string tid as an immediate).
let mutable private nameOf : Dict<string, string> = dictNew ()
let mutable private gcStrTid = 0
let mutable private gcByteTid = 0
let mutable private gcIntTid = 0
// a ref-array tid baked for the hand-emitted $str_split_char helper (which has
// no LowCtx to call gcTid); registered eagerly beside the string/byte tids
let mutable private gcArrTid = 0
// reserved-shape tids the hand-emitted $cmpv matches: under GC an object's
// word-0 is (tid<<1)|1, NOT the class-id, so $cmpv compares those headers.
// Interned eagerly with the SAME shape keys lowObj/lowBox64 use (shared tids).
let mutable private gcFloatTid = 0
let mutable private gcInt64Tid = 0
/// one tid per boxed scalar kind, index 1..9 (0 unused)
let mutable private gcBoxwTids : int[] = Array.zeroCreate 10
let mutable private gcListTid = 0
let mutable private gcIterTid = 0
let mutable private gcArrIterTid = 0
// FK_STRUCT cons tids selected at a GENERIC cons site by the element witness's
// refMask: RAW head (scan tail only) vs REF head (scan head+tail). Both map to
// CID_LIST so $isBuiltinSeq still recognises them.
let mutable private curFnDbg = "?"
/// The type arguments of the STAMPED CLONE currently being emitted, read off
/// its mangled name ("HashLeaf$string$int" -> ["string"; "int"]; a stamped
/// member spells the class' parameters first). A stamped function has no
/// hidden ctor witness parameters, so this is where its constructions get the
/// constant witnesses their trailing slots must hold. Empty for anything that
/// is not a stamp.
let mutable private curStampArgs : string list = []
/// The function being emitted is GENERIC but has no witness channel: it is a
/// vtable implementation, so it cannot take hidden witness parameters (the row's
/// signature is fixed) and `self` carries witnesses only for the CLASS' own type
/// parameters — never for a method-level one like `FoldWith`'s `'s`, and never
/// at all when the receiver is a union. There is still no third case: a virtual
/// call goes through the vtable's UNIFORM ABI, so every value crossing it is a
/// tagged scalar or a pointer, never a raw one. The uniform witness is therefore
/// the correct answer for whatever `self` could not supply — the UNKNOWN
/// sentinel was only ever an admission that nobody had worked this out.
/// the ids the ENCLOSING definition's scheme quantifies. A `#N` with no witness
/// in scope is one of two very different things, and only this tells them
/// apart: a variable the definition IS generic in (a missing CHANNEL — the
/// backend owes it a parameter) or one it is not (Link should have collapsed
/// the name to `obj` before the backend ever saw it).
let mutable private curFnQuantIds : int list = []
let mutable private curNoWitnessChannel = false
let mutable private curChannelKind = "?"
let mutable private chkSite = 0
let mutable private gcConsRawTid = 0
let mutable private gcConsRefTid = 0
let mutable private gcCmpTblSlot = 0
let mutable private gcCidEqSlot = 0
let mutable private gcWitOffSlot = 0
// identity dispatch ($cmpv/$hashv -> a class' own Equals/GetHashCode/CompareTo):
// where the vtable lives and how wide a row is. Slots 0/1/2 of every row are
// reserved for those three; 0 means "not declared, use the structural fold".
let mutable private vtBaseConst = 0
let mutable private vtRootSlot = 0
let mutable private vtNSlots = 0
// GC: wasm global name ("$g<hash>" of a top-level binding) -> its root-table
// slot, so emitLowE can turn a global read/write into a root-table load/store.
// Set by the driver per compile.
let mutable private gcGlobalSlots : Dict<string, int> = dictNew ()
/// case name -> root-table slot holding its shared instance
let mutable private caseSingleton : Dict<string, int> = dictNew ()
/// module-level bindings whose type is a 64-bit scalar or a single: those live
/// in a TYPED wasm global holding the raw value. They used to take a root slot
/// and a heap box each — the last ordinary shape in which a float allocated.
let mutable private globalScalarTy : Dict<string, LTy> = dictNew ()
/// module-level bindings whose type is a BY-VALUE struct: the value lives in
/// one typed global per field, so `let mutable b = a` COPIES the way F# says
/// it does instead of aliasing one shared object.
let mutable private globalStructTy : Dict<string, string> = dictNew ()

// fpprt's reserved type-ids; the compiler numbers its own from here (mirrors
// FPPRT_TID_FIRST in fpprt.h)
let private TID_FIRST = 3
// fpprt type kinds (enum fpprt_type_kind)
let private FK_STRUCT = 0
let private FK_REF_ARRAY = 1
let private FK_SCALAR_ARRAY = 2
let private FK_TAGGED = 5    // uniform tagged-word objects (see fpprt-embedder.h)

// import fpprt's memory and the allocator/GC/root API a GC-mode module needs.
// Declared among the imports so the shared memory is index 0 and every fpprt
// function keeps a stable index below the module's own functions.
let private importFpprt (m : Mod) : unit =
    importFn m "fpprt" "_initialize" "$fpinit" [] []
    importFn m "fpprt" "fpprt_init" "$fpheap" [ "i32" ] []
    importFn m "fpprt" "fpprt_alloc" "$fpalloc" [ "i32" ] [ "i32" ]
    importFn m "fpprt" "fpprt_inline_hp_addr" "$fphp" [] [ "i32" ]
    importFn m "fpprt" "fpprt_inline_limit_addr" "$fplim" [] [ "i32" ]
    if System.Environment.GetEnvironmentVariable "FPP_CONSCHECK" = "1" then
        importFn m "fpprt" "fpprt_dbg_live" "$fpdbglive" [ "i32" ] [ "i32" ]
    importFn m "fpprt" "fpprt_alloc_array" "$fpallocn" [ "i32"; "i32" ] [ "i32" ]
    importFn m "fpprt" "fpprt_register_type_s" "$fpreg" [ "i32"; "i32"; "i32"; "i32"; "i32"; "i32" ] []
    importFn m "fpprt" "fpprt_add_static_roots" "$fproots" [ "i32"; "i32" ] []
    importFn m "fpprt" "fpprt_frame_push" "$fppush" [ "i32" ] []
    importFn m "fpprt" "fpprt_frame_pop" "$fppop" [ "i32" ] []
    importFn m "fpprt" "fpprt_write_ref" "$fpwr" [ "i32"; "i32"; "i32" ] []
    importFn m "fpprt" "fpprt_wasm_roots_base" "$rootsbase" [] [ "i32" ]
    importFn m "fpprt" "fpprt_wasm_roots_register" "$rootsreg" [ "i32" ] []
    importFn m "fpprt" "fpprt_wasm_sstack_top" "$ssptop" [] [ "i32" ]
    importFn m "fpprt" "fpprt_wasm_sstack_base" "$sspbase" [] [ "i32" ]
    importFn m "fpprt" "fpprt_wasm_tiidx_base" "$tiidxbase" [] [ "i32" ]
    importFn m "fpprt" "fpprt_wasm_typeinfo_alloc" "$tialloc" [ "i32" ] [ "i32" ]
    importFn m "fpprt" "fpprt_wasm_refoffs_base" "$refoffsbase" [] [ "i32" ]
    importFn m "fpprt" "fpprt_tid_scans" "$tidscans" [ "i32"; "i32" ] [ "i32" ]
    // deterministic cleanup: watch an object, drain its tag once dead,
    // force a collection (GC.OnCleanup / GC.Collect / Js.watch)
    importFn m "fpprt" "fpprt_watch" "$fpwatch" [ "i32"; "i32"; "i32" ] []
    importFn m "fpprt" "fpprt_idhash" "$fpidh" [ "i32" ] [ "i32" ]
    // weak references and ephemerons: a weak ref is an ephemeron whose key
    // and value are both the target, so it keeps nothing alive and reads as
    // 0 once the target is collected. The general form holds `value` only
    // while `key` lives — a value that points BACK at its key (the adaptive
    // port's callback objects do) still dies, which a weak-key/strong-value
    // table could never manage.
    importFn m "fpprt" "fpprt_weak_new" "$fpweaknew" [ "i32" ] [ "i32" ]
    importFn m "fpprt" "fpprt_weak_get" "$fpweakget" [ "i32" ] [ "i32" ]
    importFn m "fpprt" "fpprt_eph_new" "$fpephnew" [ "i32"; "i32" ] [ "i32" ]
    importFn m "fpprt" "fpprt_eph_key" "$fpephkey" [ "i32" ] [ "i32" ]
    importFn m "fpprt" "fpprt_eph_value" "$fpephval" [ "i32" ] [ "i32" ]
    importFn m "fpprt" "fpprt_drain1" "$fpdrain1" [ "i32" ] [ "i32" ]
    importFn m "fpprt" "fpprt_collect" "$fpcollect" [] []
    importFn m "fpprt" "fpprt_allocated_bytes" "$fpallocated" [] [ "i32" ]
    importFn m "fpprt" "fpprt_env_get" "$fpenvget" [ "i32"; "i32" ] [ "i32" ]
    importFn m "fpprt" "fpprt_env_byte" "$fpenvbyte" [ "i32" ] [ "i32" ]
    // per-object pinning: real under the mmc reactor, aborts under semi —
    // Array.pin's zero-copy contract needs the object to stop moving
    importFn m "fpprt" "fpprt_pin" "$fppin" [ "i32" ] []
    importFn m "fpprt" "fpprt_unpin" "$fppunpin" [ "i32" ] []
    importMem m "fpprt" "memory" 258 32768

// the slot key for an interface method uses the interface's BARE name: the
// declaration, an impl clause and a dispatch site spell its arity and type
// arguments differently, but all mean one slot
let private bareIfaceOf (n : string) : string =
    let n = if n.Contains "$<" then n.Substring (0, n.IndexOf "$<") else n
    match n.IndexOf '`' with i when i > 0 -> n.Substring (0, i) | _ -> n

// GC mode: intern an fpprt type-id for a shape and queue its registration.
// `sizeBytes` is the total object size (header included) for TAGGED/STRUCT, or
// the element size for arrays; `start` is the first-payload word index a
// TAGGED tracer scans from (skipping the header and any raw metadata words).
let private gcTid (st : St) (shapeKey : string) (sizeBytes : int) (kind : int) (start : int) : int =
    match dictTryFind st.Tids shapeKey with
    | Some t -> t
    | None ->
        let t = st.TidNext
        st.TidNext <- t + 1
        dictSet st.Tids shapeKey t
        vecAdd st.TidRegs (t, sizeBytes, kind, start)
        if System.Environment.GetEnvironmentVariable "FPP_TIDDUMP" = "1" then
            eprintfn "TID %d = %s (kind %d)" t shapeKey kind
        t

// intern a FK_STRUCT tid with an explicit ref-offset map (byte offsets of the
// object's pointer words). `start` carries nrefs for the $fpreg call; the
// offsets are recorded in TidRefoffs and emitted into the static g_refoffs pool
// at startup. Lets a tuple/union hold raw inline scalars — the collector traces
// ONLY these offsets, so an even int word is never chased as a pointer.
let private gcTidRef (st : St) (shapeKey : string) (sizeBytes : int) (refoffs : int list) : int =
    match dictTryFind st.Tids shapeKey with
    | Some t -> t
    | None ->
        let t = st.TidNext
        st.TidNext <- t + 1
        dictSet st.Tids shapeKey t
        vecAdd st.TidRegs (t, sizeBytes, FK_STRUCT, List.length refoffs)
        dictSet st.TidRefoffs t refoffs
        if System.Environment.GetEnvironmentVariable "FPP_TIDDUMP" = "1" then
            // (fun r -> string r), never bare `string`: a builtin conversion
            // is not a first-class function under self-host
            eprintfn "TID %d = %s (refoffs %s)" t shapeKey (String.concat "," (List.map (fun r -> string r) refoffs))
        t

// intern a packed-scalar array tid AND map it to CID_ARRAY on first creation,
// so a dynamically seq-typed scalar array (`int[]`/`float[]`/… reached via
// `(x.ToArray() :> seq).GetEnumerator()`) is recognised by $isBuiltinSeq and
// routed to the built-in array iterator. Ref arrays share the eagerly-mapped
// gcArrTid; strings (CID_STRING) never come through here.
let private gcArrTidReg (st : St) (shapeKey : string) (sizeBytes : int) (kind : int) : int =
    let isNew = (dictTryFind st.Tids shapeKey).IsNone
    let t = gcTid st shapeKey sizeBytes kind 0
    if isNew then vecAdd st.TidCid (t, CID_ARRAY)
    t

/// the scalars that share CID_BOXW. Kept in one place: the type test, the
/// downcast and the `:? t as v` binder all have to agree on the set, and a
/// name in one list but not another is a value that tests true and then
/// unboxes as a pointer.
/// which scalars are BOXED into the shared 32-bit box class (CID_BOXW) — the
/// ones a `:?` test unboxes. Their box kinds are 1..8; kind 9 (the native-width
/// pair) is deliberately NOT one of them, as it never was.
///
/// This answers for ONE name the old list did not: `int32`, which is `int`.
/// The list had simply never been told the alias. It changes nothing
/// observable — the sites that ask (a type test, a checked cast) receive the
/// name already canonicalized, which is why `box 3 :?> int32` works today —
/// but an alias answering differently from the type it names is how these
/// lists go wrong in the first place.
let private boxedScalarName (n : string) : bool =
    match TypeInfo.primitiveOf n with
    | Some s -> s.BoxKind >= 1 && s.BoxKind <= 8
    | None -> false

/// Which scalar a box holds, stored as its first word. Without it every
/// 32-bit scalar shared one representation, so `box true :? int` was true,
/// `box true :?> int` handed back 1 where F# throws, and `1 :> obj` compared
/// EQUAL to `true :> obj`. 0 means "not one of these".
let private scalarKindOf (n : string) : int =
    match TypeInfo.primitiveOf n with Some s -> s.BoxKind | None -> 0

/// does a value of this type ride a RAW machine word — never a pointer, never
/// scanned or rooted? Read off the primitive table rather than listed: a
/// non-float primitive of at most a word. (A float32 is a word wide and is not
/// one of these: it rides an f32 register, not an integer word.)
let private rawScalarName (n : string) : bool =
    // a JsObj is a raw HANDLE id into the JS glue's table (linear memory
    // cannot hold externref), which is not a primitive but is certainly raw
    if n = "JsObj" then true
    else
        match TypeInfo.primitiveOf n with
        | Some s -> not s.Float && s.Bytes <= 4
        | None -> false

// the concrete type-constructor a value expression statically denotes, ""
// when underivable. Bare `print` has no runtime value dispatch on linear (a
// raw int is indistinguishable from a pointer), so the backend picks the
// int / float / string path from this.
let rec private printConOf (st : St) (e : Expr) : string =
    match e with
    | ELit (LInt s) ->
        if s.EndsWith "UL" || s.EndsWith "uL" then "uint64"
        elif s.EndsWith "L" || s.EndsWith "l" then "int64"
        else "int"
    | ELit (LFloat s) when s.EndsWith "h" || s.EndsWith "H" -> "float16"
    | ELit (LFloat _) -> "float"
    | ELit (LBool _) -> "bool"
    | ELit (LChar _) -> "char"
    | ELit (LString _) -> "string"
    // `?` is the ANONYMOUS type, not a type NAME: returning it as one made
    // this function answer "?" for a call whose stamped result type never got
    // a concrete name, and "?" is not "float", so `EIf` took the uniform join
    // and BOTH arms boxed. Every `Real.PositiveInfinity` inside a member did
    // it — `Ray3d.IntersectTriangle` boxed its result once per call, which is
    // the 16 bytes an iteration the ray/triangle benchmark still allocated
    // after the by-value work. Unknown must read as unknown: the join then
    // takes the OTHER arm's type, which is the concrete one.
    | EVar (_, sch) | EVarI (_, sch, _) ->
        (match prune sch.Body with TCon ("?", []) -> "" | TCon (n, []) -> n | _ -> "")
    // the intrinsics whose result type is FIXED, whatever the operand:
    // `print (hash x)` classified as "" and printed the int as a string
    | EApp (EUnknown ("hash" | "$hash" | "compare" | "sign" | "$idhash"), _) -> "int"
    | EApp (EUnknown n, _) ->
        // a builtin conversion names its RESULT before the '#'
        let i = n.IndexOf "#"
        if i > 0 then n.Substring (0, i)
        // a class-dispatch call carries the operand type as its LAST segment
        // ("$class:Math:truncate:float") — for the 'a -> 'a members that is
        // also the result type; without it `print (truncate 5.9)` classified
        // as "" and printed the boxed float as a (blank) string
        elif n.StartsWith "$class:" then
            (match n.LastIndexOf ':' with
             | j when j > 0 && j < strLen n - 1 -> n.Substring (j + 1)
             | _ -> "")
        else ""
    | EApp _ ->
        let rec flat e acc = match e with EApp (h, a) -> flat h (a @ acc) | _ -> (e, acc)
        let head, args = flat e []
        (match head with
         // a BUILTIN head whose scheme is just the "?" marker: classify the
         // type-preserving members by their OPERANDS (truncate/sqrt/abs and
         // the operator zoo return their operand type; compare/sign/hash
         // return int) — else `print (truncate 5.9)` printed a blank line
         | (EVar (v, hsch) | EVarI (v, hsch, _)) when
               v.Path = "(builtin)" && (match hsch.Body with TCon ("?", []) -> true | _ -> false) ->
             (match v.Name with
              | "truncate" | "sqrt" | "abs" | "max" | "min"
              | "exp" | "log" | "log2" | "log10" | "pow" | "pown"
              | "sin" | "cos" | "tan" | "asin" | "acos" | "atan" | "atan2"
              | "sinh" | "cosh" | "tanh" | "asinh" | "acosh" | "atanh"
              | "floor" | "ceil" | "ceiling" | "round"
              | "(%)" | "(+)" | "(-)" | "(*)" | "(/)" | "(~-)" | "(**)" ->
                  (match args |> List.map (printConOf st) |> List.filter (fun c -> c <> "" && c <> "?") with
                   | c :: _ -> c
                   | [] -> "")
              | "compare" | "sign" | "hash" -> "int"
              | _ -> "")
         | (EVar (_, sch) | EVarI (_, sch, _)) as hd ->
             let rec peel t k = if k <= 0 then t else (match prune t with TFun (_, r) -> peel r (k - 1) | _ -> t)
             (match prune (peel sch.Body (List.length args)) with
              | TCon ("?", []) -> ""
              | TCon (n, []) -> n
              // a generic result ('a -> 'a members like truncate/sqrt):
              // resolve the var through the call's instantiation names; an
              // unresolved "?" falls back to the ARGUMENT declared at the
              // same var — `print (truncate 5.9)` classified as "" otherwise
              // and printed the boxed float as a (blank) string
              | TVar rv ->
                  let viaInst =
                      (match hd with
                       | EVarI (_, _, inst) ->
                           (match List.tryFindIndex (fun (qv : Var) -> qv.Id = rv.Id) sch.Quantified with
                            | Some k -> (match List.tryItem k inst with Some nm -> nm | None -> "")
                            | None -> "")
                       | _ -> "")
                  if viaInst <> "" && viaInst <> "?" && not (viaInst.StartsWith "'") && not (viaInst.StartsWith "#") then viaInst
                  else
                      let rec pars t k acc =
                          match prune t with
                          | TFun (a, r) -> pars r (k + 1) ((k, a) :: acc)
                          | _ -> acc
                      (match pars sch.Body 0 []
                             |> List.tryPick (fun (k, pt) ->
                                 match prune pt with
                                 | TVar pv when pv.Id = rv.Id -> List.tryItem k args
                                 | _ -> None) with
                       | Some argE -> printConOf st argE
                       | None -> "")
              | _ -> "")
         | ELam (ps, body) when List.length args >= List.length ps -> printConOf st body
         | _ -> "")
    | EField (_, fname, owner) ->
        (match dictTryFind st.RecFieldTypes owner with
         | Some fs -> (match fs |> List.tryPick (fun (n, t) -> if n = fname then Some t else None) with Some t -> t | None -> "")
         | None -> "")
    | ECast (tn, _, _) -> tn
    | EPrim (op, _) ->
        // arithmetic carries its operand type as the op suffix (+f, -l, …).
        // EVERY kind letter must strip: `v` (uint64) did not, so `x >>> 58`
        // classified as "" and `|> int` fell through to the identity — the
        // BOX POINTER came back as the count (DeltaOperationList64's 6-bit
        // count, which drove the Myers diff into an endless churn).
        let n = strLen op
        let sfx = if n > 1 then op.Substring (n - 1) else ""
        let b0 = if n > 1 then op.Substring (0, n - 1) else op
        // `not` also ends in a kind letter — strip only when what remains is
        // itself an operator
        let stripped =
            (sfx = "f" || sfx = "s" || sfx = "l" || sfx = "w" || sfx = "v" || sfx = "p" || sfx = "h" || sfx = "t")
            && (match b0 with
                | "+" | "-" | "*" | "/" | "%" | "u-" | "sqrt" | "truncate" | "abs"
                | "&&&" | "|||" | "^^^" | "<<<" | ">>>" | "u~~~"
                | "<" | ">" | "<=" | ">=" | "=" | "<>" -> true
                | _ -> false)
        let b = if stripped then b0 else op
        (match b with
         | "<" | ">" | "<=" | ">=" | "=" | "<>" | "&&" | "||" | "not"
         | "=i" | "<>i" | "=t" | "<>t" | "<t" | ">t" | "<=t" | ">=t" -> "bool"
         | _ when op.Contains "@" &&
                  (match op.Substring (0, op.IndexOf "@") with
                   | "<" | ">" | "<=" | ">=" | "=" | "<>" -> true | _ -> false) -> "bool"
         | "+" | "-" | "*" | "/" | "%" | "u-" | "sqrt" | "truncate" | "abs"
         | "&&&" | "|||" | "^^^" | "<<<" | ">>>" | "u~~~" when stripped ->
             (match sfx with
              | "l" -> "int64"
              | "s" -> "float32"
              | "w" -> "uint32"
              | "v" -> "uint64"
              | "p" -> "nativeint"
              | "h" -> "float16"
              | "t" -> "string"
              | _ -> "float")
         | "+" | "-" | "*" | "/" | "%" | "&&&" | "|||" | "^^^" | "<<<" | ">>>" | "u-" | "u~~~" | "abs" -> "int"
         | _ -> "")
    | EIf (_, a, b) -> (let x = printConOf st a in if x <> "" then x else printConOf st b)
    | ELet (_, _, _, _, b) -> printConOf st b
    | ESeq xs -> (match List.tryLast xs with Some b -> printConOf st b | None -> "")
    | EMatch (_, cs) ->
        (match cs |> List.map (fun (_, _, b) -> printConOf st b) |> List.filter (fun s -> s <> "") with
         | x :: _ -> x
         | [] -> "")
    | _ -> ""

/// Type names whose REPRESENTATION is a raw scalar although the name is not a
/// scalar type: an enum (its slot holds the tag's int) and a COLLAPSED
/// single-field record (`[<Struct>] type Symbol = { Id : int }` IS its int).
/// Separate from `rawScalarName`, which also answers "which scalar type is
/// this" for boxing and `:?` — those must keep naming real scalar types, while
/// TRACING has to follow the representation or a collection chases an integer.
let mutable private rawReprNames : Dict<string, bool> = dictNew ()
let private rawReprName (n : string) : bool =
    rawScalarName n || (dictTryFind rawReprNames n).IsSome

let rec private refKindOfTy (t : Type) : RefKind =
    match prune t with
    | TVar _ -> RKGen
    // `unit` is RAW. It carries no information, it is always the constant 0,
    // and it can never be a pointer — but it was not in `rawScalarName` (that
    // predicate also NAMES a box type, and unit has no storage kind), so it
    // came back RKRef and every unit binder was rooted and boxed. `let u = ()`
    // in expression position cost 16 bytes, which is what a NULLARY call costs
    // once inlined: the inliner binds the argument, so `Real.PositiveInfinity`,
    // `V3d.Zero` and every other `()`-taking member allocated per call.
    | TCon ("unit", _) -> RKRaw
    | TCon (n, _) -> if rawReprName n then RKRaw else RKRef
    | TFun _ | TTuple _ -> RKRef
    | TApp (h, _) -> (match prune h with TVar _ -> RKGen | _ -> RKRef)

/// The concrete scalar an expression yields, wherever refKindOfExpr would call
/// it RKRaw — mirrors that function's raw paths, so a box always knows which
/// type it holds. "" only if the kind itself was not raw.
let rec private rawScalarNameOfExpr (e : Expr) : string =
    match e with
    | ELit (LInt s) ->
        // the SUFFIX names the type: `3uy` is a byte, not an int, and boxing
        // it as one made `box 3uy :? byte` false and `:? int` true
        // no System.Char.IsDigit / ToLowerInvariant here: this file is
        // compiler SOURCE and has to stay inside the self-hosting subset —
        // they stubbed, and stage-1 trapped the moment a literal was boxed
        let isDig (c : char) = c >= '0' && c <= '9'
        let lower (c : char) = if c >= 'A' && c <= 'Z' then char (int c + 32) else c
        let suf =
            let mutable i = s.Length
            while i > 0 && not (isDig s.[i - 1]) do i <- i - 1
            let mutable acc = ""
            for j in i .. s.Length - 1 do acc <- acc + string (lower s.[j])
            acc
        (match suf with
         | "uy" -> "byte"
         | "y" -> "sbyte"
         | "s" -> "int16"
         | "us" -> "uint16"
         | "u" | "ul" -> "uint32"
         | "n" -> "nativeint"
         | "un" -> "unativeint"
         | "l" -> ""          // int64
         | "" -> "int"
         | _ -> "")
    | ELit (LBool _) -> "bool"
    | ELit (LChar _) -> "char"
    | EVar (_, sch) | EVarI (_, sch, _) ->
        (match prune sch.Body with TCon (n, _) when rawScalarName n -> n | _ -> "")
    | EApp (_, _) ->
        let rec flat e acc = match e with EApp (h, a) -> flat h (a @ acc) | _ -> (e, acc)
        let head, args = flat e []
        (match head with
         | (EVar (_, sch) | EVarI (_, sch, _)) as hd ->
             let rec peel t n = if n <= 0 then t else (match prune t with TFun (_, r) -> peel r (n - 1) | _ -> t)
             (match prune (peel sch.Body (List.length args)) with
              | TCon (n, _) when rawScalarName n -> n
              | TVar rv ->
                  (match hd with
                   | EVarI (_, _, inst) ->
                       (match List.tryFindIndex (fun (qv : Var) -> qv.Id = rv.Id) sch.Quantified with
                        | Some k -> (match List.tryItem k inst with Some nm when rawScalarName nm -> nm | _ -> "")
                        | None -> "")
                   | _ -> "")
              | _ -> "")
         | ELam (_, body) -> rawScalarNameOfExpr body
         // A BUILTIN CONVERSION NAMES ITS RESULT TYPE. `byte 7` reaches here
         // as `byte#i 7`, whose head is an unknown rather than a scheme-
         // carrying variable — so nothing named it and the box fell back to
         // `int`. `box (byte 7) :? byte` was then FALSE and `:? int` true: the
         // box carried the wrong type, which is the whole job of a box.
         | EUnknown n ->
             let b = match n.IndexOf '#' with i when i > 0 -> n.Substring (0, i) | _ -> n
             if rawScalarName b then b else ""
         | _ -> "")
    | EArrayLen _ -> "int"
    | ETypeTest _ -> "bool"
    | EIndex (k, _, _) -> if rawScalarName k then k else ""
    | EPrim (op, _) ->
        let b = if op.Length > 1 && (op.EndsWith "f" || op.EndsWith "s" || op.EndsWith "l") then op.Substring (0, op.Length - 1) else op
        (match b with
         | "<" | ">" | "<=" | ">=" | "=" | "<>" -> "bool"
         | "&&" | "||" | "not" when op = b -> "bool"
         | "+w" | "-w" | "*w" | "/w" | "%w" | "<<<w" | ">>>w" -> "uint32"
         | _ when op = b -> "int"
         | _ -> "")
    | EIf (_, a, b) -> (let x = rawScalarNameOfExpr a in if x <> "" then x else rawScalarNameOfExpr b)
    | ELet (_, _, _, _, body) -> rawScalarNameOfExpr body
    | ESeq xs -> (match List.tryLast xs with Some b -> rawScalarNameOfExpr b | None -> "")
    | EMatch (_, cs) | ETry (_, cs) ->
        (match cs |> List.map (fun (_, _, b) -> rawScalarNameOfExpr b) |> List.filter (fun x -> x <> "") with
         | x :: _ -> x
         | [] -> "")
    | _ -> ""

// the ref-kind of an EXPRESSION's value, from its static type. Conservative:
// anything it cannot pin down is RKGen (→ the container falls back to the safe
// tagged form). It NEVER answers RKRaw unless sure — a ref mis-classified raw
// would drop a live pointer from the scan.
let rec private refKindOfExpr (e : Expr) : RefKind =
    match e with
    | ELit (LInt s) -> if s.EndsWith "L" || s.EndsWith "l" then RKRef else RKRaw
    | ELit (LBool _) | ELit (LChar _) -> RKRaw
    | ELit (LFloat s) when s.EndsWith "h" || s.EndsWith "H" -> RKRaw
    | ELit (LFloat _) | ELit (LString _) -> RKRef
    | ELit (LNull) -> RKRef
    | EVar (_, sch) | EVarI (_, sch, _) -> refKindOfTy sch.Body
    | EApp (_, _) ->
        // flatten the whole application spine so a CURRIED call
        // (`EApp(EApp(f,a1),a2)`) and a beta-redex (`EApp(ELam…,args)`, e.g. an
        // eta-expansion) resolve their result kind, not just a direct EVar head.
        let rec flat e acc = match e with EApp (h, a) -> flat h (a @ acc) | _ -> (e, acc)
        let head, args = flat e []
        (match head with
         | (EVar (_, sch) | EVarI (_, sch, _)) as hd ->
             let rec peel t n = if n <= 0 then t else (match prune t with TFun (_, r) -> peel r (n - 1) | _ -> t)
             (match prune (peel sch.Body (List.length args)) with
              | TVar rv ->
                  // a call whose result rides a quantified type var: resolve it through
                  // the call's instantiation NAMES (EVarI.inst, positional to Quantified)
                  // so a concrete raw result (an `int`-returning generic) is RKRaw.
                  (match hd with
                   | EVarI (_, _, inst) ->
                       (match List.tryFindIndex (fun (qv : Var) -> qv.Id = rv.Id) sch.Quantified with
                        | Some k -> (match List.tryItem k inst with Some nm -> (if rawScalarName nm then RKRaw else RKRef) | None -> RKGen)
                        | None -> RKGen)
                   | _ -> RKGen)
              | rt -> refKindOfTy rt)
         // a fully-applied beta-redex resolves to its body's kind
         | ELam (ps, body) when List.length args >= List.length ps -> refKindOfExpr body
         // A BUILTIN CONVERSION NAMES ITS RESULT TYPE: `byte 7` arrives as
         // `byte#i 7`, whose head is an unknown rather than a scheme-carrying
         // variable. Unclassified it answered RKGen, so `box (byte 7)` built NO
         // BOX AT ALL and the raw word travelled as an `obj` — every `:?` on it
         // was false, including `:? int`. Only the RAW results are claimed
         // here; a float or int64 conversion yields a box of its own, and
         // saying so is a separate change with its own blast radius.
         | EUnknown n ->
             let b = match n.IndexOf '#' with i when i > 0 -> n.Substring (0, i) | _ -> n
             if rawScalarName b then RKRaw else RKGen
         | _ -> RKGen)
    // a COLLAPSED record literal is its field: `{ Id = 2 }` of
    // `[<Struct>] type Symbol = { Id : int }` yields the bare int, so the slot
    // that stores it holds a raw word. Classified RKRef by the catch-all
    // below, the cons cell traced the 2 as a pointer.
    | ERecord (n, _) | ERecordExt (n, _, _) when rawReprName n -> RKRaw
    | ETuple _ | EListLit _ | EArray _ | EArrayCreate _ | ERecord _ | ERecordExt _ | ECtor _ | ELam _ -> RKRef
    // an array length / type test is always a raw scalar (int / bool), never a
    // pointer — a generic aggregate storing one must exclude it from its scan
    | EArrayLen _ | ETypeTest _ | EArrayPin _ | EArrayUnpin _ | EArrayBytes _ -> RKRaw
    | EPrim (op, _) ->
        let b = if op.Length > 1 && (op.EndsWith "f" || op.EndsWith "s" || op.EndsWith "l") then op.Substring (0, op.Length - 1) else op
        (match b with
         // int arithmetic / comparisons / bool ops -> a raw scalar result;
         // the `w` (uint32) forms are raw i32 words too
         | "+w" | "-w" | "*w" | "/w" | "%w" | "<<<w" | ">>>w" -> RKRaw
         // …AND THE BITWISE AND COMPARISON `w` FORMS. Only arithmetic and the
         // shifts were listed, so `(data <<< 1) ||| uint32 k` — adaptive's
         // SetNode packing a kind and a payload into one uint32 — classified
         // RKGen. The mutable then took the WITNESS-selected cell, whose
         // tagged payload is scanned: the raw 12 in it was read as a pointer
         // and the collector aborted (`BADFIELD tid=… val=0x0000000c`). A `w`
         // comparison answers a bool, which is as raw as the int forms.
         | "&&&w" | "|||w" | "^^^w" | "~~~w" | "u~~~w" -> RKRaw
         | "<w" | ">w" | "<=w" | ">=w" | "=w" | "<>w" -> RKRaw
         | "+" | "-" | "*" | "/" | "%" when op = b -> RKRaw
         | "<" | ">" | "<=" | ">=" | "=" | "<>" -> RKRaw
         | "&&" | "||" | "not" | "&&&" | "|||" | "^^^" | "<<<" | ">>>" when op = b -> RKRaw
         // the UNARY int forms are raw too. Left out, `box (-2)` saw RKGen,
         // skipped its box, and the raw -2 in an obj slot was dereferenced
         // as a pointer — a memory fault at 0xfffffffe
         | "u-" | "u~~~" | "u+" when op = b -> RKRaw
         // a float/int64-suffixed op yields a boxed scalar (pointer)
         | _ when op <> b -> RKRef
         | _ -> RKGen)
    | EIndex (k, _, _) ->
        // `arr.[i]` rides the array's ELEMENT kind, carried as the node's kind
        // string `k`. A concrete raw scalar (int/char/bool/…) is an even RAW word,
        // so the cons head must be RKRaw — excluded from refoffs, never chased as a
        // pointer. Without this the element was RKGen with no witness and rebuilt
        // under the tag-scanning gcListTid, which traced a raw int as a ref.
        if rawScalarName k then RKRaw else RKRef
    | EIf (_, a, b) -> (match refKindOfExpr a, refKindOfExpr b with x, y when x = y -> x | RKGen, y -> y | x, RKGen -> x | _ -> RKGen)
    | ELet (_, _, _, _, body) -> refKindOfExpr body
    | ESeq xs -> (match List.tryLast xs with Some b -> refKindOfExpr b | None -> RKGen)
    | EMatch (_, cs) | ETry (_, cs) ->
        (match cs |> List.map (fun (_, _, b) -> refKindOfExpr b) |> List.filter (fun k -> k <> RKGen) with
         | [] -> RKGen
         | x :: rest -> if List.forall (fun k -> k = x) rest then x else RKGen)
    | _ -> RKGen

// the type-var id of an expression whose value's type IS a type parameter (a
// generic aggregate element). Matches the RKGen cases of refKindOfExpr; used to
// find the witness param that describes the element for the GC scan map.
let rec private tyVarIdOfExpr (e : Expr) : int option =
    let ofTy t = match prune t with TVar v -> Some v.Id | _ -> None
    // the ELEMENT type-var of a generic array `'a[]` expression, for `arr.[i]`
    // whose result rides the element's type var — the witness the collector needs.
    let arrElemVar (arr : Expr) : int option =
        let elemOf ty =
            match prune ty with
            | TCon ("array", (el :: _)) -> ofTy el
            | TApp (h, (el :: _)) -> (match prune h with TCon ("array", _) -> ofTy el | _ -> None)
            | _ -> None
        match arr with EVar (_, sch) | EVarI (_, sch, _) -> elemOf sch.Body | _ -> None
    match e with
    | EVar (_, sch) | EVarI (_, sch, _) -> ofTy sch.Body
    | EApp ((EVar (_, sch) | EVarI (_, sch, _)), args) ->
        let rec peel t n = if n <= 0 then t else (match prune t with TFun (_, r) -> peel r (n - 1) | _ -> t)
        ofTy (peel sch.Body (List.length args))
    | EIndex (_, arr, _) -> arrElemVar arr
    | EIf (_, a, b) -> (match tyVarIdOfExpr a with Some x -> Some x | None -> tyVarIdOfExpr b)
    | ELet (_, _, _, _, body) -> tyVarIdOfExpr body
    | ESeq xs -> (match List.tryLast xs with Some b -> tyVarIdOfExpr b | None -> None)
    | EMatch (_, cs) | ETry (_, cs) -> cs |> List.tryPick (fun (_, _, b) -> tyVarIdOfExpr b)
    | _ -> None

// where a captured-mutable cell keeps its value: at offset 0 in the standalone
// headerless cell, or after the fpprt header in GC mode (a cell is a TAGGED
// object so its value is scanned)
let private cellOff () : int = if gc then HDR else 0

let private key (v : VarId) : string = v.Path + ":" + string v.Offset

// AN EMITTED NAME IS A 32-BIT HASH OF THE KEY, AND TWO KEYS CAN COLLIDE.
// `abs (strHash …)` over ~18000 functions is a birthday problem with a real
// probability (~7% at that count), and it landed: two distinct functions came
// out as `$f348013614`, so the second's declaration overwrote the first's type
// and a call went to a body with another signature. wasm-tools said "func 8556
// failed to validate: type mismatch: expected f64, found i64" and nothing in
// the compiler said anything at all.
//
// The name is now UNIQUE by construction: the first key to claim a spelling
// keeps it, and a colliding key takes the next free suffix. Deterministic —
// the claim order is the emission order, which is a function of the input, so
// the self-host fixpoint still reproduces byte for byte.
let mutable private nameOfKey : Dict<string, string> = dictNew<string, string> ()
let mutable private keyOfName : Dict<string, string> = dictNew<string, string> ()
let private uniqueName (prefix : string) (k : string) : string =
    match dictTryFind nameOfKey (prefix + k) with
    | Some n -> n
    | None ->
        let bare = prefix + string (abs (strHash k))
        let mutable cand = bare
        let mutable i = 0
        while (match dictTryFind keyOfName cand with
               | Some owner -> owner <> prefix + k
               | None -> false) do
            i <- i + 1
            cand <- bare + "_" + string i
        dictSet keyOfName cand (prefix + k)
        dictSet nameOfKey (prefix + k) cand
        cand
let private resetNameTables () : unit =
    nameOfKey <- dictNew<string, string> ()
    keyOfName <- dictNew<string, string> ()
let private fn (v : VarId) : string = uniqueName "$f" (key v)
let private gl (v : VarId) : string = uniqueName "$g" (key v)

let private err (st : St) (m : string) : unit =
    match st.GapSink with
    | Some v -> vecAdd v m
    | None -> vecAdd st.Errors m

// a UTF-16 string constant, baked into the active data segment; its address
// is stable and even (a heap pointer). Layout: [i32 kind=1][i32 nunits][u16..]
let private internStr (st : St) (s : string) : int =
    match dictTryFind st.Consts s with
    | Some a -> a
    | None ->
        let addr = st.ConstNext
        // the literal is the RAW source token (quotes, escapes and all) —
        // unescape it to little-endian UTF-16 unit bytes, the same routine
        // the wasm-GC backend uses
        let ub = Fpp.Backend.StrLit.unescape s
        let n = ub.Length / 2
        // header = the string class-id (nunits @4 and units @8 unchanged, so
        // the string runtime functions need no adjustment)
        emitByte st.ConstData (CID_STRING &&& 0xFF); emitByte st.ConstData ((CID_STRING >>> 8) &&& 0xFF)
        emitByte st.ConstData ((CID_STRING >>> 16) &&& 0xFF); emitByte st.ConstData ((CID_STRING >>> 24) &&& 0xFF)
        emitByte st.ConstData (n &&& 0xFF); emitByte st.ConstData ((n >>> 8) &&& 0xFF)
        emitByte st.ConstData ((n >>> 16) &&& 0xFF); emitByte st.ConstData ((n >>> 24) &&& 0xFF)
        for b in ub do emitByte st.ConstData (int b)
        // 4-align the next constant
        let total = 8 + 2 * n
        let pad = (4 - (total &&& 3)) &&& 3
        for _ in 1 .. pad do emitByte st.ConstData 0
        st.ConstNext <- st.ConstNext + total + pad
        dictSet st.Consts s addr
        addr

// GC: assign a string constant its root-table slot (1-based; slot 0 is the
// scratch buffer) and record its UTF-16 bytes for startup allocation. No data
// segment — constants become fpprt objects kept alive by the root table.
let private internStrGc (st : St) (s : string) : int =
    match dictTryFind st.Consts s with
    | Some slot -> slot
    | None ->
        let slot = st.RootNext
        st.RootNext <- slot + 1
        vecAdd st.GcConstData (slot, Fpp.Backend.StrLit.unescape s)
        dictSet st.Consts s slot
        slot

// intern a RAW string value (already-decoded text, NOT a quoted source literal):
// each char is one UTF-16 unit verbatim. `unescape` is for LITERALS — it strips
// surrounding quotes and processes `\` escapes and UTF-8, which mangles the baked
// PRELUDE source (its own `\n`/`\\` and first/last chars), flattening the parse.
let private internStrRawGc (st : St) (s : string) : int =
    let key = "raw:" + s
    match dictTryFind st.Consts key with
    | Some slot -> slot
    | None ->
        let slot = st.RootNext
        st.RootNext <- slot + 1
        let out = vecNew<byte> ()
        let mutable k = 0
        while k < strLen s do
            let u = int (charAt s k)
            vecAdd out (byte (u % 256))
            vecAdd out (byte ((u / 256) % 256))
            k <- k + 1
        vecAdd st.GcConstData (slot, vecToArray out)
        dictSet st.Consts key slot
        slot

/// the STANDALONE twin of internStrRawGc: already-decoded text baked into the
/// data segment, each char one UTF-16 unit verbatim. Interning raw text through
/// `internStr` instead ran `unescape` over it, which STRIPS THE FIRST AND LAST
/// CHARACTER (they are a literal's quotes) — so `typeName<int>` answered "n"
/// and a stamped `typeName<'a>` at float answered "loa".
let private internStrRaw (st : St) (s : string) : int =
    let quoted =
        let out = vecNew<char> ()
        vecAdd out '"'
        let mutable k = 0
        while k < strLen s do
            let c = charAt s k
            if c = '"' || c = '\\' then vecAdd out '\\'
            vecAdd out c
            k <- k + 1
        vecAdd out '"'
        System.String (vecToArray out)
    internStr st quoted

// a string constant as a value: standalone bakes it at a fixed address; GC
// loads its (possibly relocated) pointer from the root table
let private lowStrConst (st : St) (s : string) : LExpr =
    if gc then LLoad (W, LGetGlobal "$roots", 4 * internStrGc st s)
    else LConstW (internStr st s)

// a RAW (un-unescaped) string constant — for the baked prelude source text.
let private lowStrConstRaw (st : St) (s : string) : LExpr =
    if gc then LLoad (W, LGetGlobal "$roots", 4 * internStrRawGc st s)
    else LConstW (internStrRaw st s)

// ---- tag helpers (operate on the wasm stack) ------------------------------
let private tagi (f : Fn) : unit =           // i32 int -> tagged
    ic f 1; ins f "i32.shl"; ic f 1; ins f "i32.or"
let private untagi (f : Fn) : unit =         // tagged -> i32 int
    ic f 1; ins f "i32.shr_s"
let private constInt (f : Fn) (n : int) : unit =
    ic f ((n <<< 1) ||| 1)

// ---- the runtime, emitted as wasm -----------------------------------------
let private rtTypesLin (m : Mod) : unit =
    tyFunc m "$lt_i2i" [ "i32" ] [ "i32" ]
    tyFunc m "$lt_ii2i" [ "i32"; "i32" ] [ "i32" ]
    tyFunc m "$lt_iii2i" [ "i32"; "i32"; "i32" ] [ "i32" ]
    tyFunc m "$lt_iiii2i" [ "i32"; "i32"; "i32"; "i32" ] [ "i32" ]
    tyFunc m "$lt_i2v" [ "i32" ] []
    tyFunc m "$lt_v2v" [] []
    tyFunc m "$fd_write" [ "i32"; "i32"; "i32"; "i32" ] [ "i32" ]
    // the closure calling convention: (environment, argument) -> result
    tyFunc m "$lclo" [ "i32"; "i32" ] [ "i32" ]
    // the exception tag carries the thrown value (a tagged i32)
    tyFunc m "$exntag" [ "i32" ] []
    // GC shadow stack: push a value (i32->void), pop one (void->i32)
    tyFunc m "$lt_v2i" [] [ "i32" ]
    // $atol: string pointer -> raw i64
    tyFunc m "$lt_i2j" [ "i32" ] [ "i64" ]
    // $atof: string pointer -> raw f64
    tyFunc m "$lt_i2d" [ "i32" ] [ "f64" ]
    // WASI path_open: (dirfd, dirflags, path, len, oflags, rights, rights_inh, fdflags, retptr)
    tyFunc m "$lt_po" [ "i32"; "i32"; "i32"; "i32"; "i32"; "i64"; "i64"; "i32"; "i32" ] [ "i32" ]
    // $memcopy: (dst, src, n) -> ()
    tyFunc m "$lt_iii2v" [ "i32"; "i32"; "i32" ] []
    // half-precision: $h2f (bits -> f32), $f2h (f32 -> bits), $f2h64 (f64 -> bits)
    rtTypes12 m
    rtTypesHalf m


let private rtDeclsLin (m : Mod) : unit =
    importFn m "wasi_snapshot_preview1" "fd_write" "$fd_write" [ "i32"; "i32"; "i32"; "i32" ] [ "i32" ]
    // host FILE READS (readTextRaw/existsRaw): WASI against the preopened
    // dir (fd 3) — what lets the SELF-HOSTED compiler load real sources
    importFn m "wasi_snapshot_preview1" "path_open" "$path_open" [ "i32"; "i32"; "i32"; "i32"; "i32"; "i64"; "i64"; "i32"; "i32" ] [ "i32" ]
    importFn m "wasi_snapshot_preview1" "fd_read" "$fd_read" [ "i32"; "i32"; "i32"; "i32" ] [ "i32" ]
    importFn m "wasi_snapshot_preview1" "fd_close" "$fd_close" [ "i32" ] [ "i32" ]
    importFn m "wasi_snapshot_preview1" "fd_filestat_get" "$fd_filestat_get" [ "i32"; "i32" ] [ "i32" ]
    // the monotonic clock (Time.now): id, precision, out-pointer -> errno
    importFn m "wasi_snapshot_preview1" "clock_time_get" "$clock_time_get" [ "i32"; "i64"; "i32" ] [ "i32" ]
    // the JS boundary (browser host): one import per Js.* primitive, module
    // "jslin". Handles/ints/bools cross raw, floats f64, strings as linear
    // pointers. Registered ONLY when the program touches Js.* — an unused
    // import set would break plain wasmtime programs at instantiation.
    if jsUsed then
        importFn m "jslin" "global" "$jsi_global" [ "i32" ] [ "i32" ]
        importFn m "jslin" "get" "$jsi_get" [ "i32"; "i32" ] [ "i32" ]
        importFn m "jslin" "set" "$jsi_set" [ "i32"; "i32"; "i32" ] []
        importFn m "jslin" "getNum" "$jsi_getNum" [ "i32"; "i32" ] [ "f64" ]
        importFn m "jslin" "setNum" "$jsi_setNum" [ "i32"; "i32"; "f64" ] []
        importFn m "jslin" "item" "$jsi_item" [ "i32"; "i32" ] [ "i32" ]
        importFn m "jslin" "itemSet" "$jsi_itemSet" [ "i32"; "i32"; "i32" ] []
        for a in 0 .. 12 do
            importFn m "jslin" ("call" + string a) ("$jsi_call" + string a) (List.replicate (2 + a) "i32") [ "i32" ]
        for a in 0 .. 2 do
            importFn m "jslin" ("new" + string a) ("$jsi_new" + string a) (List.replicate (1 + a) "i32") [ "i32" ]
        importFn m "jslin" "num" "$jsi_num" [ "f64" ] [ "i32" ]
        importFn m "jslin" "toNum" "$jsi_toNum" [ "i32" ] [ "f64" ]
        importFn m "jslin" "bool" "$jsi_bool" [ "i32" ] [ "i32" ]
        importFn m "jslin" "toBool" "$jsi_toBool" [ "i32" ] [ "i32" ]
        importFn m "jslin" "str" "$jsi_str" [ "i32" ] [ "i32" ]
        importFn m "jslin" "toStr" "$jsi_tostr" [ "i32" ] [ "i32" ]
        importFn m "jslin" "mkFn" "$jsi_mkFn" [ "i32" ] [ "i32" ]
        importFn m "jslin" "undef" "$jsi_undef" [] [ "i32" ]
        importFn m "jslin" "obj" "$jsi_obj" [] [ "i32" ]
        importFn m "jslin" "arr" "$jsi_arr" [] [ "i32" ]
        importFn m "jslin" "push" "$jsi_push" [ "i32"; "i32" ] []
        for sfx in [ "U8"; "U16"; "I32"; "F32"; "F64" ] do
            importFn m "jslin" ("view" + sfx) ("$jsi_view" + sfx) [ "i32"; "i32" ] [ "i32" ]
        // [<JsImport>] typed externs: module "jsxl", the kind signature
        // mangled into the import name so the glue's Proxy can wrap the
        // user's plain function with the per-kind conversions
        for _, (fnm, nm, pks, rk) in dictPairs jsxSigs do
            let vt k = if k = "d" then "f64" else "i32"
            importFn m "jsxl" nm fnm
                (pks |> List.filter (fun k -> k <> "u") |> List.map vt)
                (if rk = "u" then [] else [ vt rk ])
    // Plain user externs: a raw-ABI import, registered whenever declared (an
    // unreferenced extern is DCE-safe: nothing calls it, but the import only
    // exists when the program declared it, so programs without externs stay
    // import-free).
    //
    // The module they come from is "env" — a host the runner supplies, which
    // for a hand-written one can import fpprt's memory and read the heap.
    //
    // FPP_EXTERN_MODULE names a different one. C interop means the C side
    // reads and writes the F++ heap through the pointers it is handed, so both
    // sides must share ONE linear memory; the practical way to get that from
    // emscripten is to compile the C INTO the fpprt reactor, which `--gc`
    // merges in — and then these imports have to name "fpprt" to find it.
    // A separate module would be given a memory of its own, and every pointer
    // handed across would name somebody else's bytes.
    let externModule =
        match System.Environment.GetEnvironmentVariable "FPP_EXTERN_MODULE" with
        | null -> "env"
        | "" -> "env"
        | m2 -> m2
    for _, (fnm, nm, pks, rk) in dictPairs envSigs do
        let vt k = if k = "d" then "f64" else "i32"
        importFn m externModule nm fnm
            (pks |> List.filter (fun k -> k <> "u") |> List.map vt)
            (if rk = "u" then [] else [ vt rk ])
    // GC mode imports fpprt's memory + API (all imports must precede declared
    // functions in the index space); the standalone path defines+exports its own
    if gc then importFpprt m else exportMem m "memory"
    if gc && gcExportMem then exportMem m "memory"
    // GC shadow-stack push/pop for in-flight roots (declared before the string
    // helpers so declaration order matches body-emission order)
    if gc then (declFn m "$spush" "$lt_i2v"; declFn m "$spop" "$lt_v2i")
    declFn m "$lalloc" "$lt_i2i"
    declFn m "$str_of_int" "$lt_i2i"
    declFn m "$str_of_char" "$lt_i2i"
    declFn m "$str_cat" "$lt_ii2i"
    declFn m "$prints" "$lt_i2v"
    declFn m "$eprints" "$lt_i2v"
    declFn m "$printraw" "$lt_i2v"
    declFn m "$ftoa6" "$lt_i2i"
    declFn m "$streq" "$lt_ii2i"
    declFn m "$str_starts" "$lt_ii2i"
    declFn m "$str_ends" "$lt_ii2i"
    declFn m "$str_find" "$lt_iii2i"
    declFn m "$str_last_find" "$lt_ii2i"
    declFn m "$strsub" "$lt_iii2i"
    declFn m "$str_trim" "$lt_i2i"
    declFn m "$str_replace" "$lt_iii2i"
    declFn m "$str_find_char" "$lt_ii2i"
    declFn m "$str_last_find_char" "$lt_ii2i"
    declFn m "$str_split_char" "$lt_ii2i"
    declFn m "$str_upper" "$lt_i2i"
    declFn m "$str_lower" "$lt_i2i"
    declFn m "$str_chars" "$lt_i2i"
    declFn m "$str_pad" "$lt_iiii2i"
    declFn m "$str_trim_start_chars" "$lt_ii2i"
    declFn m "$str_trim_end_chars" "$lt_ii2i"
    declFn m "$str_insert" "$lt_iii2i"
    declFn m "$str_remove2" "$lt_iii2i"
    declFn m "$str_cmp" "$lt_ii2i"
    declFn m "$cmpv" "$lt_ii2i"
    declFn m "$eqv" "$lt_ii2i"
    declFn m "$hashv" "$lt_i2i"
    declFn m "$lappend" "$lt_ii2i"
    declFn m "$isBuiltinSeq" "$lt_i2i"
    declFn m "$literNew" "$lt_i2i"
    declFn m "$literNext" "$lt_i2i"
    declFn m "$literCur" "$lt_i2i"
    declFn m "$atoi" "$lt_i2i"
    declFn m "$atol" "$lt_i2j"
    declFn m "$readfile" "$lt_i2i"
    declFn m "$fexists" "$lt_i2i"
    // raw linear-memory access (the Mem module): size probe and block copy
    declFn m "$memsize" "$lt_v2i"
    declFn m "$memcopy" "$lt_iii2v"
    // shortest-form float formatting (print <float>, string <float>)
    declFn m "$ftoa_s" "$lt_i2i"
    // int64/uint64 decimal formatting (print <int64>, string <int64>)
    declFn m "$ltoa_s" "$lt_i2i"
    declFn m "$ultoa_s" "$lt_i2i"
    // callback/cleanup-closure registration: needed by JS callbacks AND by
    // GC.OnCleanup (gc mode parks cleanup closures in the same slot area)
    if jsUsed || gc then declFn m "$cbreg" "$lt_i2i"
    // gc: drain the dead cleanup queue, invoking each parked closure
    if gc then (declFn m "$gcdrain" "$lt_v2v"; declFn m "$rootswipe" "$lt_v2v")
    // JS interop helpers: the JS->wasm call bridge and the string-shell
    // allocator the glue fills (utf-16 units at +8)
    if jsUsed then
        declFn m "$jscall" "$lt_ii2i"
        declFn m "$lin_salloc" "$lt_i2i"
    // half-precision widen/narrow, declared LAST — rtCore12/rtCoreHalf emit
    // their bodies last too (the function and code sections are positional)
    rtDecls12 m
    rtDeclsHalf m
    declFn m "$atof" "$lt_i2d"
    declFn m "$novt" "$lt_ii2i"
    // ... and one per WIDER slot shape. A vtable slot that carries witness
    // parameters is entered through a call_indirect of its own type, and a
    // 0 row is index 0 — `$novt`, whose type is the two-argument one. The
    // check then fails BEFORE the trap, and the engine says "indirect call
    // type mismatch" with nothing to name. Each width has its own trap now,
    // so a missing row is a NAMED frame again (~/claude/fpp-base-snags.md #48).
    declFn m "$novt3" "$lt_iii2i"
    declFn m "$novt4" "$lt_iiii2i"
    declFn m "$clseq" "$lt_ii2i"
    declFn m "$clshash" "$lt_ii2i"
    declFn m "$showv" "$lt_i2i"
    declFn m "$strv" "$lt_i2i"

// $atoi(s): signed decimal string -> raw i32, over the linear string layout
// (len at +4, UTF-16 units at +8). Mirrors the wasm-GC oracle's $atoi: an
// optional leading '-', then digits; no error path (the compiler parses only
// numerals it printed itself — "@env:N" slot suffixes, offsets).

// $atof: string -> f64, mantissa/fraction/exponent stages. Ported from the
// GC backend verbatim except the two string reads: a linear string is
// [cid][len][utf-16 units], so length is a load at +4 and unit i a
// load16_u at +8 + 2i.
let private emitAtof (m : Mod) : unit =
    // $atof: mantissa/fraction/exponent stages
    let f = beginFn m [ "$s" ]
    local f "$i" "i32"
    local f "$n" "i32"
    local f "$neg" "i32"
    local f "$v" "f64"
    local f "$scale" "f64"
    local f "$stage" "i32"
    local f "$exp" "i32"
    local f "$esign" "i32"
    local f "$c" "i32"
    local f "$k" "i32"
    localsDone f
    lg f "$s"
    ic f 4; ins f "i32.add"; mem f "i32.load"
    ls f "$n"
    // the NAMED values: F#'s `float "NaN"` is nan and `float "Infinity"` is
    // infinity, while the digit scanner below reads them as no digits at all
    // and answers 0. Recognised by their first letter (and 'I' after a '-'),
    // which no numeric spelling can start with.
    lg f "$n"
    ic f 0
    ins f "i32.gt_s"
    ifE f
    lg f "$s"; ic f 8; ins f "i32.add"; mem f "i32.load16_u"; ls f "$c"
    lg f "$c"; ic f 78; ins f "i32.eq"      // 'N'
    lg f "$c"; ic f 110; ins f "i32.eq"     // 'n'
    ins f "i32.or"
    ifE f
    fc f FINF
    fc f FINF
    ins f "f64.sub"
    ins f "return"
    endB f
    lg f "$c"; ic f 73; ins f "i32.eq"      // 'I'
    lg f "$c"; ic f 105; ins f "i32.eq"     // 'i'
    ins f "i32.or"
    ifE f
    fc f FINF
    ins f "return"
    endB f
    lg f "$c"; ic f 45; ins f "i32.eq"      // '-' then a name
    lg f "$n"; ic f 1; ins f "i32.gt_s"
    ins f "i32.and"
    ifE f
    lg f "$s"; ic f 10; ins f "i32.add"; mem f "i32.load16_u"; ls f "$c"
    lg f "$c"; ic f 73; ins f "i32.eq"
    lg f "$c"; ic f 105; ins f "i32.eq"
    ins f "i32.or"
    ifE f
    fc f FINF
    ins f "f64.neg"
    ins f "return"
    endB f
    lg f "$c"; ic f 78; ins f "i32.eq"
    lg f "$c"; ic f 110; ins f "i32.eq"
    ins f "i32.or"
    ifE f
    fc f FINF
    fc f FINF
    ins f "f64.sub"
    ins f "return"
    endB f
    endB f
    endB f
    fc f FTENTH
    ls f "$scale"
    ic f 1
    ls f "$esign"
    blockE f "$done"
    loopE f "$go"
    lg f "$i"
    lg f "$n"
    ins f "i32.ge_u"
    brIf f "$done"
    lg f "$s"
    lg f "$i"
    ic f 1; ins f "i32.shl"; ins f "i32.add"; ic f 8; ins f "i32.add"; mem f "i32.load16_u"
    ls f "$c"
    lg f "$c"
    ic f 45
    ins f "i32.eq"
    lg f "$i"
    ins f "i32.eqz"
    ins f "i32.and"
    ifE f
    ic f 1
    ls f "$neg"
    endB f
    lg f "$c"
    ic f 46
    ins f "i32.eq"
    ifE f
    ic f 1
    ls f "$stage"
    endB f
    lg f "$c"
    ic f 101
    ins f "i32.eq"
    lg f "$c"
    ic f 69
    ins f "i32.eq"
    ins f "i32.or"
    ifE f
    ic f 2
    ls f "$stage"
    endB f
    lg f "$c"
    ic f 45
    ins f "i32.eq"
    lg f "$stage"
    ic f 2
    ins f "i32.eq"
    ins f "i32.and"
    ifE f
    ic f -1
    ls f "$esign"
    endB f
    lg f "$c"
    ic f 48
    ins f "i32.ge_u"
    lg f "$c"
    ic f 57
    ins f "i32.le_u"
    ins f "i32.and"
    ifE f
    lg f "$stage"
    ins f "i32.eqz"
    ifE f
    lg f "$v"
    fc f F10
    ins f "f64.mul"
    lg f "$c"
    ic f 48
    ins f "i32.sub"
    ins f "f64.convert_i32_u"
    ins f "f64.add"
    ls f "$v"
    endB f
    lg f "$stage"
    ic f 1
    ins f "i32.eq"
    ifE f
    lg f "$v"
    lg f "$c"
    ic f 48
    ins f "i32.sub"
    ins f "f64.convert_i32_u"
    lg f "$scale"
    ins f "f64.mul"
    ins f "f64.add"
    ls f "$v"
    lg f "$scale"
    fc f FTENTH
    ins f "f64.mul"
    ls f "$scale"
    endB f
    lg f "$stage"
    ic f 2
    ins f "i32.eq"
    ifE f
    lg f "$exp"
    ic f 10
    ins f "i32.mul"
    lg f "$c"
    ic f 48
    ins f "i32.sub"
    ins f "i32.add"
    ls f "$exp"
    endB f
    endB f
    lg f "$i"
    ic f 1
    ins f "i32.add"
    ls f "$i"
    br f "$go"
    endB f
    endB f
    blockE f "$edone"
    loopE f "$ego"
    lg f "$k"
    lg f "$exp"
    ins f "i32.ge_s"
    brIf f "$edone"
    lg f "$esign"
    ic f 0
    ins f "i32.gt_s"
    ifE f
    lg f "$v"
    fc f F10
    ins f "f64.mul"
    ls f "$v"
    elseB f
    lg f "$v"
    fc f F10
    ins f "f64.div"
    ls f "$v"
    endB f
    lg f "$k"
    ic f 1
    ins f "i32.add"
    ls f "$k"
    br f "$ego"
    endB f
    endB f
    lg f "$neg"
    ifV f "f64"
    lg f "$v"
    ins f "f64.neg"
    elseB f
    lg f "$v"
    endB f
    endFn f

let private emitAtoi (m : Mod) : unit =
    let f = beginFn m [ "$s" ]
    local f "$n" "i32"; local f "$i" "i32"; local f "$acc" "i32"; local f "$neg" "i32"
    localsDone f
    lg f "$s"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$n"
    ic f 0; ls f "$i"; ic f 0; ls f "$acc"; ic f 0; ls f "$neg"
    lg f "$n"; ic f 0; ins f "i32.gt_s"
    ifE f
    lg f "$s"; ic f 8; ins f "i32.add"; mem f "i32.load16_u"; ic f 45; ins f "i32.eq"
    ifE f; ic f 1; ls f "$neg"; ic f 1; ls f "$i"; endB f
    endB f
    blockE f "$ad"; loopE f "$ago"
    lg f "$i"; lg f "$n"; ins f "i32.ge_s"; brIf f "$ad"
    lg f "$acc"; ic f 10; ins f "i32.mul"
    lg f "$s"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    ic f 48; ins f "i32.sub"; ins f "i32.add"; ls f "$acc"
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$ago"; endB f; endB f
    lg f "$neg"
    ifE f; ic f 0; lg f "$acc"; ins f "i32.sub"; ls f "$acc"; endB f
    lg f "$acc"
    endFn f

// $atol(s): $atoi's i64 twin — signed decimal string -> raw i64, so
// `int64 "123"` parses instead of handing the string POINTER out widened
let private emitAtol (m : Mod) : unit =
    let f = beginFn m [ "$s" ]
    local f "$n" "i32"; local f "$i" "i32"; local f "$neg" "i32"; local f "$acc" "i64"
    localsDone f
    lg f "$s"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$n"
    ic f 0; ls f "$i"; lc f 0L; ls f "$acc"; ic f 0; ls f "$neg"
    lg f "$n"; ic f 0; ins f "i32.gt_s"
    ifE f
    lg f "$s"; ic f 8; ins f "i32.add"; mem f "i32.load16_u"; ic f 45; ins f "i32.eq"
    ifE f; ic f 1; ls f "$neg"; ic f 1; ls f "$i"; endB f
    endB f
    blockE f "$ald"; loopE f "$algo"
    lg f "$i"; lg f "$n"; ins f "i32.ge_s"; brIf f "$ald"
    lg f "$acc"; lc f 10L; ins f "i64.mul"
    lg f "$s"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    ic f 48; ins f "i32.sub"; ins f "i64.extend_i32_s"; ins f "i64.add"; ls f "$acc"
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$algo"; endB f; endB f
    lg f "$neg"
    ifE f; lc f 0L; lg f "$acc"; ins f "i64.sub"; ls f "$acc"; endB f
    lg f "$acc"
    endFn f

// %f: .NET's fixed-six-decimals form, ported to the linear string layout.
// Takes a boxed f64 pointer, returns a string pointer. Handles NaN, sign,
// rounding at the sixth decimal, an i64 integer part and six fractionals.
// A store16 helper writes one UTF-16 unit and advances $w.
// allocate a fresh string of `pushLen` UTF-16 units, leaving its pointer in the
// caller's `$p` local. Standalone bump-allocs and writes the [kind][len] header;
// GC calls fpprt_alloc_array (which writes the tag and length). `pushLen` emits
// code leaving the unit count on the stack, and is invoked up to twice.
let private strAllocN (f : Fn) (pushLen : unit -> unit) : unit =
    if gc then
        ic f gcStrTid; pushLen (); callf f "$fpallocn"; ls f "$p"
    else
        ic f 8; pushLen (); ic f 1; ins f "i32.shl"; ins f "i32.add"; callf f "$lalloc"; ls f "$p"
        lg f "$p"; ic f CID_STRING; mem f "i32.store"
        lg f "$p"; ic f 4; ins f "i32.add"; pushLen (); mem f "i32.store"

// push/pop a source string pointer across a string allocation (GC only): the
// allocation may collect and relocate the source we are about to copy from
let private strGuard (f : Fn) (locals : string list) : (unit -> unit) =
    if gc then
        for v in locals do lg f v; callf f "$spush"
        fun () -> for v in List.rev locals do callf f "$spop"; ls f v
    else fun () -> ()

// GC: reload $sbuf from the (rooted) scratch buffer's current address — after a
// safepoint the collector may have relocated it
let private emitSbufRefresh (f : Fn) : unit =
    if gc then (gg f "$roots"; mem f "i32.load"; ic f 8; ins f "i32.add"; gs f "$sbuf")

// a scratch address: a fixed low offset in the standalone path, or `$sbuf`
// (the fpprt-allocated scratch buffer) plus that offset in GC mode, where no
// fixed low memory is ours.
let private saddr (f : Fn) (n : int) : unit =
    if gc then
        gg f "$sbuf"
        if n <> 0 then (ic f n; ins f "i32.add")
    else ic f n

// ---- WASI file reading (readTextRaw/existsRaw) ----------------------------
// Scratch layout inside FMTBUF's 512 bytes (never live while formatting):
// path UTF-8 at +0..199, the opened fd at +200, the filestat at +208 (64 B,
// 8-aligned since FMTBUF is). The iovec staging reuses fd_write's slots.

/// stage the path string `$s` as UTF-8 at FMTBUF (ASCII paths — a unit is a
/// byte), leaving its length in `$n`
let private stagePath (f : Fn) : unit =
    lg f "$s"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$n"
    ic f 0; ls f "$i"
    blockE f "$spd"; loopE f "$spg"
    lg f "$i"; lg f "$n"; ins f "i32.ge_s"; brIf f "$spd"
    saddr f FMTBUF; lg f "$i"; ins f "i32.add"
    lg f "$s"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    mem f "i32.store8"
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$spg"; endB f; endB f

/// path_open on the preopened dir (fd 3), rights = fd_read|fd_filestat_get;
/// leaves the WASI errno on the stack, the fd at scratch FMTBUF+200
let private emitPathOpen (f : Fn) : unit =
    ic f 3; ic f 0
    saddr f FMTBUF; lg f "$n"
    ic f 0; lc f 0x200002L; lc f 0L; ic f 0
    saddr f (FMTBUF + 200)
    callf f "$path_open"

// $readfile(s): read the file named by string s (relative to the preopened
// dir) into a fresh Latin-1 string — one byte, one unit. 0 on any failure
// (readTextRaw null -> None upstream). The bytes are read INTO the string's
// own data area and widened in place back-to-front, so there is exactly one
// allocation and nothing to root across it.
let private emitReadFile (m : Mod) : unit =
    let f = beginFn m [ "$s" ]
    local f "$n" "i32"; local f "$i" "i32"; local f "$fd" "i32"; local f "$sz" "i32"
    local f "$p" "i32"; local f "$got" "i32"; local f "$tot" "i32"
    localsDone f
    lg f "$s"; ins f "i32.eqz"; ifE f; ic f 0; ins f "return"; endB f
    stagePath f
    emitPathOpen f
    ifE f; ic f 0; ins f "return"; endB f
    saddr f (FMTBUF + 200); mem f "i32.load"; ls f "$fd"
    lg f "$fd"; saddr f (FMTBUF + 208); callf f "$fd_filestat_get"
    ifE f; lg f "$fd"; callf f "$fd_close"; ins f "drop"; ic f 0; ins f "return"; endB f
    saddr f (FMTBUF + 208); ic f 32; ins f "i32.add"; mem f "i64.load"; ins f "i32.wrap_i64"; ls f "$sz"
    // a fresh string of $sz units; the alloc may move the scratch buffer
    strAllocN f (fun () -> lg f "$sz")
    emitSbufRefresh f
    // read $sz bytes into the string's data area, in as many reads as WASI takes
    ic f 0; ls f "$tot"
    blockE f "$rfd"; loopE f "$rfg"
    lg f "$tot"; lg f "$sz"; ins f "i32.ge_s"; brIf f "$rfd"
    saddr f IOV_PTR; lg f "$p"; ic f 8; ins f "i32.add"; lg f "$tot"; ins f "i32.add"; mem f "i32.store"
    saddr f IOV_LEN; lg f "$sz"; lg f "$tot"; ins f "i32.sub"; mem f "i32.store"
    lg f "$fd"; saddr f IOV_PTR; ic f 1; saddr f NWRITTEN; callf f "$fd_read"
    brIf f "$rfd"
    saddr f NWRITTEN; mem f "i32.load"; ls f "$got"
    lg f "$got"; ins f "i32.eqz"; brIf f "$rfd"
    lg f "$tot"; lg f "$got"; ins f "i32.add"; ls f "$tot"
    br f "$rfg"; endB f; endB f
    lg f "$fd"; callf f "$fd_close"; ins f "drop"
    lg f "$tot"; lg f "$sz"; ins f "i32.ne"
    ifE f; ic f 0; ins f "return"; endB f
    // widen in place, back to front: unit i's write (bytes 2i, 2i+1) never
    // lands on a byte j <= i still to be read
    lg f "$sz"; ls f "$i"
    blockE f "$rwd"; loopE f "$rwg"
    lg f "$i"; ins f "i32.eqz"; brIf f "$rwd"
    lg f "$i"; ic f 1; ins f "i32.sub"; ls f "$i"
    lg f "$p"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"
    lg f "$p"; ic f 8; ins f "i32.add"; lg f "$i"; ins f "i32.add"; mem f "i32.load8_u"
    mem f "i32.store16"
    br f "$rwg"; endB f; endB f
    lg f "$p"
    endFn f

// $fexists(s): path_open succeeds -> 1, else 0 (bools are RAW words here)
let private emitFexists (m : Mod) : unit =
    let f = beginFn m [ "$s" ]
    local f "$n" "i32"; local f "$i" "i32"
    localsDone f
    lg f "$s"; ins f "i32.eqz"; ifE f; ic f 0; ins f "return"; endB f
    stagePath f
    emitPathOpen f
    ifE f; ic f 0; ins f "return"; endB f
    saddr f (FMTBUF + 200); mem f "i32.load"; callf f "$fd_close"; ins f "drop"
    ic f 1
    endFn f

// $memsize(): the linear memory's current byte size (memory.size pages << 16)
let private emitMemsize (m : Mod) : unit =
    let f = beginFn m []
    localsDone f
    emitByte f.B 0x3F; emitByte f.B 0
    ic f 16; ins f "i32.shl"
    endFn f

// $memcopy(dst, src, n): a raw block move over linear memory
let private emitMemcopy (m : Mod) : unit =
    let f = beginFn m [ "$d"; "$s"; "$n" ]
    localsDone f
    lg f "$d"; lg f "$s"; lg f "$n"
    memCopy f
    endFn f

// $cbreg(clo): park a closure where JS can call back into it — the returned
// SLOT ADDRESS is the callback token the glue holds (it never sees the
// closure pointer itself, which a collection may move). Standalone: a
// $lalloc'd word, nothing moves. GC: a fixed root slot from the cbBase area,
// scanned and relocated with the heap; slots are handed out by $cbnext and
// never reclaimed (a JS-held callback has no observable death on linear).
// $clseq / $clshash: the DEFAULT identity trio for a CLASS. A class compares
// and hashes by REFERENCE (DIVERGENCES.md), so they sit in every class' vtable
// row unless the class declares its own — without them $cmpv/$hashv walked a
// class structurally and a genuinely RECURSIVE one (`{ value; nodes : cset<T> }`)
// recursed until the stack ran out.
// $novt: table index 0. A vtable row of 0 means NO IMPLEMENTATION; calling
// through it used to run whatever function happened to be first in the table
// (an eta-expanded dispatcher, which then called itself forever). Reserving
// index 0 for a trap turns a missing row into an immediate, locatable failure.
/// The class id of an object whose HEADER WORD is on the stack, read THROUGH
/// ITS TYPE: header -> tid -> descriptor -> cid.
///
/// This used to be a lookup in `$t2c`, a table that existed for exactly one
/// property. That is the pattern PLAN-TYPEINFO exists to end: every property
/// of a type had grown its own table keyed its own way, and they drifted. The
/// class id now comes out of the same descriptor that will answer for fields,
/// generic arguments and everything added later, so there is nothing left to
/// drift against.
///
/// It costs one load more than the dedicated table did (the descriptor data
/// lives in a collected array, so its base is read from the root slot rather
/// than a global — a global copy would go stale the moment the collector moved
/// it, and pinning is not available under the semi-space shakeout reactor).
/// That is the price of an indirection through the type instead of a table per
/// question; if dispatch ever measures as the bottleneck, the fix is to give
/// the descriptor data a fixed static home, not another side table.
let private emitCidOfHdr (f : Fn) : unit =
    ic f 1; ins f "i32.shr_u"; ic f 2; ins f "i32.shl"
    gg f "$tiidx"; ins f "i32.add"; mem f "i32.load"
    memOff f "i32.load" (4 * TypeInfo.TIW_CID)

/// the vtable ROW ENTRY for `slot`, from an object's HEADER word in local
/// `hdrLocal` (0 = the class declares nothing for that slot).
///
/// Under GC the row hangs off the type's DESCRIPTOR — a class carries a
/// pointer to its type and the type carries its methods. That replaces a
/// `cid * NSlots + slot` matrix: the matrix was 442 x 350 words of heap for
/// 1134 nonzero entries, and indexing it cost a class-id read the descriptor
/// makes unnecessary. STANDALONE has no descriptors and keeps the matrix, in
/// its own data segment.
let private emitVtSlot (f : Fn) (hdrLocal : string) (slot : int) : unit =
    if gc then
        lg f hdrLocal; ic f 1; ins f "i32.shr_u"; ic f 2; ins f "i32.shl"
        gg f "$tiidx"; ins f "i32.add"; mem f "i32.load"
        memOff f "i32.load" (4 * TypeInfo.TIW_VTABLE)
        memOff f "i32.load" (4 * slot)
    else
        ic f vtBaseConst
        lg f hdrLocal
        ic f vtNSlots; ins f "i32.mul"; ic f slot; ins f "i32.add"; ic f 4; ins f "i32.mul"; ins f "i32.add"
        mem f "i32.load"

let private emitNoVt (m : Mod) : unit =
    let f = beginFn m [ "$a"; "$b" ]
    localsDone f
    // print the receiver's class id, as the wider traps below do. This slot
    // carries no witnesses, so the receiver is the FIRST argument. Without it
    // a missing row at k=0 is a bare `unreachable` in a frame named `$novt`,
    // and WHICH type had no implementation — the one thing needed — is
    // exactly what the backtrace cannot say.
    lg f "$a"; mem f "i32.load"
    (if gc then (emitCidOfHdr f))
    callf f "$str_of_int"; callf f "$prints"
    ins f "unreachable"
    endFn f

/// the same trap at the WIDER slot shapes (a slot that passes witnesses).
/// They PRINT the receiver's class id first: a missing row is otherwise a
/// bare `unreachable` in a frame named `$novt3`, and the one thing the reader
/// needs — WHICH type had no implementation — is exactly what the backtrace
/// cannot say. `FPP_VTDBG=1` prints `cid=` per class, so the number names it.
let private emitNoVtCid (m : Mod) (ps : string list) : unit =
    let f = beginFn m ps
    localsDone f
    // the header holds `tid<<1|1` under GC, the class id directly otherwise
    // the RECEIVER's class id, printed before the trap: a missing row is
    // otherwise a bare `unreachable` in a frame named `$novt3`, and the one
    // thing the reader needs — WHICH type had no implementation — is exactly
    // what the backtrace cannot say. `FPP_VTDBG=1` prints `cid=` per class,
    // so the number names it. The receiver is the SECOND argument: a slot
    // that carries witnesses passes them first.
    lg f "$b"; mem f "i32.load"
    (if gc then (emitCidOfHdr f))
    callf f "$str_of_int"; callf f "$prints"
    ins f "unreachable"
    endFn f

let private emitNoVt3 (m : Mod) : unit = emitNoVtCid m [ "$a"; "$b"; "$c" ]

let private emitNoVt4 (m : Mod) : unit = emitNoVtCid m [ "$a"; "$b"; "$c"; "$d" ]

let private emitClsEq (m : Mod) : unit =
    let f = beginFn m [ "$a"; "$b" ]
    localsDone f
    lg f "$a"; lg f "$b"; ins f "i32.eq"
    endFn f

let private emitClsHash (m : Mod) : unit =
    let f = beginFn m [ "$a"; "$b" ]
    localsDone f
    // under the moving collector the ADDRESS is not stable — fpprt keeps a
    // side table keyed by object identity; standalone never moves, so the
    // pointer itself is the hash
    if gc then (lg f "$a"; callf f "$fpidh") else lg f "$a"
    endFn f

// $showv: `%A` at a hole whose type is not known statically. Mirrors the GC
// backend's: a raw int prints decimal, the wide boxes print their value, a
// string prints QUOTED as F# does, anything else is "?" (the GC backend's
// answer too — the parity bar is exactly this).
/// A BOXED SCALAR RENDERS AS THE TYPE IT CARRIES. The box classes are the
/// point of `box true` being a bool and not an integer — and both runtime
/// renderers answered "?" for every one of them, which is the same information
/// loss one layer further on. `k` is the box kind (1..9); the payload is the
/// word after the header.
let private emitBoxArms (st : St) (f : Fn) (cls : string) : unit =
    if gc then
        let strConst (txt : string) = (gg f "$roots"; ic f (4 * internStrRawGc st txt); ins f "i32.add"; mem f "i32.load")
        for k in 1 .. 9 do
            if gcBoxwTids.[k] <> 0 then
                lg f cls; ic f ((gcBoxwTids.[k] <<< 1) ||| 1); ins f "i32.eq"
                ifE f
                (if k = 2 then
                    // bool: the two words F# prints, and what `string true`
                    // already answers for an unboxed one
                    (lg f "$v"; memOff f "i32.load" HDR
                     ifE f; strConst "True"; ret f; elseB f; strConst "False"; ret f; endB f)
                 elif k = 3 then (lg f "$v"; memOff f "i32.load" HDR; callf f "$str_of_char"; ret f)
                 else (lg f "$v"; memOff f "i32.load" HDR; callf f "$str_of_int"; ret f))
                endB f

let private emitShowv (st : St) (m : Mod) : unit =
    let f = beginFn m [ "$v" ]
    local f "$c" "i32"; local f "$msz" "i32"
    localsDone f
    let hv cid tid = if gc then (tid <<< 1) ||| 1 else cid
    // not a pointer (odd, zero, or beyond memory) -> a raw int
    memSizeIns f; ic f 16; ins f "i32.shl"; ls f "$msz"
    lg f "$v"; ic f 1; ins f "i32.and"
    lg f "$v"; ins f "i32.eqz"; ins f "i32.or"
    lg f "$v"; lg f "$msz"; ins f "i32.ge_u"; ins f "i32.or"
    // BELOW the constant base is the fixed scratch area, never an object:
    // a small even int (12) would otherwise read a "header" at address 12
    lg f "$v"; ic f CONST_BASE; ins f "i32.lt_u"; ins f "i32.or"
    ifE f; lg f "$v"; callf f "$str_of_int"; ret f; endB f
    lg f "$v"; mem f "i32.load"; ls f "$c"
    lg f "$c"; ic f (hv CID_FLOAT gcFloatTid); ins f "i32.eq"
    ifE f; lg f "$v"; callf f "$ftoa_s"; ret f; endB f
    lg f "$c"; ic f (hv CID_INT64 gcInt64Tid); ins f "i32.eq"
    ifE f; lg f "$v"; callf f "$ltoa_s"; ret f; endB f
    lg f "$c"; ic f (hv CID_STRING gcStrTid); ins f "i32.eq"
    ifE f
    ic f 34; callf f "$str_of_char"; lg f "$v"; callf f "$str_cat"
    ic f 34; callf f "$str_of_char"; callf f "$str_cat"
    ret f
    endB f
    emitBoxArms st f "$c"
    ic f 63; callf f "$str_of_char"
    endFn f

// $strv: `string x` where the operand type is NOT statically known (a
// generic function's `string x.V`). Same dispatch as $showv, but a string
// renders as ITSELF — `string` is not `%A`.
let private emitStrv (st : St) (m : Mod) : unit =
    let f = beginFn m [ "$v" ]
    local f "$c" "i32"; local f "$msz" "i32"; local f "$vt" "i32"
    localsDone f
    let hv cid tid = if gc then (tid <<< 1) ||| 1 else cid
    memSizeIns f; ic f 16; ins f "i32.shl"; ls f "$msz"
    lg f "$v"; ic f 1; ins f "i32.and"
    lg f "$v"; ins f "i32.eqz"; ins f "i32.or"
    lg f "$v"; lg f "$msz"; ins f "i32.ge_u"; ins f "i32.or"
    // BELOW the constant base is the fixed scratch area, never an object:
    // a small even int (12) would otherwise read a "header" at address 12
    lg f "$v"; ic f CONST_BASE; ins f "i32.lt_u"; ins f "i32.or"
    ifE f; lg f "$v"; callf f "$str_of_int"; ret f; endB f
    lg f "$v"; mem f "i32.load"; ls f "$c"
    lg f "$c"; ic f (hv CID_FLOAT gcFloatTid); ins f "i32.eq"
    ifE f; lg f "$v"; callf f "$ftoa_s"; ret f; endB f
    lg f "$c"; ic f (hv CID_INT64 gcInt64Tid); ins f "i32.eq"
    ifE f; lg f "$v"; callf f "$ltoa_s"; ret f; endB f
    lg f "$c"; ic f (hv CID_STRING gcStrTid); ins f "i32.eq"
    ifE f; lg f "$v"; ret f; endB f
    emitBoxArms st f "$c"
    // A CLASS THAT OVERRIDES ToString ANSWERS FOR ITSELF. Slot 3 of its
    // vtable row (0 = not declared), the same dispatch $cmpv uses for
    // Equals/CompareTo — and what makes `x.ToString ()` through an INTERFACE,
    // or `string x` in a generic body, reach the object's own rendering
    // instead of the "?" below (~/claude/fpp-base-snags.md #46).
    if vtNSlots > 0 then
        let cidOfHdr () =
            if gc then (lg f "$c"; emitCidOfHdr f)
            else lg f "$c"
        cidOfHdr (); ic f CID_FIRST_USER; ins f "i32.ge_s"
        ifE f
        emitVtSlot f "$c" 3; ls f "$vt"
        lg f "$vt"
        ifE f
        // the member takes (self, unit) — the unit argument is the 0 every
        // other two-argument row call passes
        lg f "$v"; ic f 0; lg f "$vt"; callIndirect f "$lfn2"; ins f "return"
        endB f
        endB f
    ic f 63; callf f "$str_of_char"
    endFn f

let private emitCbreg (m : Mod) : unit =
    let f = beginFn m [ "$clo" ]
    local f "$p" "i32"
    localsDone f
    if gc then
        // pop a recycled slot (content = next | 1) or bump a fresh one;
        // $p is a zeroed wasm local, so "no recycled slot" reads as 0
        gg f "$cbfree"
        ifE f
        gg f "$cbfree"; ls f "$p"
        lg f "$p"; mem f "i32.load"; ic f -2; ins f "i32.and"; gs f "$cbfree"
        endB f
        lg f "$p"; ins f "i32.eqz"
        ifE f
        // out of slots: the next bump would land in the SHADOW STACK, which
        // reads back as a bogus closure (a call_indirect into nowhere, or a
        // hang). Fail here, where the cause is visible.
        gg f "$cbnext"; ic f CB_SLOTS; ins f "i32.ge_u"
        ifE f; ins f "unreachable"; endB f
        gg f "$roots"; ic f (cbBase * 4); ins f "i32.add"
        gg f "$cbnext"; ic f 2; ins f "i32.shl"; ins f "i32.add"; ls f "$p"
        gg f "$cbnext"; ic f 1; ins f "i32.add"; gs f "$cbnext"
        endB f
    else
        ic f 4; callf f "$lalloc"; ls f "$p"
    lg f "$p"; lg f "$clo"; mem f "i32.store"
    lg f "$p"
    endFn f

// $gcdrain(): pop dead cleanup tags (kind 1 = closure slot addresses) and
// invoke each parked closure once. The slot is recycled onto the $cbfree
// freelist BEFORE the call — the closure pointer already rides a local, and
// a cleanup that registers new cleanups may reuse the slot. A cleanup can
// allocate and so trigger further collections; the loop drains whatever
// they queue too, until the queue reads empty.
let private emitGcdrain (m : Mod) : unit =
    let f = beginFn m []
    local f "$t" "i32"; local f "$clo" "i32"
    localsDone f
    blockE f "$dend"; loopE f "$dgo"
    ic f 1; callf f "$fpdrain1"; ls f "$t"
    lg f "$t"; ins f "i32.eqz"; brIf f "$dend"
    lg f "$t"; mem f "i32.load"; ls f "$clo"
    lg f "$t"; gg f "$cbfree"; ic f 1; ins f "i32.or"; mem f "i32.store"
    lg f "$t"; gs f "$cbfree"
    lg f "$clo"; ic f 0
    lg f "$clo"; ic f (HDR + 4); ins f "i32.add"; mem f "i32.load"
    callIndirect f "$lclo"
    ins f "drop"
    br f "$dgo"; endB f; endB f
    endFn f

// $rootswipe(): zero the shadow-stack region above $sp. Pops leave their
// values behind and the WHOLE registered range is scanned, so the residue
// acts like conservative roots — objects stay alive until their stale slot
// is overwritten. GC.Collect wipes first, which is what makes it the
// deterministic cleanup point. 2097152 slots = FPPRT_WASM_NROOTS.
let private emitRootswipe (m : Mod) : unit =
    let f = beginFn m []
    localsDone f
    gg f "$roots"; gg f "$sp"; ins f "i32.add"
    ic f 0
    ic f (2097152 * 4); gg f "$sp"; ins f "i32.sub"
    // memory.fill
    emitByte f.B 0xFC; emitU32 f.B 0x0B; emitByte f.B 0
    endFn f

// $jscall(slot, h): the JS->wasm bridge — load the closure's CURRENT pointer
// from its slot and call it with the raw handle as its one argument
let private emitJscall (m : Mod) : unit =
    let f = beginFn m [ "$slot"; "$h" ]
    local f "$clo" "i32"
    localsDone f
    lg f "$slot"; mem f "i32.load"; ls f "$clo"
    lg f "$clo"; lg f "$h"
    lg f "$clo"; ic f (HDR + 4); ins f "i32.add"; mem f "i32.load"
    callIndirect f "$lclo"
    endFn f

// $lin_salloc(units): a fresh string SHELL for the JS glue to fill (utf-16
// units at +8) — how a JS string crosses INTO linear memory
let private emitLinSalloc (m : Mod) : unit =
    let f = beginFn m [ "$n" ]
    local f "$p" "i32"
    localsDone f
    strAllocN f (fun () -> lg f "$n")
    lg f "$p"
    endFn f

let private emitFtoa6 (m : Mod) : unit =
    let f = beginFn m [ "$x" ]
    local f "$v" "f64"; local f "$w" "i32"; local f "$ip" "f64"; local f "$frac" "f64"
    local f "$ipi" "i64"; local f "$tmp" "i64"; local f "$d" "i32"; local f "$k" "i32"
    local f "$cur" "i32"; local f "$p" "i32"; local f "$len" "i32"; local f "$i" "i32"
    localsDone f
    let put (code : unit -> unit) =
        lg f "$w"; code (); mem f "i32.store16"; lg f "$w"; ic f 2; ins f "i32.add"; ls f "$w"
    emitSbufRefresh f
    lg f "$x"; ic f HDR; ins f "i32.add"; mem f "f64.load"; ls f "$v"
    saddr f FMTBUF; ls f "$w"
    blockE f "$fin"
    // NaN
    lg f "$v"; lg f "$v"; ins f "f64.ne"
    ifE f
    for c in [ 78; 97; 78 ] do put (fun () -> ic f c)
    br f "$fin"
    endB f
    // sign
    lg f "$v"; fc f 0L; ins f "f64.lt"
    ifE f
    put (fun () -> ic f 45)
    lg f "$v"; ins f "f64.neg"; ls f "$v"
    endB f
    // round at the sixth decimal (add 5e-7)
    lg f "$v"; fc f 4512825593480736141L; ins f "f64.add"; ls f "$v"
    lg f "$v"; ins f "f64.floor"; ls f "$ip"
    lg f "$ip"; ins f "i64.trunc_f64_s"; ls f "$ipi"
    // integer part: count digits (d), then write back-to-front from $w
    ic f 1; ls f "$d"
    lg f "$ipi"; ls f "$tmp"
    blockE f "$dc"; loopE f "$dl"
    lg f "$tmp"; lc f 10L; ins f "i64.lt_u"; brIf f "$dc"
    lg f "$tmp"; lc f 10L; ins f "i64.div_u"; ls f "$tmp"
    lg f "$d"; ic f 1; ins f "i32.add"; ls f "$d"
    br f "$dl"; endB f; endB f
    // write digits into [$w .. $w+2*d), MSB first via back-to-front
    lg f "$w"; lg f "$d"; ic f 1; ins f "i32.sub"; ic f 1; ins f "i32.shl"; ins f "i32.add"; ls f "$cur"
    lg f "$ipi"; ls f "$tmp"
    blockE f "$wc"; loopE f "$wl"
    lg f "$cur"
    lg f "$tmp"; lc f 10L; ins f "i64.rem_u"; ins f "i32.wrap_i64"; ic f 48; ins f "i32.add"
    mem f "i32.store16"
    lg f "$cur"; ic f 2; ins f "i32.sub"; ls f "$cur"
    lg f "$tmp"; lc f 10L; ins f "i64.div_u"; ls f "$tmp"
    lg f "$tmp"; lc f 0L; ins f "i64.eq"; brIf f "$wc"
    br f "$wl"; endB f; endB f
    lg f "$w"; lg f "$d"; ic f 1; ins f "i32.shl"; ins f "i32.add"; ls f "$w"
    // decimal point
    put (fun () -> ic f 46)
    // six fractional digits
    lg f "$v"; lg f "$ip"; ins f "f64.sub"; ls f "$frac"
    ic f 0; ls f "$k"
    blockE f "$fc2"; loopE f "$fl2"
    lg f "$k"; ic f 6; ins f "i32.ge_s"; brIf f "$fc2"
    lg f "$frac"; fc f 4621819117588971520L; ins f "f64.mul"; ls f "$frac"
    lg f "$frac"; ins f "f64.floor"; ins f "i32.trunc_f64_s"; ls f "$d"
    put (fun () -> ic f 48; lg f "$d"; ins f "i32.add")
    lg f "$frac"; lg f "$frac"; ins f "f64.floor"; ins f "f64.sub"; ls f "$frac"
    lg f "$k"; ic f 1; ins f "i32.add"; ls f "$k"
    br f "$fl2"; endB f; endB f
    endB f  // $fin
    // build the string [kind=1][len][units] from FMTBUF
    lg f "$w"; saddr f FMTBUF; ins f "i32.sub"; ic f 1; ins f "i32.shr_u"; ls f "$len"
    strAllocN f (fun () -> lg f "$len")
    // the result allocation may have moved the scratch buffer we copy from
    emitSbufRefresh f
    ic f 0; ls f "$i"
    blockE f "$cc"; loopE f "$cl"
    lg f "$i"; lg f "$len"; ins f "i32.ge_u"; brIf f "$cc"
    lg f "$p"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"
    saddr f FMTBUF; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    mem f "i32.store16"
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$cl"; endB f; endB f
    lg f "$p"
    endFn f

// $ftoa_s(x): the SHORTEST-form float -> string (mirrors the wasm-GC $ftoa):
// NaN, sign, ∞ (U+221E, .NET's spelling), >=1e18 normalizes to <10 with an
// E+ exponent, integer digits, then up to 15 fraction digits stopping when
// the residue hits zero — f64 rounding makes 0.1 come out as "0.1" and 5.0
// as "5". Backs `print <float>` and `string <float>`, which have no
// fixed-width form ($ftoa6 is %f's fixed six decimals).
let private emitFtoaS (m : Mod) : unit =
    let f = beginFn m [ "$x" ]
    local f "$v" "f64"; local f "$w" "i32"; local f "$ip" "f64"; local f "$frac" "f64"
    local f "$ipi" "i64"; local f "$tmp" "i64"; local f "$d" "i32"; local f "$k" "i32"
    local f "$cur" "i32"; local f "$p" "i32"; local f "$len" "i32"; local f "$i" "i32"
    local f "$e" "i32"
    localsDone f
    let put (code : unit -> unit) =
        lg f "$w"; code (); mem f "i32.store16"; lg f "$w"; ic f 2; ins f "i32.add"; ls f "$w"
    emitSbufRefresh f
    lg f "$x"; ic f HDR; ins f "i32.add"; mem f "f64.load"; ls f "$v"
    saddr f FMTBUF; ls f "$w"
    blockE f "$fin"
    // NaN
    lg f "$v"; lg f "$v"; ins f "f64.ne"
    ifE f
    for c in [ 78; 97; 78 ] do put (fun () -> ic f c)
    br f "$fin"
    endB f
    // sign
    lg f "$v"; fc f 0L; ins f "f64.lt"
    ifE f
    put (fun () -> ic f 45)
    lg f "$v"; ins f "f64.neg"; ls f "$v"
    endB f
    // infinity
    lg f "$v"; fc f 9218868437227405312L; ins f "f64.eq"
    ifE f
    put (fun () -> ic f 0x221E)
    br f "$fin"
    endB f
    // >= 1e18: scale below 10, counting the exponent
    lg f "$v"; fc f 4876203697187506176L; ins f "f64.ge"
    ifE f
    blockE f "$sc"; loopE f "$sgo"
    lg f "$v"; fc f 4621819117588971520L; ins f "f64.lt"; brIf f "$sc"
    lg f "$v"; fc f 4621819117588971520L; ins f "f64.div"; ls f "$v"
    lg f "$e"; ic f 1; ins f "i32.add"; ls f "$e"
    br f "$sgo"; endB f; endB f
    endB f
    lg f "$v"; ins f "f64.floor"; ls f "$ip"
    lg f "$ip"; ins f "i64.trunc_f64_s"; ls f "$ipi"
    // integer digits: count, then write back-to-front
    ic f 1; ls f "$d"
    lg f "$ipi"; ls f "$tmp"
    blockE f "$dc"; loopE f "$dl"
    lg f "$tmp"; lc f 10L; ins f "i64.lt_u"; brIf f "$dc"
    lg f "$tmp"; lc f 10L; ins f "i64.div_u"; ls f "$tmp"
    lg f "$d"; ic f 1; ins f "i32.add"; ls f "$d"
    br f "$dl"; endB f; endB f
    lg f "$w"; lg f "$d"; ic f 1; ins f "i32.sub"; ic f 1; ins f "i32.shl"; ins f "i32.add"; ls f "$cur"
    lg f "$ipi"; ls f "$tmp"
    blockE f "$wc"; loopE f "$wl"
    lg f "$cur"
    lg f "$tmp"; lc f 10L; ins f "i64.rem_u"; ins f "i32.wrap_i64"; ic f 48; ins f "i32.add"
    mem f "i32.store16"
    lg f "$cur"; ic f 2; ins f "i32.sub"; ls f "$cur"
    lg f "$tmp"; lc f 10L; ins f "i64.div_u"; ls f "$tmp"
    lg f "$tmp"; lc f 0L; ins f "i64.eq"; brIf f "$wc"
    br f "$wl"; endB f; endB f
    lg f "$w"; lg f "$d"; ic f 1; ins f "i32.shl"; ins f "i32.add"; ls f "$w"
    // fraction: only when non-zero; stop the moment the residue is exact
    lg f "$v"; lg f "$ip"; ins f "f64.sub"; ls f "$frac"
    lg f "$frac"; fc f 0L; ins f "f64.gt"
    ifE f
    put (fun () -> ic f 46)
    ic f 0; ls f "$k"
    blockE f "$fc2"; loopE f "$fl2"
    lg f "$k"; ic f 15; ins f "i32.ge_s"; brIf f "$fc2"
    lg f "$frac"; fc f 4621819117588971520L; ins f "f64.mul"; ls f "$frac"
    lg f "$frac"; ins f "f64.floor"; ins f "i32.trunc_f64_s"; ls f "$d"
    put (fun () -> ic f 48; lg f "$d"; ins f "i32.add")
    lg f "$frac"; lg f "$frac"; ins f "f64.floor"; ins f "f64.sub"; ls f "$frac"
    lg f "$frac"; fc f 0L; ins f "f64.eq"; brIf f "$fc2"
    lg f "$k"; ic f 1; ins f "i32.add"; ls f "$k"
    br f "$fl2"; endB f; endB f
    endB f
    // E+<e>
    lg f "$e"; ic f 0; ins f "i32.ne"
    ifE f
    put (fun () -> ic f 69)
    put (fun () -> ic f 43)
    ic f 1; ls f "$d"
    lg f "$e"; ls f "$i"
    blockE f "$ec"; loopE f "$el"
    lg f "$i"; ic f 10; ins f "i32.lt_u"; brIf f "$ec"
    lg f "$i"; ic f 10; ins f "i32.div_u"; ls f "$i"
    lg f "$d"; ic f 1; ins f "i32.add"; ls f "$d"
    br f "$el"; endB f; endB f
    lg f "$w"; lg f "$d"; ic f 1; ins f "i32.sub"; ic f 1; ins f "i32.shl"; ins f "i32.add"; ls f "$cur"
    lg f "$e"; ls f "$i"
    blockE f "$ewc"; loopE f "$ewl"
    lg f "$cur"
    lg f "$i"; ic f 10; ins f "i32.rem_u"; ic f 48; ins f "i32.add"
    mem f "i32.store16"
    lg f "$cur"; ic f 2; ins f "i32.sub"; ls f "$cur"
    lg f "$i"; ic f 10; ins f "i32.div_u"; ls f "$i"
    lg f "$i"; ic f 0; ins f "i32.eq"; brIf f "$ewc"
    br f "$ewl"; endB f; endB f
    lg f "$w"; lg f "$d"; ic f 1; ins f "i32.shl"; ins f "i32.add"; ls f "$w"
    endB f
    endB f  // $fin
    // build the string [hdr][len][units] from FMTBUF
    lg f "$w"; saddr f FMTBUF; ins f "i32.sub"; ic f 1; ins f "i32.shr_u"; ls f "$len"
    strAllocN f (fun () -> lg f "$len")
    emitSbufRefresh f
    ic f 0; ls f "$i"
    blockE f "$cc"; loopE f "$cl"
    lg f "$i"; lg f "$len"; ins f "i32.ge_u"; brIf f "$cc"
    lg f "$p"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"
    saddr f FMTBUF; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    mem f "i32.store16"
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$cl"; endB f; endB f
    lg f "$p"
    endFn f

// $ltoa_s / $ultoa_s: int64/uint64 BOX -> decimal string. Signed handles
// i64.min by negating in the unsigned domain (0 - v reads back the right
// magnitude). Digits stage back-to-front in FMTBUF like the other writers.
let private emitLtoa (m : Mod) (signed : bool) : unit =
    let f = beginFn m [ "$x" ]
    local f "$v" "i64"; local f "$w" "i32"; local f "$d" "i32"; local f "$cur" "i32"
    local f "$p" "i32"; local f "$len" "i32"; local f "$i" "i32"; local f "$neg" "i32"
    localsDone f
    emitSbufRefresh f
    lg f "$x"; ic f HDR; ins f "i32.add"; mem f "i64.load"; ls f "$v"
    saddr f FMTBUF; ls f "$w"
    (if signed then
        lg f "$v"; lc f 0L; ins f "i64.lt_s"
        ifE f
        ic f 1; ls f "$neg"
        lc f 0L; lg f "$v"; ins f "i64.sub"; ls f "$v"
        endB f)
    // stage digits back-to-front from the end of a 20-unit window (a u64
    // has at most 20 decimal digits), remember where the last write landed
    lg f "$w"; ic f (21 * 2); ins f "i32.add"; ls f "$cur"
    lg f "$cur"; ls f "$len"
    blockE f "$lc"; loopE f "$ll"
    lg f "$cur"; ic f 2; ins f "i32.sub"; ls f "$cur"
    lg f "$cur"
    lg f "$v"; lc f 10L; ins f "i64.rem_u"; ins f "i32.wrap_i64"; ic f 48; ins f "i32.add"
    mem f "i32.store16"
    lg f "$v"; lc f 10L; ins f "i64.div_u"; ls f "$v"
    lg f "$v"; lc f 0L; ins f "i64.eq"; brIf f "$lc"
    br f "$ll"; endB f; endB f
    // shift the digits down to $w (plus the sign), so the string starts at FMTBUF
    (if signed then
        lg f "$neg"
        ifE f
        lg f "$w"; ic f 45; mem f "i32.store16"
        endB f)
    let signOff () = if signed then (lg f "$neg"; ic f 1; ins f "i32.shl"; ins f "i32.add") else ()
    // units = (len - cur)/2; copy [cur, len) to [w+sign, ...)
    ic f 0; ls f "$i"
    blockE f "$cc"; loopE f "$cl"
    lg f "$cur"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"
    lg f "$len"; ins f "i32.ge_u"; brIf f "$cc"
    lg f "$w"; signOff (); lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"
    lg f "$cur"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    mem f "i32.store16"
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$cl"; endB f; endB f
    // total units = i + neg
    lg f "$i"
    (if signed then (lg f "$neg"; ins f "i32.add") else ())
    ls f "$d"
    strAllocN f (fun () -> lg f "$d")
    emitSbufRefresh f
    ic f 0; ls f "$i"
    blockE f "$sc"; loopE f "$sl"
    lg f "$i"; lg f "$d"; ins f "i32.ge_u"; brIf f "$sc"
    lg f "$p"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"
    saddr f FMTBUF; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    mem f "i32.store16"
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$sl"; endB f; endB f
    lg f "$p"
    endFn f

// $lalloc(n): 8-align the bump pointer, reserve n bytes, grow memory as
// needed, return the aligned start. Eight, not four: `Mem.alloc` promises
// 8-aligned blocks (the WebGPU command stream is a Float64Array over one).
let private emitLalloc (m : Mod) : unit =
    let f = beginFn m [ "$n" ]
    local f "$p" "i32"
    localsDone f
    gg f "$hp"
    ic f 7; ins f "i32.add"; ic f -8; ins f "i32.and"
    ls f "$p"
    // grow if $p + n exceeds current memory
    lg f "$p"; lg f "$n"; ins f "i32.add"
    memSizeIns f; ic f 16; ins f "i32.shl"
    ins f "i32.gt_u"
    ifE f
    ic f 64; memGrowIns f; ins f "drop"
    endB f
    lg f "$p"; lg f "$n"; ins f "i32.add"; gs f "$hp"
    lg f "$p"
    endFn f

// GC shadow stack (in-flight roots): a LIFO of live heap pointers in the
// scanned root table, above the scratch/global/constant slots. A value pushed
// before an allocation survives the collection it might trigger, and pop reads
// its (possibly relocated) address back. $sp is a byte offset into $roots.
let private emitSpush (m : Mod) : unit =
    let f = beginFn m [ "$v" ]
    localsDone f
    // FPP_SPUSHCHK=1: trap where a RAW SCALAR is pushed as an in-flight root.
    // Only a reference belongs here, so a small even non-zero word is a value
    // that reached a reference path untagged — the collector would later trace
    // it as a pointer. Trapping at the PUSH keeps the storing function and its
    // callers in the backtrace; found at collection time they are long gone.
    if System.Environment.GetEnvironmentVariable "FPP_SPUSHCHK" = "1" then
        lg f "$v"; ic f 0; ins f "i32.ne"
        lg f "$v"; ic f 1; ins f "i32.and"; ins f "i32.eqz"; ins f "i32.and"
        lg f "$v"; ic f 65536; ins f "i32.lt_u"; ins f "i32.and"
        ifE f; ins f "unreachable"; endB f
    gg f "$roots"; gg f "$sp"; ins f "i32.add"; lg f "$v"; mem f "i32.store"
    gg f "$sp"; ic f 4; ins f "i32.add"; gs f "$sp"
    endFn f

let private emitSpop (m : Mod) : unit =
    let f = beginFn m []
    local f "$a" "i32"; local f "$r" "i32"
    localsDone f
    gg f "$sp"; ic f 4; ins f "i32.sub"; gs f "$sp"
    gg f "$roots"; gg f "$sp"; ins f "i32.add"; ls f "$a"
    lg f "$a"; mem f "i32.load"; ls f "$r"
    lg f "$a"; ic f 0; mem f "i32.store"      // clear the popped slot (no stale scan)
    lg f "$r"
    endFn f

// $str_of_int(raw i32): decimal, with a leading '-' for negatives.
let private emitStrOfInt (m : Mod) : unit =
    let f = beginFn m [ "$v" ]
    local f "$n" "i32"; local f "$neg" "i32"; local f "$d" "i32"
    local f "$p" "i32"; local f "$w" "i32"; local f "$t" "i32"
    localsDone f
    lg f "$v"; ls f "$n"
    // neg = n < 0 ; if so n = -n
    ic f 0; ls f "$neg"
    lg f "$n"; ic f 0; ins f "i32.lt_s"
    ifE f
    ic f 1; ls f "$neg"
    ic f 0; lg f "$n"; ins f "i32.sub"; ls f "$n"
    endB f
    // count digits (t = n, d = count; at least 1)
    ic f 1; ls f "$d"
    lg f "$n"; ls f "$t"
    blockE f "$dc"; loopE f "$dl"
    lg f "$t"; ic f 10; ins f "i32.lt_u"; brIf f "$dc"
    lg f "$t"; ic f 10; ins f "i32.div_u"; ls f "$t"
    lg f "$d"; ic f 1; ins f "i32.add"; ls f "$d"
    br f "$dl"; endB f; endB f
    // total units = d + neg. GC: fpprt_alloc_array writes the tag and length;
    // standalone: bump-alloc 8 + 2*units and write the header + length here.
    if gc then
        ic f gcStrTid
        lg f "$d"; lg f "$neg"; ins f "i32.add"
        callf f "$fpallocn"; ls f "$p"
    else
        ic f 8
        lg f "$d"; lg f "$neg"; ins f "i32.add"; ic f 1; ins f "i32.shl"
        ins f "i32.add"
        callf f "$lalloc"; ls f "$p"
        lg f "$p"; ic f 1; mem f "i32.store"
        lg f "$p"; ic f 4; ins f "i32.add"
        lg f "$d"; lg f "$neg"; ins f "i32.add"; mem f "i32.store"
    // write digits back to front into [p+8 .. )
    // w = p + 8 + 2*(neg + d - 1)  (last digit slot)
    lg f "$p"; ic f 8; ins f "i32.add"
    lg f "$neg"; lg f "$d"; ins f "i32.add"; ic f 1; ins f "i32.sub"
    ic f 1; ins f "i32.shl"; ins f "i32.add"; ls f "$w"
    blockE f "$wc"; loopE f "$wl"
    lg f "$w"
    lg f "$n"; ic f 10; ins f "i32.rem_u"; ic f 48; ins f "i32.add"
    mem f "i32.store16"
    lg f "$w"; ic f 2; ins f "i32.sub"; ls f "$w"
    lg f "$n"; ic f 10; ins f "i32.div_u"; ls f "$n"
    lg f "$n"; ic f 0; ins f "i32.eq"; brIf f "$wc"
    br f "$wl"; endB f; endB f
    // leading '-' at [p+8]
    lg f "$neg"
    ifE f
    lg f "$p"; ic f 8; ins f "i32.add"; ic f 45; mem f "i32.store16"
    endB f
    lg f "$p"
    endFn f

// $str_of_char(c): a fresh one-unit string holding the raw char code c.
let private emitStrOfChar (m : Mod) : unit =
    let f = beginFn m [ "$c" ]
    local f "$p" "i32"
    localsDone f
    strAllocN f (fun () -> ic f 1)
    lg f "$p"; ic f 8; ins f "i32.add"; lg f "$c"; mem f "i32.store16"
    lg f "$p"
    endFn f

// $str_cat(a, b): a fresh string of a's units then b's.
let private emitStrCat (m : Mod) : unit =
    let f = beginFn m [ "$a"; "$b" ]
    local f "$la" "i32"; local f "$lb" "i32"; local f "$p" "i32"
    local f "$i" "i32"
    localsDone f
    lg f "$a"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$la"
    lg f "$b"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$lb"
    let unpin = strGuard f [ "$a"; "$b" ]
    strAllocN f (fun () -> lg f "$la"; lg f "$lb"; ins f "i32.add")
    unpin ()
    // copy a
    ic f 0; ls f "$i"
    blockE f "$ac"; loopE f "$al"
    lg f "$i"; lg f "$la"; ins f "i32.ge_u"; brIf f "$ac"
    lg f "$p"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"
    lg f "$a"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    mem f "i32.store16"
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$al"; endB f; endB f
    // copy b after a
    ic f 0; ls f "$i"
    blockE f "$bc"; loopE f "$bl"
    lg f "$i"; lg f "$lb"; ins f "i32.ge_u"; brIf f "$bc"
    lg f "$p"; ic f 8; ins f "i32.add"; lg f "$la"; lg f "$i"; ins f "i32.add"; ic f 1; ins f "i32.shl"; ins f "i32.add"
    lg f "$b"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    mem f "i32.store16"
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$bl"; endB f; endB f
    lg f "$p"
    endFn f

// $lappend(a, b): rebuild list a's spine onto b (`a @ b`). Recursive like the GC
// backend's $append; a tagged/linear cons is [cid-or-tid][head][tail] and nil is
// 0. GC mode roots the head across the recursive call and the head+result across
// the allocation (both are safepoints); standalone bump-allocs and writes the cid.
let private emitLappend (m : Mod) : unit =
    let f = beginFn m [ "$a"; "$b" ]
    local f "$h" "i32"; local f "$rec" "i32"; local f "$cell" "i32"
    localsDone f
    // nil ++ b = b
    lg f "$a"; ins f "i32.eqz"; ifE f; lg f "$b"; ins f "return"; endB f
    // GC: never put the HEAD on the shadow stack — it may be a RAW even int
    // (an int list) the pointer scanner would chase. Root the SOURCE cons `$a`
    // (always a real pointer) across both safepoints and re-read the head from
    // it afterwards: tracing updates $a's own head slot, so the re-read is
    // correct whether the head is raw or a moved ref.
    if gc then
        lg f "$a"; callf f "$spush"
        lg f "$a"; ic f (HDR + 4); ins f "i32.add"; mem f "i32.load"
        lg f "$b"
        callf f "$lappend"; ls f "$rec"
        callf f "$spop"; ls f "$a"
        // allocate with the SOURCE list's own tid (read from `$a`'s header) — NOT
        // the uniform FK_TAGGED gcListTid: a concrete raw-headed list carries a
        // tid whose refoffs EXCLUDE the head, and rebuilding it under the
        // tag-scanning gcListTid would chase that raw head as a pointer.
        lg f "$a"; callf f "$spush"; lg f "$rec"; callf f "$spush"
        lg f "$a"; mem f "i32.load"; ic f 1; ins f "i32.shr_u"; callf f "$fpalloc"; ls f "$cell"
        callf f "$spop"; ls f "$rec"; callf f "$spop"; ls f "$a"
        lg f "$a"; ic f HDR; ins f "i32.add"; mem f "i32.load"; ls f "$h"
    else
        lg f "$a"; ic f HDR; ins f "i32.add"; mem f "i32.load"; ls f "$h"
        lg f "$a"; ic f (HDR + 4); ins f "i32.add"; mem f "i32.load"
        lg f "$b"
        callf f "$lappend"; ls f "$rec"
        ic f (HDR + 8); callf f "$lalloc"; ls f "$cell"
        lg f "$cell"; ic f CID_LIST; mem f "i32.store"
    lg f "$cell"; ic f HDR; ins f "i32.add"; lg f "$h"; mem f "i32.store"
    lg f "$cell"; ic f (HDR + 4); ins f "i32.add"; lg f "$rec"; mem f "i32.store"
    lg f "$cell"
    endFn f

// The built-in list iterator: `for x in (list :> seq)` lowers to the enumerator
// protocol, but a cons list has no IEnumerable vtable row, so GetEnumerator/
// MoveNext/Current on one route here (see the EIfaceCall lowering) instead of a
// vtable dispatch that would read slot 0 and trap. Mirrors the GC backend's
// $isBuiltinSeq/$iterNew/$iterNext/$iterCur.
let private emitListIter (m : Mod) : unit =
    // $isBuiltinSeq(v) -> raw 0/1: nil (empty list) or a cons cell. A cons is
    // recognised by its CLASS-ID = CID_LIST, not a single tid: under GC a
    // concrete-element cons carries a per-refmap FK_STRUCT tid (so an unboxed
    // int head is skipped by the collector), and ALL of those — plus the
    // uniform cons — map to CID_LIST in the tid->cid table. Checking the raw
    // header instead would miss every FK_STRUCT variant and mis-route a real
    // list to the (absent) IEnumerable vtable row.
    // arrays route here too now (CID_ARRAY): ResizeArray/Dict enumerate via
    // `(x.ToArray() :> seq).GetEnumerator()`, and an array carries no vtable row.
    let arrIterHdr = (gcArrIterTid <<< 1) ||| 1
    let isArrIter (f : Fn) = (lg f "$it"; mem f "i32.load"; ic f (if gc then arrIterHdr else CID_ARRITER); ins f "i32.eq")
    let cidOf (f : Fn) (v : string) =
        if gc then (lg f v; mem f "i32.load"; emitCidOfHdr f)
        else (lg f v; mem f "i32.load")
    let f = beginFn m [ "$v" ]
    local f "$c" "i32"
    localsDone f
    lg f "$v"; ins f "i32.eqz"; ifE f; ic f 1; ins f "return"; endB f
    cidOf f "$v"; ls f "$c"
    lg f "$c"; ic f CID_LIST; ins f "i32.eq"
    lg f "$c"; ic f CID_ARRAY; ins f "i32.eq"
    ins f "i32.or"
    // a STRING is a seq<char>: `Seq.length "abc"`, `List.ofSeq s`. It has no
    // vtable row either, and $literNew turns it into its char array — the
    // same copy `ToCharArray` makes, which is observationally the lazy walk
    // because a string is immutable.
    lg f "$c"; ic f CID_STRING; ins f "i32.eq"
    ins f "i32.or"
    endFn f
    // $literNew(src): an array -> [array][index=-1] (index-based); else a list
    // iterator [remaining=list][current=0].
    let f = beginFn m [ "$src" ]
    local f "$it" "i32"; local f "$c" "i32"
    localsDone f
    cidOf f "$src"; ls f "$c"
    // a string enumerates as its chars, through the ARRAY iterator
    lg f "$c"; ic f CID_STRING; ins f "i32.eq"
    ifE f
    lg f "$src"; callf f "$str_chars"; ls f "$src"
    ic f CID_ARRAY; ls f "$c"
    endB f
    lg f "$c"; ic f CID_ARRAY; ins f "i32.eq"
    ifE f
    (if gc then (lg f "$src"; callf f "$spush"; ic f gcArrIterTid; callf f "$fpalloc"; ls f "$it"; callf f "$spop"; ls f "$src")
     else (ic f (HDR + 8); callf f "$lalloc"; ls f "$it"; lg f "$it"; ic f CID_ARRITER; mem f "i32.store"))
    lg f "$it"; ic f HDR; ins f "i32.add"; lg f "$src"; mem f "i32.store"
    lg f "$it"; ic f (HDR + 4); ins f "i32.add"; ic f (0 - 1); mem f "i32.store"   // index = -1
    elseB f
    (if gc then (lg f "$src"; callf f "$spush"; ic f gcIterTid; callf f "$fpalloc"; ls f "$it"; callf f "$spop"; ls f "$src")
     else (ic f (HDR + 8); callf f "$lalloc"; ls f "$it"; lg f "$it"; ic f CID_ITER; mem f "i32.store"))
    lg f "$it"; ic f HDR; ins f "i32.add"; lg f "$src"; mem f "i32.store"
    lg f "$it"; ic f (HDR + 4); ins f "i32.add"; ic f 0; mem f "i32.store"
    endB f
    lg f "$it"
    endFn f
    // $literNext(it) -> RAW bool. Array: bump the index, true while in bounds.
    // List: pop the head into current, advance remaining. RAW (0/1), not tagged.
    let f = beginFn m [ "$it" ]
    local f "$rem" "i32"; local f "$idx" "i32"
    localsDone f
    isArrIter f
    ifE f
    lg f "$it"; ic f (HDR + 4); ins f "i32.add"; mem f "i32.load"; ic f 1; ins f "i32.add"; ls f "$idx"
    lg f "$it"; ic f (HDR + 4); ins f "i32.add"; lg f "$idx"; mem f "i32.store"
    lg f "$idx"; lg f "$it"; ic f HDR; ins f "i32.add"; mem f "i32.load"; ic f HDR; ins f "i32.add"; mem f "i32.load"; ins f "i32.lt_s"; ins f "return"
    elseB f
    lg f "$it"; ic f HDR; ins f "i32.add"; mem f "i32.load"; ls f "$rem"
    lg f "$rem"; ins f "i32.eqz"; ifE f; ic f 0; ins f "return"; endB f   // nil -> false
    // current = the CONS CELL itself (a pointer), NOT its head value: the
    // head of a concrete-element cons is an UNBOXED scalar, and stored into a
    // scanned `current` slot an even int was chased as a pointer (the list
    // iterator's half of the seq-over-seq GC trap). $literCur reads the head
    // from this cons on demand, exactly as the array iterator reads arr[idx].
    lg f "$it"; ic f (HDR + 4); ins f "i32.add"; lg f "$rem"; mem f "i32.store"
    lg f "$it"; ic f HDR; ins f "i32.add"; lg f "$rem"; ic f (HDR + 4); ins f "i32.add"; mem f "i32.load"; mem f "i32.store"
    ic f 1; ins f "return"
    endB f
    ins f "unreachable"
    endFn f
    // $literCur(it) -> the current element. Array: arr[idx]. List: stored current.
    let f = beginFn m [ "$it" ]
    local f "$idx" "i32"
    localsDone f
    isArrIter f
    ifE f
    lg f "$it"; ic f (HDR + 4); ins f "i32.add"; mem f "i32.load"; ls f "$idx"
    lg f "$it"; ic f HDR; ins f "i32.add"; mem f "i32.load"; ic f (HDR + 4); ins f "i32.add"; lg f "$idx"; ic f 4; ins f "i32.mul"; ins f "i32.add"; mem f "i32.load"; ins f "return"
    elseB f
    // list: current holds the CONS CELL; the element is its head word
    lg f "$it"; ic f (HDR + 4); ins f "i32.add"; mem f "i32.load"; ic f HDR; ins f "i32.add"; mem f "i32.load"; ins f "return"
    endB f
    ins f "unreachable"
    endFn f

// $prints(s): UTF-16 -> UTF-8 into PRINTBUF, then fd_write(1). Handles the
// BMP (1/2/3-byte forms); surrogate pairs are written as their raw units
// (adequate for slice 1's ASCII-and-Latin output).
let private emitPrintsFd (m : Mod) (fd : int) : unit =
    let f = beginFn m [ "$s" ]
    local f "$len" "i32"; local f "$i" "i32"; local f "$w" "i32"; local f "$u" "i32"
    localsDone f
    // GC: the scratch buffer may have moved since the last print — reload its
    // current address from the root table
    if gc then (gg f "$roots"; mem f "i32.load"; ic f 8; ins f "i32.add"; gs f "$sbuf")
    lg f "$s"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$len"
    saddr f PRINTBUF; ls f "$w"
    ic f 0; ls f "$i"
    blockE f "$pc"; loopE f "$pl"
    lg f "$i"; lg f "$len"; ins f "i32.ge_u"; brIf f "$pc"
    lg f "$s"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"; ls f "$u"
    // 1-byte: u < 0x80
    lg f "$u"; ic f 0x80; ins f "i32.lt_u"
    ifE f
    lg f "$w"; lg f "$u"; mem f "i32.store8"
    lg f "$w"; ic f 1; ins f "i32.add"; ls f "$w"
    elseB f
    lg f "$u"; ic f 0x800; ins f "i32.lt_u"
    ifE f
    // 2-byte
    lg f "$w"; lg f "$u"; ic f 6; ins f "i32.shr_u"; ic f 0xC0; ins f "i32.or"; mem f "i32.store8"
    lg f "$w"; ic f 1; ins f "i32.add"; lg f "$u"; ic f 0x3F; ins f "i32.and"; ic f 0x80; ins f "i32.or"; mem f "i32.store8"
    lg f "$w"; ic f 2; ins f "i32.add"; ls f "$w"
    elseB f
    // 3-byte
    lg f "$w"; lg f "$u"; ic f 12; ins f "i32.shr_u"; ic f 0xE0; ins f "i32.or"; mem f "i32.store8"
    lg f "$w"; ic f 1; ins f "i32.add"; lg f "$u"; ic f 6; ins f "i32.shr_u"; ic f 0x3F; ins f "i32.and"; ic f 0x80; ins f "i32.or"; mem f "i32.store8"
    lg f "$w"; ic f 2; ins f "i32.add"; lg f "$u"; ic f 0x3F; ins f "i32.and"; ic f 0x80; ins f "i32.or"; mem f "i32.store8"
    lg f "$w"; ic f 3; ins f "i32.add"; ls f "$w"
    endB f
    endB f
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$pl"; endB f; endB f
    // iovec = (PRINTBUF, w - PRINTBUF); fd_write(fd, IOV, 1, NWRITTEN)
    saddr f IOV_PTR; saddr f PRINTBUF; mem f "i32.store"
    saddr f IOV_LEN; lg f "$w"; saddr f PRINTBUF; ins f "i32.sub"; mem f "i32.store"
    ic f fd; saddr f IOV_PTR; ic f 1; saddr f NWRITTEN
    callf f "$fd_write"; ins f "drop"
    endFn f

let private emitPrints (m : Mod) : unit = emitPrintsFd m 1
let private emitEprints (m : Mod) : unit = emitPrintsFd m 2

// $printraw: each UTF-16 unit becomes ONE byte (the Latin-1 inverse) — the
// raw-byte channel a binary-emitting driver prints modules through. $prints'
// UTF-8 encoding DOUBLES bytes >= 0x80 (the linear fixpoint's stage-1 module
// came out mojibake'd).
let private emitPrintRaw (m : Mod) : unit =
    let f = beginFn m [ "$s" ]
    local f "$len" "i32"; local f "$i" "i32"; local f "$w" "i32"
    localsDone f
    if gc then (gg f "$roots"; mem f "i32.load"; ic f 8; ins f "i32.add"; gs f "$sbuf")
    lg f "$s"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$len"
    saddr f PRINTBUF; ls f "$w"
    ic f 0; ls f "$i"
    blockE f "$qc"; loopE f "$ql"
    lg f "$i"; lg f "$len"; ins f "i32.ge_u"; brIf f "$qc"
    // window full -> flush and rewind (a self-sized module dwarfs PRINTCAP)
    lg f "$w"; saddr f (PRINTBUF + PRINTCAP - 4); ins f "i32.ge_u"
    ifE f
    saddr f IOV_PTR; saddr f PRINTBUF; mem f "i32.store"
    saddr f IOV_LEN; lg f "$w"; saddr f PRINTBUF; ins f "i32.sub"; mem f "i32.store"
    ic f 1; saddr f IOV_PTR; ic f 1; saddr f NWRITTEN
    callf f "$fd_write"; ins f "drop"
    saddr f PRINTBUF; ls f "$w"
    endB f
    lg f "$w"
    lg f "$s"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    mem f "i32.store8"
    lg f "$w"; ic f 1; ins f "i32.add"; ls f "$w"
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$ql"; endB f; endB f
    saddr f IOV_PTR; saddr f PRINTBUF; mem f "i32.store"
    saddr f IOV_LEN; lg f "$w"; saddr f PRINTBUF; ins f "i32.sub"; mem f "i32.store"
    ic f 1; saddr f IOV_PTR; ic f 1; saddr f NWRITTEN
    callf f "$fd_write"; ins f "drop"
    endFn f

// $streq(a, b): value equality of two strings. 1 when equal, 0 otherwise —
// same pointer short-circuits, then length, then unit-by-unit. String
// PATTERNS (`match name with "i32.add" -> …`) compile to this.
let private emitStreq (m : Mod) : unit =
    let f = beginFn m [ "$a"; "$b" ]
    local f "$la" "i32"; local f "$i" "i32"
    localsDone f
    lg f "$a"; lg f "$b"; ins f "i32.eq"
    ifE f; ic f 1; ins f "return"; endB f
    // exactly ONE of them is null here (both-null took the pointer test
    // above), so they differ. Without this the length load below read
    // address 4 for the null side, found the 0 that happens to sit there,
    // and matched the EMPTY string: `("" = null)` answered true, and a
    // null fell into a `| "" ->` pattern clause.
    lg f "$a"; ins f "i32.eqz"; lg f "$b"; ins f "i32.eqz"; ins f "i32.or"
    ifE f; ic f 0; ins f "return"; endB f
    lg f "$a"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$la"
    lg f "$la"; lg f "$b"; ic f 4; ins f "i32.add"; mem f "i32.load"; ins f "i32.ne"
    ifE f; ic f 0; ins f "return"; endB f
    ic f 0; ls f "$i"
    blockE f "$sc"; loopE f "$sl"
    lg f "$i"; lg f "$la"; ins f "i32.ge_u"; brIf f "$sc"
    lg f "$a"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    lg f "$b"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    ins f "i32.ne"
    ifE f; ic f 0; ins f "return"; endB f
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$sl"; endB f; endB f
    ic f 1
    endFn f

// string-method runtime, over the [cid][nunits@4][u16 units@8] layout. u16 unit
// i of string x is at x + 8 + 2*i; its length is the word at x + 4.

// $str_starts(s, p): 1 if s begins with p
let private emitStrStarts (m : Mod) : unit =
    let f = beginFn m [ "$s"; "$p" ]
    local f "$pl" "i32"; local f "$sl" "i32"; local f "$i" "i32"
    localsDone f
    lg f "$p"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$pl"
    lg f "$s"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$sl"
    lg f "$pl"; lg f "$sl"; ins f "i32.gt_s"
    ifE f; ic f 0; ins f "return"; endB f
    ic f 0; ls f "$i"
    blockE f "$c"; loopE f "$l"
    lg f "$i"; lg f "$pl"; ins f "i32.ge_s"; brIf f "$c"
    lg f "$s"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    lg f "$p"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    ins f "i32.ne"
    ifE f; ic f 0; ins f "return"; endB f
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$l"; endB f; endB f
    ic f 1
    endFn f

// $str_ends(s, p): 1 if s ends with p (compare p against s from offset sl-pl)
let private emitStrEnds (m : Mod) : unit =
    let f = beginFn m [ "$s"; "$p" ]
    local f "$pl" "i32"; local f "$sl" "i32"; local f "$i" "i32"; local f "$off" "i32"
    localsDone f
    lg f "$p"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$pl"
    lg f "$s"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$sl"
    lg f "$pl"; lg f "$sl"; ins f "i32.gt_s"
    ifE f; ic f 0; ins f "return"; endB f
    lg f "$sl"; lg f "$pl"; ins f "i32.sub"; ls f "$off"
    ic f 0; ls f "$i"
    blockE f "$c"; loopE f "$l"
    lg f "$i"; lg f "$pl"; ins f "i32.ge_s"; brIf f "$c"
    lg f "$s"; ic f 8; ins f "i32.add"; lg f "$off"; lg f "$i"; ins f "i32.add"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    lg f "$p"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    ins f "i32.ne"
    ifE f; ic f 0; ins f "return"; endB f
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$l"; endB f; endB f
    ic f 1
    endFn f

// $str_find(s, p, from): index of the first occurrence of p in s at or after
// `from`, or -1. An empty pattern matches at `from`.
let private emitStrFind (m : Mod) : unit =
    let f = beginFn m [ "$s"; "$p"; "$from" ]
    local f "$pl" "i32"; local f "$sl" "i32"; local f "$j" "i32"; local f "$k" "i32"; local f "$mm" "i32"
    localsDone f
    lg f "$p"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$pl"
    lg f "$s"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$sl"
    lg f "$pl"; ins f "i32.eqz"
    ifE f; lg f "$from"; ins f "return"; endB f
    lg f "$from"; ls f "$j"
    blockE f "$jc"; loopE f "$jl"
    lg f "$j"; lg f "$sl"; lg f "$pl"; ins f "i32.sub"; ins f "i32.gt_s"; brIf f "$jc"
    ic f 1; ls f "$mm"; ic f 0; ls f "$k"
    blockE f "$kc"; loopE f "$kl"
    lg f "$k"; lg f "$pl"; ins f "i32.ge_s"; brIf f "$kc"
    lg f "$s"; ic f 8; ins f "i32.add"; lg f "$j"; lg f "$k"; ins f "i32.add"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    lg f "$p"; ic f 8; ins f "i32.add"; lg f "$k"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    ins f "i32.ne"
    ifE f; ic f 0; ls f "$mm"; br f "$kc"; endB f
    lg f "$k"; ic f 1; ins f "i32.add"; ls f "$k"
    br f "$kl"; endB f; endB f
    lg f "$mm"; ifE f; lg f "$j"; ins f "return"; endB f
    lg f "$j"; ic f 1; ins f "i32.add"; ls f "$j"
    br f "$jl"; endB f; endB f
    ic f -1
    endFn f

// $str_last_find(s, p): the index where p LAST occurs in s, -1 when it does
// not. The same match loop as $str_find, walked from the end — `"hello"
// .LastIndexOf "l"` is 3 where IndexOf is 2. An empty needle answers the
// string's length, which is where .NET puts it.
let private emitStrLastFind (m : Mod) : unit =
    let f = beginFn m [ "$s"; "$p" ]
    local f "$pl" "i32"; local f "$sl" "i32"; local f "$j" "i32"; local f "$k" "i32"; local f "$mm" "i32"
    localsDone f
    lg f "$p"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$pl"
    lg f "$s"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$sl"
    lg f "$pl"; ins f "i32.eqz"
    ifE f; lg f "$sl"; ins f "return"; endB f
    // start at the last position the needle can still fit
    lg f "$sl"; lg f "$pl"; ins f "i32.sub"; ls f "$j"
    blockE f "$jc"; loopE f "$jl"
    lg f "$j"; ic f 0; ins f "i32.lt_s"; brIf f "$jc"
    ic f 1; ls f "$mm"; ic f 0; ls f "$k"
    blockE f "$kc"; loopE f "$kl"
    lg f "$k"; lg f "$pl"; ins f "i32.ge_s"; brIf f "$kc"
    lg f "$s"; ic f 8; ins f "i32.add"; lg f "$j"; lg f "$k"; ins f "i32.add"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    lg f "$p"; ic f 8; ins f "i32.add"; lg f "$k"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    ins f "i32.ne"
    ifE f; ic f 0; ls f "$mm"; br f "$kc"; endB f
    lg f "$k"; ic f 1; ins f "i32.add"; ls f "$k"
    br f "$kl"; endB f; endB f
    lg f "$mm"; ifE f; lg f "$j"; ins f "return"; endB f
    lg f "$j"; ic f -1; ins f "i32.add"; ls f "$j"
    br f "$jl"; endB f; endB f
    ic f -1
    endFn f

// $strsub(s, start, len): a fresh string of s' units [start, start+len)
let private emitStrsub (m : Mod) : unit =
    let f = beginFn m [ "$s"; "$start"; "$len" ]
    local f "$p" "i32"; local f "$i" "i32"
    localsDone f
    let unpin = strGuard f [ "$s" ]
    strAllocN f (fun () -> lg f "$len")
    unpin ()
    ic f 0; ls f "$i"
    blockE f "$c"; loopE f "$l"
    lg f "$i"; lg f "$len"; ins f "i32.ge_s"; brIf f "$c"
    lg f "$p"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"
    lg f "$s"; ic f 8; ins f "i32.add"; lg f "$start"; lg f "$i"; ins f "i32.add"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    mem f "i32.store16"
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$l"; endB f; endB f
    lg f "$p"
    endFn f

// $str_trim(s): s with leading and trailing ASCII whitespace removed. Finds
// the first and last non-space unit, then reuses $strsub for the copy.
let private emitStrTrim (m : Mod) : unit =
    let f = beginFn m [ "$s" ]
    local f "$sl" "i32"; local f "$i" "i32"; local f "$j" "i32"; local f "$u" "i32"
    localsDone f
    let isWs () =
        lg f "$u"; ic f 0x20; ins f "i32.eq"
        lg f "$u"; ic f 0x09; ins f "i32.eq"; ins f "i32.or"
        lg f "$u"; ic f 0x0A; ins f "i32.eq"; ins f "i32.or"
        lg f "$u"; ic f 0x0D; ins f "i32.eq"; ins f "i32.or"
    lg f "$s"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$sl"
    ic f 0; ls f "$i"
    blockE f "$sc"; loopE f "$sl2"
    lg f "$i"; lg f "$sl"; ins f "i32.ge_s"; brIf f "$sc"
    lg f "$s"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"; ls f "$u"
    isWs (); ins f "i32.eqz"; brIf f "$sc"
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$sl2"; endB f; endB f
    lg f "$sl"; ls f "$j"
    blockE f "$ec"; loopE f "$el"
    lg f "$j"; lg f "$i"; ins f "i32.le_s"; brIf f "$ec"
    lg f "$s"; ic f 8; ins f "i32.add"; lg f "$j"; ic f 1; ins f "i32.sub"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"; ls f "$u"
    isWs (); ins f "i32.eqz"; brIf f "$ec"
    lg f "$j"; ic f 1; ins f "i32.sub"; ls f "$j"
    br f "$el"; endB f; endB f
    lg f "$s"; lg f "$i"; lg f "$j"; lg f "$i"; ins f "i32.sub"; callf f "$strsub"
    endFn f

// $str_replace(s, a, b): s with every occurrence of a replaced by b. Two
// passes: count occurrences (via $str_find) to size the result, then build it.
let private emitStrReplace (m : Mod) : unit =
    let f = beginFn m [ "$s"; "$a"; "$b" ]
    local f "$sl" "i32"; local f "$al" "i32"; local f "$bl" "i32"
    local f "$cnt" "i32"; local f "$pos" "i32"; local f "$idx" "i32"
    local f "$p" "i32"; local f "$w" "i32"; local f "$i" "i32"; local f "$k" "i32"
    localsDone f
    lg f "$s"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$sl"
    lg f "$a"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$al"
    lg f "$b"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$bl"
    // empty pattern: return s unchanged
    lg f "$al"; ins f "i32.eqz"; ifE f; lg f "$s"; ins f "return"; endB f
    // count occurrences
    ic f 0; ls f "$cnt"; ic f 0; ls f "$pos"
    blockE f "$cc"; loopE f "$cl"
    lg f "$s"; lg f "$a"; lg f "$pos"; callf f "$str_find"; ls f "$idx"
    lg f "$idx"; ic f 0; ins f "i32.lt_s"; brIf f "$cc"
    lg f "$cnt"; ic f 1; ins f "i32.add"; ls f "$cnt"
    lg f "$idx"; lg f "$al"; ins f "i32.add"; ls f "$pos"
    br f "$cl"; endB f; endB f
    // resultLen = sl + cnt*(bl - al); alloc
    lg f "$sl"; lg f "$cnt"; lg f "$bl"; lg f "$al"; ins f "i32.sub"; ins f "i32.mul"; ins f "i32.add"; ls f "$k"
    let unpin = strGuard f [ "$s"; "$b" ]
    strAllocN f (fun () -> lg f "$k")
    unpin ()
    // build
    ic f 0; ls f "$w"; ic f 0; ls f "$i"
    blockE f "$bc"; loopE f "$bl2"
    lg f "$i"; lg f "$sl"; ins f "i32.ge_s"; brIf f "$bc"
    lg f "$s"; lg f "$a"; lg f "$i"; callf f "$str_find"; ls f "$idx"
    lg f "$idx"; lg f "$i"; ins f "i32.eq"
    ifE f
    // copy b (bl units) into p[w..]
    ic f 0; ls f "$k"
    blockE f "$bkc"; loopE f "$bkl"
    lg f "$k"; lg f "$bl"; ins f "i32.ge_s"; brIf f "$bkc"
    lg f "$p"; ic f 8; ins f "i32.add"; lg f "$w"; lg f "$k"; ins f "i32.add"; ic f 1; ins f "i32.shl"; ins f "i32.add"
    lg f "$b"; ic f 8; ins f "i32.add"; lg f "$k"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    mem f "i32.store16"
    lg f "$k"; ic f 1; ins f "i32.add"; ls f "$k"
    br f "$bkl"; endB f; endB f
    lg f "$w"; lg f "$bl"; ins f "i32.add"; ls f "$w"
    lg f "$i"; lg f "$al"; ins f "i32.add"; ls f "$i"
    elseB f
    lg f "$p"; ic f 8; ins f "i32.add"; lg f "$w"; ic f 1; ins f "i32.shl"; ins f "i32.add"
    lg f "$s"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    mem f "i32.store16"
    lg f "$w"; ic f 1; ins f "i32.add"; ls f "$w"
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    endB f
    br f "$bl2"; endB f; endB f
    lg f "$p"
    endFn f

// $str_find_char(s, c): index of the first unit equal to c, or -1.
let private emitStrFindChar (m : Mod) : unit =
    let f = beginFn m [ "$s"; "$c" ]
    local f "$sl" "i32"; local f "$i" "i32"
    localsDone f
    lg f "$s"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$sl"
    ic f 0; ls f "$i"
    blockE f "$c0"; loopE f "$l"
    lg f "$i"; lg f "$sl"; ins f "i32.ge_s"; brIf f "$c0"
    lg f "$s"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    lg f "$c"; ins f "i32.eq"
    ifE f; lg f "$i"; ins f "return"; endB f
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$l"; endB f; endB f
    ic f -1
    endFn f

// $str_last_find_char(s, c): index of the last unit equal to c, or -1.
let private emitStrLastFindChar (m : Mod) : unit =
    let f = beginFn m [ "$s"; "$c" ]
    local f "$i" "i32"
    localsDone f
    lg f "$s"; ic f 4; ins f "i32.add"; mem f "i32.load"; ic f 1; ins f "i32.sub"; ls f "$i"
    blockE f "$c0"; loopE f "$l"
    lg f "$i"; ic f 0; ins f "i32.lt_s"; brIf f "$c0"
    lg f "$s"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    lg f "$c"; ins f "i32.eq"
    ifE f; lg f "$i"; ins f "return"; endB f
    lg f "$i"; ic f 1; ins f "i32.sub"; ls f "$i"
    br f "$l"; endB f; endB f
    ic f -1
    endFn f

// $str_split_char(s, c): split s on unit c into a fresh string array of n+1
// pieces (n = separator count). Two passes: count, then cut each [start, i)
// slice via $strsub. Under GC the source `$s` and the growing result `$r` are
// rooted across every $strsub allocation (a safepoint may relocate them).
// Array layout matches EArrayCreate: [cid@0][len@4][elem0@8][elem i@8+4i].
let private emitStrSplitChar (m : Mod) : unit =
    let f = beginFn m [ "$s"; "$c" ]
    local f "$sl" "i32"; local f "$n" "i32"; local f "$i" "i32"
    local f "$start" "i32"; local f "$k" "i32"; local f "$r" "i32"; local f "$sub" "i32"
    localsDone f
    lg f "$s"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$sl"
    // pass 1: n = 1 + count(c)
    ic f 1; ls f "$n"
    ic f 0; ls f "$i"
    blockE f "$c1"; loopE f "$l1"
    lg f "$i"; lg f "$sl"; ins f "i32.ge_s"; brIf f "$c1"
    lg f "$s"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    lg f "$c"; ins f "i32.eq"
    ifE f; lg f "$n"; ic f 1; ins f "i32.add"; ls f "$n"; endB f
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$l1"; endB f; endB f
    // allocate the result array (root $s across the alloc)
    let unpinA = strGuard f [ "$s" ]
    if gc then (ic f gcArrTid; lg f "$n"; callf f "$fpallocn"; ls f "$r")
    else
        ic f 8; lg f "$n"; ic f 2; ins f "i32.shl"; ins f "i32.add"; callf f "$lalloc"; ls f "$r"
        lg f "$r"; ic f CID_ARRAY; mem f "i32.store"
        lg f "$r"; ic f 4; ins f "i32.add"; lg f "$n"; mem f "i32.store"
    unpinA ()
    // pass 2: cut a piece at each separator
    ic f 0; ls f "$i"; ic f 0; ls f "$start"; ic f 0; ls f "$k"
    blockE f "$c2"; loopE f "$l2"
    lg f "$i"; lg f "$sl"; ins f "i32.ge_s"; brIf f "$c2"
    lg f "$s"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    lg f "$c"; ins f "i32.eq"
    ifE f
    let unpin = strGuard f [ "$s"; "$r" ]
    lg f "$s"; lg f "$start"; lg f "$i"; lg f "$start"; ins f "i32.sub"; callf f "$strsub"; ls f "$sub"
    unpin ()
    lg f "$r"; ic f 8; ins f "i32.add"; lg f "$k"; ic f 2; ins f "i32.shl"; ins f "i32.add"; lg f "$sub"; mem f "i32.store"
    lg f "$k"; ic f 1; ins f "i32.add"; ls f "$k"
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$start"
    endB f
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$l2"; endB f; endB f
    // the final piece: [start, sl)
    let unpin2 = strGuard f [ "$s"; "$r" ]
    lg f "$s"; lg f "$start"; lg f "$sl"; lg f "$start"; ins f "i32.sub"; callf f "$strsub"; ls f "$sub"
    unpin2 ()
    lg f "$r"; ic f 8; ins f "i32.add"; lg f "$k"; ic f 2; ins f "i32.shl"; ins f "i32.add"; lg f "$sub"; mem f "i32.store"
    lg f "$r"
    endFn f

// $str_upper / $str_lower: ASCII case mapping, unit for unit. `lower=false`
// emits $str_upper (a..z -> A..Z), `lower=true` emits $str_lower — declared and
// emitted in that order. The mapped unit is chosen branchless via `select`.
let private emitStrCase (m : Mod) (lower : bool) : unit =
    let f = beginFn m [ "$s" ]
    local f "$p" "i32"; local f "$len" "i32"; local f "$i" "i32"; local f "$c" "i32"
    localsDone f
    lg f "$s"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$len"
    let unpin = strGuard f [ "$s" ]
    strAllocN f (fun () -> lg f "$len")
    unpin ()
    ic f 0; ls f "$i"
    blockE f "$d"; loopE f "$go"
    lg f "$i"; lg f "$len"; ins f "i32.ge_s"; brIf f "$d"
    lg f "$s"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"; ls f "$c"
    lg f "$p"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"
    lg f "$c"; ic f (if lower then 32 else -32); ins f "i32.add"     // val1 = c + delta
    lg f "$c"                                                        // val2 = c
    lg f "$c"; ic f (if lower then 65 else 97); ins f "i32.ge_u"
    lg f "$c"; ic f (if lower then 90 else 122); ins f "i32.le_u"; ins f "i32.and"   // cond = in range
    ins f "select"
    mem f "i32.store16"
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$go"; endB f; endB f
    lg f "$p"
    endFn f

// $str_chars(s): a fresh array of the string's units as TAGGED chars (the
// array element representation used everywhere: odd = int/char). Root $s across
// the array allocation.
let private emitStrChars (m : Mod) : unit =
    let f = beginFn m [ "$s" ]
    local f "$r" "i32"; local f "$len" "i32"; local f "$i" "i32"
    localsDone f
    lg f "$s"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$len"
    let unpin = strGuard f [ "$s" ]
    // a `char[]` holds RAW chars — `char` is a raw scalar everywhere else, and
    // a char-array literal stores it untagged. Allocating the REF-array tid and
    // TAGGING each unit (as this did) made `"abc".ToCharArray()` read back
    // 195, 197, 199: the reader does not untag, because nothing else tags.
    // The scalar tid also keeps the collector off the elements, which is why
    // the tag was there in the first place.
    if gc then (ic f gcIntTid; lg f "$len"; callf f "$fpallocn"; ls f "$r")
    else
        ic f 8; lg f "$len"; ic f 2; ins f "i32.shl"; ins f "i32.add"; callf f "$lalloc"; ls f "$r"
        lg f "$r"; ic f CID_ARRAY; mem f "i32.store"
        lg f "$r"; ic f 4; ins f "i32.add"; lg f "$len"; mem f "i32.store"
    unpin ()
    ic f 0; ls f "$i"
    blockE f "$d"; loopE f "$go"
    lg f "$i"; lg f "$len"; ins f "i32.ge_s"; brIf f "$d"
    lg f "$r"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 2; ins f "i32.shl"; ins f "i32.add"
    lg f "$s"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    mem f "i32.store"
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$go"; endB f; endB f
    lg f "$r"
    endFn f

// $str_pad(s, w, pc, right): pad s to width w with unit pc. right=1 appends the
// padding (PadRight), right=0 prepends it (PadLeft). Result length = max(len,w).
let private emitStrPad (m : Mod) : unit =
    let f = beginFn m [ "$s"; "$w"; "$pc"; "$right" ]
    local f "$p" "i32"; local f "$len" "i32"; local f "$out" "i32"; local f "$pad" "i32"
    local f "$i" "i32"; local f "$src" "i32"
    localsDone f
    lg f "$s"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$len"
    // out = max(len, w); pad = out - len
    lg f "$len"; lg f "$w"; lg f "$len"; lg f "$w"; ins f "i32.gt_s"; ins f "select"; ls f "$out"
    lg f "$out"; lg f "$len"; ins f "i32.sub"; ls f "$pad"
    let unpin = strGuard f [ "$s" ]
    strAllocN f (fun () -> lg f "$out")
    unpin ()
    ic f 0; ls f "$i"
    blockE f "$d"; loopE f "$go"
    lg f "$i"; lg f "$out"; ins f "i32.ge_s"; brIf f "$d"
    // src index: right ? i : i - pad
    lg f "$i"; lg f "$i"; lg f "$pad"; ins f "i32.sub"; lg f "$right"; ins f "select"; ls f "$src"
    // dest addr p+8+2i
    lg f "$p"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"
    // isContent: right ? (i < len) : (i >= pad)
    lg f "$i"; lg f "$len"; ins f "i32.lt_s"
    lg f "$i"; lg f "$pad"; ins f "i32.ge_s"
    lg f "$right"; ins f "select"
    ifV f "i32"
    lg f "$s"; ic f 8; ins f "i32.add"; lg f "$src"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"
    elseB f
    lg f "$pc"
    endB f
    mem f "i32.store16"
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$go"; endB f; endB f
    lg f "$p"
    endFn f

// $str_trim_start_chars / _end: trim leading/trailing units that are in the set
// $cs (a char or a tagged-char array). `atStart=true` emits the start variant.
let private emitStrTrimChars (m : Mod) (atStart : bool) : unit =
    let f = beginFn m [ "$s"; "$cs" ]
    local f "$len" "i32"; local f "$a" "i32"; local f "$b" "i32"
    local f "$c" "i32"; local f "$j" "i32"; local f "$hit" "i32"; local f "$cn" "i32"
    localsDone f
    lg f "$s"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$len"
    // count of set elements: 1 for a char, array length for an array
    lg f "$cs"; ic f 1; ins f "i32.and"
    ifV f "i32"
    ic f 1
    elseB f
    lg f "$cs"; ic f 4; ins f "i32.add"; mem f "i32.load"
    endB f
    ls f "$cn"
    ic f 0; ls f "$a"
    lg f "$len"; ls f "$b"
    blockE f "$done"; loopE f "$go"
    lg f "$a"; lg f "$b"; ins f "i32.ge_s"; brIf f "$done"
    // current unit: from the start or just before the end
    (if atStart then (lg f "$s"; ic f 8; ins f "i32.add"; lg f "$a"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u")
     else (lg f "$s"; ic f 8; ins f "i32.add"; lg f "$b"; ic f 1; ins f "i32.sub"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"))
    ls f "$c"
    // hit = c in set
    ic f 0; ls f "$hit"; ic f 0; ls f "$j"
    blockE f "$sd"; loopE f "$sg"
    lg f "$j"; lg f "$cn"; ins f "i32.ge_s"; brIf f "$sd"
    // set element j (untagged): char -> cs>>1; array -> tag at elem, >>1
    lg f "$cs"; ic f 1; ins f "i32.and"
    ifV f "i32"
    lg f "$cs"; ic f 1; ins f "i32.shr_s"
    elseB f
    // char-array ELEMENTS are raw 4-byte words (chars are raw i32 at rest);
    // the old >>1 "untag" halved every set element and nothing ever matched
    lg f "$cs"; ic f 8; ins f "i32.add"; lg f "$j"; ic f 2; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"
    endB f
    lg f "$c"; ins f "i32.eq"
    ifE f; ic f 1; ls f "$hit"; br f "$sd"; endB f
    lg f "$j"; ic f 1; ins f "i32.add"; ls f "$j"
    br f "$sg"; endB f; endB f
    lg f "$hit"; ins f "i32.eqz"; brIf f "$done"
    (if atStart then (lg f "$a"; ic f 1; ins f "i32.add"; ls f "$a") else (lg f "$b"; ic f 1; ins f "i32.sub"; ls f "$b"))
    br f "$go"; endB f; endB f
    lg f "$s"; lg f "$a"; lg f "$b"; lg f "$a"; ins f "i32.sub"; callf f "$strsub"
    endFn f

// $str_insert(s, i, v): s[0..i) ++ v ++ s[i..). $str_remove2(s, i, n): s[0..i)
// ++ s[i+n..). Both cut with $strsub then $str_cat; each intermediate string is
// rooted over the next allocation (GC only) via the shadow stack.
let private emitStrInsert (m : Mod) : unit =
    let f = beginFn m [ "$s"; "$i"; "$v" ]
    local f "$len" "i32"; local f "$h" "i32"; local f "$t" "i32"; local f "$hv" "i32"
    localsDone f
    lg f "$s"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$len"
    // h = s[0, i)   (root s and v across the alloc)
    let u1 = strGuard f [ "$s"; "$v" ]
    lg f "$s"; ic f 0; lg f "$i"; callf f "$strsub"; ls f "$h"
    u1 ()
    // hv = h ++ v   (root s across it — $str_cat guards h and v itself)
    let u2 = strGuard f [ "$s"; "$h" ]
    lg f "$h"; lg f "$v"; callf f "$str_cat"; ls f "$hv"
    u2 ()
    // t = s[i, len-i)  (root hv across the alloc)
    let u3 = strGuard f [ "$hv" ]
    lg f "$s"; lg f "$i"; lg f "$len"; lg f "$i"; ins f "i32.sub"; callf f "$strsub"; ls f "$t"
    u3 ()
    lg f "$hv"; lg f "$t"; callf f "$str_cat"
    endFn f

let private emitStrRemove2 (m : Mod) : unit =
    let f = beginFn m [ "$s"; "$i"; "$n" ]
    local f "$len" "i32"; local f "$h" "i32"; local f "$t" "i32"
    localsDone f
    lg f "$s"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$len"
    let u1 = strGuard f [ "$s" ]
    lg f "$s"; ic f 0; lg f "$i"; callf f "$strsub"; ls f "$h"
    u1 ()
    // t = s[i+n, len-i-n)  (root h across the alloc)
    let u2 = strGuard f [ "$s"; "$h" ]
    lg f "$s"; lg f "$i"; lg f "$n"; ins f "i32.add"; lg f "$len"; lg f "$i"; ins f "i32.sub"; lg f "$n"; ins f "i32.sub"; callf f "$strsub"; ls f "$t"
    u2 ()
    lg f "$h"; lg f "$t"; callf f "$str_cat"
    endFn f

// $str_cmp(a, b): lexical comparison of two strings -> -1/0/1 (shorter first on
// a tie). Both args ARE strings, so no class-id dispatch.
let private emitStrCmp (m : Mod) : unit =
    let f = beginFn m [ "$a"; "$b" ]
    local f "$n" "i32"; local f "$mm" "i32"; local f "$i" "i32"; local f "$x" "i32"; local f "$y" "i32"
    localsDone f
    // NULL first, and before any load: the length word of a null would be
    // read from address 4, where the 0 that happens to sit there made a null
    // compare EQUAL to the empty string. String `=` lowers to this, so
    // `("" = null)` answered true. .NET orders null BELOW the empty string.
    lg f "$a"; ins f "i32.eqz"
    ifE f
    lg f "$b"; ins f "i32.eqz"
    ifE f; ic f 0; ins f "return"; endB f
    ic f (-1); ins f "return"
    endB f
    lg f "$b"; ins f "i32.eqz"
    ifE f; ic f 1; ins f "return"; endB f
    lg f "$a"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$n"
    lg f "$b"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$mm"
    ic f 0; ls f "$i"
    blockE f "$d"; loopE f "$g"
    lg f "$i"; lg f "$n"; ins f "i32.ge_s"; brIf f "$d"
    lg f "$i"; lg f "$mm"; ins f "i32.ge_s"; brIf f "$d"
    lg f "$a"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"; ls f "$x"
    lg f "$b"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"; ls f "$y"
    lg f "$x"; lg f "$y"; ins f "i32.ne"
    ifE f; lg f "$x"; lg f "$y"; ins f "i32.gt_u"; lg f "$x"; lg f "$y"; ins f "i32.lt_u"; ins f "i32.sub"; ins f "return"; endB f
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$g"; endB f; endB f
    lg f "$n"; lg f "$mm"; ins f "i32.gt_s"; lg f "$n"; lg f "$mm"; ins f "i32.lt_s"; ins f "i32.sub"
    endFn f

// $cmpv(a, b): structural comparison -> -1/0/1 for the SELF-DESCRIBING reps —
// tagged int, nil(0), string, float, int64, list and array (element-wise,
// recursively). Tuples/records have no arity in the object, so they are compared
// by TYPE-DIRECTED synthesis at the call site, not here; a nested tuple reaching
// $cmpv falls to the best-effort equal tail. Never allocates. Under GC an
// object's word-0 is (tid<<1)|1, so we match the reserved tid headers (else the
// raw class-id in the standalone path).
/// The per-TID field DESCRIPTOR walk, shared by the three runtime walkers.
/// For every slot a shape declares it loads both operands at that slot's own
/// width and signedness — which is what an INLINE layout needs and what the
/// word+ref-bitmask encoding can never express. `mode`: 0 compare, 1 equals,
/// 2 hash. Emits its own `return` on every path that decides.
let private emitDescWalk (f : Fn) (mode : int) (av : string) (bv : string) : unit =
    // THE TYPE'S OWN FIELD TABLE — read through the same descriptor everything
    // else reads. This used to be a separate per-tid table (TidDesc) built only
    // for pod shapes, which is how the walkers and the collector came to
    // disagree about what a type contains.
    //
    // Guarded on INLINE: a uniform object's fields are one TAGGED WORD each, so
    // its field types describe values and not slots — reading a float field at
    // its own width would read a pointer as a double. Those fall through to the
    // word walk below, exactly as they did when they simply had no descriptor.
    gg f "$tiidx"; lg f "$tid"; ic f 2; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"; ls f "$dp"
    lg f "$dp"; ic f 0; ins f "i32.ne"
    lg f "$dp"; memOff f "i32.load" (4 * TypeInfo.TIW_INLINE); ic f 0; ins f "i32.ne"; ins f "i32.and"
    ifE f
    lg f "$dp"; memOff f "i32.load" (4 * TypeInfo.TIW_NFIELDS); ls f "$dn"
    lg f "$dn"
    ifE f
    // the field run: [off0, ti0, off1, ti1, …], each ti a descriptor address
    lg f "$dp"; memOff f "i32.load" (4 * TypeInfo.TIW_FIELDS); ls f "$dd"
    ic f 0; ls f "$di"
    (if mode = 2 then (ic f 0; ls f "$h"))
    blockE f "$dend"; loopE f "$dgo"
    lg f "$di"; lg f "$dn"; ins f "i32.ge_s"; brIf f "$dend"
    lg f "$dd"; lg f "$di"; ic f 3; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"; ls f "$doff"
    // the slot's load kind comes from the FIELD'S OWN descriptor — the
    // structure is recursive, so no walker needs its own encoding of what a
    // type is. A field whose type could not be described reads as one word.
    lg f "$dd"; ic f 4; ins f "i32.add"; lg f "$di"; ic f 3; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"; ls f "$dix"
    ic f 0; ls f "$dk"
    lg f "$dix"
    ifE f
    lg f "$dix"; memOff f "i32.load" (4 * TypeInfo.TIW_LOADKIND); ls f "$dk"
    endB f
    // load one side's slot at the descriptor's width into the right local
    let loadSide (side : string) (dst : string) (k : int) =
        lg f side; lg f "$doff"; ins f "i32.add"
        (if k = 3 then mem f "f64.load"
         elif k = 6 then (mem f "f32.load"; ins f "f64.promote_f32")
         elif k = 4 || k = 5 then mem f "i64.load"
         elif k = 7 then mem f "i32.load16_s"
         elif k = 8 then mem f "i32.load16_u"
         elif k = 9 then mem f "i32.load8_s"
         elif k = 10 then mem f "i32.load8_u"
         else mem f "i32.load")
        ls f dst
    // one KIND's body, guarded by a test on $dk
    let arm (k : int) (body : unit -> unit) =
        lg f "$dk"; ic f k; ins f "i32.eq"
        ifE f
        body ()
        endB f
    // 0: a REFERENCE slot — recurse through the walker itself
    arm 0 (fun () ->
        if mode = 2 then
            (lg f av; lg f "$doff"; ins f "i32.add"; mem f "i32.load"; callf f "$hashv"; ls f "$r")
        else
            (lg f av; lg f "$doff"; ins f "i32.add"; mem f "i32.load"
             lg f bv; lg f "$doff"; ins f "i32.add"; mem f "i32.load"
             callf f (if mode = 1 then "$eqv" else "$cmpv"); ls f "$r"))
    // 3/6: a FLOAT slot (f32 promoted). Ordering is the TOTAL order — NaN
    // equal to itself, below every number — and raises $unord; equality is
    // IEEE; a zero hashes as 0 whatever its sign.
    let floatArm (k : int) =
        arm k (fun () ->
            loadSide av "$fa" k
            (if mode <> 2 then loadSide bv "$fb" k)
            if mode = 0 then
                (lg f "$fa"; lg f "$fb"; ins f "f64.gt"; lg f "$fa"; lg f "$fb"; ins f "f64.lt"; ins f "i32.sub"; ls f "$r"
                 lg f "$r"; ins f "i32.eqz"
                 lg f "$fa"; lg f "$fb"; ins f "f64.eq"; ins f "i32.eqz"
                 ins f "i32.and"
                 ifE f
                 ic f 1; gs f "$unord"
                 lg f "$fa"; lg f "$fa"; ins f "f64.ne"
                 ifE f
                 lg f "$fb"; lg f "$fb"; ins f "f64.ne"
                 ifE f; ic f 0; ls f "$r"; elseB f; ic f (0 - 1); ls f "$r"; endB f
                 elseB f
                 ic f 1; ls f "$r"
                 endB f
                 endB f)
            elif mode = 1 then (lg f "$fa"; lg f "$fb"; ins f "f64.eq"; ls f "$r")
            else
                (lg f "$fa"; ic f 0; ins f "f64.convert_i32_s"; ins f "f64.eq"
                 ifE f
                 ic f 0; ls f "$r"
                 elseB f
                 lg f "$fa"; ins f "i64.reinterpret_f64"; ls f "$la"
                 lg f "$la"; ins f "i32.wrap_i64"; lg f "$la"; lc f 32L; ins f "i64.shr_u"; ins f "i32.wrap_i64"; ins f "i32.xor"; ls f "$r"
                 endB f))
    floatArm 3
    floatArm 6
    // 4/5: a 64-bit INTEGER slot, signed or not
    let wideArm (k : int) =
        arm k (fun () ->
            loadSide av "$la" k
            (if mode <> 2 then loadSide bv "$lb" k)
            if mode = 0 then
                (lg f "$la"; lg f "$lb"; ins f (if k = 5 then "i64.gt_u" else "i64.gt_s")
                 lg f "$la"; lg f "$lb"; ins f (if k = 5 then "i64.lt_u" else "i64.lt_s")
                 ins f "i32.sub"; ls f "$r")
            elif mode = 1 then (lg f "$la"; lg f "$lb"; ins f "i64.eq"; ls f "$r")
            else
                (lg f "$la"; ins f "i32.wrap_i64"; lg f "$la"; lc f 32L; ins f "i64.shr_u"; ins f "i32.wrap_i64"; ins f "i32.xor"; ls f "$r"))
    wideArm 4
    wideArm 5
    // 1/2/7/8/9/10: a WORD-sized slot, at its own width and signedness
    let wordArm (k : int) =
        arm k (fun () ->
            loadSide av "$x" k
            (if mode <> 2 then loadSide bv "$y" k)
            if mode = 0 then
                (lg f "$x"; lg f "$y"; ins f (if k = 2 || k = 8 || k = 10 then "i32.gt_u" else "i32.gt_s")
                 lg f "$x"; lg f "$y"; ins f (if k = 2 || k = 8 || k = 10 then "i32.lt_u" else "i32.lt_s")
                 ins f "i32.sub"; ls f "$r")
            elif mode = 1 then (lg f "$x"; lg f "$y"; ins f "i32.eq"; ls f "$r")
            else (lg f "$x"; ls f "$r"))
    wordArm 1
    wordArm 2
    wordArm 7
    wordArm 8
    wordArm 9
    wordArm 10
    // combine: compare and equality decide early, a hash folds every slot
    (if mode = 0 then (lg f "$r"; ifE f; lg f "$r"; ins f "return"; endB f)
     elif mode = 1 then (lg f "$r"; ins f "i32.eqz"; ifE f; ic f 0; ins f "return"; endB f)
     else (lg f "$h"; ic f 31; ins f "i32.mul"; lg f "$r"; ins f "i32.add"; ls f "$h"))
    lg f "$di"; ic f 1; ins f "i32.add"; ls f "$di"
    br f "$dgo"
    endB f; endB f
    (if mode = 0 then (ic f 0; ins f "return")
     elif mode = 1 then (ic f 1; ins f "return")
     else (lg f "$h"; ins f "return"))
    endB f
    endB f

let private emitCmpv (m : Mod) : unit =
    let f = beginFn m [ "$a"; "$b" ]
    local f "$ca" "i32"; local f "$cb" "i32"; local f "$x" "i32"; local f "$y" "i32"
    local f "$n" "i32"; local f "$mm" "i32"; local f "$i" "i32"; local f "$r" "i32"
    local f "$w" "i32"; local f "$st" "i32"; local f "$tot" "i32"; local f "$tbl" "i32"; local f "$tid" "i32"; local f "$msz" "i32"
    local f "$fa" "f64"; local f "$fb" "f64"; local f "$la" "i64"; local f "$lb" "i64"
    local f "$dt" "i32"; local f "$dix" "i32"; local f "$dd" "i32"; local f "$dp" "i32"
    local f "$dn" "i32"; local f "$di" "i32"; local f "$doff" "i32"; local f "$dk" "i32"
    localsDone f
    let hv cid tid = if gc then (tid <<< 1) ||| 1 else cid
    let strH = hv CID_STRING gcStrTid
    let fltH = hv CID_FLOAT gcFloatTid
    let i64H = hv CID_INT64 gcInt64Tid
    let arrH = hv CID_ARRAY gcArrTid
    let both h = (lg f "$ca"; ic f h; ins f "i32.eq"; lg f "$cb"; ic f h; ins f "i32.eq"; ins f "i32.and")
    lg f "$a"; lg f "$b"; ins f "i32.eq"; ifE f; ic f 0; ins f "return"; endB f
    // both odd: compare the WORDS directly. For the tagged pairs a FK_TAGGED
    // walk recurses on, sign(2x+1 - (2y+1)) = sign(x - y), so the unshifted
    // compare orders identically; for RAW full-width ints (an unwitnessed
    // `compare` eta's operands) it is the CORRECT compare, where the old
    // shifted form mis-ordered odd-vs-even raw pairs (compare 3 2 gave -1
    // and List.sort of ints — including the emitter's own vArities sort —
    // came out wrong).
    lg f "$a"; ic f 1; ins f "i32.and"; lg f "$b"; ic f 1; ins f "i32.and"; ins f "i32.and"
    ifE f
    lg f "$a"; lg f "$b"; ins f "i32.gt_s"; lg f "$a"; lg f "$b"; ins f "i32.lt_s"; ins f "i32.sub"; ins f "return"
    endB f
    // ZERO is null — but only against a POINTER. Against a raw scalar (an odd
    // word) it is the integer 0, and `compare -7 0` must be -1: the old
    // null-orders-first shortcut answered 1 (`sign -7` came out positive).
    lg f "$a"; ins f "i32.eqz"
    ifE f
    lg f "$b"; ic f 1; ins f "i32.and"
    ifE f; lg f "$a"; lg f "$b"; ins f "i32.gt_s"; lg f "$a"; lg f "$b"; ins f "i32.lt_s"; ins f "i32.sub"; ins f "return"; endB f
    ic f -1; ins f "return"
    endB f
    lg f "$b"; ins f "i32.eqz"
    ifE f
    lg f "$a"; ic f 1; ins f "i32.and"
    ifE f; lg f "$a"; lg f "$b"; ins f "i32.gt_s"; lg f "$a"; lg f "$b"; ins f "i32.lt_s"; ins f "i32.sub"; ins f "return"; endB f
    ic f 1; ins f "return"
    endB f
    // one odd, one even: the even side is a POINTER only if it looks like a
    // managed object (in-memory, odd header, tid inside the shape table) —
    // then ints order before pointers, arbitrarily but consistently. An even
    // side that fails the test is a raw EVEN int: compare the words.
    memSizeIns f; ic f 16; ins f "i32.shl"; ls f "$msz"
    (if gc then (gg f "$roots"; ic f (4 * gcCmpTblSlot); ins f "i32.add"; mem f "i32.load"; ls f "$tbl"))
    let rawCmp () = (lg f "$a"; lg f "$b"; ins f "i32.gt_s"; lg f "$a"; lg f "$b"; ins f "i32.lt_s"; ins f "i32.sub"; ins f "return")
    // isPtr(reg): even && < msz && header odd && tid < table count
    let isPtr (r : string) =
        lg f r; lg f "$msz"; ins f "i32.lt_u"
        // ... and ABOVE the constant base: below it is fixed scratch, never an
        // object. Without this every small even int (a loop counter at 2) was
        // "a pointer" and ordered after any tagged int — `k >= n` in an
        // object-expression enumerator stopped at exactly 2, whatever n was.
        lg f r; ic f CONST_BASE; ins f "i32.ge_u"; ins f "i32.and"
        (if gc then (
            lg f r; mem f "i32.load"; ls f "$x"
            lg f "$x"; ic f 1; ins f "i32.and"; ins f "i32.and"
            lg f "$x"; ic f 1; ins f "i32.shr_u"; lg f "$tbl"; ic f 4; ins f "i32.add"; mem f "i32.load"; ins f "i32.lt_u"; ins f "i32.and"))
    lg f "$a"; ic f 1; ins f "i32.and"
    ifE f
    isPtr "$b"
    ifE f; ic f -1; ins f "return"; endB f
    rawCmp ()
    endB f
    lg f "$b"; ic f 1; ins f "i32.and"
    ifE f
    isPtr "$a"
    ifE f; ic f 1; ins f "return"; endB f
    rawCmp ()
    endB f
    // both even and non-zero here. A generic comparison is UNWITNESSED, so a RAW
    // scalar payload word (a large `int` tuple field — the compiler's synthetic
    // 5e8-range offsets) is indistinguishable from a pointer by value alone.
    // Reading its "header" below would load at that value's address and fault out
    // of bounds. Guard the header load: if EITHER side is beyond linear memory it
    // cannot be a heap object, so order the two directly as signed words. A small
    // raw int (< memory) still rides the tid-table guard below, unchanged.
    memSizeIns f; ic f 16; ins f "i32.shl"; ls f "$msz"
    lg f "$a"; lg f "$msz"; ins f "i32.ge_u"; lg f "$b"; lg f "$msz"; ins f "i32.ge_u"; ins f "i32.or"
    // ... or below the constant base: two small even ints are INTS
    lg f "$a"; ic f CONST_BASE; ins f "i32.lt_u"; ins f "i32.or"
    lg f "$b"; ic f CONST_BASE; ins f "i32.lt_u"; ins f "i32.or"
    ifE f; lg f "$a"; lg f "$b"; ins f "i32.gt_s"; lg f "$a"; lg f "$b"; ins f "i32.lt_s"; ins f "i32.sub"; ins f "return"; endB f
    lg f "$a"; mem f "i32.load"; ls f "$ca"
    lg f "$b"; mem f "i32.load"; ls f "$cb"
    // IDENTITY DISPATCH: a class that declares its own CompareTo/Equals
    // orders/compares by THAT, not by the structural word fold — a Map or
    // HashMap over a tree whose SHAPE differs for equal contents would
    // otherwise call equal maps unequal. Slots 2 and 0 of the class' vtable
    // row; 0 means "not declared".
    let cidOfHdr (hdrLocal : string) =
        if gc then (lg f hdrLocal; emitCidOfHdr f)
        else lg f hdrLocal
    let vtRowAddr (slot : int) = emitVtSlot f "$ca" slot
    if vtNSlots > 0 then
        // both sides the same class, that class has a REAL id (an unmapped
        // tid reads cid 0, whose row belongs to another type — dispatching
        // through it compared two equal `Some 0`s by reference), and it
        // declares one of the trio
        lg f "$ca"; lg f "$cb"; ins f "i32.eq"
        cidOfHdr "$ca"; ic f CID_FIRST_USER; ins f "i32.ge_s"; ins f "i32.and"
        ifE f
        vtRowAddr 2; ls f "$x"
        lg f "$x"; ifE f
        lg f "$a"; lg f "$b"; lg f "$x"; callIndirect f "$lfn2"; ins f "return"
        endB f
        vtRowAddr 0; ls f "$x"
        lg f "$x"; ifE f
        // Equals answers a bool: equal -> 0, else an arbitrary but stable
        // order (by address), so sorting a set of them still terminates
        lg f "$a"; lg f "$b"; lg f "$x"; callIndirect f "$lfn2"
        ifE f; ic f 0; ins f "return"; endB f
        lg f "$a"; lg f "$b"; ins f "i32.gt_u"; lg f "$a"; lg f "$b"; ins f "i32.lt_u"; ins f "i32.sub"; ins f "return"
        endB f
        endB f
    both strH
    ifE f; lg f "$a"; lg f "$b"; callf f "$str_cmp"; ins f "return"; endB f
    both fltH
    ifE f
    lg f "$a"; ic f HDR; ins f "i32.add"; mem f "f64.load"; ls f "$fa"
    lg f "$b"; ic f HDR; ins f "i32.add"; mem f "f64.load"; ls f "$fb"
    // the same TOTAL order structCmpW uses: `gt - lt` answers 0 for an
    // unordered pair, so NaN would compare equal to every number — and
    // `List.sort` passes `compare` as a VALUE, which lands here rather than
    // in the float-shaped compare.
    lg f "$fa"; lg f "$fb"; ins f "f64.gt"; lg f "$fa"; lg f "$fb"; ins f "f64.lt"; ins f "i32.sub"; ls f "$x"
    lg f "$x"; ins f "i32.eqz"
    lg f "$fa"; lg f "$fb"; ins f "f64.eq"; ins f "i32.eqz"
    ins f "i32.and"
    ifE f
    // unordered: answer the total order, but raise $unord so an ORDERING
    // operator over the structure that contains this float answers false
    // (F#'s operators are a PER, `compare` is total)
    ic f 1; gs f "$unord"
    lg f "$fa"; lg f "$fa"; ins f "f64.ne"
    ifE f
    lg f "$fb"; lg f "$fb"; ins f "f64.ne"
    ifE f; ic f 0; ls f "$x"; elseB f; ic f -1; ls f "$x"; endB f
    elseB f
    ic f 1; ls f "$x"
    endB f
    endB f
    lg f "$x"; ins f "return"
    endB f
    both i64H
    ifE f
    lg f "$a"; ic f HDR; ins f "i32.add"; mem f "i64.load"; ls f "$la"
    lg f "$b"; ic f HDR; ins f "i32.add"; mem f "i64.load"; ls f "$lb"
    lg f "$la"; lg f "$lb"; ins f "i64.gt_s"; lg f "$la"; lg f "$lb"; ins f "i64.lt_s"; ins f "i32.sub"; ins f "return"
    endB f
    both arrH
    ifE f
    // arrays compare by IDENTITY (DIVERGENCES.md): same pointer returned 0
    // at entry, different arrays order by ADDRESS — never element-wise
    lg f "$a"; lg f "$b"; ins f "i32.gt_u"; lg f "$a"; lg f "$b"; ins f "i32.lt_u"; ins f "i32.sub"; ins f "return"
    endB f
    // remaining compound shapes: under GC walk the payload words structurally via
    // the tid->info table (tuples/records/lists/cons/closures, uniform); raw
    // metadata words (a union tag) compare as ints, ref/payload words recurse.
    // Different tids order by header. Standalone has no table -> equal (0).
    if gc then
        gg f "$roots"; ic f (4 * gcCmpTblSlot); ins f "i32.add"; mem f "i32.load"; ls f "$tbl"
        // is $a a managed heap object? its header word must be an odd (tid<<1)|1
        // with a tid inside the shape table. Otherwise $a is a RAW scalar — an
        // even int under the raw-int model, whose value-as-address read a
        // non-header — and $a/$b are compared DIRECTLY as signed words. Without
        // this, $cmpv indexed `$tbl + 8 + 4*tid` with a raw int as the tid (OOB),
        // and even the header comparison below was against garbage. (The value's
        // own witness would say raw vs ref, but comparison sites are unwitnessed;
        // the runtime shape table is the available discriminator.)
        lg f "$ca"; ic f 1; ins f "i32.and"
        lg f "$ca"; ic f 1; ins f "i32.shr_u"; lg f "$tbl"; ic f 4; ins f "i32.add"; mem f "i32.load"; ins f "i32.lt_u"
        ins f "i32.and"; ins f "i32.eqz"
        ifE f; lg f "$a"; lg f "$b"; ins f "i32.gt_s"; lg f "$a"; lg f "$b"; ins f "i32.lt_s"; ins f "i32.sub"; ins f "return"; endB f
        // DIFFERENT headers are not necessarily different TYPES: one shape can
        // intern under several tids (a witness-selected raw payload and the
        // tagged fallback both build `Some 0`), and ordering by header then
        // called two equal values unequal — `tryFind k m = Some v` was false
        // for a map built inside the prelude. Order by CLASS-ID, and only when
        // the ids genuinely differ; equal ids fall through to the word walk,
        // which reads $a's layout (same shape, so it describes both).
        lg f "$ca"; lg f "$cb"; ins f "i32.ne"
        ifE f
        cidOfHdr "$ca"; ls f "$x"
        cidOfHdr "$cb"; ls f "$y"
        // canonicalize a stamped subclass' cid to its base for structural
        // comparison (0 in the table = no override)
        (if gc then
            let tbl () = (gg f "$roots"; ic f (4 * gcCidEqSlot); ins f "i32.add"; mem f "i32.load")
            lg f "$x"
            tbl (); ic f 8; ins f "i32.add"; lg f "$x"; ic f 2; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"
            tbl (); ic f 8; ins f "i32.add"; lg f "$x"; ic f 2; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"; ins f "i32.eqz"
            ins f "select"; ls f "$x")
        // canonicalize a stamped subclass' cid to its base for structural
        // comparison (0 in the table = no override)
        (if gc then
            let tbl () = (gg f "$roots"; ic f (4 * gcCidEqSlot); ins f "i32.add"; mem f "i32.load")
            lg f "$y"
            tbl (); ic f 8; ins f "i32.add"; lg f "$y"; ic f 2; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"
            tbl (); ic f 8; ins f "i32.add"; lg f "$y"; ic f 2; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"; ins f "i32.eqz"
            ins f "select"; ls f "$y")
        lg f "$x"; lg f "$y"; ins f "i32.ne"
        ifE f
        lg f "$x"; lg f "$y"; ins f "i32.gt_s"; lg f "$x"; lg f "$y"; ins f "i32.lt_s"; ins f "i32.sub"; ins f "return"
        endB f
        endB f
        lg f "$ca"; ic f 1; ins f "i32.and"; ins f "i32.eqz"; ifE f; ic f 0; ins f "return"; endB f
        lg f "$ca"; ic f 1; ins f "i32.shr_u"; ls f "$tid"
        lg f "$tbl"; ic f 8; ins f "i32.add"; lg f "$tid"; ic f 2; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"; ls f "$r"
        // PACKED SCALAR ARRAY sentinel (nwords = 0x3FF): arrays compare by
        // IDENTITY (DIVERGENCES.md) — same pointer already returned 0 above,
        // so different arrays order by ADDRESS. The sentinel exists so the
        // compound word walk below never reads packed f64 payload halves as
        // refs (that faulted at the double's bit pattern).
        lg f "$r"; ic f 0x3FF; ins f "i32.and"; ic f 0x3FF; ins f "i32.eq"
        ifE f
        lg f "$a"; lg f "$b"; ins f "i32.gt_u"; lg f "$a"; lg f "$b"; ins f "i32.lt_u"; ins f "i32.sub"; ins f "return"
        endB f
        // an INLINE layout describes itself field by field
        emitDescWalk f 0 "$a" "$b"
        // tid -> info: low 10 bits = nword count, the high bits a REF BITMASK (bit
        // w set = word w is a pointer). ONE walk over words [1, nwords): a ref word
        // recurses through $cmpv; a raw word (a union tag, or a tuple/record's
        // inline int) orders as a signed int. The bitmask replaces a
        // raw-prefix/ref-suffix split, which could not describe a ref field BEFORE
        // a raw one (a `(string, int)` dict key) — that made $cmpv deref the int as
        // a pointer, so every generic Dict keyed by such a tuple mis-compared.
        lg f "$r"; ic f 0x3FF; ins f "i32.and"; ls f "$tot"
        lg f "$r"; ic f 10; ins f "i32.shr_u"; ls f "$st"
        ic f 1; ls f "$w"
        blockE f "$td"; loopE f "$tgo"
        lg f "$w"; lg f "$tot"; ins f "i32.ge_s"; brIf f "$td"
        lg f "$st"; lg f "$w"; ins f "i32.shr_u"; ic f 1; ins f "i32.and"
        ifE f
        lg f "$a"; lg f "$w"; ic f 2; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"
        lg f "$b"; lg f "$w"; ic f 2; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"
        callf f "$cmpv"; ls f "$r"
        elseB f
        lg f "$a"; lg f "$w"; ic f 2; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"; ls f "$x"
        lg f "$b"; lg f "$w"; ic f 2; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"; ls f "$y"
        lg f "$x"; lg f "$y"; ins f "i32.gt_s"; lg f "$x"; lg f "$y"; ins f "i32.lt_s"; ins f "i32.sub"; ls f "$r"
        endB f
        lg f "$r"; ifE f; lg f "$r"; ins f "return"; endB f
        lg f "$w"; ic f 1; ins f "i32.add"; ls f "$w"
        br f "$tgo"; endB f; endB f
    ic f 0
    endFn f

// $eqv(a, b): STRUCTURAL EQUALITY, which is not `$cmpv … = 0`. F# keeps the
// two relations apart and floats are where they part: comparison is a total
// order (NaN equal to itself, below everything) so that values sort, while
// equality is IEEE, so `nan = nan` is false and `[nan] = [nan]` with it. The C
// backend has had `fpp_eqv` beside `fpp_cmpv` all along; this is its wasm
// counterpart, and the shapes it answers for match it: strings by content,
// floats by IEEE, arrays and classes by identity (DIVERGENCES.md), records,
// unions, tuples and lists field by field.
let private emitEqv (m : Mod) : unit =
    let f = beginFn m [ "$a"; "$b" ]
    local f "$ca" "i32"; local f "$cb" "i32"; local f "$x" "i32"
    local f "$w" "i32"; local f "$tot" "i32"; local f "$st" "i32"; local f "$r" "i32"
    local f "$tbl" "i32"; local f "$tid" "i32"; local f "$msz" "i32"
    local f "$fa" "f64"; local f "$fb" "f64"; local f "$y" "i32"; local f "$la" "i64"; local f "$lb" "i64"
    local f "$dt" "i32"; local f "$dix" "i32"; local f "$dd" "i32"; local f "$dp" "i32"
    local f "$dn" "i32"; local f "$di" "i32"; local f "$doff" "i32"; local f "$dk" "i32"
    localsDone f
    let hv cid tid = if gc then (tid <<< 1) ||| 1 else cid
    let strH = hv CID_STRING gcStrTid
    let fltH = hv CID_FLOAT gcFloatTid
    let i64H = hv CID_INT64 gcInt64Tid
    let both h = (lg f "$ca"; ic f h; ins f "i32.eq"; lg f "$cb"; ic f h; ins f "i32.eq"; ins f "i32.and")
    memSizeIns f; ic f 16; ins f "i32.shl"; ls f "$msz"
    (if gc then (gg f "$roots"; ic f (4 * gcCmpTblSlot); ins f "i32.add"; mem f "i32.load"; ls f "$tbl"))
    let isPtr (r : string) =
        lg f r; lg f "$msz"; ins f "i32.lt_u"
        lg f r; ic f CONST_BASE; ins f "i32.ge_u"; ins f "i32.and"
        (if gc then (
            lg f r; mem f "i32.load"; ls f "$x"
            lg f "$x"; ic f 1; ins f "i32.and"; ins f "i32.and"
            lg f "$x"; ic f 1; ins f "i32.shr_u"; lg f "$tbl"; ic f 4; ins f "i32.add"; mem f "i32.load"; ins f "i32.lt_u"; ins f "i32.and"))
    // ADDRESSABLE means: even, non-zero, inside linear memory and above the
    // constant base. Only then may a header be loaded — a raw scalar like -1
    // would otherwise be dereferenced at 0xffffffff.
    let addressable (r : string) =
        lg f r; ic f 1; ins f "i32.and"; ins f "i32.eqz"
        lg f r; ic f CONST_BASE; ins f "i32.ge_u"; ins f "i32.and"
        lg f r; lg f "$msz"; ins f "i32.lt_u"; ins f "i32.and"
    // the SAME WORD is equal to itself — except a float box, whose NaN is not
    // equal to itself
    lg f "$a"; lg f "$b"; ins f "i32.eq"
    ifE f
    addressable "$a"
    ifE f
    lg f "$a"; mem f "i32.load"; ic f fltH; ins f "i32.ne"
    ifE f; ic f 1; ins f "return"; endB f
    elseB f
    ic f 1; ins f "return"
    endB f
    endB f
    // distinct words: a tagged scalar, a null, or anything not addressable is
    // equal only to itself, and it was not itself
    addressable "$a"; ins f "i32.eqz"
    ifE f; ic f 0; ins f "return"; endB f
    addressable "$b"; ins f "i32.eqz"
    ifE f; ic f 0; ins f "return"; endB f
    // ... and its header must name a shape the table knows
    isPtr "$a"; ins f "i32.eqz"
    ifE f; ic f 0; ins f "return"; endB f
    isPtr "$b"; ins f "i32.eqz"
    ifE f; ic f 0; ins f "return"; endB f
    lg f "$a"; mem f "i32.load"; ls f "$ca"
    lg f "$b"; mem f "i32.load"; ls f "$cb"
    let cidOfHdr (hdrLocal : string) =
        if gc then (lg f hdrLocal; emitCidOfHdr f)
        else lg f hdrLocal
    let vtRowAddr (slot : int) = emitVtSlot f "$ca" slot
    // a class (or any type declaring Equals) answers for itself — slot 0 of
    // its vtable row, which every class row carries ($clseq by default, i.e.
    // reference equality)
    if vtNSlots > 0 then
        lg f "$ca"; lg f "$cb"; ins f "i32.eq"
        cidOfHdr "$ca"; ic f CID_FIRST_USER; ins f "i32.ge_s"; ins f "i32.and"
        ifE f
        vtRowAddr 0; ls f "$x"
        lg f "$x"; ifE f
        lg f "$a"; lg f "$b"; lg f "$x"; callIndirect f "$lfn2"
        ins f "return"
        endB f
        endB f
    both strH
    ifE f; lg f "$a"; lg f "$b"; callf f "$str_cmp"; ins f "i32.eqz"; ins f "return"; endB f
    both fltH
    ifE f
    lg f "$a"; ic f HDR; ins f "i32.add"; mem f "f64.load"; ls f "$fa"
    lg f "$b"; ic f HDR; ins f "i32.add"; mem f "f64.load"; ls f "$fb"
    // IEEE: this is the one place equality and comparison disagree
    lg f "$fa"; lg f "$fb"; ins f "f64.eq"; ins f "return"
    endB f
    both i64H
    ifE f
    lg f "$a"; ic f HDR; ins f "i32.add"; mem f "i64.load"
    lg f "$b"; ic f HDR; ins f "i32.add"; mem f "i64.load"
    ins f "i64.eq"; ins f "return"
    endB f
    if gc then
        // different CLASS-IDs are different values (one shape can intern under
        // several tids, so compare ids and not headers — see $cmpv)
        lg f "$ca"; lg f "$cb"; ins f "i32.ne"
        ifE f
        cidOfHdr "$ca"; ls f "$x"
        cidOfHdr "$cb"; ls f "$r"
        // canonicalize a stamped subclass' cid to its base for structural
        // comparison (0 in the table = no override)
        (if gc then
            let tbl () = (gg f "$roots"; ic f (4 * gcCidEqSlot); ins f "i32.add"; mem f "i32.load")
            lg f "$x"
            tbl (); ic f 8; ins f "i32.add"; lg f "$x"; ic f 2; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"
            tbl (); ic f 8; ins f "i32.add"; lg f "$x"; ic f 2; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"; ins f "i32.eqz"
            ins f "select"; ls f "$x")
        // canonicalize a stamped subclass' cid to its base for structural
        // comparison (0 in the table = no override)
        (if gc then
            let tbl () = (gg f "$roots"; ic f (4 * gcCidEqSlot); ins f "i32.add"; mem f "i32.load")
            lg f "$r"
            tbl (); ic f 8; ins f "i32.add"; lg f "$r"; ic f 2; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"
            tbl (); ic f 8; ins f "i32.add"; lg f "$r"; ic f 2; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"; ins f "i32.eqz"
            ins f "select"; ls f "$r")
        lg f "$x"; lg f "$r"; ins f "i32.ne"
        ifE f; ic f 0; ins f "return"; endB f
        endB f
        lg f "$ca"; ic f 1; ins f "i32.and"; ins f "i32.eqz"; ifE f; ic f 0; ins f "return"; endB f
        lg f "$ca"; ic f 1; ins f "i32.shr_u"; ls f "$tid"
        lg f "$tbl"; ic f 8; ins f "i32.add"; lg f "$tid"; ic f 2; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"; ls f "$r"
        // packed scalar array: arrays are equal only when IDENTICAL
        // (DIVERGENCES.md), and identity was answered at the top
        lg f "$r"; ic f 0x3FF; ins f "i32.and"; ic f 0x3FF; ins f "i32.eq"
        ifE f; ic f 0; ins f "return"; endB f
        emitDescWalk f 1 "$a" "$b"
        lg f "$r"; ic f 0x3FF; ins f "i32.and"; ls f "$tot"
        lg f "$r"; ic f 10; ins f "i32.shr_u"; ls f "$st"
        ic f 1; ls f "$w"
        blockE f "$ed"; loopE f "$ego"
        lg f "$w"; lg f "$tot"; ins f "i32.ge_s"; brIf f "$ed"
        lg f "$st"; lg f "$w"; ins f "i32.shr_u"; ic f 1; ins f "i32.and"
        ifE f
        lg f "$a"; lg f "$w"; ic f 2; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"
        lg f "$b"; lg f "$w"; ic f 2; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"
        callf f "$eqv"; ls f "$r"
        elseB f
        lg f "$a"; lg f "$w"; ic f 2; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"
        lg f "$b"; lg f "$w"; ic f 2; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"
        ins f "i32.eq"; ls f "$r"
        endB f
        lg f "$r"; ins f "i32.eqz"; ifE f; ic f 0; ins f "return"; endB f
        lg f "$w"; ic f 1; ins f "i32.add"; ls f "$w"
        br f "$ego"; endB f; endB f
    ic f 1
    endFn f

// $hashv(v): a structural hash. The dicts are insertion-ordered, so hash
// values never reach any output — only CONSISTENCY matters: equal values must
// hash equal, and $hashv must agree with the witnessed raw fast path (a raw
// element IS its own hash). Standalone: a tagged int hashes to its value; a
// string to the SAMPLED FNV (up to four units from each end); an array to its
// length; the wide boxes to their bit pattern folded to 32; other objects to
// the class-id. GC: headers are (tid<<1)|1, so the old CID dispatch never
// matched — every string hashed to the constant string-tid header and every
// same-shape tuple to ITS OWN header (equal keys, different tids from the
// interning path taken) — a `(string, int)`-keyed Dict missed on lookup,
// which is exactly how the self-hosted compiler stubbed 105 prelude members
// ("unbound variable"/"capture not in scope": VarId-tuple dict misses). GC
// path mirrors $cmpv: raw scalars (odd, beyond-memory, or not-a-managed-tid)
// hash to themselves; known tids dispatch; everything else walks the payload
// words [1,nwords) via the tid table's ref bitmask — h = h*31 + (ref word ?
// $hashv(w) : w) — matching the wasm-GC fold shape (tuple h0*31+h1, union
// tag*31+payload).
let private emitHashv (m : Mod) : unit =
    let f = beginFn m [ "$v" ]
    local f "$h" "i32"; local f "$n" "i32"; local f "$i" "i32"; local f "$cid" "i32"; local f "$b" "i64"
    local f "$tbl" "i32"; local f "$tid" "i32"; local f "$r" "i32"; local f "$tot" "i32"; local f "$st" "i32"; local f "$w" "i32"; local f "$msz" "i32"
    local f "$x" "i32"; local f "$y" "i32"; local f "$fa" "f64"; local f "$fb" "f64"; local f "$la" "i64"; local f "$lb" "i64"
    local f "$dt" "i32"; local f "$dix" "i32"; local f "$dd" "i32"; local f "$dp" "i32"
    local f "$dn" "i32"; local f "$di" "i32"; local f "$doff" "i32"; local f "$dk" "i32"
    localsDone f
    let hv cid tid = if gc then (tid <<< 1) ||| 1 else cid
    if gc then
        // a raw int (odd, or beyond linear memory, or not a managed header
        // below) is its own hash — agree with the witnessed raw fast path
        lg f "$v"; ic f 1; ins f "i32.and"; ifE f; lg f "$v"; ins f "return"; endB f
        lg f "$v"; ins f "i32.eqz"; ifE f; ic f 0; ins f "return"; endB f
        memSizeIns f; ic f 16; ins f "i32.shl"; ls f "$msz"
        lg f "$v"; lg f "$msz"; ins f "i32.ge_u"; ifE f; lg f "$v"; ins f "return"; endB f
    else
        lg f "$v"; ic f 1; ins f "i32.and"
        ifE f; lg f "$v"; ic f 1; ins f "i32.shr_s"; ins f "return"; endB f
    // STANDALONE: an even word is a raw int unless it addresses a real
    // object. Below the constant base is fixed scratch and beyond memory is
    // nothing, so both are the value itself — reading a "header" there faulted
    // (a large int hashed out of bounds).
    if not gc then
        memSizeIns f; ic f 16; ins f "i32.shl"; ls f "$msz"
        lg f "$v"; ins f "i32.eqz"
        lg f "$v"; ic f CONST_BASE; ins f "i32.lt_u"; ins f "i32.or"
        lg f "$v"; lg f "$msz"; ins f "i32.ge_u"; ins f "i32.or"
        ifE f; lg f "$v"; ins f "return"; endB f
    lg f "$v"; mem f "i32.load"; ls f "$cid"
    // IDENTITY DISPATCH: a class that declares GetHashCode hashes by THAT —
    // equal-by-Equals values must hash equal, and the structural fold over a
    // tree's words does not (its shape varies with insertion order)
    if vtNSlots > 0 then
        let cidOfCur () =
            if gc then (lg f "$cid"; emitCidOfHdr f)
            else lg f "$cid"
        emitVtSlot f "$cid" 1; ls f "$r"
        // a row is written only for a real class/record/union id, so a
        // nonzero row IS the guard — requiring cid >= CID_FIRST_USER here
        // ALSO rejected a class whose tid the t2c map does not carry, and the
        // structural walk then recursed forever on a recursive class graph
        lg f "$r"; ifE f
        // GetHashCode takes (self) but rides the 2-param indirect signature
        // the identity trio shares — the extra word is ignored
        lg f "$v"; ic f 0; lg f "$r"; callIndirect f "$lfn2"; ins f "return"
        endB f
    lg f "$cid"; ic f (hv CID_STRING gcStrTid); ins f "i32.eq"
    ifE f
    lg f "$v"; ic f 4; ins f "i32.add"; mem f "i32.load"; ls f "$n"
    lg f "$n"; ic f -2128831035; ins f "i32.xor"; ls f "$h"
    ic f 0; ls f "$i"
    blockE f "$hd"; loopE f "$hgo"
    lg f "$i"; ic f 4; ins f "i32.ge_u"; brIf f "$hd"
    lg f "$i"; lg f "$n"; ins f "i32.ge_u"; brIf f "$hd"
    lg f "$h"
    lg f "$v"; ic f 8; ins f "i32.add"; lg f "$i"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"; ins f "i32.xor"; ic f 16777619; ins f "i32.mul"
    lg f "$v"; ic f 8; ins f "i32.add"; lg f "$n"; ic f 1; ins f "i32.sub"; lg f "$i"; ins f "i32.sub"; ic f 1; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load16_u"; ins f "i32.xor"; ic f 16777619; ins f "i32.mul"
    ls f "$h"
    lg f "$i"; ic f 1; ins f "i32.add"; ls f "$i"
    br f "$hgo"; endB f; endB f
    lg f "$h"; ins f "return"
    endB f
    lg f "$cid"; ic f (hv CID_ARRAY gcArrTid); ins f "i32.eq"
    ifE f; lg f "$v"; ic f HDR; ins f "i32.add"; mem f "i32.load"; ins f "return"; endB f
    lg f "$cid"; ic f (hv CID_FLOAT gcFloatTid); ins f "i32.eq"
    ifE f
    lg f "$v"; ic f HDR; ins f "i32.add"; mem f "f64.load"; ins f "i64.reinterpret_f64"; ls f "$b"
    lg f "$b"; ins f "i32.wrap_i64"; lg f "$b"; lc f 32L; ins f "i64.shr_u"; ins f "i32.wrap_i64"; ins f "i32.xor"; ins f "return"
    endB f
    lg f "$cid"; ic f (hv CID_INT64 gcInt64Tid); ins f "i32.eq"
    ifE f
    lg f "$v"; ic f HDR; ins f "i32.add"; mem f "i64.load"; ls f "$b"
    lg f "$b"; ins f "i32.wrap_i64"; lg f "$b"; lc f 32L; ins f "i64.shr_u"; ins f "i32.wrap_i64"; ins f "i32.xor"; ins f "return"
    endB f
    if gc then
        // walk the payload words via the tid table (see $cmpv): a header whose
        // tid is outside the table means a raw even int -> identity hash
        gg f "$roots"; ic f (4 * gcCmpTblSlot); ins f "i32.add"; mem f "i32.load"; ls f "$tbl"
        lg f "$cid"; ic f 1; ins f "i32.and"
        lg f "$cid"; ic f 1; ins f "i32.shr_u"; lg f "$tbl"; ic f 4; ins f "i32.add"; mem f "i32.load"; ins f "i32.lt_u"
        ins f "i32.and"; ins f "i32.eqz"
        ifE f; lg f "$v"; ins f "return"; endB f
        lg f "$cid"; ic f 1; ins f "i32.shr_u"; ls f "$tid"
        lg f "$tbl"; ic f 8; ins f "i32.add"; lg f "$tid"; ic f 2; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"; ls f "$r"
        // PACKED SCALAR ARRAY sentinel: an array's hash is its LENGTH
        // (DIVERGENCES.md) — the walk below would hash the contents (a
        // mutated array then changed its hash) or read f64 payload halves
        lg f "$r"; ic f 0x3FF; ins f "i32.and"; ic f 0x3FF; ins f "i32.eq"
        ifE f; lg f "$v"; ic f 4; ins f "i32.add"; mem f "i32.load"; ins f "return"; endB f
        emitDescWalk f 2 "$v" "$v"
        lg f "$r"; ic f 0x3FF; ins f "i32.and"; ls f "$tot"
        lg f "$r"; ic f 10; ins f "i32.shr_u"; ls f "$st"
        ic f 0; ls f "$h"
        ic f 1; ls f "$w"
        blockE f "$td"; loopE f "$tgo"
        lg f "$w"; lg f "$tot"; ins f "i32.ge_s"; brIf f "$td"
        lg f "$st"; lg f "$w"; ins f "i32.shr_u"; ic f 1; ins f "i32.and"
        ifE f
        lg f "$v"; lg f "$w"; ic f 2; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"; callf f "$hashv"; ls f "$r"
        elseB f
        lg f "$v"; lg f "$w"; ic f 2; ins f "i32.shl"; ins f "i32.add"; mem f "i32.load"; ls f "$r"
        endB f
        lg f "$h"; ic f 31; ins f "i32.mul"; lg f "$r"; ins f "i32.add"; ls f "$h"
        lg f "$w"; ic f 1; ins f "i32.add"; ls f "$w"
        br f "$tgo"; endB f; endB f
        lg f "$h"; ins f "return"
    lg f "$cid"
    endFn f

// operators arrive with a type-kind suffix (`+i`, `<>i`, `=l`); slice 1 is
// int-only, so strip a trailing kind letter to recover the base operator
let private baseOp (op : string) : string =
    if strLen op >= 2 then
        let last = charAt op (strLen op - 1)
        if (last = 'i' || last = 'l' || last = 'f' || last = 's' || last = 'h'
            || last = 'w' || last = 'v' || last = 'p')
           && List.contains (substr op 0 (strLen op - 1)) [ "+"; "-"; "*"; "/"; "%"; "<"; ">"; "<="; ">="; "="; "<>" ]
        then substr op 0 (strLen op - 1)
        else op
    else op

// which let-bound mutables need a heap cell: those that are ASSIGNED and also
// referenced INSIDE a lambda (captured). A top-level function's outermost
// lambda IS the function, not a capture boundary, so its params are skipped.
/// `(builtin)`-path names that lower as INTRINSICS and therefore hold no
/// value a closure could capture (see the capture scanner below).
let private builtinIntrinsic (n : string) : bool =
    n.StartsWith "compare"
    || n = "gcOnCleanup" || n = "gcCollect" || n = "gcHeapRefs"
    || n = "gcAllocatedBytes" || n = "envGetLen" || n = "envGetByte"
    || n = "gcWeakSupported" || n = "gcWeakNew" || n = "gcWeakGet"
    || n = "gcEphNew" || n = "gcEphKey" || n = "gcEphValue"

let private cellScan (decls : Decl list) : Dict<string, bool> =
    let letBound = dictNew<string, bool> ()
    let assigned = dictNew<string, bool> ()
    let inLambda = dictNew<string, bool> ()
    // A var only needs a cell when it is CAPTURED by a lambda nested inside its
    // OWN binding scope. `depth` is lambda-nesting from the top; comparing a
    // use's depth to the binder's catches capture. A GLOBAL depth test was
    // wrong: a var bound AND used at the same depth inside a nested function
    // (every `let rec … and` member is one) read as captured, so an ordinary
    // loop counter became a heap cell and its `<-` never reached the condition.
    let bindDepth = dictNew<string, int> ()
    let deeper (v : VarId) (depth : int) : bool =
        match dictTryFind bindDepth (key v) with Some d -> depth > d | None -> depth > 0
    let rec go (depth : int) (e : Expr) : unit =
        let g = go depth
        match e with
        | EVar (v, _) | EVarI (v, _, _) -> if deeper v depth then dictSet inLambda (key v) true
        | ELam (ps, b) ->
            for pv, _ in ps do dictSet bindDepth (key pv) (depth + 1)
            go (depth + 1) b
        | EAssign (v, x) ->
            dictSet assigned (key v) true
            (if deeper v depth then dictSet inLambda (key v) true)
            g x
        | ELet (_, v, _, EApp (EUnknown "$forcecell", [ r ]), b) ->
            dictSet letBound (key v) true; dictSet bindDepth (key v) depth; dictSet assigned (key v) true; dictSet inLambda (key v) true; g r; g b
        | ELet (_, v, _, r, b) -> dictSet letBound (key v) true; dictSet bindDepth (key v) depth; g r; g b
        | EApp (fn, args) -> g fn; List.iter g args
        | EIf (a, b, c) -> g a; g b; g c
        | EMatch (s, cs) | ETry (s, cs) ->
            g s
            for _, gd, b in cs do (match gd with Some gd -> g gd | None -> ()); g b
        | ETuple xs | EListLit xs | ESeq xs | EPrim (_, xs) | ECtor (_, _, xs) | EArray (_, xs) -> List.iter g xs
        | ERecord (_, fs) -> for _, v in fs do g v
        | ERecordExt (_, b, fs) -> g b; (for _, v in fs do g v)
        | EField (r, _, _) -> g r
        | EFieldSet (r, _, _, v) -> g r; g v
        | EWhile (c, b) -> g c; g b
        | EIndex (_, a, i) -> g a; g i
        | EIndexSet (_, a, i, v) -> g a; g i; g v
        | EArrayLen (_, a) | EArrayPin (_, a) | EArrayUnpin (_, a) | EArrayBytes (_, a) | ECast (_, a, _) | ETypeTest (_, a) -> g a
        | EArrayCreate (_, n, v) -> g n; g v
        | EIfaceCall (_, _, recv, args) -> g recv; List.iter g args
        | _ -> ()
    let skipParams (e : Expr) : Expr = match e with ELam (_, b) -> b | _ -> e
    for d in decls do match d with DLet (_, _, _, e) -> go 0 (skipParams e) | _ -> ()
    let cells = dictNew<string, bool> ()
    for k, _ in dictPairs assigned do
        if (dictTryFind letBound k).IsSome && (dictTryFind inLambda k).IsSome then dictSet cells k true
    cells

// the ref-kind of each cell var's held value, from the INIT value it is bound to
// (the same kind lowLetBind gives the cell at creation). A whole-program pass, so
// a `$cellget` reads the right kind even when the cell is created in a function
// emitted AFTER the one that reads it (a class-level `let mutable` read across
// members). Without this a mutable int read into a record field defaulted to the
// tagged form and its even value was chased as a pointer.
let private cellKindScan (decls : Decl list) (cells : Dict<string, bool>) : Dict<string, RefKind> =
    let out = dictNew<string, RefKind> ()
    let rec go (e : Expr) : unit =
        (match e with
         | ELet (_, v, sch, rhs, _) when (dictTryFind cells (key v)).IsSome ->
             let init = match rhs with EApp (EUnknown "$forcecell", [ r ]) -> r | _ -> rhs
             // MUST match lowLetBind: the declared type is authoritative for
             // raw-vs-ref, falling back to the initialiser only when it is generic
             dictSet out (key v) (match refKindOfTy sch.Body with RKGen -> refKindOfExpr init | k -> k)
         | _ -> ())
        match e with
        | ELet (_, _, _, r, b) -> go r; go b
        | ELam (_, b) -> go b
        | EApp (f, args) -> go f; List.iter go args
        | EIf (a, b, c) -> go a; go b; go c
        | EMatch (s, cs) | ETry (s, cs) -> go s; for _, gd, bb in cs do (match gd with Some g -> go g | None -> ()); go bb
        | ETuple xs | EListLit xs | ESeq xs | EPrim (_, xs) | ECtor (_, _, xs) | EArray (_, xs) -> List.iter go xs
        | ERecord (_, fs) -> for _, x in fs do go x
        | ERecordExt (_, bb, fs) -> go bb; (for _, x in fs do go x)
        | EField (r, _, _) -> go r
        | EFieldSet (r, _, _, x) -> go r; go x
        | EWhile (c, b) -> go c; go b
        | EAssign (_, x) -> go x
        | EIndex (_, a, i) -> go a; go i
        | EIndexSet (_, a, i, x) -> go a; go i; go x
        | EArrayLen (_, a) | EArrayPin (_, a) | EArrayUnpin (_, a) | EArrayBytes (_, a) | ECast (_, a, _) | ETypeTest (_, a) -> go a
        | EArrayCreate (_, a, b) -> go a; go b
        | EIfaceCall (_, _, recv, args) -> go recv; List.iter go args
        | _ -> ()
    for d in decls do match d with DLet (_, _, _, e) -> go e | _ -> ()
    out

// ---- lambda lifting -------------------------------------------------------
// the variables a pattern binds (so a match/try arm's binders shadow the
// captured set); mirrors the shape lowPatTest binds
let rec private patBinders (p : Pat) : VarId list =
    match p with
    | PVar (v, _) -> [ v ]
    | PAs (inner, v, _) -> v :: patBinders inner
    | PCtor (_, _, ps) | PTuple ps | PListLit ps | PArrLit (_, ps) | POr ps -> List.collect patBinders ps
    | PAnd (a, b) -> patBinders a @ patBinders b
    | PCons (a, b) -> patBinders a @ patBinders b
    | _ -> []

// the free (path,offset) VarIds a lambda body reads, EXCLUDING its own
// bound param, globals and top-level functions — those resolve directly.
let private freeVars (st : St) (bound : Dict<string, bool>) (body : Expr) : (string * int * Type) list =
    let acc = vecNew<string * int * Type> ()
    let seen = dictNew<string, bool> ()
    let rec go (bnd : Dict<string, bool>) (e : Expr) : unit =
        match e with
        | EVar (v, sch) | EVarI (v, sch, _) ->
            let k = key v
            dictSet nameOf k v.Name
            // a `(builtin)` INTRINSIC has NO value: a coreToLowE handler
            // lowers its application, so capturing the NAME into a closure
            // env makes the lambda read a variable that does not exist (and
            // the whole lambda is stubbed). `compare` was the first; every
            // extern the backend intrinsifies belongs on the list — using
            // `gcWeakNew` inside a lambda hit exactly this. But OTHER
            // `(builtin)`-path names are genuine locals (a prelude fold's
            // `acc`, a lambda's `x`): those MUST be captured.
            if not (v.Path = "(builtin)" && builtinIntrinsic v.Name)
               && (dictTryFind bnd k).IsNone
               && (dictTryFind st.Globals k).IsNone
               && (dictTryFind st.Funcs k).IsNone
               && (dictTryFind seen k).IsNone then
                dictSet seen k true
                vecAdd acc (v.Path, v.Offset, sch.Body)
        | ELam (ps, b) ->
            let bnd2 = dictNew<string, bool> ()
            for kv in dictPairs bnd do dictSet bnd2 (fst kv) (snd kv)
            for pv, _ in ps do dictSet bnd2 (key pv) true
            go bnd2 b
        | ELet (r, v, _, rhs, b) ->
            let bnd2 = dictNew<string, bool> ()
            for kv in dictPairs bnd do dictSet bnd2 (fst kv) (snd kv)
            dictSet bnd2 (key v) true
            // a `let rec` binds v in its OWN rhs: a recursive self-reference is
            // NOT a free variable, so it must not be captured by an enclosing
            // lambda (which would then fail to resolve it in the outer scope)
            go (if r then bnd2 else bnd) rhs
            go bnd2 b
        | ESeq xs | EPrim (_, xs) | ETuple xs | EListLit xs | ECtor (_, _, xs) | EArray (_, xs) -> for x in xs do go bnd x
        | EApp (g, xs) -> go bnd g; for x in xs do go bnd x
        | EIf (a, b, c) | EIndexSet (_, a, b, c) -> go bnd a; go bnd b; go bnd c
        | EWhile (a, b) | EIndex (_, a, b) | EArrayCreate (_, a, b) -> go bnd a; go bnd b
        | EAssign (v, x) ->
            // a mutable ASSIGNED inside a lambda is captured too (it lives in a
            // shared cell) — count the target as free, exactly like a read
            let k = key v
            if (dictTryFind bnd k).IsNone && (dictTryFind st.Globals k).IsNone
               && (dictTryFind st.Funcs k).IsNone && (dictTryFind seen k).IsNone then
                dictSet seen k true
                // an assigned mutable is captured as its shared CELL pointer — a
                // reference; the recorded type only needs to classify non-raw.
                vecAdd acc (v.Path, v.Offset, TCon ("obj", []))
            go bnd x
        | EField (r, _, _) | EArrayLen (_, r) | ECast (_, r, _) | ETypeTest (_, r) | EArrayPin (_, r) | EArrayUnpin (_, r) | EArrayBytes (_, r) -> go bnd r
        | EFieldSet (r, _, _, x) -> go bnd r; go bnd x
        | ERecord (_, fs) -> for _, x in fs do go bnd x
        | ERecordExt (_, b, fs) -> go bnd b; for _, x in fs do go bnd x
        | EIfaceCall (_, _, r, xs) -> go bnd r; for x in xs do go bnd x
        | EMatch (s, cs) | ETry (s, cs) ->
            go bnd s
            for pat, guard, body2 in cs do
                let bnd2 = dictNew<string, bool> ()
                for kv in dictPairs bnd do dictSet bnd2 (fst kv) (snd kv)
                for v in patBinders pat do dictSet bnd2 (key v) true
                (match guard with Some g -> go bnd2 g | None -> ())
                go bnd2 body2
        | _ -> ()
    go bound body
    vecToList acc

// discover every nested lambda, curry to unary, name it, record its
// captures — the same lifting the wasm-GC backend does.
let rec private discover (st : St) (e : Expr) : unit =
    match e with
    | ELam ([ (pv, psch) ], body) ->
        let name = "$blam" + string (vecLen st.Lams)
        refMapSet st.LamName e name
        let bnd = dictNew<string, bool> ()
        dictSet bnd (key pv) true
        let caps = freeVars st bnd body
        // snapshot the captures' BINDER types while this decl's map is live
        let capTys = dictNew<string, Type> ()
        for (cp, co, _) in caps do
            let ck = cp + ":" + string co
            (match dictTryFind st.BinderTys ck with Some t -> dictSet capTys ck t | None -> ())
        dictSet st.LamCapTys name capTys
        vecAdd st.Lams (name, (pv, psch), body, caps)
        discover st body
    | ELam ((pv, psch) :: rest, body) ->
        let curried = ELam ([ (pv, psch) ], ELam (rest, body))
        discover st curried
        (match refMapTryFind st.LamName curried with
         | Some n -> refMapSet st.LamName e n
         | None -> ())
    | ELet (_, _, _, a, b) | EWhile (a, b) | EIndex (_, a, b) | EArrayCreate (_, a, b) -> discover st a; discover st b
    | ESeq xs | EPrim (_, xs) | ETuple xs | EListLit xs | ECtor (_, _, xs) | EArray (_, xs) -> for x in xs do discover st x
    | EApp (g, xs) -> discover st g; for x in xs do discover st x
    | EIf (a, b, c) | EIndexSet (_, a, b, c) -> discover st a; discover st b; discover st c
    | EAssign (_, x) -> discover st x
    | EField (r, _, _) | EArrayLen (_, r) | ECast (_, r, _) | ETypeTest (_, r) | EArrayPin (_, r) | EArrayUnpin (_, r) | EArrayBytes (_, r) -> discover st r
    | EFieldSet (r, _, _, x) -> discover st r; discover st x
    | ERecord (_, fs) -> for _, x in fs do discover st x
    | ERecordExt (_, b, fs) -> discover st b; for _, x in fs do discover st x
    | EIfaceCall (iface, mn, r, xs) ->
        // the slot's k witnesses ride ahead of the receiver, so the
        // call_indirect type is k wider (see the SLOT WITNESS ABI)
        let k =
            match dictTryFind st.SlotOf (bareIfaceOf iface + "|" + bareMemberOf mn) with
            | Some slot -> (match dictTryFind st.SlotWitN slot with Some x -> x | None -> 0)
            | None -> 0
        dictSet st.IfaceArities (k + 1 + List.length xs) true
        discover st r; for x in xs do discover st x
    | EMatch (s, cs) | ETry (s, cs) ->
        discover st s
        for _, guard, body2 in cs do
            (match guard with Some g -> discover st g | None -> ())
            discover st body2
    | _ -> ()

// intern every string literal up front, so the heap pointer's start (after
// the constant region) is known before any global is declared
// intern EVERY string literal reachable in a body — a literal missed here
// is baked at an address the heap pointer already claimed, so $hp must
// only settle once every constant is counted
// a string literal in a match PATTERN interns like one in an expression:
// lowPatTest compares through lowStrConst, and a constant first seen at
// LOWERING time lands past the baked $hp — the first allocation overwrites
// it and the pattern silently stops matching (found by the dom gate's
// `match tagName with "CANVAS"`, whose literal appears ONLY in patterns)
let rec private scanPatConsts (st : St) (p : Pat) : unit =
    match p with
    | PLit (LString s) -> (if gc then internStrGc st s else internStr st s) |> ignore
    | PAs (q, _, _) -> scanPatConsts st q
    | PCtor (_, _, subs) | PTuple subs | PListLit subs | PArrLit (_, subs) | POr subs -> for q in subs do scanPatConsts st q
    | PAnd (a, b) -> scanPatConsts st a; scanPatConsts st b
    | PCons (a, b) -> scanPatConsts st a; scanPatConsts st b
    | _ -> ()

let rec private scanConsts (st : St) (e : Expr) : unit =
    match e with
    | ELit (LString s) -> (if gc then internStrGc st s else internStr st s) |> ignore
    | ELet (_, _, _, a, b) | EWhile (a, b) | EIndex (_, a, b) | EArrayCreate (_, a, b) -> scanConsts st a; scanConsts st b
    | EIf (a, b, c) | EIndexSet (_, a, b, c) -> scanConsts st a; scanConsts st b; scanConsts st c
    | ESeq xs | EPrim (_, xs) | ETuple xs | EListLit xs | ECtor (_, _, xs) | EArray (_, xs) -> for x in xs do scanConsts st x
    // the function position matters: an eta-expansion lambda lives there and
    // may hold string literals (a missed one is interned late, past $hp, and
    // the first allocation overwrites it)
    | EApp (EUnknown "printb", xs) ->
        // printb spells its booleans out at emission time — intern the two
        // words HERE or (standalone) they land past the baked $hp
        (if gc then internStrGc st "\"True\"" |> ignore else internStr st "\"True\"" |> ignore)
        (if gc then internStrGc st "\"False\"" |> ignore else internStr st "\"False\"" |> ignore)
        for x in xs do scanConsts st x
    | EApp (g, xs) -> scanConsts st g; for x in xs do scanConsts st x
    | EAssign (_, r) | EField (r, _, _) | EArrayLen (_, r) | ECast (_, r, _) | ETypeTest (_, r) -> scanConsts st r
    | EFieldSet (r, _, _, v) -> scanConsts st r; scanConsts st v
    | ELam (_, b) -> scanConsts st b
    | EMatch (s, cs) -> scanConsts st s; for p, g, b in cs do scanPatConsts st p; (match g with Some x -> scanConsts st x | None -> ()); scanConsts st b
    | ERecord (_, fs) -> for _, v in fs do scanConsts st v
    | ERecordExt (_, b, fs) -> scanConsts st b; for _, v in fs do scanConsts st v
    | EIfaceCall (_, _, r, xs) -> scanConsts st r; for x in xs do scanConsts st x
    | ETry (b, cs) -> scanConsts st b; for p, g, x in cs do scanPatConsts st p; (match g with Some y -> scanConsts st y | None -> ()); scanConsts st x
    | _ -> ()

// a reference-map hash over lambda nodes, keyed by the bound param's offset
// the function currently being emitted, for SELF-tail-call detection: its
// wasm name, its result LTy, and (gc) the register holding the ENTRY $sp —
// return_call skips every pop between here and the epilogue, so the emitter
// restores $sp wholesale first
let mutable private tailFnName : string = ""
/// the KEY of the function being emitted, beside its emitted name. A self-tail
/// call must be decided on identity, not on a spelling: `fn v` is a name, and a
/// name is exactly the thing that can be shared by two definitions.
let mutable private tailFnKey : string = ""
let mutable private tailFnRet : LTy = W
let mutable private tailSpReg : int = -1

let rec private markTails (st : St) (e : Expr) : unit =
    match e with
    | EApp (_, _) -> refMapSet st.TailApp e true
    | ELet (_, _, _, _, b) -> markTails st b
    | ESeq xs -> (match List.tryLast xs with Some x -> markTails st x | None -> ())
    | EIf (_, t, el) -> markTails st t; markTails st el
    | EMatch (_, cs) -> for _, _, b in cs do markTails st b
    | _ -> ()

let private shallowLamHash (e : Expr) : int =
    match e with
    | ELam ((pv, _) :: _, _) -> 31 * pv.Offset + 7
    | _ -> 7

// ---- LowIR: Core -> a shared machine IR, then IR -> wasm ------------------
// The migration seam off the hand-lowering above. A function whose body lies
// in the supported subset is lowered to LowIR (Core/LowIR.fs) and emitted
// from there; everything else still goes through `lower`. Tag/box arithmetic
// is EXPANDED here into plain machine ops, so LowIR carries no tag primitive
// of its own — the property that lets one IR serve the C backend and an
// eventual native backend the same way it serves this one. As coverage grows,
// `lowSupported` widens until `lower` is dead and the IR is the only path.

/// A visited-set bucket for a Core expression: cheap and STABLE (it reads
/// only the constructor shape, never a mutable field), which is all an
/// identity-keyed map needs.
let private exprBucket (e : Expr) : int =
    match e with
    | EIndex (k, _, _) -> hash k * 8 + 1
    | EIndexSet (k, _, _, _) -> hash k * 8 + 2
    | EVar _ -> 3
    | ELit _ -> 4
    | _ -> 5

/// ---- eliding the bounds check ------------------------------------------
/// An access is safe when the index is known BOTH >= 0 and < the array's
/// length, and the two halves are tracked separately: a counter that only
/// decrements keeps its upper bound while losing its lower one, and one that
/// only increments does the reverse. Keeping them apart is what lets a
/// quicksort partition prove anything at all.
///
///   Lo : var -> a known lower bound (>= 0 to be useful)
///   Hi : "array|var" -> that var is below THAT array's length
///
/// Facts come from four places: a counted loop's own guard, a comparison in
/// an enclosing `if`/`while`, a check that already ran, and — across function
/// boundaries — a PRECONDITION on a parameter (see inferPreconditions).
let rec private assignsVar (k : string) (e : Expr) : bool =
    match e with
    | EAssign (v, r) -> key v = k || assignsVar k r
    | _ -> children e |> List.exists (assignsVar k)

/// every value assigned to `k` anywhere in `e`
let rec private assignedValues (k : string) (e : Expr) : Expr list =
    match e with
    | EAssign (v, r) when key v = k -> r :: assignedValues k r
    | _ -> children e |> List.collect (assignedValues k)

let private intLit (e : Expr) : int option =
    match e with
    | ELit (LInt n) when n.Length > 0 ->
        let neg = n.[0] = '-'
        let ds = if neg then n.Substring 1 else n
        let mutable v = 0
        let mutable ok = ds.Length > 0
        for c in ds do
            if c >= '0' && c <= '9' then v <- v * 10 + (int c - int '0') else ok <- false
        if ok then Some (if neg then 0 - v else v) else None
    | _ -> None

/// `v <- v + k` for a positive k, and nothing else: the lower bound survives
let private onlyRises (k : string) (body : Expr) : bool =
    assignedValues k body
    |> List.forall (fun r ->
        match r with
        | EPrim ("+", [ EVar (v, _); d ]) -> key v = k && (match intLit d with Some n -> n >= 0 | None -> false)
        | EPrim ("-", [ EVar (v, _); d ]) -> key v = k && (match intLit d with Some n -> n <= 0 | None -> false)
        | _ -> false)

/// `v <- v - k` for a positive k, and nothing else: the upper bound survives
let private onlyFalls (k : string) (body : Expr) : bool =
    assignedValues k body
    |> List.forall (fun r ->
        match r with
        | EPrim ("-", [ EVar (v, _); d ]) -> key v = k && (match intLit d with Some n -> n >= 0 | None -> false)
        | EPrim ("+", [ EVar (v, _); d ]) -> key v = k && (match intLit d with Some n -> n <= 0 | None -> false)
        | _ -> false)

let private pairKey (a : string) (i : string) : string = a + "|" + i

/// `let a = Array.zeroCreate n` at module level: the array's length IS `n`,
/// for as long as neither name is ever assigned. A loop guarded by `i < n`
/// then bounds every such array, which is the shape a program writes by hand
/// — the guard mentions the LENGTH, so nothing keyed on the array sees it.
let mutable private globalArrLen : Map<string, string> = Map.empty
/// module-level `let n = <literal>`, so a length written as a name can still
/// be compared against a constant (`qsort 0 (n - 1)` needs n >= 1)
let mutable private globalIntLit : Map<string, int> = Map.empty
/// PRECONDITIONS: "funcKey|paramIndex|arrayKey" — this parameter is a valid
/// index into that array at every call
let mutable private paramInRange : Set<string> = Set.empty
/// accesses PROVEN in range, by node identity. Module-level because the
/// analysis is: a precondition on one function's parameter is established by
/// its callers, so nothing can be decided one body at a time.
let mutable private safeIdx : RefMap<Expr, bool> = refMapNew exprBucket
/// funcKey -> arity, and funcKey -> its parameter keys: the call-site view
/// the fixpoint needs while it walks callers
let mutable private callArity : Map<string, int> = Map.empty
let mutable private calleeParams : Map<string, string list> = Map.empty



/// counters for FPP_BOUNDS_STATS — wall-clock on these benchmarks moves by
/// 10% between runs, so "did the pass fire" is answered by counting, not by
/// timing
let mutable private boundsEmitted = 0
let mutable private boundsElided = 0
/// The DISTINCT expressions that still carry a check. The emitted COUNT is
/// not a stable measure once inlining is on: a copied body re-emits the
/// checks it always had, so the number climbs without the proof pass having
/// lost anything — `a.dig.[i]` went 8 -> 12 purely by being inlined into more
/// callers. What the gate wants to know is whether a SHAPE that used to be
/// proven stopped being proven, and that is this set.
let private boundsSites = dictNew<string, bool> ()

/// How a length is NAMED, so a creation and a loop guard can be compared:
/// a binding by its key, a literal by its digits.
let rec private lenKeyOf (e : Expr) : string option =
    match e with
    | EVar (n, _) -> Some (key n)
    | ELit (LInt d) -> Some ("#lit:" + d)
    // a FLATTENED 2D array: `Array.zeroCreate (rows * cols)`. Kept as a
    // product so an `i * cols + j` index can be checked against its factors
    // — the shape every matrix in flat storage uses, and one that proves
    // nothing when the length is treated as opaque.
    | EPrim ("*", [ a; b ]) ->
        (match lenKeyOf a, lenKeyOf b with
         | Some ka, Some kb when not (ka.Contains "*") && not (kb.Contains "*") -> Some (ka + "*" + kb)
         | _ -> None)
    | _ -> None

/// is this length KNOWN to be at least one? `a.[n - 1]` is only in range for
/// a non-empty array
let private lenAtLeastOne (lk : string) : bool =
    if lk.StartsWith "#lit:" then
        match intLit (ELit (LInt (lk.Substring 5))) with Some v -> v >= 1 | None -> false
    else match Map.tryFind lk globalIntLit with Some v -> v >= 1 | None -> false

let private buildArrLen (decls : Decl list) : Map<string, string> =
    let candidates =
        decls
        |> List.choose (fun d ->
            match d with
            | DLet (_, v, _, EArrayCreate (_, len, _)) ->
                (match lenKeyOf len with Some lk -> Some (key v, lk) | None -> None)
            | _ -> None)
    if List.isEmpty candidates then Map.empty
    else
        let bodies = decls |> List.choose (fun d -> match d with DLet (_, _, _, b) -> Some b | _ -> None)
        candidates
        |> List.filter (fun (ak, lk) ->
            not (bodies |> List.exists (fun b ->
                    assignsVar ak b || (not (lk.StartsWith "#lit:") && assignsVar lk b))))
        |> Map.ofList

/// ---- the abstract state -------------------------------------------------

type private Bounds =
    { Lo : Map<string, int>      // v >= this
      Hi : Set<string>           // "array|v" : v < that array's length
      /// a boolean binding and the comparison it holds. `for i in 0 .. n - 1`
      /// lowers to `let go = i <= hi in while go do ...`, so the loop's real
      /// guard is one indirection away — without this the whole counted-loop
      /// shape proves nothing.
      Flag : Map<string, Expr>
      /// `var < bound` where the bound is a plain name or literal, with no
      /// array involved. A flattened matrix needs this: `i * cols + j` is in
      /// range because i is under ROWS and j under COLS, neither of which is
      /// the array's length.
      Ub : Set<string>
      /// LOCAL arrays and the length they were created with. Most of the
      /// prelude's array code is this shape — `let r = Array.zeroCreate n`
      /// then a loop to `n` — and keying only on module-level arrays left
      /// every one of those checked.
      ArrLen : Map<string, string> }

let private emptyB = { Lo = Map.empty; Hi = Set.empty; Flag = Map.empty; ArrLen = Map.empty; Ub = Set.empty }

/// the entry state for a body whose parameters carry preconditions
let private entryBoundsWith (facts : Set<string>) (pks : string list) : Bounds =
    pks |> List.fold (fun acc pk ->
        Map.toList globalArrLen
        |> List.fold (fun a2 (ak, _) ->
               if Set.contains (ak + "|" + pk) facts
               then { a2 with Lo = Map.add pk 0 a2.Lo; Hi = Set.add (ak + "|" + pk) a2.Hi }
               else a2) acc) emptyB

let private inRange (b : Bounds) (ak : string) (vk : string) : bool =
    (match Map.tryFind vk b.Lo with Some n -> n >= 0 | None -> false)
    && Set.contains (pairKey ak vk) b.Hi

/// forget everything about a variable
let private forget (b : Bounds) (vk : string) : Bounds =
    { Lo = Map.remove vk b.Lo
      Hi = b.Hi |> Set.filter (fun p -> not (p.EndsWith ("|" + vk)))
      Flag = Map.remove vk b.Flag
      ArrLen = Map.remove vk b.ArrLen
      Ub = b.Ub |> Set.filter (fun p -> not (p.StartsWith (vk + "|"))) }

/// forget every variable the expression assigns
let private forgetAssigned (b : Bounds) (e : Expr) : Bounds =
    let ks =
        let rec go (x : Expr) : string list =
            match x with
            | EAssign (v, r) -> key v :: go r
            | _ -> children x |> List.collect go
        go e
    ks |> List.fold forget b

/// What an index EXPRESSION is worth, given the state. Returns whether it is
/// provably in range for `ak`.
let rec private idxInRange (b : Bounds) (ak : string) (ix : Expr) : bool =
    match ix with
    | EVar (v, _) -> inRange b ak (key v)
    // a non-negative literal below a KNOWN length
    | ELit (LInt _) ->
        (match intLit ix, Map.tryFind ak globalArrLen with
         | Some v, Some lk when v >= 0 ->
             if lk.StartsWith "#lit:" then
                 (match intLit (ELit (LInt (lk.Substring 5))) with Some n -> v < n | None -> false)
             else (match Map.tryFind lk globalIntLit with Some n -> v < n | None -> false)
         | _ -> false)
    // A subtraction reads two ways and BOTH must be tried — writing them as
    // separate arms let `n - 1` match the first and never reach the second,
    // which killed the base case of every recursion bounded by `n - 1`.
    //
    //   `i - k`   the upper bound carries down; the lower one needs i >= k
    //   `len - 1` the last index of an array KNOWN to be non-empty
    | EPrim ("-", [ x; d ]) ->
        let asOffset =
            match x, intLit d with
            | EVar (v, _), Some n when n >= 0 ->
                Set.contains (pairKey ak (key v)) b.Hi
                && (match Map.tryFind (key v) b.Lo with Some lo -> lo >= n | None -> false)
            | _ -> false
        let asLastIndex =
            match lenKeyOf x, intLit d, Map.tryFind ak globalArrLen with
            | Some lk, Some 1, Some alk when lk = alk -> lenAtLeastOne lk
            | _ ->
                (match lenKeyOf x, intLit d, Map.tryFind ak b.ArrLen with
                 | Some lk, Some 1, Some alk when lk = alk -> lenAtLeastOne lk
                 | _ -> false)
        asOffset || asLastIndex
    // A FLATTENED 2D index: `i * cols + j` into an array of rows*cols.
    // In range when i is under ROWS and j under COLS, since the largest it
    // can reach is (rows-1)*cols + (cols-1) = rows*cols - 1. The multiplier
    // in the index must be one factor of the length and the other factor
    // bounds i — which way round is not fixed, so both are tried.
    | EPrim ("+", [ EPrim ("*", [ EVar (i, _); m ]); EVar (j, _) ]) ->
        let lenOf =
            match Map.tryFind ak globalArrLen with
            | Some l -> Some l
            | None -> Map.tryFind ak b.ArrLen
        (match lenOf, lenKeyOf m with
         | Some l, Some mk when l.Contains "*" ->
             let parts = l.Split '*'
             if parts.Length <> 2 then false
             else
                 let ik, jk = key i, key j
                 let nonNeg (v : string) = match Map.tryFind v b.Lo with Some n -> n >= 0 | None -> false
                 // the multiplier is one factor; the OTHER bounds i, and the
                 // multiplier itself bounds j
                 let fits (rows : string) (cols : string) =
                     mk = cols
                     && Set.contains (ik + "|" + rows) b.Ub
                     && Set.contains (jk + "|" + cols) b.Ub
                 nonNeg ik && nonNeg jk
                 && (fits parts.[0] parts.[1] || fits parts.[1] parts.[0])
         | _ -> false)
    // `len / k` for k >= 2 — the middle of a non-empty array. Below the
    // length because k >= 2, at or above zero because a length is.
    | EPrim ("/", [ len; d ]) when
          (match intLit d with Some k -> k >= 2 | None -> false)
          && (match lenKeyOf len, Map.tryFind ak globalArrLen with
              | Some lk, Some alk -> lk = alk && lenAtLeastOne lk
              | _ ->
                  (match lenKeyOf len, Map.tryFind ak b.ArrLen with
                   | Some lk, Some alk -> lk = alk && lenAtLeastOne lk
                   | _ -> false)) -> true
    // the MIDPOINT of two in-range values is between them, so it is in range
    // too — whichever way round they are, since `lo + (hi - lo) / 2` lands in
    // [hi, lo] when hi < lo. No ordering fact needed.
    | EPrim ("+", [ x; EPrim ("/", [ EPrim ("-", [ y; x2 ]); d ]) ]) when d = ELit (LInt "2") ->
        idxInRange b ak x && idxInRange b ak y && exprEq x x2
    | EPrim ("/", [ EPrim ("+", [ x; y ]); d ]) when d = ELit (LInt "2") ->
        idxInRange b ak x && idxInRange b ak y
    | _ -> false

/// structural equality on the small expression shapes this analysis compares
and private exprEq (a : Expr) (b : Expr) : bool =
    match a, b with
    | EVar (x, _), EVar (y, _) -> key x = key y
    | ELit (LInt x), ELit (LInt y) -> x = y
    | _ -> false

/// What a GUARD teaches, in the branch where it holds.
let rec private applyGuard (b : Bounds) (cond : Expr) : Bounds =
    match cond with
    // `x < y`. THREE things can follow, and they are not alternatives: x
    // inherits whatever upper bounds y has, y gains a lower bound from x,
    // and — if y happens to BE some array's length — x is under that array.
    // Writing them as separate match arms let the first shadow the last, and
    // `while i < n` over `Array.zeroCreate n` proved nothing.
    | EPrim (("<" | "<="), [ EVar (x, _); rhs ]) ->
        let strict = (match cond with EPrim ("<", _) -> true | _ -> false)
        let xk = key x
        let b1 =
            match rhs with
            | EVar (y, _) ->
                let yk = key y
                let hi2 =
                    b.Hi
                    |> Set.filter (fun p -> p.EndsWith ("|" + yk))
                    |> Set.map (fun p -> p.Substring (0, p.Length - yk.Length - 1))
                    |> Set.fold (fun acc ak -> Set.add (pairKey ak xk) acc) b.Hi
                let lo2 =
                    match Map.tryFind xk b.Lo with
                    | Some n -> Map.add yk (if strict then n + 1 else n) b.Lo
                    | None -> b.Lo
                { b with Lo = lo2; Hi = hi2 }
            | _ -> b
        // the bound as a plain RELATION, whatever it is: `i < rows` says
        // nothing about any array on its own, and is exactly what a
        // flattened `i * cols + j` needs
        let b1 =
            if not strict then b1
            else
                match lenKeyOf rhs with
                | Some bk when not (bk.Contains "*") -> { b1 with Ub = Set.add (xk + "|" + bk) b1.Ub }
                | _ -> b1
        // a bound that IS a length — `x < a.Length`, or `x < n` where some
        // array was created with n. Only STRICT `<` bounds x below it.
        if not strict then b1
        else
            match rhs with
            | EArrayLen (_, EVar (a, _)) -> { b1 with Hi = Set.add (pairKey (key a) xk) b1.Hi }
            | _ ->
                (match lenKeyOf rhs with
                 | Some bk ->
                     (Map.toList globalArrLen @ Map.toList b1.ArrLen)
                     |> List.filter (fun (_, lk) -> lk = bk)
                     |> List.fold (fun acc (ak, _) -> { acc with Hi = Set.add (pairKey ak xk) acc.Hi }) b1
                 | None -> b1)
    // `x >= k` / `x > k` against a literal: the lower half
    | EPrim (">=", [ EVar (x, _); d ]) ->
        (match intLit d with Some n -> { b with Lo = Map.add (key x) n b.Lo } | None -> b)
    | EPrim (">", [ EVar (x, _); d ]) ->
        (match intLit d with Some n -> { b with Lo = Map.add (key x) (n + 1) b.Lo } | None -> b)
    // `k < x` is `x > k`
    | EPrim ("<", [ d; EVar (x, _) ]) ->
        (match intLit d with Some n -> { b with Lo = Map.add (key x) (n + 1) b.Lo } | None -> b)
    // both conjuncts hold where the whole does
    | EPrim ("&&", [ p; q ]) -> applyGuard (applyGuard b p) q
    | _ -> b

/// Where a call site sat, and what it passed: filled while walking, consumed
/// by the precondition fixpoint.
let mutable private callObs : (string * int * string * bool) list = []
let mutable private observing = false
/// call shapes the fixpoint cannot reason about (partial application, a
/// function used as a value): every precondition on that callee dies
let mutable private opaqueCallees : Set<string> = Set.empty

let rec private provenWalk
        (safe : RefMap<Expr, bool>) (arity : Map<string, int>)
        (b : Bounds) (e : Expr) : Bounds =
    let walk st x = provenWalk safe arity st x
    match e with
    | EIndex (_, EVar (a, _), ix) ->
        let b1 = walk b ix
        if idxInRange b1 (key a) ix then refMapSet safe e true
        // whether or not it was proven, AFTER the access the index is known
        // in range — a check ran, or one was already known
        (match ix with
         | EVar (v, _) ->
             { b1 with
                 Lo = (match Map.tryFind (key v) b1.Lo with Some n when n >= 0 -> b1.Lo | _ -> Map.add (key v) 0 b1.Lo)
                 Hi = Set.add (pairKey (key a) (key v)) b1.Hi }
         | _ -> b1)
    | EIndexSet (_, EVar (a, _), ix, v) ->
        let b1 = walk b v
        let b1 = forgetAssigned b1 v
        let b2 = walk b1 ix
        if idxInRange b2 (key a) ix then refMapSet safe e true
        (match ix with
         | EVar (x, _) ->
             { b2 with
                 Lo = (match Map.tryFind (key x) b2.Lo with Some n when n >= 0 -> b2.Lo | _ -> Map.add (key x) 0 b2.Lo)
                 Hi = Set.add (pairKey (key a) (key x)) b2.Hi }
         | _ -> b2)
    | EAssign (v, rhs) ->
        let b1 = walk b rhs
        let vk = key v
        let cleared = forget b1 vk
        // `v <- v + k` keeps the lower bound, `v <- v - k` the upper one
        (match rhs with
         | EPrim ("+", [ EVar (s, _); d ]) when key s = vk ->
             (match intLit d, Map.tryFind vk b1.Lo with
              | Some n, Some lo when n >= 0 -> { cleared with Lo = Map.add vk lo cleared.Lo }
              | _ -> cleared)
         | EPrim ("-", [ EVar (s, _); d ]) when key s = vk ->
             (match intLit d with
              | Some n when n >= 0 ->
                  let kept = b1.Hi |> Set.filter (fun p -> p.EndsWith ("|" + vk))
                  { cleared with Hi = Set.union cleared.Hi kept }
              | _ -> cleared)
         // assigning an expression that is itself in range for some array
         | _ ->
             globalArrLen
             |> Map.toList
             |> List.fold (fun acc (ak, _) ->
                    if idxInRange b1 ak rhs then
                        { acc with Lo = Map.add vk 0 acc.Lo; Hi = Set.add (pairKey ak vk) acc.Hi }
                    else acc) cleared)
    | ELet (_, v, _, rhs, cont) ->
        let b1 = walk b rhs
        let vk = key v
        let b2 = forget b1 vk
        // a binding inherits whatever its right-hand side was worth
        let b3 =
            match intLit rhs with
            | Some n -> { b2 with Lo = Map.add vk n b2.Lo }
            | None ->
                globalArrLen
                |> Map.toList
                |> List.fold (fun acc (ak, _) ->
                       if idxInRange b1 ak rhs then
                           { acc with Lo = Map.add vk 0 acc.Lo; Hi = Set.add (pairKey ak vk) acc.Hi }
                       else acc) b2
        // `hi = a.Length - 1` is BELOW a's length whatever the length is —
        // an empty array gives -1, which is still less than 0
        let b4 =
            match rhs with
            | EPrim ("-", [ EArrayLen (_, EVar (a, _)); d ]) when (match intLit d with Some n -> n >= 1 | None -> false) ->
                { b3 with Hi = Set.add (pairKey (key a) vk) b3.Hi }
            | EPrim ("-", [ len; d ]) when (match intLit d with Some n -> n >= 1 | None -> false) ->
                (match lenKeyOf len with
                 | Some lk ->
                     (Map.toList globalArrLen @ Map.toList b3.ArrLen)
                     |> List.filter (fun (_, l2) -> l2 = lk)
                     |> List.fold (fun acc (ak, _) -> { acc with Hi = Set.add (pairKey ak vk) acc.Hi }) b3
                 | None -> b3)
            // a boolean binding holding a comparison: remember WHICH one
            | EPrim (("<" | "<=" | ">" | ">="), _) -> { b3 with Flag = Map.add vk rhs b3.Flag }
            // a LOCAL array and the length it was made with
            | EArrayCreate (_, len, _) ->
                (match lenKeyOf len with
                 | Some lk -> { b3 with ArrLen = Map.add vk lk b3.ArrLen }
                 | None -> b3)
            | _ -> b3
        walk b4 cont
    | EIf (c, t, f) ->
        let b1 = walk b c
        walk (applyGuard b1 c) t |> ignore
        walk b1 f |> ignore
        b1
    | EMatch (scrut, cs) ->
        let b1 = walk b scrut
        for (_, g, body) in cs do
            let b2 = match g with Some x -> applyGuard (walk b1 x) x | None -> b1
            walk b2 body |> ignore
        b1
    | ETry (body, cs) ->
        walk b body |> ignore
        for (_, g, h) in cs do
            (match g with Some x -> walk b x |> ignore | None -> ())
            walk b h |> ignore
        // an exception can leave the body part-way through
        emptyB
    | ELam (_, body) ->
        provenWalk safe arity emptyB body |> ignore
        b
    | EWhile (cond, body) ->
        // The guard is re-evaluated after every iteration, so an access
        // INSIDE it may only use what survives the body's writes — not the
        // richer state that held before the loop. Walking it with the
        // pre-loop state proved `while a.[i] < p do i <- i + 1`, which is
        // exactly the scan nothing can prove: i's upper bound is gone the
        // moment it is incremented.
        let b1 = walk (loopCarried b body) cond
        // the guard holds on entry to the body; the body re-enters, so it
        // starts from the guard alone plus whatever survives its own writes
        // `while go do` where `go` holds `i <= hi`: the comparison is the real
        // guard. Sound while the body only ever CLEARS the flag — the loop
        // runs when it was last true, and the counter's step preserves it.
        let realCond =
            match cond with
            | EVar (g, _) when
                  (assignedValues (key g) body
                   |> List.forall (fun r -> match r with ELit (LBool false) -> true | _ -> false)) ->
                (match Map.tryFind (key g) b1.Flag with Some c -> c | None -> cond)
            | _ -> cond
        let entry = applyGuard b1 realCond
        provenWalk safe arity entry body |> ignore
        // AFTER the loop, a counter that only fell keeps its upper bound and
        // one that only rose keeps its lower one — the same reasoning that
        // carries them ACROSS iterations. Forgetting both is what left
        // `qsort lo j` unable to say anything about j, and with it the
        // midpoint read in the recursive call.
        loopCarried b1 body
    // `&&` SHORT-CIRCUITS, so the right operand runs only where the left
    // holds — which is how a program writes its own bounds guard:
    // `while i < n && a.[i] < p do ...`. Walking the operands as plain
    // siblings threw that away and left the access checked.
    | EPrim ("&&", [ c1; c2 ]) ->
        let b1 = walk b c1
        walk (applyGuard b1 c1) c2 |> ignore
        b1
    | ESeq xs -> xs |> List.fold walk b
    | EApp (EVar (fv, _), args) | EApp (EVarI (fv, _, _), args) ->
        let b1 = args |> List.fold walk b
        if observing then
            let fk = key fv
            (match Map.tryFind fk arity, Map.tryFind fk calleeParams with
             | Some n, Some pks when n = List.length args ->
                 List.iteri2 (fun _ (pk : string) (a : Expr) ->
                     for (ak, _) in Map.toList globalArrLen do
                         let ok = idxInRange b1 ak a
                         if not ok && System.Environment.GetEnvironmentVariable "FPP_BOUNDS_DUMP" = "1" then
                             eprintfn "NOSUPPORT %s arg=%s" pk (printExpr a)
                         callObs <- (pk, 0, ak, ok) :: callObs) pks args
             | _ -> opaqueCallees <- Set.add fk opaqueCallees)
        b1
    | EVar (fv, _) | EVarI (fv, _, _) ->
        // a function named but not applied: nothing can be assumed of its
        // parameters any more
        if observing && (Map.tryFind (key fv) arity).IsSome then
            opaqueCallees <- Set.add (key fv) opaqueCallees
        b
    | _ -> children e |> List.fold walk b

/// What survives into the NEXT iteration of a loop: a bound the body cannot
/// disturb, plus the one-sided bounds a monotone counter keeps.
and private loopCarried (b : Bounds) (body : Expr) : Bounds =
    let assigned =
        let rec go (x : Expr) : string list =
            match x with
            | EAssign (v, r) -> key v :: go r
            | _ -> children x |> List.collect go
        go body |> Set.ofList
    let lo =
        b.Lo |> Map.filter (fun k _ -> not (Set.contains k assigned) || onlyRises k body)
    let hi =
        b.Hi |> Set.filter (fun p ->
            match p.Split '|' with
            | [| _; v |] -> not (Set.contains v assigned) || onlyFalls v body
            | _ -> false)
    // an upper bound survives the same way Hi does: a counter that only
    // falls stays under whatever it was under, one that rises does not
    let ub =
        b.Ub |> Set.filter (fun p ->
            match p.Split '|' with
            | [| v; _ |] -> not (Set.contains v assigned) || onlyFalls v body
            | _ -> false)
    { Lo = lo; Hi = hi; Flag = b.Flag; ArrLen = b.ArrLen; Ub = ub }

/// ---- the PRECONDITION fixpoint -----------------------------------------
/// "parameter p of f is a valid index into array a" cannot be proven from f's
/// body — its CALLERS establish it. Start by assuming every such fact, then
/// drop the ones some call site fails to support, and repeat. The assumption
/// is discharged by induction on the execution trace: a call is supported by
/// its caller's facts, which held when the caller's own activation began.
///
/// This is what makes a recursive partition provable. In quicksort,
/// `qsort lo j` has j <= hi because j only falls from hi, `qsort i hi` has
/// i >= lo because i only rises from lo, and `qsort 0 (n - 1)` is the base —
/// so `lo` and `hi` are in range at every call, and `a.[lo + (hi - lo) / 2]`
/// follows from that.
let private inferPreconditions (safe : RefMap<Expr, bool>) (decls : Decl list) : unit =
    let funcs =
        decls |> List.choose (fun d ->
            match d with
            | DLet (_, v, _, ELam (ps, body)) -> Some (key v, List.length ps, ps, body)
            | _ -> None)
    let arity = funcs |> List.map (fun (k, n, _, _) -> (k, n)) |> Map.ofList
    // funcKey -> its parameters' keys, so a fact can name the PARAMETER
    // rather than its position
    let paramsOf =
        funcs |> List.map (fun (k, _, ps, _) -> (k, ps |> List.map (fun (pv, _) -> key pv))) |> Map.ofList
    calleeParams <- paramsOf
    // The FIXPOINT needs functions and arrays to say anything; the MARKING
    // pass below runs either way, since a loop proves its own accesses with
    // no preconditions at all. Skipping both when there were no functions
    // turned every elision off in modules that are just top-level loops.
    // optimistic start: every (function, parameter, array) triple
    let mutable facts =
        funcs
        |> List.collect (fun (_, _, ps, _) ->
            // written with collect rather than a nested comprehension: this
            // file is compiler SOURCE, and the self-hosted compiler does not
            // lower `[ for x in xs do for y in ys -> ... ]`
            ps |> List.collect (fun (pv, _) ->
                Map.toList globalArrLen |> List.map (fun (ak, _) -> pairKey ak (key pv))))
        |> Set.ofList
    let bodies = decls |> List.choose (fun d -> match d with DLet (_, _, _, b) -> Some b | _ -> None)
    let mutable changed = not (Map.isEmpty globalArrLen) && not (List.isEmpty funcs)
    let mutable rounds = 0
    while changed && rounds < 8 do
        changed <- false
        rounds <- rounds + 1
        paramInRange <- facts
        callObs <- []
        opaqueCallees <- Set.empty
        observing <- true
        // walk every body under the CURRENT assumption, recording what each
        // call site could prove about its arguments
        for (fk, _, ps, body) in funcs do
            ignore fk
            provenWalk safe arity (entryBoundsWith facts (ps |> List.map (fun (pv, _) -> key pv))) body |> ignore
        // the top-level statements are callers too, with no parameters
        for d in decls do
            match d with
            | DLet (_, _, _, ELam _) -> ()
            | DLet (_, _, _, b) -> provenWalk safe arity emptyB b |> ignore
            | _ -> ()
        observing <- false
        // a fact survives only if EVERY observed call supported it
        let unsupported =
            callObs
            |> List.filter (fun (_, _, _, ok) -> not ok)
            |> List.map (fun (pk, _, ak, _) -> pairKey ak pk)
            |> Set.ofList
        // a callee named but not called through a known application loses
        // every precondition: nothing constrains what reaches its parameters
        let opaqueParams =
            opaqueCallees
            |> Set.toList
            |> List.collect (fun fk -> match Map.tryFind fk paramsOf with Some ps -> ps | None -> [])
            |> Set.ofList
        let dead =
            facts |> Set.filter (fun f ->
                Set.contains f unsupported
                || (match f.Split '|' with
                    | [| _; pk |] -> Set.contains pk opaqueParams
                    | _ -> true))
        if not (Set.isEmpty dead) then
            facts <- Set.difference facts dead
            changed <- true
    // The facts are the OUTPUT. Marking happens later, per function, against
    // the body emission is about to lower: the bodies walked here are the
    // pre-transform ones, and node identity does not survive lifting and
    // stamping. Facts key on the PARAMETER, which does.
    paramInRange <- facts
    callArity <- arity
    if System.Environment.GetEnvironmentVariable "FPP_BOUNDS_STATS" = "1" then
        eprintfn "PRECOND: %d facts over %d funcs, %d arrays" (Set.count facts) (List.length funcs) (Map.count globalArrLen)
    ignore bodies

type private LowCtx =
    { LSt : St
      // a Core VarId (param or let) -> its dense LowIR register id
      Regs : Dict<string, int>
      // when lowering a lifted lambda body: the register holding the env
      // pointer (-1 elsewhere). Captured vars load from env+8+4*slot.
      mutable EnvReg : int
      // parallel to register ids (0..NReg-1): each local's wasm type, so the
      // declaration loop emits f64/i64 locals — not everything is a tagged i32
      // word. A scalar f64/i64 kept in a typed local survives an allocation
      // safepoint untouched (the GC never scans a value local), which is what
      // makes unboxed floats in flat arrays / struct fields correct.
      RegTys : Vec<LTy>
      // local `let`-bindings whose value rides UNBOXED in a typed f64/i64 local
      // (var key -> its scalar type). A read re-boxes for the uniform-word
      // contract (box-elim cancels it back in arithmetic); a capture re-boxes
      // into the closure env. Captured mutables are cells, so never listed here.
      VarScalar : Dict<string, LTy>
      /// the KNOWN ref-kind of a local/param whose BINDER told us — a stamped
      /// clone's `v : int` param rides a raw even word (RKRaw), its
      /// `l : Node<...>` param a pointer (RKRef) — while the USE-site scheme is
      /// still the generic `'a` (substBinderTypes substitutes binders only; a
      /// use-site substitution mis-classified refs and broke the self-host).
      /// refKindOfElemC consults this when the expression analysis answers
      /// RKGen, so a stamped body's aggregates get a PRECISE scan map: a raw
      /// int excluded (not chased), a ref included (traced) — instead of the
      /// FK_TAGGED fallback that assumes tagged scalars. Keyed by the actual
      /// STORED representation: locals by their rhs kind, params by the
      /// (substituted) binder scheme.
      VarKind : Dict<string, RefKind>
      /// a variable holding a BY-VALUE struct: field name -> its register.
      /// The value lives in registers, so reading a field is a register read
      /// and nothing is allocated; only a use of the WHOLE value materialises
      /// an object (which is where .NET boxes a struct too).
      StructVars : Dict<string, string * Dict<string, int>>
      // in a generic function: its quantified type-var id -> the register of the
      // hidden witness-pointer param for that type. A generic aggregate reads the
      // element type's witness through here to pick its GC scan map.
      Witness : Dict<int, int>
      /// while emitting a Canon generic class' constructor: the class-param
      /// witness var-ids in declared order (= this ctor's witnessVars). The
      /// class ERecord it builds stores `ctx.Witness[each]` into trailing slots.
      mutable ClassCtorWits : (int * int) list
      /// the destination register of the struct-returning call most recently
      /// LOWERED. A struct binder wants the fields the callee wrote there, not
      /// the object built afterwards for a one-value context — and it cannot
      /// find that register by scanning the lowered statements: argument setup
      /// sits in the same list, so a struct argument that is itself a
      /// struct-returning call reserved its own destination and the scan
      /// picked whichever came first. The call records the register it made;
      /// the outermost call is the last to be constructed, so its value wins.
      mutable SretDst : int option
      /// byref-as-stack-offset: the CURRENT function's eligible byref params
      /// (param var key -> payload), from St.BrParamPay at entry — empty for
      /// lambdas and globals, whose params are never marked
      BrPays : Dict<string, string>
      /// byref-as-stack-offset: statements the ENCLOSING known-function call
      /// runs after the call — the reload of each spilled local and the
      /// `$ssp` release. Pushed by the `$broff` marker lowering, drained by
      /// the call arm.
      mutable BrPost : LStmt list
      /// did any access in this body emit a check? The throw lives ONCE per
      /// function, at the end, and each check branches to it
      mutable OobUsed : bool
      /// in a stamped member with exactly ONE class type param: the register
      /// holding that param's witness. A compare/hash whose operands are generic
      /// fields (EField/EIndex of type `'k`) carries no bare type-var expr for
      /// tyVarIdOfExpr to key on, so it falls back to this unambiguous witness.
      mutable ClassWit : int option
      /// while emitting a lifted lambda body whose env is rooted on the shadow
      /// stack: the stable ADDRESS of the env's root slot (`$roots + $sp@entry`).
      /// Capture reads dereference `[EnvAddr]` so a GC that relocates the env
      /// mid-body is seen — the wasm-local `EnvReg` would go stale. None when the
      /// env is not rooted (no captures, or a top-level function).
      mutable EnvAddr : LExpr option
      /// GC: ref-typed locals rooted on the shadow stack for their scope. Maps a
      /// var key to the STABLE address of its root slot; reads/writes go through
      /// `[addr]` so a collection that relocates the value mid-scope is seen. A
      /// pointer local live across a safepoint (a for-loop's list cursor across
      /// its body's cons alloc, say) would otherwise be left stale in its wasm
      /// local — the collector never scans a wasm local. Only RKRef, non-cell,
      /// non-scalar locals are slotted; the value is a genuine pointer so the
      /// scanner (which skips odd/tagged words) traces it correctly.
      Slotted : Dict<string, LExpr>
      /// GC: generic (RKGen, type-`'a`) variables in scope whose value MIGHT be a
      /// pointer — (value register, its element witness register). A raw 'a rides
      /// an even int the pointer-scanning shadow stack would chase, so these are
      /// rooted CONDITIONALLY (only when the witness refMask says ref) across every
      /// safepoint in scope, and the register is reloaded after. The RKRef case is
      /// unconditional (Slotted); this is its generic-witness sibling.
      mutable ActiveGen : (int * int) list
      /// GC: REASSIGNED generic (`'a`) mutables that hold a ref — (value register,
      /// element witness register, slot-address register). ActiveGen's
      /// snapshot/restore would UNDO their `<-`, so instead each gets a PERSISTENT
      /// witness-conditional shadow-stack slot: pushed once at the binding (only a
      /// ref witness reserves a scanned slot; a raw 'a stays register-only), every
      /// `<-` writes through, every safepoint reloads the register from the
      /// GC-updated slot. The register stays the read home (LGet, no branch).
      mutable SlottedGen : (int * int * int) list
      mutable NReg : int }

/// ctx.Regs read WITHOUT the Dictionary indexer: under the linear
/// self-host the get_Item member call returned garbage at several
/// EMatch/binder sites while dictTryFind at the same keys answered
/// correctly (see the linear-fixpoint arc); every internal read goes
/// through this until that miscompile is found
/// Option.Value WITHOUT the member access: the stamped generic get_Value
/// (like Dictionary's get_Item) returns garbage in some linear self-host
/// contexts — patGenBinders' witOf got 0 instead of the witness register,
/// the 4-byte fixpoint diff. Plain match until the member-call miscompile
/// is found.
let private optGet (o : 'a option) : 'a =
    match o with
    | Some v -> v
    | None -> failwith "optGet: None"

let private regOf (ctx : LowCtx) (k : string) : int =
    // NOT a workaround: `.[k]` is a SEAM DIVERGENCE. Under .NET, Dict is the
    // real Dictionary (an Item indexer exists); under self-host it is the
    // bootstrap RECORD, which has none — the indexer spelling compiled as an
    // array-style read of record fields and answered garbage register ids
    // (the historical "get_Item miscompile"). dictTryFind is the seam
    // surface; use it, never `.[...]`, on bootstrap Dicts.
    match dictTryFind ctx.Regs k with
    | Some i -> i
    | None -> failwith ("regOf: no register for " + k)

let private freshReg (ctx : LowCtx) (k : string) : int =
    match dictTryFind ctx.Regs k with
    | Some id -> id
    | None ->
        let id = ctx.NReg
        dictSet ctx.Regs k id
        vecAdd ctx.RegTys W
        ctx.NReg <- id + 1
        id

let private freshTmpT (ctx : LowCtx) (ty : LTy) : int =
    let id = ctx.NReg
    vecAdd ctx.RegTys ty
    ctx.NReg <- id + 1
    id

let private freshTmp (ctx : LowCtx) : int = freshTmpT ctx W

let private wReg (id : int) : LReg = { Id = id; RTy = W }
let private fReg (id : int) : LReg = { Id = id; RTy = F64 }
let private lReg (id : int) : LReg = { Id = id; RTy = I64 }

// element kinds stored inline as a raw packed scalar (no per-element heap box),
// with (storage machine type, byte width). Since `int`/`bool`/`char` became RAW
// i32 at rest (no tag bit), they are NOT GC-safe as generic word slots — an even
// int reads as a pointer. So they store as inline scalars here, landing in the
// raw scalar prefix (records) / a FK_SCALAR_ARRAY (arrays), which the collector
// skips. float32 stores its 4-byte f32 bits in an i32 slot.
let private storLTy (k : string) : (LTy * int) option =
    // DERIVED from the one primitive table, not a second list of names: the
    // machine type follows from the width and the floatness, and a type with
    // no inline storage form (char, float16) has none here either. An ENUM
    // rides an int.
    match TypeInfo.primitiveOf k with
    | Some s when s.Stored ->
        let lt =
            if s.Float then (if s.Bytes = 8 then F64 else F32)
            elif s.Bytes = 8 then I64
            elif s.Bytes = 2 then I16
            elif s.Bytes = 1 then I8
            else W
        Some (lt, s.Bytes)
    | Some _ -> None
    | None -> if (dictTryFind enumTypeSet k).IsSome then Some (W, 4) else None
// the machine type a pre-store element value rides in before it hits its slot:
// f64/i64 stay wide; a packed narrow int or f32-bits is just an i32 word.
let private storValTy (sty : LTy) : LTy = match sty with F64 -> F64 | I64 -> I64 | F32 -> F32 | _ -> W

// ---- byref-as-stack-offset ------------------------------------------------
//
// A byref is a heap CELL (or a closure VIEW) so that ESCAPES are sound — but
// the common shape escapes nothing: `&local` handed straight to a call whose
// callee only reads and writes through the parameter. For a BLITTABLE
// payload that shape needs no GC object at all: the caller spills the
// local's registers to an `$ssp` scratch slot around the call, passes the
// slot's address TAGGED AS A SCALAR (odd word — invisible to the collector,
// immune to moving), and the callee's access dispatch grows a third arm
// that does raw loads and stores at the offset. `noalloc` for byref code.
//
// Sound because of three restrictions, each load-bearing:
//  * payload BLITTABLE (all-scalar): `$ssp` is unscanned, and a heap ref
//    in an unscanned slot is an untraced edge — stale under mmc even when
//    the pointee survives (the ref-holding version is the POD-frame root
//    mechanism the C backend already uses; wiring it here is the planned
//    second stage).
//  * callee param NON-ESCAPING: its only uses are the two dispatch shapes
//    Lower emits. A stored offset would dangle into reused stack memory.
//  * caller local UNCAPTURED and its view used ONLY as such arguments: an
//    uncaptured local cannot be observed mid-call by anyone but the byref,
//    so spill-around-the-call is indistinguishable from aliasing.

/// payload classification: "#w" (int-family, slot holds the uniform word),
/// "#f64"/"#f32"/"#i64" (raw), or a blittable struct's name. None = not
/// eligible.
let private brPayloadOf (recs : Dict<string, (string * string) list>) (t : Type) : string option =
    match prune t with
    | TCon ("ByRefCell", [ inner ]) ->
        (match prune inner with
         | TCon (tn, []) ->
             (match tn with
              | "float" | "double" -> Some "#f64"
              | "float32" | "single" -> Some "#f32"
              | "int64" | "uint64" -> Some "#i64"
              | "int" | "int32" | "uint32" | "int16" | "uint16"
              | "byte" | "sbyte" | "bool" | "char" | "nativeint" -> Some "#w"
              | _ ->
                  // a struct, blittable when every field (recursively) has a
                  // scalar storage kind — the same rule structAbiOf enforces,
                  // computed here from the DRecord decls because this pass
                  // runs before the St layouts exist
                  let rec blit (n : string) (fuel : int) : bool =
                      fuel > 0
                      && (match dictTryFind recs n with
                          | Some fs ->
                              not (List.isEmpty fs)
                              && fs |> List.forall (fun (_, k) ->
                                     (storLTy k).IsSome || blit k (fuel - 1))
                          | None -> false)
                  if blit tn 8 then Some tn
                  // anything else — a class, a record with ref fields, a
                  // string, a list — is ONE UNIFORM WORD, spilled to a
                  // ROOTED slot the collector traces and updates. "#r" is
                  // the universal fallback, and it is also what a CANONICAL
                  // generic clone's 'a payload rides.
                  else Some "#r")
         | _ -> Some "#r")
    | _ -> None

/// the READ dispatch Lower emits for a byref parameter
let private brReadShape (pk : string * int) (e : Expr) : bool =
    match e with
    | EIf (ETypeTest ("ByRefView", (EVar (v1, _) | EVarI (v1, _, _))),
           EApp (EField ((EVar (v2, _) | EVarI (v2, _, _)), "Get", "ByRefView"), [ _ ]),
           EField ((EVar (v3, _) | EVarI (v3, _, _)), "Value", "ByRefCell")) ->
        (v1.Path, v1.Offset) = pk && (v2.Path, v2.Offset) = pk && (v3.Path, v3.Offset) = pk
    | _ -> false

/// the WRITE dispatch: answers the two rhs COPIES (Lower emits the rhs into
/// both arms)
let private brWriteShape (pk : string * int) (e : Expr) : (Expr * Expr) option =
    match e with
    | EIf (ETypeTest ("ByRefView", (EVar (v1, _) | EVarI (v1, _, _))),
           EApp (EField ((EVar (v2, _) | EVarI (v2, _, _)), "Set", "ByRefView"), [ rhs1 ]),
           EFieldSet ((EVar (v3, _) | EVarI (v3, _, _)), "Value", "ByRefCell", rhs2)) when
          (v1.Path, v1.Offset) = pk && (v2.Path, v2.Offset) = pk && (v3.Path, v3.Offset) = pk ->
        Some (rhs1, rhs2)
    | _ -> None

/// peel a field CHAIN down to a byref read: `(read p).Min.X` answers
/// (p, "Min.X") — the dotted spelling structAbiOf names its leaves in
let private brFieldSpine (e : Expr) : (VarId * string) option =
    let rec peel (acc : string list) (x : Expr) : (VarId * string) option =
        match x with
        | EField (inner, f, _) -> peel (f :: acc) inner
        | EIf (ETypeTest ("ByRefView", (EVar (v1, _) | EVarI (v1, _, _))),
               EApp (EField ((EVar (v2, _) | EVarI (v2, _, _)), "Get", "ByRefView"), [ _ ]),
               EField ((EVar (v3, _) | EVarI (v3, _, _)), "Value", "ByRefCell")) when
              key v1 = key v2 && key v2 = key v3 && not (List.isEmpty acc) ->
            Some (v1, String.concat "." acc)
        | _ -> None
    peel [] e

/// the param's CURRENT value: a rooted param reads through its shadow-stack
/// slot (the raw register goes stale across safepoints — the collector moves
/// a cell and only the slot is updated); an unrooted one reads its register
let private brParamVal (ctx : LowCtx) (pv : VarId) (pReg : int) : LExpr =
    match dictTryFind ctx.Slotted (key pv) with
    | Some sa -> LLoad (W, sa, 0)
    | None -> LGet (wReg pReg)

/// the param aliased to a fresh register, so re-lowering the shape cannot
/// re-fire the interception arm
let private brAliasSub (pk : string) (aliasV : VarId) (e : Expr) : Expr =
    let rec sub (x : Expr) : Expr =
        match x with
        | EVar (w, sc) when key w = pk -> EVar (aliasV, sc)
        | EVarI (w, sc, _) when key w = pk -> EVar (aliasV, sc)
        | other -> mapChildren sub other
    sub e

/// every use of `pk` in the body is one of the two dispatch shapes, or a
/// FORWARD: the bare param as a direct argument at a position `fwdOk`
/// blesses (another eligible byref param of equal payload — the value is
/// already a cell, a view or an offset, all of which the receiver
/// dispatches on, so forwarding needs no spill). A bare struct-payload
/// read materialises, which is allowed — the arm handles it.
let private brParamOk (fwdOk : Expr -> int -> bool) (pk : string * int) (body : Expr) : bool =
    let rec ok (e : Expr) : bool =
        if brReadShape pk e then true
        else
            match brWriteShape pk e with
            | Some (r1, r2) -> ok r1 && ok r2
            | None ->
                match e with
                | EApp (((EVar _ | EVarI _) as fe), args) ->
                    let bad = vecNew<bool> ()
                    vecAdd bad false
                    (if not (ok fe) then vecSet bad 0 true)
                    args
                    |> List.iteri (fun i a ->
                        match a with
                        | (EVar (v, _) | EVarI (v, _, _)) when (v.Path, v.Offset) = pk ->
                            if not (fwdOk fe i) then vecSet bad 0 true
                        | _ -> if not (ok a) then vecSet bad 0 true)
                    not (vecGet bad 0)
                | EVar (v, _) | EVarI (v, _, _) when (v.Path, v.Offset) = pk -> false
                | _ ->
                    let bad = vecNew<bool> ()
                    vecAdd bad false
                    mapChildren (fun c -> (if not (ok c) then vecSet bad 0 true); c) e |> ignore
                    not (vecGet bad 0)
    ok body

/// The whole pass: callee eligibility, then the caller rewrite. Answers the
/// rewritten decls and the param-key -> payload map for the callee arms.
/// v1 payload: the int family only ("#w" — the slot holds the uniform word,
/// so both dispatch arms agree without conversion); floats and structs join
/// on typed registers and follow in the next slice.


/// the zero of a machine type. An f32 has no constant of its own in the IR —
/// it is the f64 zero demoted, which folds to `f32.const 0` on the way out.
let private zeroOfTy (ty : LTy) : LExpr =
    match ty with
    | F64 -> LConstF 0.0
    | I64 -> LConstL 0L
    | F32 -> LPrim (DemF, [ LConstF 0.0 ])
    | _ -> LConstW 0

/// the descriptor code for a field of this declared type. 0 is a REFERENCE
/// what a NAME is, as facts rather than as a verdict: the language's primitive
/// table, plus the one thing only the backend knows — that this name is an
/// ENUM, which rides an int and still compares structurally.
let private scalarDescOf (n : string) : TypeInfo.ScalarDesc option =
    match TypeInfo.primitiveOf n with
    | Some s -> Some s
    | None ->
        if (dictTryFind enumTypeSet n).IsSome then
            Some { TypeInfo.Bytes = 4; TypeInfo.Signed = true; TypeInfo.Float = false
                   TypeInfo.BoxKind = 0; TypeInfo.Enum = true; TypeInfo.Stored = true
                   TypeInfo.Numeric = true }
        else None

/// (the walkers recurse); everything else names a width and a signedness, so
/// an inline slot is compared, tested and hashed as the value it holds rather
/// than as raw words.
let private descKindOf (ty : string) : int = TypeInfo.loadKindOf (scalarDescOf ty)
// resolve an array-element KIND through the newtype collapse: a collapsed
// single-field record IS its field, so `F1[]` (F1 = { V : float32 }) stores
// PACKED float32 — which is what lets Array.pin + zero-copy views alias real
// scalar data (matching the wasm-GC backend's packed representations).
let rec private storKindRes (st : St) (k : string) : string =
    match dictTryFind st.Collapse k with
    | Some f ->
        (match dictTryFind st.RecFieldTypes k with
         | Some fs ->
             (match fs |> List.tryPick (fun (n, t) -> if n = f then Some t else None) with
              | Some t when t <> k -> storKindRes st t
              | _ -> k)
         | None -> k)
    | None -> k
let private storShape (k : string) : string = "sa:" + k

// an array whose element is an ALL-SCALAR inline record stores the elements
// contiguously and HEADERLESS (`[tag][len][fields][fields]…`): element i's
// fields sit at ARRHDR + i*stride, stride = the record's field bytes (size-HDR),
// and a field at record-offset off is at +(off-HDR). No per-element box or
// header, GC-invisible (a scalar array). Returns (field layout, stride). Mixed
// (ref-holding) element records need a per-element ref-map — not yet.
let private ARRHDR = HDR + 4

/// A POINTER is one `nativeint` — the single place the target's pointer width
/// is spelled, so a 64-bit target changes here rather than in every layout.
let private PTRW = 4

/// A resolver from a type name to a [<Struct>] record's declared fields, or
/// None for anything that is NOT a struct: the presence of an entry IS the
/// value-vs-reference distinction (`St.RecFieldTys` is [<Struct>]-only).
type private LayRes = string -> (string * string) list option

/// The fields of `ty` when a value of it is laid out INLINE, else None.
/// A [<Struct>] record always inlines — this is interop surface, not an
/// optimisation: `{ Lo : V2d; Hi : V2d }` has to be the 32 contiguous bytes C
/// gives the same declaration, or a struct handed to C is a different type than
/// the one C reads. The single exception is a BARE type-variable field, whose
/// runtime value may be a raw scalar or a pointer; no static layout describes
/// both, so such a record stays a reference.
let rec private layInlineFields (resolve : LayRes) (depth : int) (ty : string) : (string * string) list option =
    if depth > 16 then None                 // a value type cannot contain itself
    else
        match resolve ty with
        | Some fs when not (List.isEmpty fs)
                       && fs |> List.forall (fun (_, t) ->
                            not (t.StartsWith "'") && not (t.StartsWith "#") && t <> ""
                            && ((storLTy t).IsSome || (resolve t).IsNone
                                || (layInlineFields resolve (depth + 1) t).IsSome)) -> Some fs
        | _ -> None

/// (size, alignment) of a value of this declared type: a scalar is its own
/// width, an inline struct is its fields laid out sequentially, anything else
/// is one pointer.
let rec private laySizeAlign (resolve : LayRes) (depth : int) (ty : string) : int * int =
    match storLTy ty with
    | Some (_, w) -> (w, w)
    | None ->
        match layInlineFields resolve depth ty with
        | Some fs ->
            let mutable off = 0
            let mutable al = 1
            for (_, ft) in fs do
                let (fsz, fal) = laySizeAlign resolve (depth + 1) ft
                off <- ((off + fal - 1) / fal) * fal + fsz
                if fal > al then al <- fal
            (((off + al - 1) / al) * al, al)
        | None -> (PTRW, PTRW)

/// every scalar-or-pointer LEAF of a field list, at absolute offsets starting
/// from `baseOff`, with inline struct fields expanded in place. The GC tracer
/// and the structural walkers both need the leaves, not the declared fields:
/// a nested struct holding a string contributes a reference at ITS offset.
/// Alignment is RELATIVE to the record's own start, never to the absolute
/// address: the header is 4 bytes, so a record begins at a 4-aligned offset and
/// its first double sits at HDR+0 — aligning the absolute offset instead pushes
/// that double to 8 and every later leaf drifts. On a struct ending in one
/// reference that drift put the first ref exactly on `size/4`, which is the
/// value that means "no references at all", and a struct holding a string was
/// packed into an array as if it held none.
let rec private layLeavesAt (resolve : LayRes) (depth : int) (baseOff : int) (fs : (string * string) list) : (int * string) list =
    let acc = vecNew<int * string> ()
    let mutable rel = 0
    for (_, ft) in fs do
        let (fsz, fal) = laySizeAlign resolve depth ft
        rel <- ((rel + fal - 1) / fal) * fal
        (match layInlineFields resolve depth ft with
         | Some inner -> for it in layLeavesAt resolve (depth + 1) (baseOff + rel) inner do vecAdd acc it
         | None -> vecAdd acc (baseOff + rel, ft))
        rel <- rel + fsz
    vecToList acc

/// the inline layout of a field list, in DECLARATION order: a scalar sits at a
/// multiple of its own width, an inline struct at a multiple of ITS alignment,
/// a reference field takes one pointer, and the size rounds up to the widest
/// member so an ARRAY of the record strides the way C says. The order is not
/// cosmetic — the structural comparator walks an object's WORDS, so a layout
/// that hoisted the scalars in front of the references made `compare` disagree
/// with the field order the source declares, and with a hand-written instance.
/// `firstRefWord` is the word index of the first reference LEAF (the whole size
/// in words when there is none, which is what marks an all-value record
/// packable as an array element).
let private layoutDeclWith (resolve : LayRes) (fs : (string * string) list) : Dict<string, int * string> * int * int =
    let m = dictNew<string, int * string> ()
    let align (o : int) (a : int) = ((o + a - 1) / a) * a
    let maxA = fs |> List.fold (fun acc (_, ty) -> max acc (snd (laySizeAlign resolve 0 ty))) 1
    let mutable off = HDR
    for (fnm, ty) in fs do
        let (w, a) = laySizeAlign resolve 0 ty
        off <- HDR + align (off - HDR) a
        dictSet m fnm (off, ty)
        off <- off + w
    let size = HDR + align (off - HDR) maxA
    // a nested struct's OWN reference fields count, so the scan start comes
    // from the leaves rather than from the declared fields
    let refLeaves =
        layLeavesAt resolve 0 HDR fs
        |> List.filter (fun (_, ty) -> (storLTy ty).IsNone && (layInlineFields resolve 0 ty).IsNone)
    let firstRef = refLeaves |> List.fold (fun acc (o, _) -> if acc < 0 || o < acc then o else acc) (0 - 1)
    (m, size, (if firstRef < 0 then size / 4 else firstRef / 4))

/// the byte offsets of an inline layout's reference LEAVES, ascending
/// The ONE construction of TypeInfo's view onto this backend's tables — used
/// by the comparers, the walkers and the FPP_TICHECK cross-check alike. Kept
/// in a single place on purpose: a second construction is a second answer, and
/// two answers is the disease TypeInfo exists to cure.
/// The descriptor reads `RecPod` DIRECTLY and must keep doing so. The lazy
/// accessor `podOf` falls back to `podSynth`, which MUTATES — it writes the
/// synthesized layout into RecPod — so deriving a descriptor would CREATE
/// layout entries as a side effect, in an order that depends on which types a
/// pass happens to ask about first. Measured: routing the descriptor through
/// it broke the self-host fixpoint (stage-0 and stage-1 differed before the
/// first function) while changing no answer — the 87 StructTuple disagreements
/// stayed 87, because podSynth refuses exactly those types anyway.
///
/// So "reading a lazily-populated table directly" is a real hazard here, and
/// calling the accessor is a worse one. What the descriptor needs is a PURE
/// view of the layout; see PLAN-TYPEINFO.md.

let private typeInfoEnvOf (st : St) : TypeInfo.LayoutEnv =
    // PURE, and covering both sources. `RecPod` is filled EAGERLY for declared
    // records, so reading it is fine; only StructTuple names are synthesized
    // lazily, and for those the structural field list plus `layoutDeclWith`
    // gives the same answer without calling the synthesizer — which MUTATES
    // (it writes into RecPod), and routing derivation through it made the
    // result order-dependent and broke the self-host fixpoint.
    { Layout =
        (fun n ->
            match dictTryFind st.RecPod n with
            | Some (m, size, _) -> Some (dictPairs m |> List.map (fun (f, (o, t)) -> (f, o, t)), size)
            | None ->
                match layInlineFields (fun k -> dictTryFind st.RecFieldTys k) 0 n with
                | Some fs ->
                    let (m, size, _) = layoutDeclWith (fun k -> dictTryFind st.RecFieldTys k) fs
                    Some (dictPairs m |> List.map (fun (f, (o, t)) -> (f, o, t)), size)
                | None -> None)
      FieldTypes = (fun n -> dictTryFind st.RecFieldTypes n)
      UnionCases = (fun n ->
            match dictTryFind st.UnionFlat n with
            | Some cases ->
                Some (cases |> List.map (fun (cn, _) ->
                        cn, (match dictTryFind st.RecFieldTypes cn with Some fs -> fs | None -> [])))
            | None -> None)
      Cid = (fun n -> match dictTryFind st.ClassId n with Some c -> c | None -> 0)
      ScalarWidth = (fun n -> match storLTy n with
                              | Some (F64, _) -> Some (8, true)
                              | Some (I64, _) -> Some (8, true)
                              | Some (I16, _) -> Some (2, false)
                              | Some (I8, _) -> Some (1, false)
                              | Some _ -> Some (4, false)
                              | None -> None)
      Args = (fun n ->
            let i = n.IndexOf "$<"
            if i <= 0 || not (n.EndsWith ">") then []
            else (n.Substring (i + 2, n.Length - i - 3)).Split '.' |> Array.toList)
      ByValue = (fun n ->
            match layInlineFields (fun k -> dictTryFind st.RecFieldTys k) 0 n with
            | Some _ -> Some (laySizeAlign (fun k -> dictTryFind st.RecFieldTys k) 0 n)
            | None -> None)
      Header = HDR }

let private typeInfoScalarOf (_st : St) (n : string) : TypeInfo.ScalarDesc option = scalarDescOf n

/// THE COLLECTOR'S REF MAP: the byte offsets of an inline layout's POINTER
/// words. Derived from the same field list the comparers walk, not from a
/// second splice of its own — the collector and the comparers disagreeing
/// about what an object contains is the shape of every heap-GC regression this
/// arc began with. A slot is a pointer exactly when it has no load kind, which
/// is to say it is not a scalar with an inline storage form.
///
/// Verified equal to the splice it replaced on every pod shape of the
/// self-hosting compiler before the switch (FPP_TICHECK, 40 of 40) — and that
/// comparison is what turned up the bug that made them differ.
let private podRefOffsOf (st : St) (layout : Dict<string, int * string>) : int list =
    TypeInfo.fieldsOfLayout (typeInfoEnvOf st)
        (dictPairs layout |> List.map (fun (f, (o, t)) -> (f, o, t)))
    |> List.filter (fun (sl : TypeInfo.Slot) -> TypeInfo.loadKindOf (scalarDescOf sl.Ty) = 0)
    |> List.map (fun (sl : TypeInfo.Slot) -> sl.Offset)

/// the (offset, leaf type) pairs an inline layout is MADE of, ascending: what
/// a bulk copy of the value moves. A nested struct field expands to its own
/// leaves, so copying `{ Lo : V2d; Hi : V2d }` moves four doubles rather than
/// asking for the storage type of `V2d` and finding none.
let private podLayoutLeaves (st : St) (layout : Dict<string, int * string>) : (int * string) list =
    // the SHARED splice — this was a third private copy of it, beside podTid's
    // and the comparers'. Three derivations of the same question is how the
    // first two drifted.
    TypeInfo.fieldsOfLayout (typeInfoEnvOf st)
        (dictPairs layout |> List.map (fun (f, (o, t)) -> (f, o, t)))
    |> List.map (fun (sl : TypeInfo.Slot) -> sl.Offset, sl.Ty)

/// THE KEYSTONE (PLAN-TYPEINFO stage 3): build the runtime descriptor table —
/// ONE record per TYPE — and the tid -> descriptor index that resolves an
/// object's header to it.
///
/// Until now no object could name its own type. The header carries a `tid`,
/// which is interned per shape PATTERN: one type owns several (the ref-mask
/// variants of the same record), and unrelated types share one (every
/// two-word all-ref tuple). So every question that is really about the TYPE —
/// what are its fields, its class id, its generic arguments — had to be
/// answered by some other table keyed some other way, and those tables drifted
/// apart. This is the indirection that ends that: header -> tid -> descriptor,
/// and the descriptor IS the type.
///
/// A descriptor is identified BY ITS ADDRESS. The pool is STATIC runtime
/// memory (`g_typeinfo` in the shim), not a collected array, so an address
/// stays valid — which is what lets a descriptor pointer be threaded into
/// generic code and stored inside another descriptor. Here, where there is no
/// address yet, a "pointer" is the word INDEX its record starts at; emission
/// turns index `i` into `base + 4*i`, with 0 staying 0 for "none".
///
/// Returns (tid, descriptor index) pairs and the flat data, each word tagged
/// with whether it is such a POINTER (and so needs the base added at startup)
/// or a plain value.
let private buildTypeInfo (st : St) (internName : string -> int) (typeId : string -> int)
                          (vtRowOf : int -> int list)
                          : (int * int) list * (bool * int) list * Dict<string, int> =
    let env = typeInfoEnvOf st
    let scalarOf = typeInfoScalarOf st
    let data = vecNew<bool * int> ()
    let idxOf = dictNew<string, int> ()
    let lit (i : int) (v : int) : unit = vecSet data i (false, v)
    let ptr (i : int) (v : int) : unit = vecSet data i (true, v)
    let blank () : int =
        let i = vecLen data
        for _j in 0 .. TypeInfo.TI_WORDS - 1 do vecAdd data (false, 0)
        i
    // index 0 is reserved as "no type", and it is a WHOLE zero RECORD, not a
    // single zero word: a reader that lands on it must see zero in every
    // field. With one word, `cid` at index 0 would have read word 7 of the
    // first real descriptor — an unmapped shape would have answered with some
    // other type's class id.
    //
    // The records after it are the ones WITNESS SITES already reserved while
    // functions were being emitted: their addresses are baked into the code,
    // so their indices are fixed and only their CONTENTS are written here,
    // once every layout is final.
    for _j in 0 .. st.TiReqNext - 1 do vecAdd data (false, 0)
    // ...except its NAME: a witness with no type answers "obj", which is what
    // entry 0 of the old type-name table said. Keeping that answer here is
    // what lets `typeName` read one mechanism with no special case.
    lit TypeInfo.TIW_NAME (internName "obj")
    // THE VTABLE ROWS, shared by content. A class' row is NSlots words and
    // almost all of them are the same row: 442 classes of the self-hosting
    // compiler have 90 distinct rows, and the matrix they replace was
    // 442 x 350 words of heap for 1134 nonzero entries.
    let rowIdx = dictNew<string, int> ()
    let rowOfCid = dictNew<int, int> ()
    let vtRowIndex (cid : int) : int =
        match dictTryFind rowOfCid cid with
        | Some i -> i
        | None ->
            let row = vtRowOf cid
            let key = row |> List.map (fun w -> string w) |> String.concat ","
            let i =
                match dictTryFind rowIdx key with
                | Some j -> j
                | None ->
                    let at = vecLen data
                    for w in row do vecAdd data (false, w)
                    dictSet rowIdx key at
                    at
            dictSet rowOfCid cid i
            i
    // ...and it dispatches through a ZERO row, so a call on a type nothing
    // knows reads 0 — the answer an empty matrix row gave.
    ptr TypeInfo.TIW_VTABLE (vtRowIndex 0)
    let rec tiOf (depth : int) (name : string) : int =
        match dictTryFind idxOf name with
        | Some i -> i
        | None when depth > 24 -> 0
        | None ->
            let ti = TypeInfo.derive env scalarOf name
            let idx = blank ()
            // claim the index BEFORE describing the children: a type that
            // reaches itself through a field — a list, a tree, any recursive
            // union — would otherwise recurse forever
            dictSet idxOf name idx
            let runOf (xs : (bool * int) list) : int =
                if List.isEmpty xs then 0
                else
                    let at = vecLen data
                    for x in xs do vecAdd data x
                    at
            // the children are described FIRST and appended after this record,
            // so the runs are only laid down once their contents exist
            let fieldKids = ti.Fields |> List.collect (fun f -> [ (false, f.Offset); (true, tiOf (depth + 1) f.Ty) ])
            let argKids = ti.Args |> List.map (fun a -> (true, tiOf (depth + 1) a))
            let fieldRun = runOf fieldKids
            let argRun = runOf argKids
            // words 0/1 are the VALUE form — this is the value witness the
            // generic ABI reads; the object's own footprint gets its own words
            lit (idx + TypeInfo.TIW_SIZE) ti.ValSize
            lit (idx + TypeInfo.TIW_ALIGN) ti.ValAlign
            lit (idx + TypeInfo.TIW_OBJSIZE) ti.Size
            lit (idx + TypeInfo.TIW_OBJALIGN) ti.Align
            lit (idx + TypeInfo.TIW_REFMASK) (TypeInfo.refMaskOfKind ti.Kind)
            lit (idx + TypeInfo.TIW_CMPKIND) ti.CmpKind
            // the NAME id, at the offset a value witness carries it: this is
            // what makes the descriptor readable BY the witness ABI, and it is
            // why the table is built before the name table is sized.
            lit (idx + TypeInfo.TIW_TYID) (typeId name)
            lit (idx + TypeInfo.TIW_KIND) (TypeInfo.kindCode ti.Kind)
            lit (idx + TypeInfo.TIW_SCALARKIND) ti.ScalarKind
            lit (idx + TypeInfo.TIW_LOADKIND) ti.LoadKind
            lit (idx + TypeInfo.TIW_INLINE) (if ti.Inline then 1 else 0)
            lit (idx + TypeInfo.TIW_CID) ti.Cid
            ptr (idx + TypeInfo.TIW_VTABLE) (vtRowIndex ti.Cid)
            lit (idx + TypeInfo.TIW_NAME) (internName name)
            lit (idx + TypeInfo.TIW_NFIELDS) (List.length ti.Fields)
            ptr (idx + TypeInfo.TIW_FIELDS) fieldRun
            lit (idx + TypeInfo.TIW_NARGS) (List.length ti.Args)
            ptr (idx + TypeInfo.TIW_ARGS) argRun
            idx
    // a class id names a type; take the first name that claims it
    let nameOfCid = dictNew<int, string> ()
    for nm, c in dictPairs st.ClassId do
        if (dictTryFind nameOfCid c).IsNone then dictSet nameOfCid c nm
    let cidIdx = dictNew<int, int> ()
    let idxForCid (c : int) : int =
        match dictTryFind cidIdx c with
        | Some i -> i
        | None ->
            let i =
                match dictTryFind nameOfCid c with
                | Some nm ->
                    let i = tiOf 0 nm
                    let (_, dc) = vecGet data (i + TypeInfo.TIW_CID)
                    if dc = c then i
                    elif dc = 0 then (lit (i + TypeInfo.TIW_CID) c; i)
                    else
                        // two names claiming one class id: give the tid its own
                        // record rather than overwriting the other type's
                        let j = blank ()
                        lit (j + TypeInfo.TIW_CID) c
                        lit (j + TypeInfo.TIW_KIND) (TypeInfo.kindCode TypeInfo.KOpaque)
                        j
                | None ->
                    // a BUILT-IN family (lists, arrays, …) has a class id but no
                    // declared type to derive from. It still gets a descriptor,
                    // so every object answers through ONE mechanism and no
                    // reader needs a special case for the builtins.
                    let j = blank ()
                    lit (j + TypeInfo.TIW_CID) c
                    lit (j + TypeInfo.TIW_KIND) (TypeInfo.kindCode TypeInfo.KOpaque)
                    j
            dictSet cidIdx c i
            i
    let pairs = vecNew<int * int> ()
    for tid, cid in vecToList st.TidCid do
        vecAdd pairs (tid, idxForCid cid)
    // EVERY NAMED WITNESS gets a descriptor too, not only every allocated
    // shape: a witness now carries a pointer to one, and a generic body reads
    // its type's fields and arguments through it. `TypeIds` is exactly the set
    // of names some witness was interned for.
    for nm, _ in dictPairs st.TypeIds do tiOf 0 nm |> ignore
    // FILL THE WITNESS RECORDS. The first four words are the SITE's — what is
    // in that slot — and every other word is the TYPE's, copied from its own
    // descriptor. So a generic body reading its parameter's witness reads a
    // full type: its fields, its generic arguments, its name.
    let nameOfTyId = dictNew<int, string> ()
    for nm, i in dictPairs st.TypeIds do
        if (dictTryFind nameOfTyId i).IsNone then dictSet nameOfTyId i nm
    for i, size, align, refMask, cmpKind, tyId in vecToList st.TiReqData do
        lit (i + TypeInfo.TIW_SIZE) size
        lit (i + TypeInfo.TIW_ALIGN) align
        lit (i + TypeInfo.TIW_REFMASK) refMask
        lit (i + TypeInfo.TIW_CMPKIND) cmpKind
        let nm = match dictTryFind nameOfTyId tyId with Some n -> n | None -> ""
        if nm = "" then
            // a witness the compiler could not name: it still answers "obj",
            // which is what type-id 0 used to mean
            lit (i + TypeInfo.TIW_NAME) (internName "obj")
            lit (i + TypeInfo.TIW_KIND) (TypeInfo.kindCode TypeInfo.KOpaque)
            ptr (i + TypeInfo.TIW_VTABLE) (vtRowIndex 0)
        else
            let src = tiOf 0 nm
            let copy (w : int) = lit (i + w) (let (_, v) = vecGet data (src + w) in v)
            let copyPtr (w : int) = ptr (i + w) (let (_, v) = vecGet data (src + w) in v)
            copy TypeInfo.TIW_TYID
            copy TypeInfo.TIW_KIND
            copy TypeInfo.TIW_SCALARKIND
            copy TypeInfo.TIW_LOADKIND
            copy TypeInfo.TIW_INLINE
            copy TypeInfo.TIW_NAME
            copy TypeInfo.TIW_NFIELDS
            copy TypeInfo.TIW_NARGS
            copy TypeInfo.TIW_OBJSIZE
            copy TypeInfo.TIW_OBJALIGN
            copyPtr TypeInfo.TIW_FIELDS
            copyPtr TypeInfo.TIW_ARGS
            // a BOXED scalar in this slot is a box, and a box has its own class
            // id — the one `:?` already tests against. The type's own cid would
            // describe something that is not what the slot holds.
            let k = scalarKindOf nm
            let cid = let (_, v) = vecGet data (src + TypeInfo.TIW_CID) in v
            let cidHere = if refMask = 1 && k > 0 then CID_BOX_BASE + k else cid
            lit (i + TypeInfo.TIW_CID) cidHere
            ptr (i + TypeInfo.TIW_VTABLE) (vtRowIndex cidHere)
    vecToList pairs, vecToList data, idxOf

/// how one LEAF of an inline layout is moved: (storage type, register type,
/// is-a-reference). A scalar rides its own width; anything else — a string, an
/// option, a nested reference — is ONE uniform word, which the pod builder
/// roots across its allocation. Asking `storLTy` alone and unwrapping it
/// CRASHED the compiler on every inline struct holding a reference (an
/// `optGet: None` naming a load, nowhere near the declaration —
/// ~/claude/fpp-base-snags.md #40 and #41).
let private podLeafTy (ity : string) : LTy * LTy * bool =
    match storLTy ity with
    | Some (isty, _) -> (isty, storValTy isty, false)
    | None -> (W, W, true)

/// the layout resolver for a program: struct records resolve to their fields
let private layResOf (st : St) : LayRes = fun n -> dictTryFind st.RecFieldTys n

/// the type-id of an inline record. FK_TAGGED can only say "every word from N
/// on is a reference", so a record whose references are not a contiguous
/// SUFFIX — declaration order puts them wherever the author wrote them —
/// carries the explicit ref-offset map instead.
let private podTid (st : St) (key : string) (layout : Dict<string, int * string>) (size : int) (firstRefWord : int) : int =
    let refs = podRefOffsOf st layout
    let suffix = List.init (size / 4 - firstRefWord) (fun k -> 4 * (firstRefWord + k))
    let known = (dictTryFind st.Tids key).IsSome
    let t =
        if List.isEmpty refs || refs = suffix then gcTid st key size FK_TAGGED firstRefWord
        else gcTidRef st key size refs
    // No second field table here any more. The runtime walkers read the TYPE'S
    // descriptor, which carries this same splice — they used to read a per-tid
    // copy built right here, and one copy of a fact is the point.
    if not known && System.Environment.GetEnvironmentVariable "FPP_DESCDBG" = "1" then
        let entries =
            TypeInfo.fieldsOfLayout (typeInfoEnvOf st)
                (dictPairs layout |> List.map (fun (f, (o, t)) -> (f, o, t)))
            |> List.map (fun (sl : TypeInfo.Slot) -> sl.Offset, descKindOf sl.Ty)
        eprintfn "DESC %s tid=%d size=%d entries=[%s]" key t size
            (entries |> List.map (fun (o, k) -> string o + ":" + string k) |> String.concat " ")
    t

let private podArrOf (st : St) (kind : string) : (Dict<string, int * string> * int) option =
    match dictTryFind st.RecPod kind with
    | Some (layout, size, firstRefWord) when firstRefWord = size / 4 -> Some (layout, size - HDR)
    | _ -> None
// A record name that NO decl declared: a Canon (unstamped) body builds
// `StructTuple2$<Node$<Index.ElementOperation$<#42>>.bool>`, while every stamped
// twin of it IS registered, with the scalars-first inline layout. The name
// spells out each component's type, so the same rule reproduces the twin's
// offsets exactly. Without this the generic constructor wrote Item1 at HDR+0
// where the stamped reader reads Item2 — the adaptive enumerator's
// `let struct(n, deep) = x.Head` then bound n to the BOOL, and CurrentNode
// became 1.
let private podSynth (st : St) (name : string) : (Dict<string, int * string> * int * int) option =
    let i = name.IndexOf "$<"
    if not (name.StartsWith "StructTuple") || i <= 0 || not (name.EndsWith ">") then None
    else
        let inner = name.Substring (i + 2, name.Length - i - 3)
        let args = vecNew<string> ()
        let mutable depth = 0
        let mutable start = 0
        for k in 0 .. inner.Length - 1 do
            let c = inner.[k]
            if c = '<' then depth <- depth + 1
            elif c = '>' then depth <- depth - 1
            elif c = '.' && depth = 0 then
                vecAdd args (inner.Substring (start, k - start))
                start <- k + 1
        vecAdd args (inner.Substring (start, inner.Length - start))
        let fs = vecToList args |> List.mapi (fun k ty -> ("Item" + string (k + 1)), ty)
        // a BARE type variable's scalar-ness is not decidable from the name, so
        // such a tuple stays on the uniform word path — the same call the
        // registration loop makes for a `'a` field.
        if List.length fs < 2 || fs |> List.exists (fun (_, ty) -> ty.StartsWith "#" || ty.StartsWith "'" || ty = "") then None
        else
            if fs |> List.forall (fun (_, ty) -> (storLTy ty).IsNone) then None
            else
                let (m, size, firstRefWord) = layoutDeclWith (layResOf st) fs
                dictSet st.RecFields name (fs |> List.map fst)
                dictSet st.RecFieldTypes name fs
                dictSet st.RecPod name (m, size, firstRefWord)
                Some (m, size, firstRefWord)

/// the inline layout of a record name, synthesizing an unregistered struct
/// tuple's (podSynth) so a Canon body and its stamped twins agree on offsets.
/// the inline layout of a union case, when it has one. `$tag` is field 0, the
/// payload slots are `Item1…` — the same shape a record layout has, so the
/// same builder, the same tid interning and the same field emitters serve it.
let private casePodOf (st : St) (case : string) : (Dict<string, int * string> * int * int) option =
    dictTryFind st.CasePod case

let private podOf (st : St) (name : string) : (Dict<string, int * string> * int * int) option =
    match dictTryFind st.RecPod name with
    | Some v -> Some v
    | None -> podSynth st name

let private regNm (r : LReg) : string = "$r" + string r.Id
// the class-id descriptor for a record type / a union case's union; -1 for an
// undeclared name (a value no type test looks for)
let private cidRec (st : St) (name : string) : int = match dictTryFind st.ClassId name with Some c -> c | None -> 0 - 1

// a field's slot index in its owner's layout, resolving a stamped subclass
// (which owns no field names) through the base it was stamped from.
let rec private recFieldIdxOpt (st : St) (owner : string) (fname : string) : int option =
    let viaBase () = match dictTryFind st.RecBase owner with Some b when b <> owner -> recFieldIdxOpt st b fname | _ -> None
    match dictTryFind st.RecFields owner with
    | Some order -> (match List.tryFindIndex (fun x -> x = fname) order with Some i -> Some i | None -> viaBase ())
    | None -> viaBase ()

let rec private recFieldIdx (st : St) (owner : string) (fname : string) : int =
    match recFieldIdxOpt st owner fname with Some i -> i | None -> 0

// the slot index with LOST-OWNER recovery: an unresolved owner falls back to
// the field NAME when exactly one record declares it. Anything else answers
// None — the ACCESS SITE then compiles to a warned, localized trap, never
// the old silent index 0 (which compiled `sch.Body` as a Quantified read
// and made the self-hosted keep/witOf lie; a whole-function gap was tried
// and too blunt — it stubbed RunGenerators for a `.Message` in a catch arm
// the self-compile never runs).
let private recFieldIdxE (st : St) (owner : string) (fname : string) : int option =
    match recFieldIdxOpt st owner fname with
    | Some i -> Some i
    | None ->
        // several owners are still UNAMBIGUOUS when they all place the field
        // at the same slot (Scheme and its stamped copies) — the read is
        // position-based, so any of them yields the same load
        match dictTryFind st.FieldOwnerOf fname with
        | Some owners ->
            (match owners |> List.choose (fun o -> recFieldIdxOpt st o fname) |> List.distinct with
             | [ i ] -> Some i
             | _ -> None)
        | None -> None

// a field's declared type, resolving a stamped subclass through its base — the
// subclass has no RecFieldTypes of its own, so a mutable scalar field (`&int`)
// would otherwise miss its RAW cell-content kind and be mishandled as a pointer.
let rec private recFieldTy (st : St) (owner : string) (fname : string) : string option =
    let viaBase () = match dictTryFind st.RecBase owner with Some b when b <> owner -> recFieldTy st b fname | _ -> None
    match dictTryFind st.RecFieldTypes owner with
    | Some fs -> (match fs |> List.tryPick (fun (fn, ty) -> if fn = fname then Some ty else None) with Some ty -> Some ty | None -> viaBase ())
    | None -> viaBase ()

// a class' fields in DECLARED order, resolving a stamped subclass through the
// base it was stamped from — the subclass owns no field names of its own, so
// its RecFields is empty and a construction that used it would store NO fields,
// leaving every slot uninitialised (a `'k[]` field then reads a garbage array).
let rec private recFieldsOf (st : St) (owner : string) : string list =
    match dictTryFind st.RecFields owner with
    | Some o when not (List.isEmpty o) -> o
    | _ -> (match dictTryFind st.RecBase owner with Some b when b <> owner -> recFieldsOf st b | _ -> [])

// the field order a `new`/`with` uses. A stamped SUBCLASS (has a RecBase entry)
// resolves through its base; anything else keeps the exact prior behaviour, so
// only subclass construction — previously storing zero fields — changes.
let private ctorOrder (st : St) (name : string) (provided : string list) : string list =
    match dictTryFind st.RecBase name with
    | Some _ -> (match recFieldsOf st name with [] -> provided | o -> o)
    | None -> (match dictTryFind st.RecFields name with Some o -> o | None -> provided)
let private cidCase (st : St) (case : string) : int = match dictTryFind st.CaseClass case with Some c -> c | None -> 0 - 1
// the class-id a `:? T` / `:?>` looks for. An instantiated name tests its
// erased head (the header carries no type arguments); an unknown name yields
// -1, which no object header holds, so the test is a safe false.
/// Is a case's TAG enough to identify it, without the class-id test in front?
/// Tags are numbered PER class-id group, so two cases of one union in different
/// groups can carry the same tag — that is what the cid test is for. When every
/// case of the union sits in ONE group the tag is already unique, and the
/// scrutinee of the match is statically that union, so the test is dead weight:
/// nine instructions (header load, shift, table index, load, compare, branch)
/// per case test, in the hottest code a functional program has.
let private caseTagUnique (st : St) (case : string) : bool =
    match dictPairs st.UnionFlat
          |> List.tryPick (fun (_, cs) -> if cs |> List.exists (fun (c, _) -> c = case) then Some cs else None) with
    | Some cs -> (cs |> List.map (fun (c, _) -> cidCase st c) |> List.distinct |> List.length) = 1
    | None -> false

let private typeTestCid (st : St) (tn0 : string) : int =
    let tn = if tn0.Contains "$<" then tn0.Substring (0, tn0.IndexOf "$<") else tn0
    match dictTryFind st.ClassId tn with Some c -> c | None -> 0 - 1
// the SET of class-ids `:? T` accepts: a class' own id plus its subclasses',
// an interface's implementors', or a record/union's single id
let private typeTestIds (st : St) (tn0 : string) : int list =
    let tn = if tn0.Contains "$<" then tn0.Substring (0, tn0.IndexOf "$<") else tn0
    match dictTryFind st.TestIds tn with
    | Some xs -> xs
    | None ->
        match dictTryFind st.TestIds (bareIfaceOf tn) with
        | Some xs -> xs
        | None -> match dictTryFind st.ClassId tn with Some c -> [ c ] | None -> []
// the language class-id of the object in register `t`: the header word itself
// in the standalone path, or (under GC, where the header is (tid<<1)|1) the
// class-id looked up in the tid->cid table
let private lowHeaderCid (t : LReg) : LExpr =
    if gc then
        // header -> tid -> DESCRIPTOR -> cid (see `emitCidOfHdr`)
        let tid = LPrim (ShrUW, [ LLoad (W, LGet t, 0); LConstW 1 ])
        let ti = LLoad (W, LPrim (AddW, [ LGetGlobal "$tiidx"; LPrim (ShlW, [ tid; LConstW 2 ]) ]), 0)
        LLoad (W, ti, 4 * TypeInfo.TIW_CID)
    else LLoad (W, LGet t, 0)

// GC shadow-stack push/pop, inlined (no call) — roots[sp]=v; sp+=4, and the
// reverse. Only tagged/pointer values are ever pushed (constants are stored
// directly), so a popped slot left non-zero always holds a valid pointer: the
// scanner retains it for at most one cycle until overwritten — no corruption,
// so pop need not clear the slot.
// FPP_SPUSHCHK=1: trap where a RAW SCALAR is pushed as an in-flight root. Only
// a reference belongs in a scanned slot, so a small even non-zero word is a
// value that reached a reference path untagged — the collector traces it as a
// pointer later, by which time the storing frame is gone. Trapping at the PUSH
// keeps that function and its callers in the backtrace. Note this push is
// INLINED here rather than calling $spush, so instrumenting $spush misses it.
let private spushChk = System.Environment.GetEnvironmentVariable "FPP_SPUSHCHK" = "1"
let private gcPushStmts (v : LExpr) : LStmt list =
    let slot () = LLoad (W, LPrim (AddW, [ LGetGlobal "$roots"; LGetGlobal "$sp" ]), 0)
    [ LStore (W, LPrim (AddW, [ LGetGlobal "$roots"; LGetGlobal "$sp" ]), 0, v) ]
    @ (if spushChk then
        [ LIf (LPrim (AndW,
                      [ LPrim (AndW, [ LPrim (NeW, [ slot (); LConstW 0 ])
                                       LPrim (EqW, [ LPrim (AndW, [ slot (); LConstW 1 ]); LConstW 0 ]) ])
                        LPrim (LtUW, [ slot (); LConstW 65536 ]) ]),
               [ LTrap ], []) ]
       else [])
    @ [ LSetGlobal ("$sp", LPrim (AddW, [ LGetGlobal "$sp"; LConstW 4 ])) ]
let private gcPopInto (addr : LExpr) (off : int) : LStmt list =
    [ LSetGlobal ("$sp", LPrim (SubW, [ LGetGlobal "$sp"; LConstW 4 ]))
      LStore (W, addr, off, LLoad (W, LPrim (AddW, [ LGetGlobal "$roots"; LGetGlobal "$sp" ]), 0)) ]

// an aggregate field/slot value's GC nature, resolving a `$cellget` of a raw
// mutable cell (a captured `let mutable n = 0`) to RAW. refKindOfExpr alone sees
// the untyped cell read and defaults to RKGen, so the value rode the tagged form
// and an even int in the cell was chased as a pointer. The cell's kind was
// recorded when it was created (CellKind).
let rec private refKindOfExprC (st : St) (e : Expr) : RefKind =
    match e with
    | EApp (EUnknown "$cellget", [ c ]) ->
        let rec cellKey (ce : Expr) : string option =
            match ce with
            | EVar (v, _) | EVarI (v, _, _) -> Some (key v)
            | EApp (EUnknown "$cellof", [ inner ]) -> cellKey inner
            | _ -> None
        // a class-field cell (`$cellget(this.field)`): the field holds a byref
        // cell whose declared content type names the scalar. A concrete raw
        // scalar content (`&int`) resolves to RAW so the aggregate that stores
        // the value excludes it from its scan map. Only ever RKGen -> RKRaw for a
        // proven scalar; anything else falls back (never the reverse).
        let fieldCellKind () : RefKind option =
            match c with
            | EField (_, f, owner) ->
                match recFieldTy st owner f with
                | Some ty ->
                    let inner = if ty.StartsWith "&" then ty.Substring 1 else ty
                    if rawScalarName inner then Some RKRaw else None
                | None -> None
            | _ -> None
        match cellKey c |> Option.bind (fun k -> dictTryFind st.CellKind k) with
        | Some k -> k
        | None -> match fieldCellKind () with Some k -> k | None -> refKindOfExpr e
    | EField (_, f, owner) ->
        // a record field read `x.f` rides the FIELD's type. A concrete raw scalar
        // field (an `int` Offset, say) is RKRaw so an aggregate storing it excludes
        // it from the scan map; a ref/generic field falls back (RKGen ⇒ the uniform
        // tagged form still traces an even pointer correctly). Fixes a raw int
        // field mis-traced as a pointer in a tuple/record's tagged slot.
        (match recFieldTy st owner f with
         | Some ty when rawScalarName (if ty.StartsWith "&" then ty.Substring 1 else ty) -> RKRaw
         | Some ty0 ->
             // a CONCRETE non-scalar field is a ref (or an odd-tagged word,
             // which the shadow-stack scanner skips) — classifying it RKGen
             // left `x.Field` call arguments UNROOTED across allocating
             // sibling arguments, the wandering stale-read that corrupted
             // the self-hosted linear emitter's own lowering (ctx.Regs reads
             // through a moved dict gave garbage register ids)
             let ty = if ty0.StartsWith "&" then ty0.Substring 1 else ty0
             if ty <> "" && not (ty.StartsWith "#") && not (ty.StartsWith "'") && not (ty.StartsWith "?") then RKRef
             else refKindOfExpr e
         | None -> refKindOfExpr e)
    | _ -> refKindOfExpr e

// element ref-kind for a GENERIC AGGREGATE slot, ctx-aware: a variable recorded
// as a raw narrow scalar (its binder produced a raw even word) reads RKRaw even
// when its use-site scheme is still `'a` (refKindOfExpr would say RKGen). This
// is what lets a stamped-int local ride a cons head / tuple / record field with
// a PRECISE scan map instead of the tagged fallback that chases the even int.
let private refKindOfElemC (ctx : LowCtx) (e : Expr) : RefKind =
    match e with
    // a captured-mutable CELL: `$cellof x` yields the cell POINTER (a ref),
    // whatever the content — the raw scalar lives inside the unscanned cell.
    | EApp (EUnknown "$cellof", _) -> RKRef
    | _ ->
    match refKindOfExprC ctx.LSt e with
    | RKGen ->
        (match e with
         | EVar (v, _) | EVarI (v, _, _) ->
             (match dictTryFind ctx.VarKind (key v) with Some k -> k | None -> RKGen)
         | _ -> RKGen)
    | k -> k

// the element witness register for a comparison of two operands whose static
// type is a type PARAMETER (so its ShOther comparison can pick raw-vs-ref at
// runtime). None outside a witnessed generic body — then $cmpv is the fallback.
let private cmpWit (ctx : LowCtx) (a : Expr) (b : Expr) : int option =
    let ofExpr e = tyVarIdOfExpr e |> Option.bind (fun vid -> dictTryFind ctx.Witness vid)
    match ofExpr a with
    | Some w -> Some w
    | None -> (match ofExpr b with Some w -> Some w | None -> ctx.ClassWit)

// for an aggregate allocated inside a GENERIC body, the (slot index, witness
// register) of each slot whose static type is a type PARAMETER whose witness

// int/bool/char are RAW i32 at rest (locals, params, returns, value stack) —
// full 32-bit, no tag. lowTag/lowUntag convert to/from the tagged immediate
// (2n+1) that a GC-scanned uniform slot needs to tell an int from a pointer.
/// `$box e`, built with the payload list ANNOTATED: this file has no other
/// EPrim construction, and without the annotation the self-host read the
/// argument as an Expr rather than a list and the wrong return type spread to
/// every caller (three errors from one).
let private boxRawE (e : Expr) : Expr =
    let payload : list<Expr> = [ e ]
    EPrim ("$box", payload)

let private coerceToResult (sch : Scheme) (nps : int) (body : Expr) : Expr =
    let rec resTy (t : Type) (n : int) : option<Type> =
        if n = 0 then Some t
        else match prune t with TFun (_, r) -> resTy r (n - 1) | _ -> None
    match resTy sch.Body nps with
    | Some r when (match prune r with TCon ("obj", _) -> true | _ -> false)
                  && refKindOfExpr body = RKRaw -> boxRawE body
    | _ -> body

let private coerceToParams (sch : Scheme) (args : list<Expr>) : list<Expr> =
    let rec paramTys (t : Type) (n : int) : list<Type> =
        if n = 0 then []
        else
            match prune t with
            | TFun (a, r) -> a :: paramTys r (n - 1)
            | _ -> []
    // walked pairwise rather than with List.map2: the self-host inferred the
    // map2 form's result as an Expr rather than a list of them, and the wrong
    // type spread to every caller
    let rec walk (ts : list<Type>) (es : list<Expr>) : list<Expr> =
        match ts, es with
        | p :: tr, a :: er ->
            // `obj` only, for the same reason the cast is: it is the one
            // parameter type a raw scalar can legitimately flow into
            let isObj = (match prune p with TCon ("obj", _) -> true | _ -> false)
            let a2 = if isObj && refKindOfExpr a = RKRaw then boxRawE a else a
            a2 :: walk tr er
        | _, rest -> rest
    let ps = paramTys sch.Body (List.length args)
    if List.length ps <> List.length args then args else walk ps args


let private lowInt (n : int) : LExpr = LConstW n
let private lowUntag (e : LExpr) : LExpr = LPrim (ShrSW, [ e; LConstW 1 ])
let private lowTag (e : LExpr) : LExpr = LPrim (OrW, [ LPrim (ShlW, [ e; LConstW 1 ]); LConstW 1 ])

// self-hostable integer literal parsers. The compiler runs under its OWN
// wasm-linear backend during a WasmLin self-host, where System.Int32.TryParse
// is not in the subset (it stubs coreToLowE/lowPatTest to `unreachable`). The
// literals reaching here are lexer-validated, so a plain digit fold is enough.
// invalid input -> 0, matching the Int32.TryParse fallback these replaced (a
// hex/garbage literal was already lowered to 0, so byte-exactness is preserved).
let private parseI32Lit (s : string) : int =
    let neg = strLen s > 0 && charAt s 0 = '-'
    let start = if neg then 1 else 0
    // `0x`/`0X` is hex — without this every hex literal (`0x7f`, `0x40`) parsed
    // as 0, so e.g. the LEB128 encoder's `v &&& 0x7f` became `v &&& 0` and its
    // loop never terminated (a runaway when the self-hosted compiler ran it).
    let isHex = strLen s > start + 1 && charAt s start = '0' && (charAt s (start + 1) = 'x' || charAt s (start + 1) = 'X')
    let mutable acc = 0
    let mutable i = if isHex then start + 2 else start
    let mutable go = true
    while go && i < strLen s do
        let c = charAt s i
        if c = '_' then i <- i + 1   // digit separator
        else
            let d =
                if c >= '0' && c <= '9' then int c - int '0'
                elif isHex && c >= 'a' && c <= 'f' then int c - int 'a' + 10
                elif isHex && c >= 'A' && c <= 'F' then int c - int 'A' + 10
                else -1
            // a non-digit ends the number: it is a type suffix (`100s`, `0x2Auy`)
            if d < 0 then go <- false
            else (acc <- (if isHex then acc * 16 else acc * 10) + d; i <- i + 1)
    if neg then 0 - acc else acc
let private parseI64Lit (s : string) : int64 =
    let neg = strLen s > 0 && charAt s 0 = '-'
    let start = if neg then 1 else 0
    let isHex = strLen s > start + 1 && charAt s start = '0' && (charAt s (start + 1) = 'x' || charAt s (start + 1) = 'X')
    let mutable acc = 0L
    let mutable i = if isHex then start + 2 else start
    let mutable go = true
    while go && i < strLen s do
        let c = charAt s i
        if c = '_' then i <- i + 1
        else
            let d =
                if c >= '0' && c <= '9' then int c - int '0'
                elif isHex && c >= 'a' && c <= 'f' then int c - int 'a' + 10
                elif isHex && c >= 'A' && c <= 'F' then int c - int 'A' + 10
                else -1
            // a non-digit ends the number: an `L`/`l` int64 suffix or a type tag
            if d < 0 then go <- false
            else (acc <- (if isHex then acc * 16L else acc * 10L) + int64 d; i <- i + 1)
    if neg then 0L - acc else acc
// float literal -> its double value: drop the F++ width suffix (Double.Parse
// throws on `5.0f`, unlike the old TryParse), and round a `float32` literal
// through f32 so it matches the value stored. `parseFloat` (the Double.Parse
// leaf) is isolated so this caller self-hosts.
let private parseFloatLit (s : string) : float =
    let num = s |> String.filter (fun c -> (c >= '0' && c <= '9') || c = '.' || c = '-' || c = '+' || c = 'e' || c = 'E')
    if s.EndsWith "f" || s.EndsWith "F" then float (float32 (Fpp.Prelude.parseFloat num))
    else Fpp.Prelude.parseFloat num

let private intArithOp (b : string) : LOp =
    match b with
    | "+" -> AddW
    | "-" -> SubW
    | "*" -> MulW
    | "/" -> DivSW
    // bitwise AND logical ops were falling through to RemSW — `&&&`/`&&`
    // compiled as `rem`. `&&`/`||` on 0/1 bools give the right result via
    // AndW/OrW (both operands are pure comparisons where this reaches the backend).
    | "&&&" | "&&" -> AndW
    | "|||" | "||" -> OrW
    | "^^^" -> XorW
    | "<<<" -> ShlW
    | ">>>" -> ShrSW
    | "%" -> RemSW
    | other ->
        (if not (isNull (System.Environment.GetEnvironmentVariable "FPP_OPDUMP")) then
             eprintfn "INTARITHOP-DEFAULT %s" other)
        RemSW

let private intCmpOp (b : string) : LOp =
    match b with
    | "<" -> LtSW
    | ">" -> GtSW
    | "<=" -> LeSW
    | ">=" -> GeSW
    | "=" -> EqW
    | _ -> NeW

// a `let rec f = fun … and g = fun …` group is a spine of consecutive
// recursive lambda bindings; collect them and the body they wrap.
let rec private recGroupOf (e : Expr) : (VarId * Expr) list * Expr =
    match e with
    | ELet (true, v, _, (ELam (_, _) as lam), rest) -> let ms, body = recGroupOf rest in (v, lam) :: ms, body
    | _ -> [], e

// The comparison shape of an operand: how `=`/`<`/`compare` must treat it. The
// tagged-int fast path is CORRECT only for scalars (immediate values); a heap
// shape needs a STRUCTURAL comparison — a tuple element-wise (its arity is not
// in the object, so it is synthesised from the static type), a string / list /
// array through the runtime $str_cmp / $cmpv.
type private CmpShape =
    | ShScalar | ShStr | ShFloat | ShInt64
    // UNSIGNED scalars compare unsigned: `compare 1UL 0x8000000000000000UL`
    // answered 1 under the signed form, which scrambled every MapExt keyed by
    // an Index (its Key is a uint64 distance that routinely crosses 2^63).
    | ShUScalar | ShUInt64
    // a float16 is its 16 raw BITS in a word — comparing those bits orders
    // wrongly (and calls -0.0h <> 0.0h), so it widens before comparing
    | ShHalf
    | ShList of CmpShape | ShArr of CmpShape | ShTup of CmpShape list | ShOther

let rec private shapeOfType (t : Type) : CmpShape =
    match prune t with
    | TTuple ts -> ShTup (List.map shapeOfType ts)
    | TCon (n, _) when n.StartsWith "$tup" -> ShOther
    | TCon ("string", _) -> ShStr
    // EVERY SCALAR ARM, from the primitive table rather than listed here.
    // Sub-word unsigned values compare SIGNED and are right to: a byte or a
    // uint16 is stored zero-extended, so it never reaches the sign bit. It is
    // the word-width unsigned types where the top bit decides, which is what
    // `compare 1UL 0x8000000000000000UL` got wrong before ShUScalar existed.
    // An enum is not a primitive and stays structural, as it was.
    | TCon (n, _) when (TypeInfo.primitiveOf n).IsSome ->
        let sd = optGet (TypeInfo.primitiveOf n)
        if sd.Float then (if sd.Bytes = 2 then ShHalf else ShFloat)
        elif sd.Bytes = 8 then (if sd.Signed then ShInt64 else ShUInt64)
        elif sd.Bytes = 4 && not sd.Signed then ShUScalar
        else ShScalar
    | TCon (("list" | "[]" | "seq"), (e :: _)) -> ShList (shapeOfType e)
    | TCon (("list" | "[]" | "seq"), _) -> ShList ShOther
    | TCon ("array", (e :: _)) -> ShArr (shapeOfType e)
    | TCon ("array", _) -> ShArr ShOther
    | TApp (h, (e :: _)) -> (match prune h with TCon (("list" | "[]" | "seq"), _) -> ShList (shapeOfType e) | TCon ("array", _) -> ShArr (shapeOfType e) | _ -> ShOther)
    | _ -> ShOther

// the unboxed local type for a monomorphic scalar binding, or None to keep it
// a tagged word (int/bool/char are already unboxed words).
let private scalarLTy (t : Type) : LTy option =
    match prune t with
    | TCon (("float" | "double"), _) -> Some F64
    // a float32 is its OWN machine type: an f32 local, not a double that
    // happens to hold a single-representable value
    | TCon (("float32" | "single"), _) -> Some F32
    | TCon (("int64" | "uint64"), _) -> Some I64
    | _ -> None

// the wasm ABI type a value of this type is passed as: a raw f64/i64 for a
// monomorphic 64-bit scalar, else a tagged word.
let private abiTy (t : Type) : LTy = match scalarLTy t with Some ty -> ty | None -> W

// ---- inline value layout (.NET-parity, value-witness groundwork) ----------
// The bytes a VALUE of a type occupies when stored INLINE — no heap box, no
// per-value header. `Size`/`Align` follow .NET SEQUENTIAL struct layout:
// declaration order, each field on its natural alignment, the whole padded to
// the struct's alignment — the SAME rule the ABI parity harness pins against a
// real C compiler (tests/tooling/abi). `RefMask` bit i set = word i (4 bytes)
// of the value is a GC pointer the collector must trace; every other word is
// raw scalar bytes it skips. `Generic = true` marks a type whose layout is not
// known statically (a type parameter or a field typed by one): a runtime
// value-witness supplies it and Size/Align/RefMask are meaningless. A reference
// type — string, list, array, closure, a reference tuple, a heap union or a
// NON-struct record — is one pointer word {4,4,ref}.
//
// This is the single source of truth for inline .NET-parity layout. RecPod's
// current scalars-first packing is a separate, pre-parity scheme (it reorders
// fields and does not size `int`); the inline-value rewrite reconciles RecPod
// TO this. Nothing consumes `layoutOf` yet — it is groundwork.
type Layout = { Size : int; Align : int; RefMask : uint64; Generic : bool }

let private layRoundUp (n : int) (a : int) : int = if a <= 1 then n else (n + a - 1) / a * a
let private layRefWord = { Size = 4; Align = 4; RefMask = 1UL; Generic = false }
let private layWitness = { Size = 0; Align = 0; RefMask = 0UL; Generic = true }
let private layScalar (b : int) : Layout = { Size = b; Align = b; RefMask = 0UL; Generic = false }

// primitive value types at their .NET widths: byte/bool = 1, char/int16 = 2
// (char is UTF-16), int/float32 = 4, int64/float = 8. Not a primitive -> None.
let private layPrim (nm : string) : Layout option =
    match nm with
    | "bool" | "byte" | "sbyte" -> Some (layScalar 1)
    | "int16" | "uint16" | "char" -> Some (layScalar 2)
    | "int" | "int32" | "uint32" | "nativeint" | "unativeint" | "float32" | "single" -> Some (layScalar 4)
    | "int64" | "uint64" | "float" | "double" -> Some (layScalar 8)
    | "unit" -> Some { Size = 0; Align = 1; RefMask = 0UL; Generic = false }
    | _ -> None

let private layStripGen (nm : string) : string =
    let a = nm.IndexOf "$<"
    let nm = if a >= 0 then nm.Substring (0, a) else nm
    let b = nm.IndexOf "<"
    if b >= 0 then nm.Substring (0, b) else nm

// sequential .NET layout of an ordered list of already-computed field layouts.
let private laySeq (fields : Layout list) : Layout =
    let mutable off = 0
    let mutable align = 1
    let mutable mask = 0UL
    let mutable generic = false
    for l in fields do
        if l.Generic then generic <- true
        let a = if l.Align < 1 then 1 else l.Align
        off <- layRoundUp off a
        if l.RefMask <> 0UL then mask <- mask ||| (l.RefMask <<< (off / 4))
        off <- off + l.Size
        if a > align then align <- a
    if generic then layWitness
    else { Size = layRoundUp off align; Align = align; RefMask = mask; Generic = false }

// `resolve name` -> a STRUCT record's declared fields in order, or None for a
// reference type (its presence IS the struct-vs-reference distinction). Pure —
// takes `resolve` rather than St, so it unit-tests without one.
let rec layoutOfWith (resolve : string -> (string * string) list option) (t : Type) : Layout =
    match prune t with
    | TVar _ -> layWitness
    | TFun _ -> layRefWord
    | TApp (h, _) -> layoutOfWith resolve h
    | TTuple _ -> layRefWord                       // reference tuple: a heap pointer
    | TCon (n, args) when n.StartsWith "StructTuple" ->
        laySeq (args |> List.map (layoutOfWith resolve))       // value tuple: inline
    | TCon (n, _) -> layByName resolve n

and private layByName (resolve : string -> (string * string) list option) (nm0 : string) : Layout =
    let nm = layStripGen nm0
    if nm = "?" || (nm.Length > 0 && nm.[0] = '\'') then layWitness   // a type parameter
    else
        match layPrim nm with
        | Some l -> l
        | None ->
            match resolve nm with
            | Some fields -> laySeq (fields |> List.map (fun (_, ty) -> layByName resolve ty))
            | None -> layRefWord

// the inline layout of a value of `t` in the context of a program's St: a
// struct record resolves to its declared fields, everything else is primitive
// / reference / generic as above.
let private layoutOf (st : St) (t : Type) : Layout =
    layoutOfWith (fun n -> dictTryFind st.RecFieldTys n) t

// intern a {size,align,refMask} witness (deduped into the static g_witnesses
// pool) and return a runtime pointer to it: $witnesses + offset.
/// how a value of the witnessed type COMPARES, for the generic path: the
/// refMask alone says raw-or-pointer, which reads a uint32 as a signed word
/// and a boxed uint64 with i64.gt_s.
/// 0 = signed word, 1 = unsigned word, 2 = boxed float, 3 = boxed int64,
/// 4 = boxed uint64, 5 = anything else (the structural walker).
/// the ordering class of a type NAME. No longer a table of names: it asks what
/// the scalar IS and lets `TypeInfo.cmpOf` decide, so the number a witness
/// carries and the number a descriptor carries cannot disagree — they are the
/// same computation. Anything that is not a primitive compares structurally.
let private cmpKindOfName (nm : string) : int =
    match scalarDescOf nm with
    | Some s -> TypeInfo.cmpOf s
    | None -> 5

/// the id of a TYPE NAME — stable within a compile, and the same for every
/// witness of that type however it is represented. `typeIdOf ""` is 0, which
/// reads as "this witness does not know what it is".
let private typeIdOf (st : St) (nm : string) : int =
    if nm = "" then 0
    else
        match dictTryFind st.TypeIds nm with
        | Some i -> i
        | None ->
            let i = st.TypeIdNext
            st.TypeIdNext <- i + 1
            dictSet st.TypeIds nm i
            i

/// A witness carries WHAT THE TYPE IS (`tyName`, interned to an id at offset
/// 16) as well as how it is represented (size/align/refMask/cmpKind). The
/// representation alone cannot tell `Leaf<'K,int>` from `Leaf<'K,obj>`, and
/// cannot tell two reference types apart at all; the id can.
let private witnessPtrRMKT (st : St) (size : int) (align : int) (refMask : int) (cmpKind : int) (tyName : string) : LExpr =
    let tid = typeIdOf st tyName
    let k = string size + ":" + string align + ":" + string refMask + ":" + string cmpKind + ":" + string tid
    let idx =
        match dictTryFind st.Witnesses k with
        | Some o -> o
        | None ->
            // reserve a whole DESCRIPTOR, not a 20-byte witness record. The
            // separate witness pool is gone: a witness was always describing a
            // type — the one actually in that slot — and a boxed float or a
            // boxed struct is a type with its own class id, not a footnote to
            // one.
            let o = st.TiReqNext
            st.TiReqNext <- o + TypeInfo.TI_WORDS
            dictSet st.Witnesses k o
            vecAdd st.TiReqData (o, size, align, refMask, cmpKind, tid)
            o
    LPrim (AddW, [ LGetGlobal "$ti"; LConstW (4 * idx) ])

let private witnessPtrRMK (st : St) (size : int) (align : int) (refMask : int) (cmpKind : int) : LExpr =
    witnessPtrRMKT st size align refMask cmpKind ""

let private witnessPtrRM (st : St) (size : int) (align : int) (refMask : int) : LExpr =
    // an unnamed witness: raw words order SIGNED, pointers structurally
    witnessPtrRMK st size align refMask (if refMask = 0 then 0 else 5)

// a concrete type's witness from its layout.
/// how often the LAYOUT-based witness calls a raw representation a pointer,
/// where the NAME-based one calls it raw (see witnessPtr)
let mutable private witRawMaskDisagree = 0

let private witnessPtr (st : St) (t : Type) : LExpr =
    let l = layoutOf st t
    let kind = match prune t with TCon (n, _) -> cmpKindOfName n | _ -> (if int l.RefMask = 0 then 0 else 5)
    // TWO DERIVATIONS OF ONE FACT, counted rather than reconciled. This path
    // takes the ref-mask from the LAYOUT, and `layByName` answers "one
    // pointer" for any name that is neither a primitive nor a struct record —
    // an ENUM among them, whose value is a raw int. The name-based path
    // (`witnessArgOfName`) asks `rawReprName` and answers raw. A witness that
    // calls a raw word a pointer is how a scanned slot comes to hold one.
    //
    // COUNTED AND NOT CHANGED: no program in the corpus reaches it, so there is
    // no failing case to justify the change — and an unproven fix to the GC ABI
    // is how this class of bug arrives in the first place.
    (match prune t with
     | TCon (n, _) when rawReprName (layStripGen n) && int l.RefMask <> 0 ->
         witRawMaskDisagree <- witRawMaskDisagree + 1
     | _ -> ())
    witnessPtrRMKT st l.Size l.Align (int l.RefMask) kind (match prune t with TCon (n, _) -> n | _ -> "")

// the witness a call must pass for one type-arg NAME (from EVarI.inst):
// - "#N": forward the enclosing function's witness param for type-var N
// - concrete: a 1-word element, ref iff the name is not a raw scalar (int/bool/
//   char are unboxed → refMask 0; everything else is a pointer → refMask 1).
//   Multi-word inline struct elements are a later step.
// refMask 2 is the UNKNOWN sentinel: a witness the compiler could not resolve
// (a `#`-marker naming a var not in scope). A slot carrying it must stay
// CONSERVATIVE (the tagged fallback), NOT precise — defaulting it to `ref`
// (refMask 1) made a raw scalar in that slot get scanned and chased once the
// node was built precise (int-valued maps trapped at scale under GC).
/// THERE IS NO THIRD CASE. A type argument is either GROUND — and then its
/// witness is a compile-time constant — or the body is generic in it and was
/// handed one to forward. What is left is a variable nothing in scope observes,
/// and an unobserved variable was never stamped; since only a stamp puts a RAW
/// scalar in a slot, such a slot holds a uniform word (a tagged scalar or a
/// pointer). This is that witness: traceable-if-even, structural compare.
///
/// It replaces an "unknown" SENTINEL (refMask 2) that meant "nobody worked this
/// out" and dropped the whole object onto the conservative tagged shape.
/// Counted anyway, so the sites stay visible (FPP_WITSCAN / FPP_WITSTRICT).
/// every DLet's declared scheme, keyed like the function table: what a use
/// that carries no scheme of its own falls back to (see `witFromArgs`).
let private defSchemeOf = dictNew<string, Scheme> ()
let mutable private witUniformCount = 0
/// why a shape ends up SCANNED rather than precisely mapped, counted per
/// cause so the work to remove the scan can be aimed
let mutable private tagWhyUnresolvedGen = 0
let mutable private tagWhyTooManyGen = 0
let mutable private tagWhyNotConcrete = 0
let mutable private tagWhyGenGuard = 0
/// class id -> the name that declared it, for reading a type's own field list
/// back at a construction site
let mutable private classNameOfCid : Dict<int, string> = dictNew ()
/// every witness ARGUMENT a call site emits, resolved or not — the denominator
/// the fallback count only means something against
let mutable private witArgCount = 0
/// how many hidden witness params a function declares — FuncWitness (an
/// ordinary generic) or SlotWitness (a vtable row filler), never both
let private hiddenWitCount (st : St) (k : string) : int =
    match dictTryFind st.FuncWitness k with
    | Some ws -> List.length ws
    | None -> (match dictTryFind st.SlotWitness k with Some ws -> List.length ws | None -> 0)

let private uniformWitnessWhy (st : St) (why : string) : LExpr =
    witUniformCount <- witUniformCount + 1
    witArgCount <- witArgCount + 1
    (if System.Environment.GetEnvironmentVariable "FPP_WITSTRICT" = "1" then
        eprintfn "WITUNIFORM %s kind=%s why=%s" curFnDbg curChannelKind why)
    // NAMED `obj`, not anonymous. Reaching here means every source has been
    // tried: the call's instantiation, the enclosing function's own witnesses
    // (by the callee's variable id, which a self or group call shares), and the
    // callee's parameters matched against the arguments' static types. If none
    // of them names this argument then nothing in the program does, and what
    // crosses is a uniform word — `obj` is its name, the same conclusion Link
    // draws for a variable its owner cannot bind. The anonymous witness carried
    // type id 0, "I do not know", which `typeName` then had to answer for out
    // of a table entry rather than from the witness itself.
    //
    // ONLY HERE. Asserting `obj` EARLIER — in Lower, at a use whose
    // instantiation was never recorded — is a different thing and a wrong one:
    // it pre-empts this fallback chain, and the `unsigned` suite trapped and
    // `typeName` on a string went blank the moment it was tried.
    witnessPtrRMKT st 4 4 1 5 "obj"
let private uniformWitness (st : St) : LExpr = uniformWitnessWhy st "?"

/// The witness for the j-th class type parameter inside a STAMPED clone: its
/// argument is concrete and spelled in the clone's own name, so the answer is
/// a compile-time constant. Without this a stamped construction stored the
/// UNKNOWN sentinel — and a generic method reached on that object by virtual
/// dispatch then read a "refMask" of 2 (or, with no slots stored at all, the
/// object's header) and compared a string by IDENTITY.
let private stampWitness (st : St) (j : int) : LExpr =
    match List.tryItem j curStampArgs with
    | Some nm ->
        let bare = layStripGen nm
        witnessPtrRMKT st 4 4 (if rawReprName bare then 0 else 1) (cmpKindOfName bare) nm
    // nothing here determines this class parameter — same conclusion
    | None -> uniformWitnessWhy st "stamparg"

/// The witness for one type-arg NAME, or None when the name is a VARIABLE this
/// body holds none for. The caller decides what to do about it — a direct call
/// still has the callee's own variable id to try (a recursive or group call
/// shares it), and only when that fails too is the answer uniform.
let private witnessArgOfNameOpt (ctx : LowCtx) (nm : string) : LExpr option =
    if nm.Length > 0 && nm.[0] = '#' then
        match dictTryFind ctx.Witness (int (nm.Substring 1)) with
        | Some reg -> witArgCount <- witArgCount + 1; Some (LGet (wReg reg))
        | None -> None
    else
        witArgCount <- witArgCount + 1
        let bare = layStripGen nm
        Some (witnessPtrRMKT ctx.LSt 4 4 (if rawReprName bare then 0 else 1) (cmpKindOfName bare) nm)

let private witnessArgOfName (ctx : LowCtx) (nm : string) : LExpr =
    if nm.Length > 0 && nm.[0] = '#' then
        match dictTryFind ctx.Witness (int (nm.Substring 1)) with
        | Some reg -> LGet (wReg reg)
        // Reaching here says two things at once: the name is a type VARIABLE,
        // so the instantiation is not ground; and this body holds no witness for
        // it, so it is not generic in it either — `union<'K,'V>` quantifies only
        // 'K, because its 'V is phantom (it appears in the body, never in a
        // parameter). A variable nothing observes was never stamped, and only a
        // stamp puts a raw scalar in a slot, so what crosses here is a tagged
        // scalar or a pointer. The uniform witness is that answer.
        | None ->
            (if System.Environment.GetEnvironmentVariable "FPP_WITSTRICT" = "1" then
                eprintfn "UNIFVAR %s kind=%s var=%s have=[%s]" curFnDbg curChannelKind nm
                    (dictPairs ctx.Witness |> List.map (fst >> string) |> List.sort |> String.concat ","))
            uniformWitnessWhy ctx.LSt
                (if List.contains (int (nm.Substring 1)) curFnQuantIds then "freevar-nochannel" else "freevar-notgeneric")
    else
        let bare = layStripGen nm
        witnessPtrRMKT ctx.LSt 4 4 (if rawReprName bare then 0 else 1) (cmpKindOfName bare) nm

// A witness LExpr for a GENERIC aggregate slot, so lowObjR takes the precise
// refoffs path (a raw element excluded, a ref included) rather than the tagged
// fallback that mis-traces even words. Resolved from whichever source applies:
// a type var's method/class witness (ctx.Witness), the call's instantiation
// (EVarI.inst), or a statically concrete type/field/element (a constant witness
// carrying that type's refMask). None only when NO source has one — a genuine
// value-witness ABI gap that lowObjR then logs.
let rec private slotWitness (ctx : LowCtx) (e : Expr) : LExpr option =
    let st = ctx.LSt
    let ofName (nm : string) =
        let bare = layStripGen nm
        witnessPtrRMKT st 4 4 (if rawReprName bare then 0 else 1) (cmpKindOfName bare) nm
    let ofTy (t : Type) : LExpr option =
        match prune t with
        | TVar tv -> (match dictTryFind ctx.Witness tv.Id with Some r -> Some (LGet (wReg r)) | None -> None)
        | TCon (n, _) -> Some (ofName n)
        | TApp (h, _) ->
            (match prune h with
             | TVar tv -> (match dictTryFind ctx.Witness tv.Id with Some r -> Some (LGet (wReg r)) | None -> None)
             | _ -> Some (witnessPtrRM st 4 4 1))
        | _ -> None
    match e with
    | EVar (_, s) | EVarI (_, s, _) -> ofTy s.Body
    // an immediately-applied lambda rides its BODY's result type
    | EApp (ELam (_, body), _) -> slotWitness ctx body
    // a builtin conversion/op: classify by the result type its name implies —
    // int/char/bool are raw scalars, string/substring/cell/float build a ref
    | EApp (EUnknown u, args) ->
        let baseU = (let i = u.IndexOf '#' in if i >= 0 then u.Substring (0, i) else u)
        if baseU = "int" || baseU = "char" || baseU = "bool" || baseU = "byte" then Some (witnessPtrRM st 4 4 0)
        elif baseU = "string" || baseU.StartsWith "$str" || baseU = "$cellof" || baseU = "float" || baseU = "int64" then Some (witnessPtrRM st 4 4 1)
        // reading a cell yields its CONTENT — the same witness as the cell's
        // element type; recurse into the cell reference.
        elif baseU = "$cellget" then (match args with [ inner ] -> slotWitness ctx inner | _ -> None)
        else None
    | EApp (((EVar (_, s) | EVarI (_, s, _)) as hd), ar) ->
        let rec pl t n = if n <= 0 then t else (match prune t with TFun (_, r) -> pl r (n - 1) | _ -> t)
        (match prune (pl s.Body (List.length ar)) with
         | TVar rv ->
             // the result rides a type var: its witness is the one the call passed
             // for that var, positional to the callee's Quantified via EVarI.inst.
             (match hd with
              | EVarI (_, sch, inst) ->
                  (match List.tryFindIndex (fun (qv : Var) -> qv.Id = rv.Id) sch.Quantified with
                   | Some k -> (match List.tryItem k inst with Some nm -> Some (witnessArgOfName ctx nm) | None -> None)
                   | None -> (match dictTryFind ctx.Witness rv.Id with Some r -> Some (LGet (wReg r)) | None -> None))
              | _ -> (match dictTryFind ctx.Witness rv.Id with Some r -> Some (LGet (wReg r)) | None -> None))
             |> (fun res ->
                 match res with
                 | Some _ -> res
                 | None ->
                     // a MEMBER ACCESSOR whose result rides the RECEIVER's class
                     // type param — `node.Key : 'k` where `node : C<'k,'v>`. The
                     // accessor's own `rv` is not in ctx.Witness, but it is the
                     // class' j-th parameter, and the receiver's ACTUAL j-th
                     // argument is: so map through the receiver's instantiation
                     // and resolve THAT (a witnessed class var, or a concrete
                     // static). Closes the `.Key`/`.Value` slots that selfWits
                     // seeded the class vars for.
                     (if System.Environment.GetEnvironmentVariable "FPP_NOACCMAP" = "1" then None else
                      match prune s.Body, ar with
                      | TFun (recvP, _), (recv :: _) ->
                          match prune recvP with
                          | TCon (_, keyParams) ->
                              (match List.tryFindIndex (fun p -> match prune p with TVar v -> v.Id = rv.Id | _ -> false) keyParams with
                               | Some j ->
                                   (match (match recv with EVar (_, rs) | EVarI (_, rs, _) -> Some (prune rs.Body) | _ -> None) with
                                    | Some (TCon (_, recvArgs)) when j < List.length recvArgs -> ofTy (List.item j recvArgs)
                                    | _ -> None)
                               | None -> None)
                          | _ -> None
                      | _ -> None))
         | t -> ofTy t)
    // a call through a function-typed field that returns a bare record param
    // (`g.Draw rng : 'a`, Draw : _ -> 'a, g : Gen<vA>): the field type is
    // "?>N", so map the result to the receiver's N-th type argument and resolve
    // THAT (a witnessed var in scope, or a concrete static) — closes the
    // generator (`Gen`) sites without witnessing the record itself.
    | EApp (EField (recv, f, owner), _) ->
        (match recFieldTy st owner f with
         | Some ty when ty.StartsWith "?>" ->
             let j = int (ty.Substring 2)
             (match (match recv with EVar (_, rs) | EVarI (_, rs, _) -> Some (prune rs.Body) | _ -> None) with
              | Some (TCon (_, recvArgs)) when j < List.length recvArgs -> ofTy (List.item j recvArgs)
              | _ -> None)
         | _ -> None)
    | EField (_, f, owner) -> (match recFieldTy st owner f with Some ty -> Some (ofName (if ty.StartsWith "&" then ty.Substring 1 else ty)) | None -> None)
    | EIndex (k, _, _) -> Some (ofName k)
    | ECast (t, _, _) -> Some (ofName t)
    | EPrim (op, _) ->
        // the result TYPE gives raw-vs-ref with no per-op tables: a string concat /
        // list append builds a heap value (ref); a string comparison is a bool (raw).
        if op = "+t" || op = "@" || op = "::" then Some (witnessPtrRM st 4 4 1)
        elif op.StartsWith "=" || op.StartsWith "<" || op.StartsWith ">" || op = "u-" || op = "unot" || op.StartsWith "u~" || op = "not" then Some (witnessPtrRM st 4 4 0)
        else None
    | EIf (_, a, b) -> (match slotWitness ctx a with Some w -> Some w | None -> slotWitness ctx b)
    | EMatch (_, cs) | ETry (_, cs) -> cs |> List.tryPick (fun (_, _, b) -> slotWitness ctx b)
    | ELet (_, _, _, _, b) -> slotWitness ctx b
    | _ -> (match tyVarIdOfExpr e |> Option.bind (fun vid -> dictTryFind ctx.Witness vid) with Some r -> Some (LGet (wReg r)) | None -> None)

// per-slot witness for a generic aggregate: an RKGen slot gets one from
// slotWitness; a resolved (RKRaw/RKRef) slot needs none. `base_` is the slot
// index of exprs.[0] (0 for a tuple/record, 1 past a union's raw tag).
let private exprTag (e : Expr) : string =
    match e with
    | EVar _ -> "EVar" | EVarI _ -> "EVarI" | EApp (EUnknown u, _) -> "EApp/" + u
    | EApp (EVar (v,_),_) | EApp (EVarI (v,_,_),_) -> "call:" + v.Name
    | EApp (h, _) -> "EApp?/" + (match h with EApp _ -> "app" | EField (_,f,_) -> "field:"+f | ELam _ -> "lam" | EMatch _ -> "match" | EIf _ -> "if" | ELet _ -> "let" | _ -> "?") | EField (_,f,_) -> "EField." + f | EIf _ -> "EIf"
    | EMatch _ -> "EMatch" | ELet _ -> "ELet" | ECtor (c,_,_) -> "ECtor:" + c
    | ELit _ -> "ELit" | ETuple _ -> "ETuple" | EPrim (o,_) -> "EPrim:" + o
    | ECast (t,_,_) -> "ECast:" + t | _ -> "other"
let private genWitsOf (ctx : LowCtx) (base_ : int) (exprs : Expr list) : (int * LExpr) list =
    if not gc then [] else
    exprs
    |> List.mapi (fun j e ->
        match refKindOfExprC ctx.LSt e with
        | RKGen ->
            (match slotWitness ctx e with
             | Some w -> Some (base_ + j, w)
             | None ->
                 (if System.Environment.GetEnvironmentVariable "FPP_WITSCAN" = "1" then
                     let hasW = if dictPairs ctx.Witness |> List.isEmpty then "noW" else "hasW"
                     witBump ("slot:" + hasW + ":" + exprTag e) curFnDbg
                     (if System.Environment.GetEnvironmentVariable "FPP_WITDET" = "1" then
                         let tv =
                             match e with
                             | EVar (_, s) | EVarI (_, s, _) ->
                                 (match prune s.Body with
                                  | TVar v -> "tv:" + string v.Id
                                  | TCon (n, _) -> "con:" + n
                                  | _ -> "oth")
                             | _ -> "-"
                         let ws = dictPairs ctx.Witness |> List.map (fst >> string) |> String.concat ","
                         eprintfn "WITDET %s %s wits=[%s] tag=%s" curFnDbg tv ws (exprTag e)))
                 None)
        | _ -> None)
    |> List.choose id

// (param abi types, return abi type) of a top-level function: peel `arity`
// arrows off its scheme. None when every slot is a plain word (nothing to
// specialize — the uniform $lfn signature already fits).
/// A [<Struct>] record whose fields are ALL scalars travels BY VALUE: its
/// fields in registers, never a pointer to a heap object. A user writes a
/// struct to avoid GC pressure, and a heap object per value breaks exactly
/// that promise. Returns the fields in layout order.
/// The registers a by-value struct expands into: one per scalar LEAF, named by
/// its dotted path (`Lo.PX`). A nested struct is part of the value — it rides
/// registers with everything else rather than forcing the whole struct onto the
/// heap — so the promise a struct makes about not allocating holds however
/// deeply it nests. Capped at four leaves, which is the register budget, not a
/// statement about which shapes are values.
let private structAbiOf (st : St) (tyName : string) : (string * int * LTy * string) list option =
    match dictTryFind st.RecFieldTys tyName, dictTryFind st.RecPod tyName with
    | Some fs, Some (layout, _, _) when not (List.isEmpty fs) ->
        let acc = vecNew<string * int * LTy * string> ()
        let mutable ok = true
        let rec walk (prefix : string) (lay : Dict<string, int * string>) (flds : (string * string) list) (shift : int) : unit =
            for (fn, _) in flds do
                match dictTryFind lay fn with
                | Some (off0, k) ->
                    let off = off0 + shift
                    (match storLTy k with
                     | Some (sty, _) -> vecAdd acc (prefix + fn, off, storValTy sty, k)
                     | None ->
                         match podOf st k, dictTryFind st.RecFieldTys k with
                         | Some (inner, _, _), Some innerFs when
                                 (layInlineFields (fun n -> dictTryFind st.RecFieldTys n) 0 k).IsSome ->
                             walk (prefix + fn + ".") inner innerFs (off - HDR)
                         | _ -> ok <- false)
                | None -> ok <- false
        walk "" layout fs 0
        // NO SIZE CAP. A struct is a struct: it passes by value whatever it
        // holds, and there is no leaf count above which it silently becomes a
        // heap object again. The cap was 4, so a `Box3d`
        // (`{ Min : V3d; Max : V3d }`, six doubles) fell off the by-value ABI
        // and every `ExtendedBy` heap-allocated its 48-byte result — 20M
        // calls allocating ~1 GB, 10.4x .NET, while the three-leaf `V3d` was
        // 3.4x. The ratio tracked the SIZE of the returned struct rather than
        // the arithmetic, which is the signature of a fallback, not of a cost.
        //
        // `ok` still gates the walk: a field with no inline layout at all
        // cannot be passed in registers, and that is a shape question rather
        // than a size one.
        if not ok || vecLen acc = 0 then None
        else
            Some (vecToList acc
                  |> List.sortWith (fun (_, a, _, _) (_, b, _, _) -> if a < b then 0 - 1 elif a > b then 1 else 0))
    | _ -> None

/// FPP_BYREF=1 turns the pointer convention on; FPP_BYREF_MIN sets the leaf
/// count from which it applies. A struct with a by-value ABI is ALL-SCALAR by
/// construction (`structAbiOf` fails on a field with no storage kind), so the
/// slot can live on the raw `$ssp` region the collector never scans.
let private byrefOn : bool =
    System.Environment.GetEnvironmentVariable "FPP_BYREF" = "1"

let private byrefMin : int =
    match System.Environment.GetEnvironmentVariable "FPP_BYREF_MIN" with
    | null | "" -> 6
    | s ->
        let mutable ok = true
        let mutable acc = 0
        for i in 0 .. strLen s - 1 do
            let c = s.[i]
            if c >= '0' && c <= '9' then acc <- acc * 10 + (int c - int '0') else ok <- false
        if ok && acc > 0 then acc else 6

/// the by-value struct type a type denotes, if any
/// the BY-VALUE name of a type, or None when it is not passed by value.
///
/// Through `typeConName`, which is how every other consumer names a type at an
/// instantiation: `G<int,int>` is the distinct type `G$<int.int>`, and that is
/// the name its stamped layout is registered under. This asked about the BARE
/// `G` instead — which has no layout, because a generic struct only has one
/// per instantiation — so no generic struct was ever passed by value, and
/// `let mutable b = a` ALIASED where F# copies. A plain struct was fine, which
/// is what kept it hidden.
let private structTyName (st : St) (t : Type) : string option =
    match prune t with
    | TCon (_, _) ->
        let n = typeConName (prune t)
        if (structAbiOf st n).IsSome then Some n else None
    | _ -> None

let private funSigOfWith (st : St) (sch : Scheme) (arity : int) (binderStructs : string option list) : (LTy list * LTy) option =
    let rec go t n = if n <= 0 then [], t else (match prune t with TFun (a, r) -> let (ps, ret) = go r (n - 1) in a :: ps, ret | _ -> [], t)
    let argTs, retT = go sch.Body arity
    if List.length argTs <> arity then None
    else
        // a BY-VALUE struct parameter contributes its FIELDS — only when the
        // binder agrees it is one (see the plan above)
        let agree =
            if List.length binderStructs = List.length argTs then
                List.map2 (fun t b -> match structTyName st t, b with
                                      | Some x, Some y when x = y -> Some x
                                      | _ -> None) argTs binderStructs
            else argTs |> List.map (fun _ -> None)
        let ps =
            List.map2 (fun t sTy ->
                match sTy with
                | Some tn -> (optGet (structAbiOf st tn)) |> List.map (fun (_, _, vty, _) -> vty)
                | None -> [ abiTy t ]) argTs agree
            |> List.concat
        let ret = abiTy retT
        if List.forall (fun t -> t = W) ps && ret = W && List.length ps = List.length argTs then None
        else Some (ps, ret)

let rec private shapeOfExpr (e : Expr) : CmpShape =
    match e with
    | ETuple xs -> ShTup (List.map shapeOfExpr xs)
    | ELit (LString _) -> ShStr
    | ELit (LFloat s) when s.EndsWith "h" || s.EndsWith "H" -> ShHalf
    | ELit (LFloat _) -> ShFloat
    // the literal's SUFFIX names its type: an unsigned one compares
    // unsigned, and read as a signed word `compare 4000000000u 2u` was
    // negative
    | ELit (LInt s) when s.EndsWith "UL" || s.EndsWith "ul" || s.EndsWith "uL" || s.EndsWith "Ul" -> ShUInt64
    | ELit (LInt s) when s.EndsWith "L" || s.EndsWith "l" -> ShInt64
    | ELit (LInt s) when s.EndsWith "u" || s.EndsWith "U" -> ShUScalar
    | ELit (LInt _ | LChar _ | LBool _) -> ShScalar
    | EListLit (x :: _) -> ShList (shapeOfExpr x)
    | EListLit [] -> ShList ShOther
    | EArray (_, (x :: _)) -> ShArr (shapeOfExpr x)
    | EArray _ -> ShArr ShOther
    | EVar (_, sch) | EVarI (_, sch, _) -> shapeOfType sch.Body
    // a function-built value (mk 3, List.head xs, …): the shape is the head's
    // RESULT type with `args` argument arrows peeled off
    | EApp ((EVar (_, sch) | EVarI (_, sch, _)), args) ->
        let rec peel t n = if n <= 0 then t else (match prune t with TFun (_, r) -> peel r (n - 1) | _ -> t)
        shapeOfType (peel sch.Body (List.length args))
    // an array length is always `int` — a KNOWN scalar. Without this it is
    // ShOther, so `count >= arr.Length` mergeShapes to ShOther and routes to
    // $cmpv on two RAW ints, which the linear backend cannot dereference.
    | EArrayLen _ -> ShScalar
    // arithmetic on raw ints yields a raw int, comparisons yield a raw bool.
    // Without this `pos + n > cap` (a class-field sum) was ShOther and went
    // to $cmpv on two RAW ints — cmpv read the even words as heap headers,
    // answered garbage, Buffer.Reserve never grew, and the next write ran
    // past the buffer into the neighbouring allocation.
    | EPrim (op, _) when not (op.Contains "@") ->
        // ONLY the raw-scalar results: an unsuffixed comparison yields a raw
        // bool, unsuffixed/w-suffixed arithmetic a raw int. Suffixed float/
        // int64/string ops stay ShOther — their operands may ride raw f64/i64
        // rails, which the ShFloat/ShInt64 struct-compare (a boxed-heap load)
        // must never see; $cmpv handled them before and still does.
        (match op with
         | "<" | ">" | "<=" | ">=" | "=" | "<>" -> ShScalar
         | "&&" | "||" | "not" -> ShScalar
         | "+" | "-" | "*" | "/" | "%" | "&&&" | "|||" | "^^^" | "<<<" | ">>>" -> ShScalar
         | _ when strLen op >= 2 && charAt op (strLen op - 1) = 'w' &&
                  (match baseOp op with
                   | "+" | "-" | "*" | "/" | "%" | "<<<" | ">>>" | "<" | ">" | "<=" | ">=" | "=" | "<>" -> true
                   | _ -> false) -> ShScalar
         | _ -> ShOther)
    | _ -> ShOther

// shapeOfExpr, but resolving a class FIELD's / array ELEMENT's declared type
// through st. EField/EIndex carry no type, so a compare of two concrete scalar
// fields (BoxI's `a < b` on int fields) would otherwise be ShOther and route to
// $cmpv on raw ints, which the tid heuristic mis-handles. A generic field/'k[]
// element stays "?"/'k -> ShOther and is served by the witness path instead.
let private shapeOfExprF (st : St) (e : Expr) : CmpShape =
    let ofTyName (ty : string) : CmpShape =
        let inner = if ty.StartsWith "&" then ty.Substring 1 else ty
        match inner with
        | "uint64" -> ShUInt64
        | "int64" -> ShInt64
        | "uint32" | "unativeint" -> ShUScalar
        | "string" -> ShStr
        | _ -> if rawScalarName inner then ShScalar else ShOther
    match e with
    | EField (_, f, owner) -> (match recFieldTy st owner f with Some ty -> ofTyName ty | None -> ShOther)
    | EIndex (ek, _, _) -> ofTyName ek
    // a builtin conversion names its RESULT before the '#' — `compare
    // (sbyte -5) (sbyte 7)` routed to $cmpv on two RAW ints without this
    | EApp (EUnknown n, _) when n.Contains "#" && not (n.StartsWith "$") ->
        ofTyName (n.Substring (0, n.IndexOf "#"))
    | _ -> shapeOfExpr e

let rec private mergeShape (a : CmpShape) (b : CmpShape) : CmpShape =
    match a, b with
    | ShOther, x | x, ShOther -> x
    | ShTup xs, ShTup ys when List.length xs = List.length ys -> ShTup (List.map2 mergeShape xs ys)
    | ShList x, ShList y -> ShList (mergeShape x y)
    | ShArr x, ShArr y -> ShArr (mergeShape x y)
    | _ -> a

let private needsStructCmp (sh : CmpShape) : bool =
    match sh with
    | ShStr | ShFloat | ShInt64 | ShUInt64 | ShHalf | ShList _ | ShArr _ | ShTup _ -> true
    // ShOther is an unknown/generic type variable ('k in a generic function, e.g.
    // dictSlotH's `d.Keys.[e-1] = k`). The tagged-int/pointer fast path below is
    // correct ONLY for a statically-known tagged scalar; a compound held in a
    // generic (tuple/string/record key) lives behind a POINTER, so the fast path
    // compares heap addresses and every distinct-but-equal key misses. $cmpv is
    // self-describing — it handles tagged ints, strings, floats and compounds
    // uniformly — so route the unknown case through it. Only a KNOWN scalar keeps
    // the fast path.
    | ShScalar | ShUScalar -> false
    | ShOther -> true

// the shape from a mangled type name — "$tupN$<t0.t1...>", "string", "int", … —
// used for the `compare` intrinsic, whose dispatch name carries the operand type
// even when the operands themselves are opaque (e.g. eta parameters).
let rec private shapeOfName (nm : string) : CmpShape =
    if nm.Contains "#" then ShOther
    elif nm.StartsWith "$tup" && nm.Contains "$<" then
        let lt = nm.IndexOf "$<"
        let inner = substr nm (lt + 2) (strLen nm - (lt + 2) - 1)
        let parts = vecNew<string> ()
        let mutable depth = 0
        let mutable start = 0
        for i in 0 .. strLen inner - 1 do
            let c = charAt inner i
            if c = '<' then depth <- depth + 1
            elif c = '>' then depth <- depth - 1
            elif c = '.' && depth = 0 then (vecAdd parts (substr inner start (i - start)); start <- i + 1)
        vecAdd parts (substr inner start (strLen inner - start))
        ShTup (List.map shapeOfName (vecToList parts))
    else
        let bare = if nm.Contains "$<" then nm.Substring (0, nm.IndexOf "$<") else nm
        match bare with
        | "string" -> ShStr
        | "float16" -> ShHalf
        | "float" | "double" | "single" | "float32" -> ShFloat
        | "uint64" -> ShUInt64
        | "int64" -> ShInt64
        | "uint32" | "unativeint" -> ShUScalar
        | "int" | "int32" | "char" | "bool" | "byte" | "sbyte" | "int16" | "uint16" | "nativeint" -> ShScalar
        | "list" | "seq" | "[]" -> ShList ShOther
        | "array" -> ShArr ShOther
        | _ -> ShOther

// compare two operand WORDS by their static shape -> a raw -1/0/1 LExpr. Scalars
// compare their tagged payloads; strings/lists/arrays go through the runtime
// helpers; a tuple is unrolled element by element (reading HDR+4*i), recursing
// and short-circuiting on the first difference.
let rec private structCmpW (ctx : LowCtx) (sh : CmpShape) (wa : LExpr) (wb : LExpr) (wit : int option) : LExpr =
    match sh with
    | ShScalar ->
        LPrim (SubW, [ LPrim (GtSW, [ wa; wb ]); LPrim (LtSW, [ wa; wb ]) ])
    // an opaque operand (a generic HOF's element, type unknown here). With the
    // element WITNESS in scope, branch on its refMask: a RAW element (int/bool/
    // char — an even word under the raw-int model) compares its words DIRECTLY;
    // $cmpv would read an even int as a heap header and index the shape table at
    // `$tbl + 8 + 4*tid` out of bounds. A REF element is a pointer -> $cmpv, the
    // self-describing comparator (ints-as-tagged, strings, float, compounds).
    | ShOther ->
        (match wit with
         | Some w ->
             // the witness' COMPARISON KIND (word 3), not just its refMask:
             // a uint32 element ordered as a SIGNED word, and a boxed uint64
             // went through i64.gt_s — both wrong for half the range
             let t = freshTmp ctx
             let ra = freshTmp ctx
             let rb = freshTmp ctx
             let ga = LGet (wReg ra)
             let gb = LGet (wReg rb)
             let kind = LLoad (W, LGet (wReg w), 12)
             let kr = freshTmp ctx
             let unsignedWord = LPrim (SubW, [ LPrim (GtUW, [ ga; gb ]); LPrim (LtUW, [ ga; gb ]) ])
             let signedWord = LPrim (SubW, [ LPrim (GtSW, [ ga; gb ]); LPrim (LtSW, [ ga; gb ]) ])
             let boxedU64 =
                 LPrim (SubW, [ LPrim (GtUL, [ LLoad (I64, ga, HDR); LLoad (I64, gb, HDR) ])
                                LPrim (LtUL, [ LLoad (I64, ga, HDR); LLoad (I64, gb, HDR) ]) ])
             LDo ([ LSet (wReg ra, wa); LSet (wReg rb, wb); LSet (wReg kr, kind)
                    LIf (LPrim (EqW, [ LGet (wReg kr); LConstW 1 ]),
                         [ LSet (wReg t, unsignedWord) ],
                         [ LIf (LPrim (EqW, [ LGet (wReg kr); LConstW 4 ]),
                                [ LSet (wReg t, boxedU64) ],
                                [ LIf (LPrim (EqW, [ LLoad (W, LGet (wReg w), 8); LConstW 0 ]),
                                       [ LSet (wReg t, signedWord) ],
                                       [ LSet (wReg t, LCall ("$cmpv", [ ga; gb ])) ]) ]) ]) ],
                   LGet (wReg t))
         | None -> LCall ("$cmpv", [ wa; wb ]))
    | ShStr -> LCall ("$str_cmp", [ wa; wb ])
    | ShFloat ->
        // `gt - lt` answers 0 for an UNORDERED pair, which would call NaN
        // equal to every number. F#'s structural order is TOTAL: NaN is equal
        // to itself and less than everything else (that is what lets a list of
        // floats sort and a float key live in a Map).
        let fa = freshTmpT ctx F64
        let fb = freshTmpT ctx F64
        let ga = LGet { Id = fa; RTy = F64 }
        let gb = LGet { Id = fb; RTy = F64 }
        let r = freshTmp ctx
        LDo ([ LSet ({ Id = fa; RTy = F64 }, LLoad (F64, wa, HDR))
               LSet ({ Id = fb; RTy = F64 }, LLoad (F64, wb, HDR))
               LSet (wReg r, LPrim (SubW, [ LPrim (GtF, [ ga; gb ]); LPrim (LtF, [ ga; gb ]) ]))
               // 0 and NOT equal => unordered => at least one is NaN
               LIf (LPrim (AndW, [ LPrim (EqW, [ LGet (wReg r); LConstW 0 ])
                                   LPrim (EqW, [ LPrim (EqF, [ ga; gb ]); LConstW 0 ]) ]),
                    [ // F#'s ORDERING OPERATORS are a partial order (PER): a
                      // NaN anywhere inside makes <, >, <= and >= all false,
                      // while `compare` stays TOTAL. The walk cannot answer
                      // both at once, so it answers the total order and
                      // records that it met an unordered pair; only the four
                      // operators read the flag.
                      LSetGlobal ("$unord", LConstW 1)
                      LIf (LPrim (NeF, [ ga; ga ]),
                           [ LIf (LPrim (NeF, [ gb; gb ]),
                                  [ LSet (wReg r, LConstW 0) ],
                                  [ LSet (wReg r, LConstW (0 - 1)) ]) ],
                           [ LSet (wReg r, LConstW 1) ]) ],
                    []) ],
             LGet (wReg r))
    | ShInt64 ->
        LPrim (SubW, [ LPrim (GtSL, [ LLoad (I64, wa, HDR); LLoad (I64, wb, HDR) ]); LPrim (LtSL, [ LLoad (I64, wa, HDR); LLoad (I64, wb, HDR) ]) ])
    | ShUInt64 ->
        LPrim (SubW, [ LPrim (GtUL, [ LLoad (I64, wa, HDR); LLoad (I64, wb, HDR) ]); LPrim (LtUL, [ LLoad (I64, wa, HDR); LLoad (I64, wb, HDR) ]) ])
    | ShUScalar ->
        LPrim (SubW, [ LPrim (GtUW, [ wa; wb ]); LPrim (LtUW, [ wa; wb ]) ])
    | ShHalf ->
        let da = LPrim (PromF, [ LCall ("$h2f", [ wa ]) ])
        let db = LPrim (PromF, [ LCall ("$h2f", [ wb ]) ])
        LPrim (SubW, [ LPrim (GtF, [ da; db ]); LPrim (LtF, [ da; db ]) ])
    | ShTup shapes ->
        let ra = freshTmp ctx
        let rb = freshTmp ctx
        let r = freshTmp ctx
        let elemCmp i shi = structCmpW ctx shi (LLoad (W, LGet (wReg ra), HDR + 4 * i)) (LLoad (W, LGet (wReg rb), HDR + 4 * i)) None
        match shapes with
        | [] -> LConstW 0
        | sh0 :: more ->
            let init = [ LSet (wReg ra, wa); LSet (wReg rb, wb); LSet (wReg r, elemCmp 0 sh0) ]
            let guards = more |> List.mapi (fun k shi -> LIf (LPrim (EqW, [ LGet (wReg r); LConstW 0 ]), [ LSet (wReg r, elemCmp (k + 1) shi) ], []))
            LDo (init @ guards, LGet (wReg r))
    | ShList esh ->
        // walk two cons chains (head@HDR, tail@HDR+4; nil = 0) element-wise; on a
        // common prefix the shorter list is the smaller
        let pa = freshTmp ctx
        let pb = freshTmp ctx
        let r = freshTmp ctx
        let notNil p = LPrim (NeW, [ LGet (wReg p); LConstW 0 ])
        let cond = LPrim (AndW, [ notNil pa; LPrim (AndW, [ notNil pb; LPrim (EqW, [ LGet (wReg r); LConstW 0 ]) ]) ])
        let body =
            [ LSet (wReg r, structCmpW ctx esh (LLoad (W, LGet (wReg pa), HDR)) (LLoad (W, LGet (wReg pb), HDR)) None)
              LIf (LPrim (EqW, [ LGet (wReg r); LConstW 0 ]),
                   [ LSet (wReg pa, LLoad (W, LGet (wReg pa), HDR + 4)); LSet (wReg pb, LLoad (W, LGet (wReg pb), HDR + 4)) ], []) ]
        LDo ([ LSet (wReg pa, wa); LSet (wReg pb, wb); LSet (wReg r, LConstW 0)
               LWhile (cond, body)
               LIf (LPrim (EqW, [ LGet (wReg r); LConstW 0 ]),
                    [ LSet (wReg r, LPrim (SubW, [ notNil pa; notNil pb ])) ], []) ],
             LGet (wReg r))
    | ShArr _ ->
        // ARRAYS compare by IDENTITY — a chosen divergence (DIVERGENCES.md):
        // equal only to themselves, ordered by address. The old element-wise
        // walk here both violated that and mis-strode packed arrays (a float
        // array's f64 halves read as 4-byte elements faulted).
        LPrim (SubW, [ LPrim (GtUW, [ wa; wb ]); LPrim (LtUW, [ wa; wb ]) ])

/// STRUCTURAL EQUALITY at a known shape -> a raw 0/1 word. Not `structCmpW …
/// = 0`: the two relations disagree on floats, where comparison is a total
/// order (so values sort) and equality is IEEE (so `nan = nan` is false, and
/// `[nan] = [nan]` with it). Everything else answers the same either way, and
/// the shapes that are IDENTITY here — arrays, classes — are the divergences
/// DIVERGENCES.md records.
let rec private structEqW (ctx : LowCtx) (sh : CmpShape) (wa : LExpr) (wb : LExpr) (wit : int option) : LExpr =
    match sh with
    | ShScalar | ShUScalar -> LPrim (EqW, [ wa; wb ])
    | ShStr -> LPrim (EqW, [ LCall ("$str_cmp", [ wa; wb ]); LConstW 0 ])
    | ShFloat -> LPrim (EqF, [ LLoad (F64, wa, HDR); LLoad (F64, wb, HDR) ])
    | ShInt64 | ShUInt64 -> LPrim (EqL, [ LLoad (I64, wa, HDR); LLoad (I64, wb, HDR) ])
    | ShHalf ->
        // widened, so -0.0h equals 0.0h and a NaN half equals nothing
        LPrim (EqF, [ LPrim (PromF, [ LCall ("$h2f", [ wa ]) ]); LPrim (PromF, [ LCall ("$h2f", [ wb ]) ]) ])
    | ShArr _ -> LPrim (EqW, [ wa; wb ])
    | ShTup shapes ->
        let ra = freshTmp ctx
        let rb = freshTmp ctx
        let r = freshTmp ctx
        let elemEq i shi = structEqW ctx shi (LLoad (W, LGet (wReg ra), HDR + 4 * i)) (LLoad (W, LGet (wReg rb), HDR + 4 * i)) None
        (match shapes with
         | [] -> LConstW 1
         | sh0 :: more ->
             let init = [ LSet (wReg ra, wa); LSet (wReg rb, wb); LSet (wReg r, elemEq 0 sh0) ]
             let guards = more |> List.mapi (fun k shi -> LIf (LGet (wReg r), [ LSet (wReg r, elemEq (k + 1) shi) ], []))
             LDo (init @ guards, LGet (wReg r)))
    | ShList esh ->
        // two cons chains, element by element; equal only if they run out
        // together (nil = 0)
        let pa = freshTmp ctx
        let pb = freshTmp ctx
        let r = freshTmp ctx
        let notNil p = LPrim (NeW, [ LGet (wReg p); LConstW 0 ])
        let cond = LPrim (AndW, [ notNil pa; LPrim (AndW, [ notNil pb; LGet (wReg r) ]) ])
        let body =
            [ LSet (wReg r, structEqW ctx esh (LLoad (W, LGet (wReg pa), HDR)) (LLoad (W, LGet (wReg pb), HDR)) None)
              LIf (LGet (wReg r),
                   [ LSet (wReg pa, LLoad (W, LGet (wReg pa), HDR + 4)); LSet (wReg pb, LLoad (W, LGet (wReg pb), HDR + 4)) ], []) ]
        LDo ([ LSet (wReg pa, wa); LSet (wReg pb, wb); LSet (wReg r, LConstW 1)
               LWhile (cond, body)
               LIf (LGet (wReg r),
                    [ LSet (wReg r, LPrim (EqW, [ notNil pa; notNil pb ])) ], []) ],
             LGet (wReg r))
    | ShOther ->
        // unknown/generic: the witness says whether the element is a RAW
        // scalar (compare the words) or a ref ($eqv walks it), exactly as
        // structCmpW does
        (match wit with
         | Some w ->
             let t = freshTmp ctx
             LDo ([ LIf (LPrim (EqW, [ LLoad (W, LGet (wReg w), 8); LConstW 0 ]),
                         [ LSet (wReg t, LPrim (EqW, [ wa; wb ])) ],
                         [ LSet (wReg t, LCall ("$eqv", [ wa; wb ])) ]) ],
                   LGet (wReg t))
         | None -> LCall ("$eqv", [ wa; wb ]))

// Should this `let`-bound var be rooted on the shadow stack for its scope? Only// Should this `let`-bound var be rooted on the shadow stack for its scope? Only
// a genuine pointer (RKRef) that is NOT a cell (cells are heap boxes with their
// own rooting) and NOT an unboxed scalar (those ride typed locals the GC never
// scans). Its value is even/pointer, so the odd-tag-skipping root scanner traces
// it correctly. Gated on gc — the standalone backend has no collector.
// Lower's desugar temps whose values are HEAP REFS by construction: the
// list-walk cursor/tail, the for-in array, the pattern-lambda scrutinee, the
// slice/range temporaries. Their schemes are the anonymous `?` (the desugar
// has no type to write), which classifies RKGen — but the values are always
// pointers, so they must be rooted like any other ref let-binder.
let private desugarRefTemps =
    Set.ofList [ "_rest"; "_tail"; "_arr"; "_arg"; "_ssrc"; "_sdst"; "_wdst"; "_wsrc"; "_rout" ]
/// FPP_CONSCHECK debug: trap when a REF-looking value (even, nonzero) about
/// to be STORED is not in the current allocation space — catches a stale
/// pointer at the write that resurrects it, with the writer in the backtrace.
// function-position on purpose: a TOP-LEVEL env read became a trapping
// stub INIT on the wasm-GC backend under self-host (BinDriver stubs value
// inits with unreachable; every probe precedent reads the env inline)
let private consCheckOn () = System.Environment.GetEnvironmentVariable "FPP_CONSCHECK" = "1"
let private chkStoreStmts (reg : int) : LStmt list =
    if consCheckOn () then
        [ LIf (LPrim (EqW, [ LPrim (AndW, [ LGet (wReg reg); LConstW 1 ]); LConstW 0 ]),
               [ LIf (LPrim (EqW, [ LCall ("$fpdbglive", [ LGet (wReg reg) ]); LConstW 0 ]),
                      [ LTrap ], []) ], []) ]
    else []

/// Can this operand be evaluated UNCONDITIONALLY? `select` computes both
/// arms, so an arm that could trap or write is not eligible. Integer divide
/// and remainder trap on zero; the float ones are IEEE and cannot. Loads are
/// excluded outright — an out-of-bounds one traps, and after the by-value
/// struct ABI the arms that matter are registers anyway.
let rec private selectSafe (e : LExpr) : bool =
    match e with
    | LConstW _ | LConstL _ | LConstF _ | LGet _ | LGetGlobal _ -> true
    | LPrim (op, xs) ->
        (match op with
         | DivSW | RemSW | DivUW | RemUW
         | DivSL | RemSL | DivUL | RemUL -> false
         | _ -> true)
        && List.forall selectSafe xs
    | _ -> false

let private shouldSlot (ctx : LowCtx) (v : VarId) (sch : Scheme) : bool =
    gc
    && ((dictTryFind ctx.LSt.CellVars (key v)).IsSome
        // a cell var's REGISTER holds the heap cell's pointer whatever the value
        // type says — a local `let mutable` cell held across a safepoint went
        // stale and was captured into a closure env (coredump'd cell$s edge), so
        // the pointer is slotted like any other ref binder
        // a BY-VALUE struct local holds no pointer — its fields live in
        // registers — so there is nothing for the collector to trace and
        // nothing to slot. Slotting one forced it back into a heap object.
        || ((structTyName ctx.LSt sch.Body).IsNone
            && (scalarLTy sch.Body).IsNone
            && (refKindOfTy sch.Body = RKRef
                || (Set.contains v.Name desugarRefTemps && refKindOfTy sch.Body <> RKRaw))))

// The element-witness register of a generic (`'a`) variable, when the enclosing
// function threads one. A cell var carries a pointer already (Slotted-covered);
// only a bare `'a`-typed, non-cell local needs the witness-conditional rooting.
let private genWitOf (ctx : LowCtx) (v : VarId) (sch : Scheme) : int option =
    if gc && (dictTryFind ctx.LSt.CellVars (key v)).IsNone then
        match prune sch.Body with TVar tv -> dictTryFind ctx.Witness tv.Id | _ -> None
    else None

// Does `k` get REASSIGNED (`v <- …`) anywhere in `e`? A mutable generic local
// that is assigned in its own body must NOT ride ActiveGen: ActiveGen roots a
// value by SNAPSHOTTING it before a safepoint and reloading it after, which
// silently UNDOES any `<-` that ran in between — a generic `let mutable acc`
// accumulated in a `for`/`while` (List.fold, Set.ofList) then always returned
// its initial value. Such a local stays an ordinary register instead.
let rec private assignsTo (k : string) (e : Expr) : bool =
    match e with
    | EAssign (v, x) -> key v = k || assignsTo k x
    | ELet (_, _, _, r, b) -> assignsTo k r || assignsTo k b
    | ELam (_, b) -> assignsTo k b
    | EApp (f, args) -> assignsTo k f || List.exists (assignsTo k) args
    | EIf (a, b, c) -> assignsTo k a || assignsTo k b || assignsTo k c
    | EMatch (s, cs) | ETry (s, cs) -> assignsTo k s || List.exists (fun (_, g, b) -> (match g with Some g -> assignsTo k g | None -> false) || assignsTo k b) cs
    | ETuple xs | EListLit xs | ESeq xs | EPrim (_, xs) | EArray (_, xs) | ECtor (_, _, xs) -> List.exists (assignsTo k) xs
    | ERecord (_, fs) -> List.exists (fun (_, x) -> assignsTo k x) fs
    | ERecordExt (_, b, fs) -> assignsTo k b || List.exists (fun (_, x) -> assignsTo k x) fs
    | EField (r, _, _) -> assignsTo k r
    | EFieldSet (r, _, _, x) -> assignsTo k r || assignsTo k x
    | EWhile (c, b) -> assignsTo k c || assignsTo k b
    | EIndex (_, a, i) | EArrayCreate (_, a, i) -> assignsTo k a || assignsTo k i
    | EIndexSet (_, a, i, x) -> assignsTo k a || assignsTo k i || assignsTo k x
    | EArrayLen (_, a) | EArrayPin (_, a) | EArrayUnpin (_, a) | EArrayBytes (_, a) | ECast (_, a, _) | ETypeTest (_, a) -> assignsTo k a
    | EIfaceCall (_, _, r, args) -> assignsTo k r || List.exists (assignsTo k) args
    | _ -> false

// Wrap a safepoint-bearing expression (an allocation or a call) so every active
// generic variable is rooted across it: push its value BEFORE — but only when the
// witness refMask says the value is a pointer (a raw `'a` is an even int the
// pointer-scanning shadow stack must not chase) — and reload the register AFTER,
// so a relocation is reflected. No active generics ⇒ unchanged (the common,
// non-generic case), so the blast radius is generic functions only.
let private rootActiveGen (ctx : LowCtx) (inner : LExpr) : LExpr =
    match ctx.ActiveGen with
    | [] -> inner
    | gens ->
        let refMask w = LLoad (W, LGet (wReg w), 8)
        let res = freshTmp ctx
        let pushes = gens |> List.map (fun (r, w) ->
            LIf (LPrim (EqW, [ refMask w; LConstW 0 ]), [], gcPushStmts (LGet (wReg r))))
        let reloads = gens |> List.rev |> List.map (fun (r, w) ->
            LIf (LPrim (EqW, [ refMask w; LConstW 0 ]), [],
                 [ LSetGlobal ("$sp", LPrim (SubW, [ LGetGlobal "$sp"; LConstW 4 ]))
                   LSet (wReg r, LLoad (W, LPrim (AddW, [ LGetGlobal "$roots"; LGetGlobal "$sp" ]), 0)) ]))
        LDo (pushes @ [ LSet (wReg res, inner) ] @ reloads, LGet (wReg res))

// A reassigned generic mutable is rooted through a PERSISTENT slot instead of
// ActiveGen's clobbering snapshot. `slotGenRaw` is the guard "the witness says
// raw" — the slot is only pushed/written/reloaded/popped in the ELSE (ref) arm,
// so a raw `'a` never reaches the pointer scanner and its `<-` is register-only.
let private slotGenRaw (wit : int) : LExpr = LPrim (EqW, [ LLoad (W, LGet (wReg wit), 8); LConstW 0 ])
let private gcSlotPush (reg : int) (wit : int) (slotReg : int) : LStmt =
    LIf (slotGenRaw wit, [],
         [ LSet (wReg slotReg, LPrim (AddW, [ LGetGlobal "$roots"; LGetGlobal "$sp" ]))
           LStore (W, LGet (wReg slotReg), 0, LGet (wReg reg))
           LSetGlobal ("$sp", LPrim (AddW, [ LGetGlobal "$sp"; LConstW 4 ])) ])
let private gcSlotPop (wit : int) : LStmt =
    LIf (slotGenRaw wit, [], [ LSetGlobal ("$sp", LPrim (SubW, [ LGetGlobal "$sp"; LConstW 4 ])) ])
// Reload each rooted register from its GC-updated slot after a safepoint (ref arm
// only). Mirrors rootActiveGen's post-reload, but there is no matching PUSH — the
// slot is persistent and kept current by every write-through, so a snapshot that
// could undo an intervening `<-` never exists.
let private reloadSlottedGen (ctx : LowCtx) (inner : LExpr) : LExpr =
    match ctx.SlottedGen with
    | [] -> inner
    | gens ->
        let res = freshTmp ctx
        let reloads = gens |> List.map (fun (reg, wit, slotReg) ->
            LIf (slotGenRaw wit, [], [ LSet (wReg reg, LLoad (W, LGet (wReg slotReg), 0)) ]))
        LDo (LSet (wReg res, inner) :: reloads, LGet (wReg res))

// the RKRef (pointer) variables a pattern binds — the match-arm analogue of a
// let-binder that must be rooted while the arm body runs (`let (a,b) = e` lowers
// to a PTuple match, and the tokenizer's `let kind, e = scanToken p` leaves the
// ref `kind` live across the allocating `scanTrailing e`). Raw/scalar binders
// and cells are excluded, as in shouldSlot.
// an ANONYMOUS binder type: a desugar that lost the real type writes `?`
// (Option .Value's payload tmp, the pattern-lambda temps). Its value may be
// a raw scalar — unconditionally rooting it as a REF let the collector's
// stale-edge tolerance NULL a live even int (witOf's witness register read
// 0: the stamped-member miscompile specimen, finally understood). These
// binders belong to the runtime-scan route (patCondBinders), never here.
let private isAnonTy (t : Type) : bool =
    match prune t with TCon ("?", []) -> true | _ -> false

let rec private patRefBinders (ctx : LowCtx) (pat : Pat) : (VarId * Scheme) list =
    let keep (v : VarId) (sch : Scheme) =
        (dictTryFind ctx.LSt.CellVars (key v)).IsNone && (scalarLTy sch.Body).IsNone
        && refKindOfTy sch.Body = RKRef && not (isAnonTy sch.Body)
    match pat with
    | PVar (v, sch) -> if keep v sch then [ v, sch ] else []
    | PAs (p, v, sch) -> (if keep v sch then [ v, sch ] else []) @ patRefBinders ctx p
    | PCtor (_, _, subs) | PTuple subs | PListLit subs | PArrLit (_, subs) -> List.collect (patRefBinders ctx) subs
    | PAnd (a, b) -> patRefBinders ctx a @ patRefBinders ctx b
    | PCons (h, tl) -> patRefBinders ctx h @ patRefBinders ctx tl
    // an or-pattern binds the SAME names in every alternative, and the binder
    // rides a register whichever alternative matched — collect from the first.
    // (`| TVar v, other | other, TVar v ->` left `other` unrooted across the
    // arm's `occurs` call; the register went stale and unify walked a moved
    // Type, the measured 16 MB fault in prune-under-adjustLevels.)
    | POr (p :: _) -> patRefBinders ctx p
    | _ -> []

// GENERIC (`'a`) pattern binders whose element witness is in scope — the arm-body
// analogue of a generic let. Each is rooted conditionally across the arm's
// safepoints (a `h::t` head held across a later allocation, say).
// GENERIC (`'a`) pattern binders whose element witness is in scope — the arm-body
// analogue of a generic let. Each is rooted conditionally across the arm's
// safepoints (a `h::t` head held across a later allocation, say).
// HISTORY: the original keep/witOf two-pass shape here mysteriously
// misbehaved under the linear self-host. The mystery is SOLVED and the
// causes are fixed — un-annotated local-lambda params were never rooted
// across safepoints (emitLambdaLow's rootArgGen), and a field access whose
// owner inference lost compiled as a SILENT index-0 read (recFieldIdxE).
// The annotated two-pass shape now fixpoints byte-exactly; this single-
// lookup form simply stays as the clearer code.
let rec private patGenBinders (ctx : LowCtx) (pat : Pat) : (VarId * int) list =
    let pick (v : VarId) (sch : Scheme) : (VarId * int) list =
        if (dictTryFind ctx.LSt.CellVars (key v)).IsSome then []
        else
            match prune sch.Body with
            | TVar tv ->
                (match dictTryFind ctx.Witness tv.Id with
                 | Some w -> [ v, w ]
                 | None -> [])
            | _ -> []
    match pat with
    | PVar (v, sch) -> pick v sch
    | PAs (p, v, sch) -> pick v sch @ patGenBinders ctx p
    | PCtor (_, _, subs) | PTuple subs | PListLit subs | PArrLit (_, subs) -> List.collect (patGenBinders ctx) subs
    | PAnd (a, b) -> patGenBinders ctx a @ patGenBinders ctx b
    | PCons (h, tl) -> patGenBinders ctx h @ patGenBinders ctx tl
    | POr (p :: _) -> patGenBinders ctx p   // same-binders-per-alternative, see patRefBinders
    | _ -> []

// Pattern binders whose static type is UNRESOLVED — not provably raw, not
// provably ref, and no witness in scope (a desugar lost the type; see the
// list-walk / pattern-lambda desugars in Lower). The binder's value came from
// a slot of the SCRUTINEE object, so the object's own scan map answers
// ref-vs-raw at runtime ($tidscans): each is rooted conditionally through the
// SlottedGen machinery with a fabricated 1-word witness. Top-level positions
// only — each carries its byte offset within the scrutinee.
let private patCondBinders (ctx : LowCtx) (pat : Pat) : (VarId * int) list =
    let st = ctx.LSt
    let dropped (v : VarId) (s : Scheme) =
        (dictTryFind st.CellVars (key v)).IsNone
        && (scalarLTy s.Body).IsNone
        && refKindOfTy s.Body <> RKRaw
        && (refKindOfTy s.Body <> RKRef || isAnonTy s.Body)
        && (match prune s.Body with TVar tv -> (dictTryFind ctx.Witness tv.Id).IsNone | _ -> true)
    let pick (off : int) (p : Pat) =
        match p with
        | PVar (v, sch) when dropped v sch -> Some (v, off)
        | _ -> None
    match pat with
    | PCons (h, t) -> List.choose id [ pick HDR h; pick (HDR + 4) t ]
    | PTuple subs -> subs |> List.mapi (fun i p -> pick (HDR + 4 * i) p) |> List.choose id
    | PCtor (case, _, subs) ->
        // an INLINE case's slots are not four bytes apart: read each binder's
        // offset from the case layout, and skip the ones the layout stores
        // RAW (a scalar slot holds no pointer to root)
        (match casePodOf st case with
         | Some (layout, _, _) when List.length subs = (List.length (dictPairs layout)) - 1 ->
             subs
             |> List.mapi (fun i p ->
                 match dictTryFind layout ("Item" + string (i + 1)) with
                 | Some (off, kind) when (storLTy kind).IsNone -> pick off p
                 | _ -> None)
             |> List.choose id
         | _ -> subs |> List.mapi (fun i p -> pick (HDR + 4 * (i + 1)) p) |> List.choose id)
    | _ -> []

let private isSafepointNode (e : Expr) : bool =
    match e with
    | EApp _ | EIfaceCall _ | ERecord _ | ERecordExt _ | ETuple _ | ECtor _
    | EArray _ | EArrayCreate _ | EListLit _ | EPrim _
    // a field/element read of a boxed scalar allocates the box; a match/try can
    // allocate while dispatching (a compare box, a cell). Conservatively a safepoint.
    | EField _ | EIndex _ | EMatch _ | ETry _ -> true
    | _ -> false

// Root every active generic (ctx.ActiveGen) across an allocating/calling node — a
// GC there can move a REF `'a` whose register would go stale. Generic functions
// only (ActiveGen empty elsewhere). Control-flow nodes recurse to their
// allocating sub-expressions, each wrapped in turn.
/// No call and no allocation anywhere in this expression, so nothing in it can
/// reach a GC safepoint. An element read only needs its `ar`/`ir`/`fv` temps to
/// pin values ACROSS such a point; without one the address can be spelled
/// inline, which is six instructions less per access and — more to the point —
/// leaves the load depending on the induction variable alone, so the hardware
/// can keep several misses in flight instead of chaining them.
let rec private lowSafeE (e : LExpr) : bool =
    match e with
    | LAlloc _ | LCall _ | LTailCall _ | LCallIndirect _ | LCallIdx _ -> false
    | LPrim (_, xs) -> xs |> List.forall lowSafeE
    | LLoad (_, a, _) -> lowSafeE a
    // a widening conversion arrives as a small LDo of plain binds; look inside
    // rather than refusing it, or every f32 and byte element keeps its temps
    | LDo (ss, t) -> lowSafeE t && ss |> List.forall lowSafeS
    | _ -> true

and private lowSafeS (st : LStmt) : bool =
    match st with
    | LSet (_, v) | LEval v -> lowSafeE v
    | _ -> false

/// an EField chain rooted at a variable, as its dotted leaf path: `b.Lo.PX`
/// over a by-value struct local is the register named "Lo.PX"
let rec private structVarPath (e : Expr) : (VarId * string) option =
    match e with
    | EField (EVar (v, _), fn, _) | EField (EVarI (v, _, _), fn, _) -> Some (v, fn)
    | EField (inner, fn, _) ->
        (match structVarPath inner with Some (v, p) -> Some (v, p + "." + fn) | None -> None)
    | _ -> None

/// The dotted LEAF path a field chain names inside a by-value struct GLOBAL,
/// with the leaf's storage kind — `gb.Min.X` on a `Box3d` global is
/// ("$g<hash>", "Min.X", "float"), which is one per-field global read.
let private globalStructPath (st : St) (e : Expr) : (string * string * string) option =
    let rec walk (x : Expr) : (VarId * string) option =
        match x with
        | EField ((EVar (v, _) | EVarI (v, _, _)), fn, _) -> Some (v, fn)
        | EField (inner, fn, _) ->
            (match walk inner with Some (v, p) -> Some (v, p + "." + fn) | None -> None)
        | _ -> None
    match walk e with
    | Some (v, path) when (dictTryFind st.Globals (key v)).IsSome ->
        let g = uniqueName "$g" (key v)
        (match dictTryFind globalStructTy g with
         | Some tn ->
             (match structAbiOf st tn with
              | Some ls ->
                  (match ls |> List.tryPick (fun (fn2, _, _, k) -> if fn2 = path then Some k else None) with
                   | Some k -> Some (g, path, k)
                   | None -> None)
              | None -> None)
         | None -> None)
    | _ -> None

/// Resolve a chain of inline-struct field accesses to (base expression,
/// absolute offset, field type). `box.Lo.PX` is one double at
/// offsetof(Box,Lo) + offsetof(V2d,PX) — the address C computes for the same
/// expression — rather than a pointer hop through a heap V2d. Folding stops at
/// a field that is a REFERENCE: there the pointer really must be followed.
let rec private podChain (st : St) (e : Expr) : (Expr * int * string) option =
    match e with
    | EField (inner, fname, owner) when (podOf st owner).IsSome ->
        let (layout, _, _) = optGet (podOf st owner)
        (match dictTryFind layout fname with
         | Some (off, ty) ->
             (match podChain st inner with
              | Some (b, off0, tyi) when (layInlineFields (fun n -> dictTryFind st.RecFieldTys n) 0 tyi).IsSome ->
                  Some (b, off0 + off - HDR, ty)
              | Some _ -> None                      // parent field is a pointer
              | None -> Some (inner, off, ty))
         | None -> None)
    | _ -> None

/// the same chain when it bottoms out in a POD ARRAY element: the offset is
/// then relative to the element, and the whole access is one load off the
/// element address with no object in between
let private podChainElem (st : St) (e : Expr) : (string * Expr * Expr * int * string) option =
    match podChain st e with
    | Some (EIndex (ek, arr, i), off, ty) when (podArrOf st ek).IsSome -> Some (ek, arr, i, off, ty)
    | _ -> None

/// The scalar fields this literal supplies, each with its offset RELATIVE TO
/// THE OBJECT, or None when some field is not a scalar the literal spells out.
/// A field that is itself an inline struct recurses, so `{ Lo = { PX = ... } }`
/// flattens to its leaves rather than falling back.
///
/// Without this, `arr.[i] <- { ... }` materialises the record on the HEAP and
/// copies it back out — an allocation per element. With a large array live, the
/// collector work behind those allocations dwarfs the loop doing the storing:
/// on the shapes benchmark the nested-Box store alone was 3.9 of 4.7 billion
/// instructions, and the whole fill loop 8.4 billion against the read loop's 0.
let rec private podFlatFields (st : St) (layout : Dict<string, int * string>)
                              (order : string list) (baseOff : int)
                              (flds : (string * Expr) list) : (int * string * Expr) list option =
    if List.isEmpty order then None
    else
        let step (acc : (int * string * Expr) list option) (fn : string) =
            match acc, dictTryFind layout fn, flds |> List.tryPick (fun (f, x) -> if f = fn then Some x else None) with
            | Some got, Some (off, kind), Some fe ->
                if (storLTy kind).IsSome then Some (got @ [ (baseOff + off, kind, fe) ])
                else
                    // an inline struct field: its own literal's leaves, shifted
                    // by where the nested layout starts inside this one
                    match podOf st kind, fe with
                    | Some (inner, _, _), ERecord (_, innerFlds) ->
                        let innerOrder = match dictTryFind st.RecFields kind with Some o -> o | None -> []
                        match podFlatFields st inner innerOrder (baseOff + off - HDR) innerFlds with
                        | Some more -> Some (got @ more)
                        | None -> None
                    | _ -> None
            | _ -> None
        List.fold step (Some []) order

let private podElemFlat (st : St) (ek : string) (flds : (string * Expr) list) : (int * string * Expr) list option =
    match podArrOf st ek with
    | None -> None
    | Some (layout, _) ->
        let order = match dictTryFind st.RecFields ek with Some o -> o | None -> []
        podFlatFields st layout order 0 flds

let rec private coreToLowE (ctx : LowCtx) (e : Expr) : LExpr =
    let r = coreToLowEBody ctx e
    if isSafepointNode e then
        let r = if List.isEmpty ctx.ActiveGen then r else rootActiveGen ctx r
        if List.isEmpty ctx.SlottedGen then r else reloadSlottedGen ctx r
    else r
and private coreToLowEBody (ctx : LowCtx) (e : Expr) : LExpr =
    let st = ctx.LSt
    match e with
    | ELit (LInt s) when s.EndsWith "L" || s.EndsWith "l" ->
        lowBoxI ctx (LConstL (parseI64Lit (s.Substring (0, s.Length - 1))))
    | ELit (LInt s) ->
        // strip an integer TYPE suffix before parsing — int16 `s`, uint16 `us`,
        // sbyte `y`, byte `uy`, uint32 `u`, nativeint `n` — else Int32.TryParse
        // rejects it and the literal silently becomes 0. (int64 `L` handled above.)
        let digits =
            match [ "us"; "uy"; "un"; "s"; "y"; "u"; "n" ] |> List.tryFind (fun sfx -> s.EndsWith sfx) with
            | Some suf -> s.Substring (0, s.Length - suf.Length)
            | None -> s
        lowInt (parseI32Lit digits)
    // a HALF literal is rounded ONCE, here, into its 16 raw bits — a half
    // value IS those bits at rest, not a boxed double
    | ELit (LFloat s) when s.EndsWith "h" || s.EndsWith "H" -> LConstW (halfBits (parseFloatLit s))
    | ELit (LFloat s) -> lowBoxF ctx (LConstF (parseFloatLit s))
    | ELit (LBool b) -> lowInt (if b then 1 else 0)
    | ELit (LChar raw) -> lowInt (Fpp.Backend.StrLit.charCode raw)
    | ELit LUnit | ELit LNull -> lowInt 0
    | ELit (LString s) -> lowStrConst st s
    | EVar (v, _) | EVarI (v, _, _) when (dictTryFind st.Externs v.Name).IsSome -> lowInt 0
    | EVar (v, _) | EVarI (v, _, _) -> dictSet nameOf (key v) v.Name; lowVarByKey ctx (key v)
    | ELet (true, _, _, ELam _, _) ->
        // a recursive local-function group: every member may reference every
        // other, so bind them all to CELLS first (their pointers are stable),
        // build each closure over those cells, then fill the cells. Reads
        // dereference the cell; a capture grabs the cell pointer. Handles both
        // self-recursion (a one-member group) and mutual `… and …`.
        let members, body = recGroupOf e
        let regs = members |> List.map (fun (v, lam) -> v, lam, freshReg ctx (key v))
        for v, _, _ in regs do dictSet ctx.LSt.CellVars (key v) true
        if gc then
            // the registers holding the group's cells go stale across the SIBLING
            // cell allocations and the closure fills; keep each cell pointer in a
            // shadow-stack slot, read through it, and build each closure BEFORE
            // re-reading its cell for the store (the store-order rule).
            let withA = regs |> List.map (fun (v, lam, id) -> v, lam, id, freshTmp ctx)
            let allocPush = withA |> List.collect (fun (_, _, id, aR) ->
                [ LSet (wReg id, lowMkCell ctx RKRef (lowInt 0))
                  LSet (wReg aR, LPrim (AddW, [ LGetGlobal "$roots"; LGetGlobal "$sp" ]))
                  LStore (W, LGet (wReg aR), 0, LGet (wReg id))
                  LSetGlobal ("$sp", LPrim (AddW, [ LGetGlobal "$sp"; LConstW 4 ])) ])
            for v, _, _, aR in withA do dictSet ctx.Slotted (key v) (LGet (wReg aR))
            let fills = withA |> List.collect (fun (_, lam, _, aR) ->
                // fresh temp for the closure value: the member's own register
                // keeps the cell pointer (pre-lowered eta references read it)
                let cv = freshTmp ctx
                [ LSet (wReg cv, coreToLowE ctx lam)
                  LStore (W, LLoad (W, LGet (wReg aR), 0), cellOff (), LGet (wReg cv)) ])
            let bodyLow = coreToLowE ctx body
            for v, _, _, _ in withA do dictRemove ctx.Slotted (key v)
            let resReg = freshTmp ctx
            LDo (allocPush @ fills
                 @ [ LSet (wReg resReg, bodyLow)
                     LSetGlobal ("$sp", LPrim (SubW, [ LGetGlobal "$sp"; LConstW (4 * List.length withA) ])) ],
                 LGet (wReg resReg))
        else
        let allocs = regs |> List.map (fun (_, _, id) -> LSet (wReg id, lowMkCell ctx RKRef (lowInt 0)))
        let fills = regs |> List.map (fun (_, lam, id) -> LStore (W, LGet (wReg id), cellOff (), coreToLowE ctx lam))
        LDo (allocs @ fills, coreToLowE ctx body)
    | ELet (_, v, sch, rhs, body) when shouldSlot ctx v sch ->
        let addrReg = freshTmp ctx
        let addr = LGet (wReg addrReg)
        let initVal = lowSlotInit ctx v sch rhs
        // The value is ALREADY in a live slot — the binder is a copy of one
        // (`match t with …` re-binds the parameter it scrutinises). A second
        // slot roots the same pointer twice: the collector updates the first,
        // so this binder can simply name it. Every recursive function that
        // matches on its own argument paid the extra push, pop and indirection.
        // Excluded when the binder is ASSIGNED — aliasing would write through
        // to the binding it was copied from.
        let aliasOf =
            match rhs with
            | EVar (sv, _) | EVarI (sv, _, _) ->
                (match dictTryFind ctx.Slotted (key sv) with
                 // ... and the SOURCE must not be a cell either. A cell var's
                 // slot holds the POINTER TO THE CELL, not the value, so
                 // aliasing a binder to it hands the binder a cell where a
                 // value belongs — `let mutable got` filled through
                 // `f (&got)`, then read as `got.N`, returned a field of the
                 // cell object. Only the new binder was checked, so the bug
                 // needed the receiver to be address-taken AND the member to
                 // be inlined, which is why it appeared the day inlining
                 // became the default.
                 // ... and NEVER for a BY-VALUE STRUCT. Naming the source's
                 // slot is aliasing, and `let q = r` on a struct COPIES — a
                 // later `r.Name <- …` must not be visible through `q`. The
                 // assignment guards above do not catch it, because a FIELD
                 // write is not an assignment to the variable, and for a
                 // reference type that distinction is exactly right.
                 | Some a when not (assignsTo (key v) body) && not (assignsTo (key sv) body)
                               && (dictTryFind ctx.LSt.CellVars (key v)).IsNone
                               && (dictTryFind ctx.LSt.CellVars (key sv)).IsNone
                               && (structCopyTyOf ctx.LSt sch rhs).IsNone -> Some a
                 | _ -> None)
            | _ -> None
        match aliasOf with
        | Some a ->
            dictSet ctx.Slotted (key v) a
            let bodyLow = coreToLowE ctx body
            dictRemove ctx.Slotted (key v)
            bodyLow
        | None ->
        dictSet ctx.Slotted (key v) addr
        let bodyLow = coreToLowE ctx body
        dictRemove ctx.Slotted (key v)
        let resReg = freshTmp ctx
        LDo ([ LSet (wReg addrReg, LPrim (AddW, [ LGetGlobal "$roots"; LGetGlobal "$sp" ]))
               LStore (W, addr, 0, initVal)
               LSetGlobal ("$sp", LPrim (AddW, [ LGetGlobal "$sp"; LConstW 4 ]))
               LSet (wReg resReg, bodyLow)
               LSetGlobal ("$sp", LPrim (SubW, [ LGetGlobal "$sp"; LConstW 4 ])) ],
             LGet (wReg resReg))
    | ELet (_, v, sch, rhs, body) when (genWitOf ctx v sch).IsSome && not (assignsTo (key v) body) ->
        // a GENERIC (`'a`) let: bind normally, then track it as an active generic
        // for its body scope so every safepoint roots it conditionally (its own
        // witness decides ref vs raw). The register is its home; reads are LGet.
        // A REASSIGNED generic mutable is excluded (assignsTo) — see genWitOf.
        let bind = lowLetBind ctx v sch rhs
        let reg = regOf ctx (key v)
        let saved = ctx.ActiveGen
        ctx.ActiveGen <- (reg, optGet (genWitOf ctx v sch)) :: ctx.ActiveGen
        let bodyLow = coreToLowE ctx body
        ctx.ActiveGen <- saved
        LDo ([ bind ], bodyLow)
    | ELet (_, v, sch, rhs, body) when (genWitOf ctx v sch).IsSome ->
        // a REASSIGNED generic mutable (the non-assigned one hit the case above):
        // ActiveGen would UNDO its `<-`, so root it through a PERSISTENT
        // witness-conditional slot instead — push once, write-through on `<-`,
        // reload from the GC-updated slot after each safepoint, pop at scope end.
        let bind = lowLetBind ctx v sch rhs
        let reg = regOf ctx (key v)
        let wit = optGet (genWitOf ctx v sch)
        let slotReg = freshTmp ctx
        let saved = ctx.SlottedGen
        ctx.SlottedGen <- (reg, wit, slotReg) :: ctx.SlottedGen
        let bodyLow = coreToLowE ctx body
        ctx.SlottedGen <- saved
        let resReg = freshTmp ctx
        LDo ([ bind; gcSlotPush reg wit slotReg; LSet (wReg resReg, bodyLow); gcSlotPop wit ], LGet (wReg resReg))
    | ELet (_, v, sch, rhs, body) ->
        LDo ([ lowLetBind ctx v sch rhs ], coreToLowE ctx body)
    | ESeq xs ->
        let rec go (xs : Expr list) : LExpr =
            match xs with
            | [] -> lowInt 0
            | [ x ] -> coreToLowE ctx x
            | x :: rest -> LDo (coreToLowS ctx x, go rest)
        go xs
    // byref-as-stack-offset, callee side: the dispatch on a MARKED param
    // grows a TAGGED arm — raw load/store at the untagged address. The else
    // path re-lowers the ORIGINAL shape with the param aliased to a fresh
    // register, which these arms do not match (the alias's key carries no
    // BrParamPay entry). Wide scalars JOIN ON A TYPED REGISTER with one
    // flatBox after the LDo — box-elim pushes through LDo, so an arithmetic
    // consumer cancels it and the read allocates nothing; joining on the
    // word register instead re-boxed per read inside the branch, where the
    // peephole cannot see the pair.
    //
    // a FIELD CHAIN over a struct payload: the raw arm is one typed load at
    // the leaf's offset
    | EField _ when
          (match brFieldSpine e with
           | Some (pv, path) ->
               (match dictTryFind ctx.BrPays (key pv) with
                | Some pay ->
                    not (pay.StartsWith "#")
                    && (dictTryFind ctx.Regs (key pv)).IsSome
                    && (match structAbiOf st pay with
                        | Some fs -> fs |> List.exists (fun (fn2, _, _, _) -> fn2 = path)
                        | None -> false)
                | None -> false)
           | None -> false) ->
        let (pv, path) = optGet (brFieldSpine e)
        let pay = optGet (dictTryFind ctx.BrPays (key pv))
        (match structAbiOf st pay |> Option.bind (List.tryPick (fun (fn2, off, vty, kind) -> if fn2 = path then Some (off, vty, kind) else None)) with
         | Some (off, _vty, kind) ->
             let pReg = optGet (dictTryFind ctx.Regs (key pv))
             let ar = freshTmp ctx
             let aliasV = { Path = "(broff)"; Offset = ar; Name = "_bra" + string ar }
             dictSet ctx.Regs (key aliasV) ar
             // a ROOTED param's alias reads through the SAME slot, or the
             // else arm would use a register the collector does not update
             (match dictTryFind ctx.Slotted (key pv) with
              | Some sa -> dictSet ctx.Slotted (key aliasV) sa
              | None -> ())
             let aliased = brAliasSub (key pv) aliasV e
             let addr = LPrim (SubW, [ brParamVal ctx pv pReg; LConstW 1 ])
             let tagged = LPrim (AndW, [ brParamVal ctx pv pReg; LConstW 1 ])
             let (sty, _) = optGet (storLTy kind)
             let pre = LSet (wReg ar, LGet (wReg pReg))
             (match kind with
              | "float" | "double" | "int64" | "uint64" | "float32" | "single" ->
                  let jt = match kind with "int64" | "uint64" -> I64 | _ -> F64
                  let rawE =
                      match kind with
                      | "float32" | "single" -> LPrim (PromF, [ LLoad (F32, addr, off) ])
                      | _ -> LLoad (jt, addr, off)
                  let r = freshTmpT ctx jt
                  let treg = { Id = r; RTy = jt }
                  LDo ([ pre
                         LIf (tagged,
                              [ LSet (treg, rawE) ],
                              [ LSet (treg, flatUnbox jt (coreToLowE ctx aliased)) ]) ],
                       flatBox ctx jt (LGet treg))
              | _ ->
                  // int family: storBox is shifts and a tag — both arms ride
                  // the word register with nothing allocated
                  let r = freshTmp ctx
                  LDo ([ pre
                         LIf (tagged,
                              [ LSet (wReg r, storBox ctx kind (LLoad (sty, addr, off))) ],
                              [ LSet (wReg r, coreToLowE ctx aliased) ]) ],
                       LGet (wReg r)))
         | None ->
             // unreachable: the guard checked the leaf exists
             err st "wasm-linear LowIR: $broff leaf vanished"
             lowInt 0)
    | EIf (ETypeTest ("ByRefView", (EVar (pv, _) | EVarI (pv, _, _))), _, _) when
          (dictTryFind ctx.BrPays (key pv)).IsSome
          && (dictTryFind ctx.Regs (key pv)).IsSome
          && (brReadShape (pv.Path, pv.Offset) e || (brWriteShape (pv.Path, pv.Offset) e).IsSome) ->
        let pay = optGet (dictTryFind ctx.BrPays (key pv))
        let pReg = optGet (dictTryFind ctx.Regs (key pv))
        let ar = freshTmp ctx
        let aliasV = { Path = "(broff)"; Offset = ar; Name = "_bra" + string ar }
        dictSet ctx.Regs (key aliasV) ar
        // a ROOTED param's alias reads through the SAME slot, or the else
        // arm would use a register the collector does not update — a cell
        // moved by the rhs's own allocation was then written at its old
        // address
        (match dictTryFind ctx.Slotted (key pv) with
         | Some sa -> dictSet ctx.Slotted (key aliasV) sa
         | None -> ())
        let aliased = brAliasSub (key pv) aliasV e
        let addr = LPrim (SubW, [ brParamVal ctx pv pReg; LConstW 1 ])
        let tagged = LPrim (AndW, [ brParamVal ctx pv pReg; LConstW 1 ])
        let pre = LSet (wReg ar, LGet (wReg pReg))
        (match brWriteShape (pv.Path, pv.Offset) e with
         | Some (_, rhs2) ->
             let rawStores =
                 match pay with
                 | "#w" | "#r" -> [ LStore (W, addr, 0, coreToLowE ctx rhs2) ]
                 | "#f64" -> [ LStore (F64, addr, 0, flatUnbox F64 (coreToLowE ctx rhs2)) ]
                 | "#i64" -> [ LStore (I64, addr, 0, flatUnbox I64 (coreToLowE ctx rhs2)) ]
                 | "#f32" -> [ LStore (F32, addr, 0, flatUnbox F32 (coreToLowE ctx rhs2)) ]
                 | tn ->
                     // scatter the rhs leaf by leaf — lowStructBind peels
                     // the lets a computed literal arrives wrapped in, so
                     // no object is built on the way
                     (match structAbiOf st tn with
                      | Some fields ->
                          let k = "$broffw$" + string (freshTmp ctx)
                          let binds = lowStructBind ctx k tn rhs2
                          let (_, fmap) = optGet (dictTryFind ctx.StructVars k)
                          dictRemove ctx.StructVars k
                          binds
                          @ (fields |> List.map (fun (fn2, off, vty, kind) ->
                                 let r = match dictTryFind fmap fn2 with Some r -> r | None -> 0
                                 let (sty, _) = optGet (storLTy kind)
                                 LStore (sty, addr, off, LGet { Id = r; RTy = vty })))
                      | None ->
                          err st ("wasm-linear LowIR: $broff write payload has no layout: " + tn)
                          [])
             LDo ([ pre; LIf (tagged, rawStores, [ LEval (coreToLowE ctx aliased) ]) ],
                  lowInt 0)
         | None ->
             (match pay with
              | "#w" | "#r" ->
                  let r = freshTmp ctx
                  LDo ([ pre
                         LIf (tagged,
                              [ LSet (wReg r, LLoad (W, addr, 0)) ],
                              [ LSet (wReg r, coreToLowE ctx aliased) ]) ],
                       LGet (wReg r))
              | "#f64" | "#i64" | "#f32" ->
                  let jt = match pay with "#i64" -> I64 | _ -> F64
                  let rawE =
                      match pay with
                      | "#f32" -> LPrim (PromF, [ LLoad (F32, addr, 0) ])
                      | "#i64" -> LLoad (I64, addr, 0)
                      | _ -> LLoad (F64, addr, 0)
                  let r = freshTmpT ctx jt
                  let treg = { Id = r; RTy = jt }
                  LDo ([ pre
                         LIf (tagged,
                              [ LSet (treg, rawE) ],
                              [ LSet (treg, flatUnbox jt (coreToLowE ctx aliased)) ]) ],
                       flatBox ctx jt (LGet treg))
              | tn ->
                  // a WHOLE-struct read: the raw arm rebuilds the object
                  // from the slot (this shape materialises on every path —
                  // .NET boxes a struct entering a uniform context too)
                  (match structAbiOf st tn, podOf st tn with
                   | Some fields, Some (layout, size, firstRefWord) ->
                       let items =
                           fields |> List.map (fun (_, off, vty, kind) ->
                               let (sty, _) = optGet (storLTy kind)
                               (off, sty, vty, false, LLoad (sty, addr, off)))
                       let c = cidRec st tn
                       let r = freshTmp ctx
                       LDo ([ pre
                              LIf (tagged,
                                   [ LSet (wReg r, lowPodBuildAt ctx (if c >= 0 then "inl:" + string c else "inl@" + tn) c layout size firstRefWord items) ],
                                   [ LSet (wReg r, coreToLowE ctx aliased) ]) ],
                            LGet (wReg r))
                   | _ ->
                       err st ("wasm-linear LowIR: $broff read payload has no layout: " + tn)
                       lowInt 0)))
    | EIf (c, a, b) ->
        // a JOIN of two 64-bit scalars keeps the value RAW across the merge.
        // The word temp below is a uniform slot, so both arms boxed their
        // result and the consumer unboxed it again — the last shape in which
        // a float still allocated on an ordinary path.
        let joinTy =
            match printConOf ctx.LSt e with
            | "float" | "double" -> Some F64
            | "int64" | "uint64" -> Some I64
            | _ -> None
        // FPP_JOIN_DBG=1: the join type this `if` resolved to, and each arm's.
        // A join that is not the arms' scalar type is the shape that boxes —
        // `a=[float] b=[?]` is how the anonymous type leaking out of
        // `printConOf` was found, and printing the arms beside the result is
        // what separates "one arm is unknown" from "both are".
        if System.Environment.GetEnvironmentVariable "FPP_JOIN_DBG" = "1" then
            eprintfn "JOIN [%s] a=[%s] b=[%s] :: %s" (printConOf ctx.LSt e) (printConOf ctx.LSt a) (printConOf ctx.LSt b) (printExpr e)
        (match joinTy with
         | Some t ->
             let condE = coreToLowE ctx c
             let aE = flatUnbox t (coreToLowE ctx a)
             let bE = flatUnbox t (coreToLowE ctx b)
             // BRANCHLESS when both arms are safe to evaluate: `select` is one
             // instruction where the branch is a block, and the engines keep
             // it in registers. `Box3d.ExtendedBy` is six of these and was
             // sixteen branches; clang's wasm for the same source emits six
             // selects and runs the benchmark in 70 ms against our 158.
             if selectSafe aE && selectSafe bE && selectSafe condE then
                 flatBox ctx t (LPrim (SelV, [ aE; bE; condE ]))
             else
             let r = freshTmpT ctx t
             let reg = { Id = r; RTy = t }
             LDo ([ LIf (condE,
                         [ LSet (reg, aE) ],
                         [ LSet (reg, bE) ]) ],
                  flatBox ctx t (LGet reg))
         | None ->
             let r = freshTmp ctx
             LDo ([ LIf (coreToLowE ctx c,
                         [ LSet (wReg r, coreToLowE ctx a) ],
                         [ LSet (wReg r, coreToLowE ctx b) ]) ],
                  LGet (wReg r)))
    | EWhile (_, _) | EAssign (_, _) -> LDo (coreToLowS ctx e, lowInt 0)
    | EPrim ("+t", [ a; b ]) ->
        // GC: root `a` across `b`'s evaluation — `"x" + string n` allocates
        // in $itoa while a's pointer waits un-rooted in a temp, and a
        // collection there hands $str_cat a stale string. $str_cat guards
        // its own alloc; the caller's window is this one. Exception-safe:
        // the ETry lowering restores $sp at every handler entry.
        if gc then
            let ra = freshTmp ctx
            let rb = freshTmp ctx
            LDo ([ LCallVoidS ("$spush", [ coreToLowE ctx a ])
                   LSet (wReg rb, coreToLowE ctx b)
                   LSet (wReg ra, LCall ("$spop", [])) ],
                 LCall ("$str_cat", [ LGet (wReg ra); LGet (wReg rb) ]))
        else LCall ("$str_cat", [ coreToLowE ctx a; coreToLowE ctx b ])
    // `&&`/`||` MUST short-circuit: the right operand can have effects or THROW
    // (e.g. `n = xs.Length && List.zip xs ys …` — the zip must not run when the
    // lengths differ). Lowering them to AndW/OrW evaluated both sides and made
    // the self-hosted emitter zip mismatched lists. `if a then b else false`.
    | EPrim ("&&", [ a; b ]) ->
        let r = freshTmp ctx
        LDo ([ LIf (coreToLowE ctx a, [ LSet (wReg r, coreToLowE ctx b) ], [ LSet (wReg r, lowInt 0) ]) ], LGet (wReg r))
    | EPrim ("||", [ a; b ]) ->
        let r = freshTmp ctx
        LDo ([ LIf (coreToLowE ctx a, [ LSet (wReg r, lowInt 1) ], [ LSet (wReg r, coreToLowE ctx b) ]) ], LGet (wReg r))
    // float and float32 arithmetic. A float32 is its OWN value set: every
    // operation answers the single-precision result, which is what the
    // rounding below makes true — computing in double and rounding once to
    // single is exactly the single-rounded answer for + - * / (53 bits is
    // more than the 2*24+2 a double rounding needs to be safe). Without it
    // `0.1f + 0.2f = 0.3f` was FALSE here and true in .NET, and every
    // float32 result carried digits a single cannot hold.
    | EPrim (op, [ a; b ]) when (op.EndsWith "f" || op.EndsWith "s") && List.contains (op.Substring (0, op.Length - 1)) [ "+"; "-"; "*"; "/" ] ->
        let single = op.EndsWith "s"
        let bop = op.Substring (0, op.Length - 1)
        if single then
            // SINGLE arithmetic, in single: the operands are f32 and so is the
            // result. (Boundary promote/demote pairs cancel, so a chain of
            // float32 work stays in f32 registers throughout.)
            let sa = flatUnbox F32 (coreToLowE ctx a)
            let sb = flatUnbox F32 (coreToLowE ctx b)
            let sop = match bop with | "+" -> AddS | "-" -> SubS | "*" -> MulS | _ -> DivS
            flatBox ctx F32 (LPrim (sop, [ sa; sb ]))
        else
        let fa = lowUnboxF (coreToLowE ctx a)
        let fb = lowUnboxF (coreToLowE ctx b)
        let fop = match bop with | "+" -> AddF | "-" -> SubF | "*" -> MulF | _ -> DivF
        lowBoxF ctx (LPrim (fop, [ fa; fb ]))
    | EPrim (op, [ a; b ]) when (op.EndsWith "f" || op.EndsWith "s") && List.contains (op.Substring (0, op.Length - 1)) [ "<"; ">"; "<="; ">="; "="; "<>" ] ->
        let fa = lowUnboxF (coreToLowE ctx a)
        let fb = lowUnboxF (coreToLowE ctx b)
        let fop = match op.Substring (0, op.Length - 1) with | "<" -> LtF | ">" -> GtF | "<=" -> LeF | ">=" -> GeF | "=" -> EqF | _ -> NeF
        (LPrim (fop, [ fa; fb ]))
    | EPrim (("u-f" | "u-s"), [ a ]) -> lowBoxF ctx (LPrim (NegF, [ lowUnboxF (coreToLowE ctx a) ]))
    | EPrim ("u-l", [ a ]) -> lowBoxI ctx (LPrim (SubL, [ LConstL 0L; lowUnboxI (coreToLowE ctx a) ]))
    // nativeint and uint32 ride the RAW word, so their unary/bitwise forms
    // are the plain integer ones (`u-p` on a nativeint stubbed the whole
    // enclosing init before this)
    | EPrim (("u-" | "u-i" | "u-p" | "u-w"), [ a ]) -> LPrim (SubW, [ LConstW 0; coreToLowE ctx a ])
    | EPrim (("u~~~" | "u~~~i" | "u~~~p" | "u~~~w"), [ a ]) -> LPrim (XorW, [ coreToLowE ctx a; LConstW -1 ])
    // `~~~` bitwise complement: i32 forms flip every bit; the i64 form rides
    // the boxed payload
    | EPrim (("u~~~" | "u~~~i" | "u~~~w"), [ a ]) -> LPrim (XorW, [ coreToLowE ctx a; LConstW (-1) ])
    | EPrim (("u~~~l" | "u~~~v"), [ a ]) -> lowBoxI ctx (LPrim (XorL, [ lowUnboxI (coreToLowE ctx a); LConstL (-1L) ]))
    | EPrim (("unot" | "not"), [ a ]) -> LPrim (EqW, [ coreToLowE ctx a; LConstW 0 ])
    | EPrim (op, [ a; b ]) when (op.EndsWith "l" || op.EndsWith "v") && List.contains (op.Substring (0, op.Length - 1)) [ "+"; "-"; "*"; "/"; "%" ] ->
        // uint64 ('v') shares the boxed-i64 representation; div/rem are the
        // ops where signedness matters. Falling through to the int32 path
        // made `255UL % 16UL` arithmetic on TAGGED word halves.
        let unsigned = op.EndsWith "v"
        let ia = lowUnboxI (coreToLowE ctx a)
        let ib = lowUnboxI (coreToLowE ctx b)
        let iop =
            match op.Substring (0, op.Length - 1) with
            | "+" -> AddL | "-" -> SubL | "*" -> MulL
            | "/" -> (if unsigned then DivUL else DivSL)
            | _ -> (if unsigned then RemUL else RemSL)
        let isDiv =
            match op.Substring (0, op.Length - 1) with
            | "/" | "%" -> true
            | _ -> false
        lowBoxI ctx (if isDiv then divGuarded ctx true iop ia ib else LPrim (iop, [ ia; ib ]))
    // int64 BITWISE — both operands are boxed i64. Without this `&&&l`/`|||l`/…
    // fell to the int32 path (or intArithOp's `%` default -> `i64 >>> n` became
    // an i32 `rem` and DIVIDED BY ZERO), which trapped the self-hosted emitter's
    // `emitF64Bits`.
    | EPrim (op, [ a; b ]) when (op.EndsWith "l" || op.EndsWith "v") && List.contains (op.Substring (0, op.Length - 1)) [ "&&&"; "|||"; "^^^" ] ->
        let ia = lowUnboxI (coreToLowE ctx a)
        let ib = lowUnboxI (coreToLowE ctx b)
        let iop = match op.Substring (0, op.Length - 1) with | "&&&" -> AndL | "|||" -> OrL | _ -> XorL
        lowBoxI ctx (LPrim (iop, [ ia; ib ]))
    // int64 SHIFT — `int64 <<< int` / `>>>`: the amount is a tagged i32, widened
    // to i64 for the wasm shift (whose count operand must match the value type).
    | EPrim (op, [ a; b ]) when (op.EndsWith "l" || op.EndsWith "v") && List.contains (op.Substring (0, op.Length - 1)) [ "<<<"; ">>>" ] ->
        let ia = lowUnboxI (coreToLowE ctx a)
        let ib = LPrim (WToL, [ (coreToLowE ctx b) ])
        // `>>>` on a UINT64 shifts in zeros: the signed form made
        // `UInt64.MaxValue >>> 60` stay all-ones instead of 15
        let iop =
            if op.Substring (0, op.Length - 1) = "<<<" then ShlL
            elif op.EndsWith "v" then ShrUL
            else ShrSL
        lowBoxI ctx (LPrim (iop, [ ia; ib ]))
    | EPrim (op, [ a; b ]) when (op.EndsWith "l" || op.EndsWith "v") && List.contains (op.Substring (0, op.Length - 1)) [ "<"; ">"; "<="; ">="; "="; "<>" ] ->
        let unsigned = op.EndsWith "v"
        let ia = lowUnboxI (coreToLowE ctx a)
        let ib = lowUnboxI (coreToLowE ctx b)
        let iop =
            match op.Substring (0, op.Length - 1) with
            | "<" -> (if unsigned then LtUL else LtSL)
            | ">" -> (if unsigned then GtUL else GtSL)
            | "<=" -> (if unsigned then LeUL else LeSL)
            | ">=" -> (if unsigned then GeUL else GeSL)
            | "=" -> EqL | _ -> NeL
        (LPrim (iop, [ ia; ib ]))
    | EPrim ("::", [ h; t ]) ->
        // concrete head: skip/scan by compile-time ref-kind. GENERIC head: pick
        // the scan map at runtime from the element type's witness refMask
        // (looked up by the head's type-var id). The tail is always a pointer.
        (match refKindOfElemC ctx h with
         | RKGen ->
             (match tyVarIdOfExpr h |> Option.bind (fun vid -> dictTryFind ctx.Witness vid) with
              | Some wreg -> lowGenericCons ctx (Some (LLoad (W, LGet (wReg wreg), 8))) (coreToLowE ctx h) (coreToLowE ctx t)
              // NO WITNESS: the head decides for itself. This used to build the
              // scanned shape — 61 of the self-host's remaining scanned
              // construction sites, every one of them a cons cell.
              //
              // GC ONLY. The runtime-shape cons roots its head across the
              // tail's evaluation, and rooting is `$roots`/`$sp` — globals the
              // STANDALONE module does not declare. Nothing moves there, so
              // the scanned shape costs nothing anyway.
              | None when gc -> lowGenericCons ctx None (coreToLowE ctx h) (coreToLowE ctx t)
              | None -> lowObjR ctx CID_LIST 0 [ coreToLowE ctx h; coreToLowE ctx t ] (Some [ RKGen; RKRef ]) [])
         | k -> lowObjR ctx CID_LIST 0 [ coreToLowE ctx h; coreToLowE ctx t ] (Some [ k; RKRef ]) [])
    // list append: `a @ b` rebuilds a's spine onto b. Without this it fell to the
    // EPrim arithmetic path and `intArithOp`'s `%` default — `a @ b` compiled as
    // `a rem b` on two list POINTERS, trapping (divide-by-zero) the moment a spine
    // reached nil (0). Mirrors the GC backend's `$append`.
    | EPrim ("@", [ a; b ]) -> lowCallR ctx "$lappend" [ a; b ]
    // |n| on a raw int, branchless: (n ^ (n>>31)) - (n>>31)
    | EPrim (("abs" | "absi"), [ a ]) ->
        let t = freshTmp ctx
        let n = LGet (wReg t)
        let m = LPrim (ShrSW, [ n; LConstW 31 ])
        LDo ([ LSet (wReg t, coreToLowE ctx a) ], LPrim (SubW, [ LPrim (XorW, [ n; m ]); m ]))
    // |x| on a boxed float: the wasm instruction (clears the sign bit, so
    // abs -0.0 = 0.0 and abs nan keeps the payload, as .NET does)
    | EPrim ("absf", [ a ]) ->
        lowBoxF ctx (LPrim (AbsF, [ lowUnboxF (coreToLowE ctx a) ]))
    // sqrt/truncate on a boxed float — the INSTRUCTION (an `if x < 0`
    // rewrite gets -0.0 and NaN wrong, mirroring the GC backend's arm). The
    // float32 variants snap the result to f32: exact for all three ops on an
    // f32 input, so the narrow-then-widen is the rounding step we owe.
    | EPrim (("sqrtf" | "sqrts" | "truncatef" | "truncates" | "abss") as op, [ a ]) ->
        let v = lowUnboxF (coreToLowE ctx a)
        let r =
            if op.StartsWith "sqrt" then LPrim (SqrtF, [ v ])
            elif op.StartsWith "abs" then LPrim (AbsF, [ v ])
            else LPrim (TruncF, [ v ])
        let r = if op.EndsWith "s" then LPrim (PromF, [ LPrim (DemF, [ r ]) ]) else r
        lowBoxF ctx r
    // |n| on a boxed int64, same identity at 64 bits
    | EPrim ("absl", [ a ]) ->
        let t = freshTmpT ctx I64
        let n = LGet { Id = t; RTy = I64 }
        let m = LPrim (ShrSL, [ n; LConstL 63L ])
        LDo ([ LSet ({ Id = t; RTy = I64 }, lowUnboxI (coreToLowE ctx a)) ],
             lowBoxI ctx (LPrim (SubL, [ LPrim (XorL, [ n; m ]); m ])))
    // the builtin `compare a b` (an unbound EVar in the unoptimised core):
    // -1/0/1 by the operands' static shape
    | EApp ((EVar (v, _) | EVarI (v, _, _)), [ a; b ]) when v.Path = "(builtin)" && v.Name.StartsWith "compare" ->
        let sh = mergeShape (shapeOfExprF st a) (shapeOfExprF st b)
        let ra, rb, pre = evalRooted ctx a b
        LDo (pre, (structCmpW ctx sh (LGet (wReg ra)) (LGet (wReg rb)) (cmpWit ctx a b)))
    // the `compare` intrinsic: -1/0/1 by the shape its dispatch name carries
    // `min`/`max` whose operand type never grounded (a `#N` marker): decide at
    // RUNTIME through the self-describing comparator. Both operands are
    // evaluated once, into rooted registers.
    | EApp (EUnknown n, [ a; b ]) when n.StartsWith "$class:MinMax:min:" || n.StartsWith "$class:MinMax:max:" ->
        let wantMin = n.StartsWith "$class:MinMax:min:"
        let sh = shapeOfName (n.Substring (n.LastIndexOf ':' + 1))
        let ra, rb, pre = evalRooted ctx a b
        let c = freshTmp ctx
        let r = freshTmp ctx
        LDo (pre
             @ [ LSet (wReg c, structCmpW ctx sh (LGet (wReg ra)) (LGet (wReg rb)) (cmpWit ctx a b))
                 LIf (LPrim ((if wantMin then LeSW else GeSW), [ LGet (wReg c); LConstW 0 ]),
                      [ LSet (wReg r, LGet (wReg ra)) ],
                      [ LSet (wReg r, LGet (wReg rb)) ]) ],
             LGet (wReg r))
    // the float instance's `compare`: the TOTAL order, raising $unord on an
    // unordered pair (see structCmpW's ShFloat arm)
    | EPrim ("$cmpf", [ a; b ]) ->
        // the operands ride whichever rail their source uses — a boxed float
        // from a list element, a RAW f64 from an inline record field — so
        // unbox them the way float arithmetic does rather than assuming a box
        let fa = freshTmpT ctx F64
        let fb = freshTmpT ctx F64
        let ga = LGet { Id = fa; RTy = F64 }
        let gb = LGet { Id = fb; RTy = F64 }
        let r = freshTmp ctx
        LDo ([ LSet ({ Id = fa; RTy = F64 }, lowUnboxF (coreToLowE ctx a))
               LSet ({ Id = fb; RTy = F64 }, lowUnboxF (coreToLowE ctx b))
               LSet (wReg r, LPrim (SubW, [ LPrim (GtF, [ ga; gb ]); LPrim (LtF, [ ga; gb ]) ]))
               LIf (LPrim (AndW, [ LPrim (EqW, [ LGet (wReg r); LConstW 0 ])
                                   LPrim (EqW, [ LPrim (EqF, [ ga; gb ]); LConstW 0 ]) ]),
                    [ LSetGlobal ("$unord", LConstW 1)
                      LIf (LPrim (NeF, [ ga; ga ]),
                           [ LIf (LPrim (NeF, [ gb; gb ]),
                                  [ LSet (wReg r, LConstW 0) ],
                                  [ LSet (wReg r, LConstW (0 - 1)) ]) ],
                           [ LSet (wReg r, LConstW 1) ]) ],
                    []) ],
             LGet (wReg r))
    // the STRUCTURAL comparator by name: Link synthesises a compound type's
    // builtin `compare` as this rather than out of `<` and `>`, which are a
    // partial order (see $unord) and would answer 0 for a NaN inside
    | EApp (EUnknown "compare", [ a; b ]) ->
        // by SHAPE when the operands have one: the runtime walker reads every
        // raw word as a SIGNED int, so `compare 4000000000u 2u` came out
        // negative and a uint64 box compared with i64.gt_s
        // by SHAPE where the operands have one, and otherwise through the
        // WITNESS: structCmpW's ShOther arm reads the witness' comparison kind
        // and only falls back to the walker when there is none
        let sh = mergeShape (shapeOfExprF st a) (shapeOfExprF st b)
        let ra, rb, pre = evalRooted ctx a b
        LDo (pre, structCmpW ctx sh (LGet (wReg ra)) (LGet (wReg rb)) (cmpWit ctx a b))
    // `x < y` on an Ordered-constrained value: Link marks the four ordering
    // operators, which are a PARTIAL order — the comparison walk answers the
    // total order and raises $unord when it met a NaN, and then all four
    // answer false. `compare` itself is unmarked and stays total.
    | EApp (EUnknown n, [ inner ]) when n.StartsWith "$per:" ->
        let boolOp =
            match n.Substring (strLen "$per:") with
            | "<" -> LtSW
            | ">" -> GtSW
            | "<=" -> LeSW
            | _ -> GeSW
        let c = freshTmp ctx
        LDo ([ LSetGlobal ("$unord", LConstW 0)
               LSet (wReg c, coreToLowE ctx inner) ],
             LPrim (AndW, [ LPrim (EqW, [ LGetGlobal "$unord"; LConstW 0 ])
                            LPrim (boolOp, [ LGet (wReg c); LConstW 0 ]) ]))
    | EApp (EUnknown n, [ a; b ]) when n.StartsWith "$class:Ordered:compare:" ->
        let sh = shapeOfName (n.Substring (strLen "$class:Ordered:compare:"))
        let ra, rb, pre = evalRooted ctx a b
        LDo (pre, (structCmpW ctx sh (LGet (wReg ra)) (LGet (wReg rb)) (cmpWit ctx a b)))
    // float16 arithmetic and comparison: widen both operands to f32, operate
    // there, round ONCE back to half — that single rounding is what makes the
    // result the correctly-rounded half. Comparison is IEEE on the widened
    // values, so -0.0h = 0.0h and a NaN half equals nothing.
    | EPrim (op, [ a; b ]) when
        strLen op > 1 && charAt op (strLen op - 1) = 'h' && not (op.Contains "@")
        && List.contains (substr op 0 (strLen op - 1)) [ "+"; "-"; "*"; "/"; "<"; ">"; "<="; ">="; "="; "<>" ] ->
        let bop = substr op 0 (strLen op - 1)
        let da = LPrim (PromF, [ LCall ("$h2f", [ coreToLowE ctx a ]) ])
        let db = LPrim (PromF, [ LCall ("$h2f", [ coreToLowE ctx b ]) ])
        (match bop with
         | "+" | "-" | "*" | "/" ->
             let fop = match bop with "+" -> AddF | "-" -> SubF | "*" -> MulF | _ -> DivF
             LCall ("$f2h64", [ LPrim (fop, [ da; db ]) ])
         | _ ->
             let cop = match bop with "<" -> LtF | ">" -> GtF | "<=" -> LeF | ">=" -> GeF | "=" -> EqF | _ -> NeF
             LPrim (cop, [ da; db ]))
    | EPrim (("sqrth" | "absh" | "truncateh" | "u-h") as op, [ a ]) ->
        let d = LPrim (PromF, [ LCall ("$h2f", [ coreToLowE ctx a ]) ])
        let r =
            match op with
            | "sqrth" -> LPrim (SqrtF, [ d ])
            | "absh" -> LPrim (AbsF, [ d ])
            | "truncateh" -> LPrim (TruncF, [ d ])
            | _ -> LPrim (NegF, [ d ])
        LCall ("$f2h64", [ r ])
    // a comparison whose operands are a COMPOUND value (tuple/list/...), a STRING
    // (`=t`/`<t` — the `t` type suffix), or a STRUCTURAL `=@Type`/`<>@Type`
    // (records/unions): the tagged-int fast path below would compare heap
    // POINTERS, so route it through a structural comparison.
    // `=@Class` / `<>@Class`: a CLASS compares by REFERENCE (DIVERGENCES.md)
    // — the structural route below would fold its fields and call two
    // distinct-but-equal instances equal
    | EPrim (op, [ a; b ]) when
        op.Contains "@"
        && (match op.Substring (0, op.IndexOf "@") with "=" | "<>" -> true | _ -> false)
        && (dictTryFind st.ClassNames (op.Substring (op.IndexOf "@" + 1))).IsSome ->
        let cb = op.Substring (0, op.IndexOf "@")
        let ra, rb, pre = evalRooted ctx a b
        LDo (pre, LPrim ((if cb = "=" then EqW else NeW), [ LGet (wReg ra); LGet (wReg rb) ]))
    | EPrim (op, [ a; b ]) when
        (let hasAt = op.Contains "@"
         let b0 = if hasAt then op.Substring (0, op.IndexOf "@") else baseOp op
         let cb = if (not hasAt) && b0.EndsWith "t" then b0.Substring (0, b0.Length - 1) else b0
         (match cb with "<" | ">" | "<=" | ">=" | "=" | "<>" -> true | _ -> false)
         && (hasAt || (baseOp op).EndsWith "t" || needsStructCmp (mergeShape (shapeOfExprF st a) (shapeOfExprF st b)))) ->
        let hasAt = op.Contains "@"
        let b0 = if hasAt then op.Substring (0, op.IndexOf "@") else baseOp op
        let isStr = (not hasAt) && b0.EndsWith "t"
        let cb = if isStr then b0.Substring (0, b0.Length - 1) else b0
        // the op's KIND SUFFIX names the operand type where it has one, and it
        // beats the inferred shape: inside a stamped generic the operands are
        // type VARIABLES (ShOther), so `>w` on two uint32 parameters went to
        // the witness path and compared them SIGNED
        let shSuffix =
            if hasAt then ShOther
            else
                // `op`, not the stripped base: baseOp has already taken the
                // kind letter off b0
                match (if baseOp op <> op && strLen op > 1 then substr op (strLen op - 1) 1 else "") with
                | "w" -> ShUScalar
                | "v" -> ShUInt64
                | "l" -> ShInt64
                | "f" -> ShFloat
                | "s" -> ShFloat
                | "h" -> ShHalf
                | _ -> ShOther
        let sh =
            if isStr then ShStr
            // `<@uint32` — an instance-TYPED operator: the name after the `@`
            // says the shape. Read as ShOther it took the witness path, so a
            // `compare` passed as a VALUE (List.sort's comparer) compared two
            // uint32s SIGNED.
            elif hasAt then shapeOfName (op.Substring (op.IndexOf "@" + 1))
            elif shSuffix <> ShOther then shSuffix
            else mergeShape (shapeOfExprF st a) (shapeOfExprF st b)
        let ra, rb, pre = evalRooted ctx a b
        let cr = freshTmp ctx
        // `=`/`<>` take the EQUALITY relation, the ordering operators take
        // comparison. They answer alike everywhere except a float, and
        // routing equality through `compare … = 0` made `[nan] = [nan]` true.
        if cb = "=" || cb = "<>" then
            LDo (pre @ [ LSet (wReg cr, structEqW ctx sh (LGet (wReg ra)) (LGet (wReg rb)) (cmpWit ctx a b)) ],
                 (if cb = "=" then LGet (wReg cr) else LPrim (EqW, [ LGet (wReg cr); LConstW 0 ])))
        else
        let boolOp = match cb with "<" -> LtSW | ">" -> GtSW | "<=" -> LeSW | _ -> GeSW
        // PER: the comparison walk answers the TOTAL order and raises $unord
        // when it met a NaN, and an ordering operator over a structured value
        // answers false in that case — `(1, nan) <= (1, 0.0)` is false in F#
        // while `compare (1, nan) (1, 0.0)` is -1.
        LDo (pre
             @ [ LSetGlobal ("$unord", LConstW 0)
                 LSet (wReg cr, structCmpW ctx sh (LGet (wReg ra)) (LGet (wReg rb)) (cmpWit ctx a b)) ],
             LPrim (AndW, [ LPrim (EqW, [ LGetGlobal "$unord"; LConstW 0 ])
                            LPrim (boolOp, [ LGet (wReg cr); LConstW 0 ]) ]))
    | EPrim (op, [ a; b ]) ->
        // int is RAW i32: plain wasm arithmetic, no tag juggling. A comparison
        // yields a raw 0/1 bool, which is also the raw representation.
        // The `w` kind suffix (uint32) picks the UNSIGNED division/remainder/
        // shift/comparison forms — the stripped route ran them signed, so
        // `4294967295u / 2u` and `4000000000u > 2u` were simply wrong.
        let unsignedW = strLen op >= 2 && charAt op (strLen op - 1) = 'w' && not (op.Contains "@")
        // baseOp strips a kind letter only off the arithmetic/comparison
        // bases; the shift/bitwise ops (`>>>w`, `&&&p`, …) kept theirs and
        // fell through intArithOp's default — `7u >>> 1` and `a &&& 24n`
        // both compiled as REM. Every kind that rides the RAW word (int,
        // nativeint, uint32) uses the plain integer instruction.
        let bop =
            let b0 = baseOp op
            if b0 <> op then b0
            else
                let last = charAt op (strLen op - 1)
                let stripped = substr op 0 (strLen op - 1)
                if (last = 'i' || last = 'p' || last = 'w')
                   && List.contains stripped [ "+"; "-"; "*"; "/"; "%"; "&&&"; "|||"; "^^^"; "<<<"; ">>>" ]
                then stripped else op
        let ta = coreToLowE ctx a
        let tb = coreToLowE ctx b
        match bop with
        | "<" -> LPrim ((if unsignedW then LtUW else LtSW), [ ta; tb ])
        | ">" -> LPrim ((if unsignedW then GtUW else GtSW), [ ta; tb ])
        | "<=" -> LPrim ((if unsignedW then LeUW else LeSW), [ ta; tb ])
        | ">=" -> LPrim ((if unsignedW then GeUW else GeSW), [ ta; tb ])
        | "=" | "<>" -> LPrim (intCmpOp bop, [ ta; tb ])
        | "/" when unsignedW -> divGuarded ctx false DivUW ta tb
        | "%" when unsignedW -> divGuarded ctx false RemUW ta tb
        | ">>>" when unsignedW -> LPrim (ShrUW, [ ta; tb ])
        | "/" | "%" -> divGuarded ctx false (intArithOp bop) ta tb
        | _ -> LPrim (intArithOp bop, [ ta; tb ])
    | ETuple xs -> lowObjR ctx CID_TUPLE 0 (List.map (coreToLowE ctx) xs) (Some (List.map (refKindOfElemC ctx) xs)) (genWitsOf ctx 0 xs)
    | EListLit xs -> lowList ctx xs
    // a collapsed one-field record IS its field value — no heap object
    | ERecord (name, fields) when (dictTryFind st.Collapse name).IsSome ->
        let f = optGet (dictTryFind st.Collapse name)
        (match fields |> List.tryPick (fun (fn2, e2) -> if fn2 = f then Some e2 else None) with
         | Some e2 -> coreToLowE ctx e2
         | None -> lowInt 0)
    | ERecordExt (name, baseE, updates) when (dictTryFind st.Collapse name).IsSome ->
        let f = optGet (dictTryFind st.Collapse name)
        (match updates |> List.tryPick (fun (fn2, e2) -> if fn2 = f then Some e2 else None) with
         | Some e2 -> coreToLowE ctx e2
         | None -> coreToLowE ctx baseE)
    // inline value type: an all-scalar record stores its fields raw inline. Each
    // raw field value rides a typed local before the allocation (GC-invisible),
    // so no shadow rooting; a field read boxes (cancelled by unbox in arithmetic).
    | ERecord (name, fields) when (podOf st name).IsSome ->
        let (layout, _, _) = optGet (podOf st name)
        let order = ctorOrder st name (List.map fst fields)
        // a NESTED struct field occupies its own bytes inside this record, so it
        // contributes its leaves at their offsets — a pointer there would
        // disagree with the layout every reader now uses
        let pre = vecNew<LStmt> ()
        let rec itemsOf (layout : Dict<string, int * string>) (order : string list)
                        (fields : (string * Expr) list) (shift : int) : (int * LTy * LTy * bool * LExpr) list =
            order |> List.collect (fun fn ->
                let (off0, kind) = optGet (dictTryFind layout fn)
                let off = off0 + shift
                let ve = fields |> List.tryPick (fun (f, e) -> if f = fn then Some e else None)
                match storLTy kind with
                | Some (sty, _) ->
                    let raw = match ve with Some e -> storUnbox kind (coreToLowE ctx e) | None -> zeroOfTy (storValTy sty)
                    [ (off, sty, storValTy sty, false, raw) ]
                | None when (podOf st kind).IsSome
                            && (layInlineFields (fun n -> dictTryFind st.RecFieldTys n) 0 kind).IsSome ->
                    let (inner, _, _) = optGet (podOf st kind)
                    let innerOrder = match dictTryFind st.RecFields kind with Some o -> o | None -> []
                    (match ve with
                     // a literal spells its own leaves
                     | Some (ERecord (_, innerFlds)) -> itemsOf inner innerOrder innerFlds (off - HDR)
                     // any other value is an instance: copy its leaves across.
                     // They are read into locals HERE, in `pre`, rather than
                     // left as loads inside the items: lowPodBuild reorders
                     // items (scalars before references), so a load left in an
                     // item could be emitted ahead of the assignment that binds
                     // the pointer it reads through.
                     | Some other ->
                         let br = freshTmp ctx
                         vecAdd pre (LSet (wReg br, coreToLowE ctx other))
                         podLayoutLeaves st inner |> List.map (fun (ioff, ity) ->
                             let (isty, vty, isRef) = podLeafTy ity
                             let id = freshTmpT ctx vty
                             vecAdd pre (LSet ({ Id = id; RTy = vty }, LLoad (isty, LGet (wReg br), ioff)))
                             (off + ioff - HDR, isty, vty, isRef, LGet { Id = id; RTy = vty }))
                     | None ->
                         podLayoutLeaves st inner |> List.map (fun (ioff, ity) ->
                             let (isty, vty, isRef) = podLeafTy ity
                             (off + ioff - HDR, isty, vty, isRef,
                              (if isRef then lowInt 0 else zeroOfTy vty))))
                | None -> [ (off, W, W, true, (match ve with Some e -> coreToLowE ctx e | None -> lowInt 0)) ])
        let built = lowPodBuild ctx name (itemsOf layout order fields 0)
        if vecLen pre = 0 then built else LDo (vecToList pre, built)
    | ERecordExt (name, baseE, updates) when (podOf st name).IsSome ->
        let (layout, _, _) = optGet (podOf st name)
        let order = ctorOrder st name (List.map fst updates)
        let bl = freshTmp ctx
        // A NESTED struct field occupies its own bytes inside this record, the
        // same as at construction (see itemsOf above) — so a copy-update must
        // carry its LEAVES, not one uniform word. Copying a word instead wrote
        // a POINTER over the first four bytes of an inline value and left the
        // rest untouched: `{ st with Turn = v }` came back as a bit pattern and
        // every OTHER struct field of the record read zero, silently
        // (~/claude/fpp-base-snags.md #56).
        let innerPodOf (kind : string) : Dict<string, int * string> option =
            if (podOf st kind).IsSome
               && (layInlineFields (fun n -> dictTryFind st.RecFieldTys n) 0 kind).IsSome then
                let (inner, _, _) = optGet (podOf st kind)
                Some inner
            else None
        let leafTy = podLeafTy
        // pre-evaluate each update value into a local; then bind base. lowPodBuild
        // then sees only pure reads (these locals + base loads), so its single
        // allocation cannot move an as-yet-unstored update value or the base.
        let updInfo =
            updates |> List.map (fun (fn, e) ->
                let (off, kind) = optGet (dictTryFind layout fn)
                match storLTy kind with
                | Some (sty, _) ->
                    let vty = storValTy sty
                    let id = freshTmpT ctx vty
                    (fn, [ LSet ({ Id = id; RTy = vty }, storUnbox kind (coreToLowE ctx e)) ],
                     [ (off, sty, vty, false, LGet { Id = id; RTy = vty }) ])
                | None ->
                    match innerPodOf kind with
                    | Some inner ->
                        // read the value's leaves out NOW, into locals, so no
                        // pointer into it is held across the base's evaluation
                        let ptr = freshTmp ctx
                        let leaves =
                            podLayoutLeaves st inner |> List.map (fun (ioff, ity) ->
                                let (isty, vty, isRef) = leafTy ity
                                (ioff, isty, vty, isRef, freshTmpT ctx vty))
                        (fn,
                         LSet (wReg ptr, coreToLowE ctx e)
                         :: (leaves |> List.map (fun (ioff, isty, vty, _, id) ->
                                LSet ({ Id = id; RTy = vty }, LLoad (isty, LGet (wReg ptr), ioff)))),
                         leaves |> List.map (fun (ioff, isty, vty, isRef, id) ->
                            (off + ioff - HDR, isty, vty, isRef, LGet { Id = id; RTy = vty })))
                    | None ->
                        let id = freshTmp ctx
                        (fn, [ LSet (wReg id, coreToLowE ctx e) ], [ (off, W, W, true, LGet (wReg id)) ]))
        let updEvals = updInfo |> List.collect (fun (_, ev, _) -> ev)
        let items =
            order |> List.collect (fun fn ->
                match updInfo |> List.tryPick (fun (f, _, its) -> if f = fn then Some its else None) with
                | Some its -> its
                | None ->
                    let (off, kind) = optGet (dictTryFind layout fn)
                    match storLTy kind with
                    | Some (sty, _) -> [ (off, sty, storValTy sty, false, LLoad (sty, LGet (wReg bl), off)) ]
                    | None ->
                        match innerPodOf kind with
                        // the base has this record's layout, so a leaf sits at
                        // the same offset in both
                        | Some inner ->
                            podLayoutLeaves st inner |> List.map (fun (ioff, ity) ->
                                let (isty, vty, isRef) = leafTy ity
                                let o = off + ioff - HDR
                                (o, isty, vty, isRef, LLoad (isty, LGet (wReg bl), o)))
                        | None -> [ (off, W, W, true, LLoad (W, LGet (wReg bl), off)) ])
        LDo (updEvals @ [ LSet (wReg bl, coreToLowE ctx baseE) ], lowPodBuild ctx name items)
    | ERecord (name, fields) ->
        let order = ctorOrder st name (List.map fst fields)
        // the field VALUE expressions in slot order — a missing field defaults to
        // 0. Their ref-kinds give a precise ref-map (an int field is excluded from
        // the scan) and, in a generic body, a generic field forwards its witness.
        let valExprs =
            order |> List.map (fun fnm ->
                match fields |> List.tryPick (fun (fn2, e2) -> if fn2 = fnm then Some e2 else None) with
                | Some e2 -> e2
                | None -> ELit (LInt "0"))
        let baseSlots = valExprs |> List.map (coreToLowE ctx)
        // a stamped narrow-scalar sub uses its substituted field kinds so the
        // raw int slot is excluded from the scan map; every other record keeps
        // the ordinary per-expression classification (int-off is unaffected).
        let subKinds = dictTryFind st.SubFieldKind name
        let baseKinds =
            match subKinds with
            | Some m -> order |> List.map (fun fnm -> match m |> List.tryPick (fun (f, k) -> if f = fnm then Some k else None) with Some k -> k | None -> RKGen)
            | None -> valExprs |> List.map (refKindOfElemC ctx)
        let baseWits = genWitsOf ctx 0 valExprs
        match (if gc then dictTryFind st.WitnessedClasses name else None) with
        | Some k ->
            // trailing class-param witness pointers, one per class type param:
            // stored RAW (never scanned — they point into immortal g_witnesses
            // static data). Slot j forwards this ctor's j-th class-param witness
            // from its hidden param, so the class' methods can read it off self.
            // an obj@ reads its enclosing type-var witnesses from the ENCLOSING
            // context (ObjWit names the vars); an ordinary class forwards its
            // ctor's hidden witness params (ClassCtorWits).
            let objVars = dictTryFind st.ObjWit name
            let witVal j =
                // an OBJECT EXPRESSION captures its enclosing type variables
                // through the closure environment — uniform slots — so where the
                // enclosing witness is out of scope (a nested obj@ inside another
                // one's member, as in `Seq.collect`) the value crossing that
                // boundary is a tagged scalar or a pointer, never a raw one
                let objUniform = objVars.IsSome
                let fromWid =
                    match objVars with
                    | Some vars -> List.tryItem j vars |> Option.bind (fun vid -> dictTryFind ctx.Witness vid)
                    | None -> List.tryItem j ctx.ClassCtorWits |> Option.bind (fun (wid, _) -> dictTryFind ctx.Witness wid)
                match fromWid with
                | Some r -> LGet (wReg r)
                | None when objUniform -> witnessPtrRMK st 4 4 1 5
                | None -> stampWitness st j
            // STORED TAGGED (odd). A witness points into immortal static data,
            // never the heap, so it must not be an edge — and declaring the
            // slot RKRaw only keeps it out of a PRECISE refoffs map. When a
            // construction falls back to the uniform FK_TAGGED shape (any slot
            // whose witness could not be resolved), that tracer scans every
            // even word and followed the witness pointer straight out of the
            // heap. Odd words are skipped by every tracer there is; the
            // recovery off `self` untags.
            let wits = [ 0 .. k - 1 ] |> List.map (fun j -> LPrim (AddW, [ witVal j; LConstW 1 ]))
            lowObjR ctx (cidRec st name) 0 (baseSlots @ wits) (Some (baseKinds @ List.replicate k RKRaw)) baseWits
        | None ->
            lowObjR ctx (cidRec st name) 0 baseSlots (Some baseKinds) baseWits
    | ERecordExt (name, baseE, updates) ->
        let order = ctorOrder st name (List.map fst updates)
        let b = freshTmp ctx
        let slots =
            order |> List.mapi (fun i fnm ->
                match updates |> List.tryPick (fun (fn2, e2) -> if fn2 = fnm then Some e2 else None) with
                | Some e2 -> coreToLowE ctx e2
                | None -> LLoad (W, LGet (wReg b), HDR + 4 * i))
        // per-slot ref-kinds so a stamped-int copied slot is excluded from the
        // scan map (its raw even int is never chased). A `&`-field is a CELL
        // (ref); a concrete NARROW scalar is RKRaw only when int-stamping is on
        // (else it is a tagged word — the tagged fallback is correct and this
        // stays int-off-byte-identical); a concrete non-scalar is a ref; a
        // generic/`#` field stays RKGen. Updated slots classify by expression.
        let subKinds = dictTryFind st.SubFieldKind name
        let copiedKind (fnm : string) : RefKind =
            match subKinds |> Option.bind (fun m -> m |> List.tryPick (fun (f, k) -> if f = fnm then Some k else None)) with
            | Some k -> k
            | None ->
                match recFieldTy st name fnm with
                | Some ty0 ->
                    if ty0.StartsWith "&" then RKRef
                    // a concrete scalar field is NEVER a pointer, so exclude it
                    // from the scan (RKRaw) unconditionally: leaving it RKGen made
                    // the WHOLE object fall to the tagged fallback, which scans it
                    // — so an inherited node's raw `count`/`hash` int was chased
                    // under evacuation. (Was gated on the never-set `intStamped`.)
                    elif rawScalarName ty0 then RKRaw
                    elif ty0 <> "" && not (ty0.StartsWith "#") && not (ty0.StartsWith "'") && not (ty0.StartsWith "?") then RKRef
                    else RKGen
                | None -> RKGen
        let kinds =
            order |> List.map (fun fnm ->
                match updates |> List.tryPick (fun (fn2, e2) -> if fn2 = fnm then Some e2 else None) with
                | Some e2 -> refKindOfElemC ctx e2
                | None -> copiedKind fnm)
        // per-slot witnesses for an inherited-class construction (a witnessed
        // class' ctor `inherit`s its base, so it lowers HERE, not through
        // ERecord): resolve each UPDATED generic slot from its value expr, so a
        // node like HashLeaf<'k,'v> is built PRECISE (its int fields excluded)
        // instead of falling to the tagged fallback that scans them — the reason
        // moving GC chased a raw hash/count under evacuation.
        let extWits =
            if gc then
                order |> List.mapi (fun i fnm ->
                    match updates |> List.tryPick (fun (fn2, e2) -> if fn2 = fnm then Some e2 else None) with
                    | Some e2 -> slotWitness ctx e2 |> Option.map (fun w -> (i, w))
                    | None -> None) |> List.choose id
            else []
        // a witnessed DERIVED class appends its trailing witness slots after all
        // fields (from the ctor's hidden witness params); the base object's own
        // witnesses are dropped — the derived's cover every param.
        match (if gc then dictTryFind st.WitnessedClasses name else None) with
        | Some k ->
            let witVal j =
                match List.tryItem j ctx.ClassCtorWits |> Option.bind (fun (wid, _) -> dictTryFind ctx.Witness wid) with
                | Some r -> LGet (wReg r)
                | None -> stampWitness st j
            // STORED TAGGED (odd). A witness points into immortal static data,
            // never the heap, so it must not be an edge — and declaring the
            // slot RKRaw only keeps it out of a PRECISE refoffs map. When a
            // construction falls back to the uniform FK_TAGGED shape (any slot
            // whose witness could not be resolved), that tracer scans every
            // even word and followed the witness pointer straight out of the
            // heap. Odd words are skipped by every tracer there is; the
            // recovery off `self` untags.
            let wits = [ 0 .. k - 1 ] |> List.map (fun j -> LPrim (AddW, [ witVal j; LConstW 1 ]))
            LDo ([ LSet (wReg b, coreToLowE ctx baseE) ], lowObjR ctx (cidRec st name) 0 (slots @ wits) (Some (kinds @ List.replicate k RKRaw)) extWits)
        | None ->
            LDo ([ LSet (wReg b, coreToLowE ctx baseE) ], lowObjR ctx (cidRec st name) 0 slots (Some kinds) extWits)
    // an enum case IS its raw integer value — no heap object
    | ECtor (case, _, _) when (dictTryFind st.EnumConst case).IsSome ->
        LConstW (optGet (dictTryFind st.EnumConst case))
    | ECtor (case, _, args) ->
        // A case with NO payload carries only its tag: every instance is
        // identical and immutable, so ONE is enough. `Leaf`, `Nil`, `None`,
        // `[]` each allocated a fresh object per construction — and in a binary
        // tree the leaves ARE half the nodes, so half of all allocation was for
        // objects differing in nothing. .NET F# shares nullary cases the same
        // way and structural equality cannot tell the difference.
        //
        // The instance lives in a ROOT-TABLE slot: traced, so it survives, and
        // updated in place when a collection moves it. Built on first use —
        // zero is "no object yet", and nothing else is live across that build.
        let shareNullary (built : LExpr) : LExpr =
            if not (gc && List.isEmpty args && (dictTryFind st.EnumConst case).IsNone) then built
            else
                let slot =
                    match dictTryFind caseSingleton case with
                    | Some sl -> sl
                    | None ->
                        let sl = st.RootNext
                        st.RootNext <- sl + 1
                        dictSet caseSingleton case sl
                        sl
                let cell = LPrim (AddW, [ LGetGlobal "$roots"; LConstW (4 * slot) ])
                LDo ([ LIf (LPrim (EqW, [ LLoad (W, cell, 0); LConstW 0 ]),
                            [ LStore (W, cell, 0, built) ], []) ],
                     LLoad (W, cell, 0))
        // a MISSING case is not tag 0: that silently made two arms of one match
        // test the same tag, so a value with any other tag matched NEITHER and
        // fell into the match's `unreachable`
        let tag =
            match dictTryFind st.UnionTag case with
            | Some t -> t
            | None ->
                vecAdd st.Warnings ("union case with no tag: " + case)
                0
        match casePodOf st case with
        | Some (layout, size, firstRefWord) ->
            // INLINE payload: each slot at its own width, the tag in field 0.
            // A MULTI-field case arrives as one TUPLE argument — spelled out
            // when the site writes a literal tuple, read element by element
            // otherwise.
            let nslots = (List.length (dictPairs layout)) - 1
            let slotVal (i : int) (kind : string) (e : Expr) : LExpr =
                match storLTy kind with
                | Some _ -> storUnbox kind (coreToLowE ctx e)
                | None -> coreToLowE ctx e
            let items =
                match args with
                | _ when List.length args = nslots ->
                    args |> List.mapi (fun i a ->
                        let (off, kind) = optGet (dictTryFind layout ("Item" + string (i + 1)))
                        match storLTy kind with
                        | Some (sty, _) -> (off, sty, storValTy sty, false, slotVal i kind a)
                        | None -> (off, W, W, true, coreToLowE ctx a))
                | [ ETuple xs ] when List.length xs = nslots ->
                    xs |> List.mapi (fun i a ->
                        let (off, kind) = optGet (dictTryFind layout ("Item" + string (i + 1)))
                        match storLTy kind with
                        | Some (sty, _) -> (off, sty, storValTy sty, false, slotVal i kind a)
                        | None -> (off, W, W, true, coreToLowE ctx a))
                | [ one ] when nslots > 1 ->
                    // a tuple VALUE: bind it, then copy its words into the
                    // inline slots (unboxing whatever the slot stores raw)
                    let tp = freshTmp ctx
                    let read i = LLoad (W, LGet (wReg tp), HDR + 4 * i)
                    (0, W, W, false, LDo ([ LSet (wReg tp, coreToLowE ctx one) ], LConstW tag))
                    :: (List.init nslots (fun i ->
                            let (off, kind) = optGet (dictTryFind layout ("Item" + string (i + 1)))
                            match storLTy kind with
                            | Some (sty, _) -> (off, sty, storValTy sty, false, storUnbox kind (read i))
                            | None -> (off, W, W, true, read i)))
                | _ -> []
            if List.isEmpty items && nslots > 0 then
                let kinds = RKRaw :: List.map (refKindOfElemC ctx) args
                shareNullary (lowObjR ctx (cidCase st case) 1 (LConstW tag :: List.map (coreToLowE ctx) args) (Some kinds) (genWitsOf ctx 1 args))
            else
                let tagOff = (optGet (dictTryFind layout "$tag") |> fun (off, _) -> off)
                // the tuple-read form already carries the tag store as its
                // first item (it has to bind the tuple first)
                let items =
                    match items with
                    | (0, _, _, _, pre) :: rest -> (tagOff, W, W, false, pre) :: rest
                    | _ -> (tagOff, W, W, false, LConstW tag) :: items
                shareNullary (lowPodBuildAt ctx ("case:" + case) (cidCase st case) layout size firstRefWord items)
        | _ ->
        // slot 0 is the raw tag word; the payload follows. A concrete payload
        // gets a ref-map so its unboxed scalars are skipped by the collector.
        let kinds = RKRaw :: List.map (refKindOfElemC ctx) args
        shareNullary (lowObjR ctx (cidCase st case) 1 (LConstW tag :: List.map (coreToLowE ctx) args) (Some kinds) (genWitsOf ctx 1 args))
    | EField (r, _, owner) when (dictTryFind st.Collapse owner).IsSome -> coreToLowE ctx r
    // fused element-field access on an array of inline records — MUST precede the
    // plain POD field cases, or a field write would copy the element out and
    // mutate the throwaway. Read fuses to the slot; write hits the slot directly.
    | EField ((EIndex (ek, arr, i)) as idxNode, fname, _) when
            (podArrOf st ek).IsSome
            && (match podArrOf st ek with
                | Some (layout, _) ->
                    (match dictTryFind layout fname with Some (_, k) -> (storLTy k).IsSome | None -> false)
                | None -> false) ->
        let (layout, stride) = optGet (podArrOf st ek)
        let (off, kind) = optGet (dictTryFind layout fname)
        let (sty, _) = optGet (storLTy kind)
        let vty = storValTy sty
        let arrE = coreToLowE ctx arr
        let iE = coreToLowE ctx i
        let direct =
            storBox ctx kind
                (LLoad (sty, LPrim (AddW, [ arrE; LPrim (MulW, [ iE; LConstW stride ]) ]), ARRHDR + off - HDR))
        // `a.[i].X` fuses the element read into the FIELD load, so it never
        // reaches the EIndex case — it needs the same guard, keyed on the
        // inner access node. A guarded read has to bind the base anyway, so
        // the inline fast paths apply only when there is nothing to check.
        let needsGuard = not (List.isEmpty (boundsGuardPeek ctx idxNode))
        if not needsGuard && lowSafeE arrE && lowSafeE iE && lowSafeE direct then direct
        // the BOX around the result may allocate (a later peephole usually
        // cancels it), and no allocation may sit between the address and the
        // load. Only the LOAD needs that ordering, so it takes a typed temp
        // while the address still goes in inline — the `ar`/`ir` copies below
        // exist for a safepoint that a plain global read and an index cannot
        // reach.
        elif not needsGuard && lowSafeE arrE && lowSafeE iE then
            let fv = freshTmpT ctx vty
            LDo ([ LSet ({ Id = fv; RTy = vty },
                         LLoad (sty, LPrim (AddW, [ arrE; LPrim (MulW, [ iE; LConstW stride ]) ]), ARRHDR + off - HDR)) ],
                 storBox ctx kind (LGet { Id = fv; RTy = vty }))
        else
        let ar = freshTmp ctx
        let ir = freshTmp ctx
        let fv = freshTmpT ctx vty
        LDo ([ LSet (wReg ar, arrE)
               LSet (wReg ir, iE) ]
             @ boundsGuard ctx idxNode ar ir
             @ [ LSet ({ Id = fv; RTy = vty }, LLoad (sty, LPrim (AddW, [ LGet (wReg ar); LPrim (MulW, [ LGet (wReg ir); LConstW stride ]) ]), ARRHDR + off - HDR)) ],
             storBox ctx kind (LGet { Id = fv; RTy = vty }))
    | EFieldSet (EIndex (ek, arr, i), fname, _, v) when
            (podArrOf st ek).IsSome
            && (match podArrOf st ek with
                | Some (layout, _) ->
                    (match dictTryFind layout fname with Some (_, k) -> (storLTy k).IsSome | None -> false)
                | None -> false) ->
        let (layout, stride) = optGet (podArrOf st ek)
        let (off, kind) = optGet (dictTryFind layout fname)
        let (sty, _) = optGet (storLTy kind)
        let vty = storValTy sty
        let fv = freshTmpT ctx vty
        let ar = freshTmp ctx
        let ir = freshTmp ctx
        LDo ([ LSet ({ Id = fv; RTy = vty }, storUnbox kind (coreToLowE ctx v))
               LSet (wReg ar, coreToLowE ctx arr)
               LSet (wReg ir, (coreToLowE ctx i))
               LStore (sty, LPrim (AddW, [ LGet (wReg ar); LPrim (MulW, [ LGet (wReg ir); LConstW stride ]) ]), ARRHDR + off - HDR, LGet { Id = fv; RTy = vty }) ],
             lowInt 0)
    // a field of a by-value struct GLOBAL is a global read
    // a SCALAR LEAF of a by-value struct global is a global read. The guard
    // has to check the field IS a leaf: a NESTED struct field (`s.Center`,
    // where the leaves are `Center.X` and `Center.Y`) matched here too, found
    // nothing, reported an error nobody printed and left an `i32.const 0`
    // where a struct value was expected — the module then failed to parse at
    // all, "popping from empty stack" (KNOWN-ISSUES #27). Falling through
    // reaches the arm that copies the nested leaves out.
    | EField (EVar (v, _), fname, _) when
            (dictTryFind ctx.LSt.Globals (key v)).IsSome
            && (match dictTryFind globalStructTy (uniqueName "$g" (key v)) with
                | Some tn ->
                    (match structAbiOf st tn with
                     | Some ls -> ls |> List.exists (fun (fn2, _, _, _) -> fn2 = fname)
                     | None -> false)
                | None -> false) ->
        let g = uniqueName "$g" (key v)
        let tn = optGet (dictTryFind globalStructTy g)
        (match optGet (structAbiOf st tn) |> List.tryPick (fun (fn2, _, vty, kind) -> if fn2 = fname then Some (vty, kind) else None) with
         | Some (vty, kind) -> storBox ctx kind (LGetGlobal (g + "$" + fname))
         | None -> err st ("wasm-linear: no field " + fname + " on struct global"); lowInt 0)
    // a NESTED LEAF of a by-value struct GLOBAL — `gb.Min.X`, where the global
    // keeps one per-field global named `Min.X`. The arm above only matches
    // `EField (EVar g, leaf)`, so a chain fell through to the materialising
    // path and rebuilt the WHOLE struct on the heap to read one double out of
    // it: 63 bytes and a 6x slowdown per read of `Box3d.Invalid.Min.X`. The
    // local case has had its register version for a while; this is the same
    // fix for the global one.
    | EField (EField (_, _, _), _, _) when
            (match globalStructPath st e with Some _ -> true | None -> false) ->
        let (g, path, kind) = optGet (globalStructPath st e)
        storBox ctx kind (LGetGlobal (g + "$" + path))
    // a NESTED field of a by-value struct is just a deeper register name
    | EField (EField (_, _, _), _, _) when
            (match structVarPath e with
             | Some (v, path) ->
                 (match dictTryFind ctx.StructVars (key v) with
                  | Some (_, fmap) -> (dictTryFind fmap path).IsSome
                  | None -> false)
             | None -> false) ->
        let (v, path) = optGet (structVarPath e)
        let (tn, fmap) = optGet (dictTryFind ctx.StructVars (key v))
        let r = optGet (dictTryFind fmap path)
        let kind =
            match structAbiOf st tn with
            | Some fs -> (match fs |> List.tryPick (fun (fn2, _, _, k) -> if fn2 = path then Some k else None) with Some k -> k | None -> "int")
            | None -> "int"
        (match vecGet ctx.RegTys r with
         | F64 -> lowBoxF ctx (LGet { Id = r; RTy = F64 })
         | I64 -> lowBoxI ctx (LGet { Id = r; RTy = I64 })
         // an f32 field register is an f32 LOCAL. Read as a word it is a
         // pointer, and the consumer then unboxes the "pointer" with an
         // f64.load — invalid wasm, since the local is not an i32. Promote
         // and box, which is what storBox does for a float32 slot.
         | F32 -> lowBoxF ctx (LPrim (PromF, [ LGet { Id = r; RTy = F32 } ]))
         | _ -> storBox ctx kind (LGet (wReg r)))
    // reading a WHOLE nested struct field out of registers materialises a copy
    | EField (EVar (v, _), fname, _) when
            (match dictTryFind ctx.StructVars (key v) with
             | Some (_, fmap) ->
                 (dictTryFind fmap fname).IsNone
                 && (dictPairs fmap |> List.exists (fun (n, _) -> n.StartsWith (fname + ".")))
             | None -> false) ->
        let (tn, fmap) = optGet (dictTryFind ctx.StructVars (key v))
        let fty =
            match dictTryFind st.RecFieldTys tn with
            | Some fs -> (match fs |> List.tryPick (fun (n2, t2) -> if n2 = fname then Some t2 else None) with Some t -> t | None -> "")
            | None -> ""
        let (parentLay, _, _) = optGet (podOf st tn)
        let (offF, _) = optGet (dictTryFind parentLay fname)
        // each leaf register of this field sits at (its parent offset) - (the
        // field's offset) inside the copy being built
        let items =
            optGet (structAbiOf st tn)
            |> List.filter (fun (n, _, _, _) -> n.StartsWith (fname + "."))
            |> List.map (fun (n, off2, vty, kind) ->
                let (isty, _) = optGet (storLTy kind)
                (off2 - offF + HDR, isty, storValTy isty, false,
                 LGet { Id = optGet (dictTryFind fmap n); RTy = vty }))
        lowPodBuild ctx fty items
    // a field of a BY-VALUE struct variable is a REGISTER read
    | EField (EVar (v, _), fname, _) when (dictTryFind ctx.StructVars (key v)).IsSome ->
        let (_, fmap) = optGet (dictTryFind ctx.StructVars (key v))
        (match dictTryFind fmap fname with
         | Some r ->
             let vty = vecGet ctx.RegTys r
             let kind =
                 match structTyName st (TCon ("?", [])) with
                 | _ -> ""
             (match vty with
              | F64 -> lowBoxF ctx (LGet { Id = r; RTy = F64 })
              | I64 -> lowBoxI ctx (LGet { Id = r; RTy = I64 })
              // see above: F32 had no arm at all, so every `*f` struct in
              // fpp.base (V3f, M44f, Box3f) emitted a module that failed
              // validation and the whole family was excluded from its build
              | F32 -> lowBoxF ctx (LPrim (PromF, [ LGet { Id = r; RTy = F32 } ]))
              | _ -> LGet (wReg r))
         | None -> err st ("wasm-linear: no field " + fname + " on by-value struct"); lowInt 0)
    // a nested chain reaching a POD ARRAY element: one load off the element
    | EField (EField (_, _, _), _, _) when
            (match podChainElem st e with Some (_, _, _, _, ty) -> (storLTy ty).IsSome | None -> false) ->
        let (ek, arr, i, off, kind) = optGet (podChainElem st e)
        let (_, stride) = optGet (podArrOf st ek)
        let (sty, _) = optGet (storLTy kind)
        let vty = storValTy sty
        let arrE = coreToLowE ctx arr
        let iE = coreToLowE ctx i
        let addr = LPrim (AddW, [ arrE; LPrim (MulW, [ iE; LConstW stride ]) ])
        let direct = storBox ctx kind (LLoad (sty, addr, ARRHDR + off - HDR))
        if lowSafeE arrE && lowSafeE iE && lowSafeE direct then direct
        elif lowSafeE arrE && lowSafeE iE then
            let fv = freshTmpT ctx vty
            LDo ([ LSet ({ Id = fv; RTy = vty }, LLoad (sty, addr, ARRHDR + off - HDR)) ],
                 storBox ctx kind (LGet { Id = fv; RTy = vty }))
        else
        let ar = freshTmp ctx
        let ir = freshTmp ctx
        let fv = freshTmpT ctx vty
        LDo ([ LSet (wReg ar, arrE)
               LSet (wReg ir, iE)
               LSet ({ Id = fv; RTy = vty },
                     LLoad (sty, LPrim (AddW, [ LGet (wReg ar); LPrim (MulW, [ LGet (wReg ir); LConstW stride ]) ]), ARRHDR + off - HDR)) ],
             storBox ctx kind (LGet { Id = fv; RTy = vty }))
    | EField (_, _, _) when (structLeafOf st e).IsSome ->
        // a SCALAR leaf of a by-value struct EXPRESSION that is not already in
        // registers — `(mk x y).X`, or `(nest v).Max.X` through a nested one.
        // The receiver used to be lowered as a VALUE, which for a call means
        // building the object whose fields the callee had just written out and
        // reading one field back: 32 bytes on the heap per call, for a struct
        // that never needed to be there. Binding the receiver puts its leaves
        // in registers, so this is a register read.
        let (base_, owner, path) = optGet (structLeafOf st e)
        let k = "$fld$" + string (freshTmp ctx)
        let stmts = lowStructBind ctx k owner base_
        let (_, fmap) = optGet (dictTryFind ctx.StructVars k)
        dictRemove ctx.StructVars k
        let (_, _, vty, kind) =
            optGet (optGet (structAbiOf st owner)
                    |> List.tryFind (fun (fn2, _, _, _) -> fn2 = path))
        let reg = { Id = (match dictTryFind fmap path with Some rr -> rr | None -> 0); RTy = vty }
        LDo (stmts, storBox ctx kind (LGet reg))
    // a nested chain over an ordinary object: one load at the summed offset
    | EField (EField (_, _, _), _, _) when
            (match podChain st e with Some (_, _, ty) -> (storLTy ty).IsSome | None -> false) ->
        let (b, off, kind) = optGet (podChain st e)
        let (sty, _) = optGet (storLTy kind)
        let vty = storValTy sty
        let fv = freshTmpT ctx vty
        LDo ([ LSet ({ Id = fv; RTy = vty }, LLoad (sty, coreToLowE ctx b, off)) ], storBox ctx kind (LGet { Id = fv; RTy = vty }))
    | EField (r, fname, owner) when (podOf st owner).IsSome ->
        let (layout, _, _) = optGet (podOf st owner)
        let (off, kind) = optGet (dictTryFind layout fname)
        (match storLTy kind with
         | Some (sty, _) ->
             let vty = storValTy sty
             let fv = freshTmpT ctx vty
             LDo ([ LSet ({ Id = fv; RTy = vty }, LLoad (sty, coreToLowE ctx r, off)) ], storBox ctx kind (LGet { Id = fv; RTy = vty }))
         // reading a nested STRUCT field yields a VALUE: copy its leaves out
         // into a fresh instance, which is what a struct assignment means
         | None when (podOf st kind).IsSome
                     && (layInlineFields (fun n -> dictTryFind st.RecFieldTys n) 0 kind).IsSome ->
             let (inner, _, _) = optGet (podOf st kind)
             let br = freshTmp ctx
             let items =
                 podLayoutLeaves st inner |> List.map (fun (ioff, ity) ->
                     let (isty, vty, isRef) = podLeafTy ity
                     (ioff, isty, vty, isRef,
                      LLoad (isty, LGet (wReg br), off + ioff - HDR)))
             LDo ([ LSet (wReg br, coreToLowE ctx r) ], lowPodBuild ctx kind items)
         | None -> LLoad (W, coreToLowE ctx r, off))
    // writing a FIELD of a by-value struct GLOBAL writes that field's global
    | EFieldSet (EVar (sv, _), fname, _, value) when
            (dictTryFind ctx.LSt.Globals (key sv)).IsSome
            && (dictTryFind globalStructTy (uniqueName "$g" (key sv))).IsSome ->
        let g = uniqueName "$g" (key sv)
        let tn = optGet (dictTryFind globalStructTy g)
        (match optGet (structAbiOf st tn) |> List.tryPick (fun (fn2, _, _, kind) -> if fn2 = fname then Some kind else None) with
         | Some kind -> LDo ([ LSetGlobal (g + "$" + fname, storUnbox kind (coreToLowE ctx value)) ], lowInt 0)
         | None -> err st ("wasm-linear: no field " + fname + " to set on struct global"); lowInt 0)
    // writing a NESTED field of a by-value struct writes its leaf register
    | EFieldSet (EField (_, _, _) as tgt, fname, _, value) when
            (match structVarPath (EField (tgt, fname, "")) with
             | Some (v, path) ->
                 (match dictTryFind ctx.StructVars (key v) with
                  | Some (_, fmap) -> (dictTryFind fmap path).IsSome
                  | None -> false)
             | None -> false) ->
        let (v, path) = optGet (structVarPath (EField (tgt, fname, "")))
        let (tn, fmap) = optGet (dictTryFind ctx.StructVars (key v))
        let r = optGet (dictTryFind fmap path)
        let kind =
            match structAbiOf st tn with
            | Some fs -> (match fs |> List.tryPick (fun (fn2, _, _, k) -> if fn2 = path then Some k else None) with Some k -> k | None -> "int")
            | None -> "int"
        let vty = vecGet ctx.RegTys r
        LDo ([ LSet ({ Id = r; RTy = vty }, storUnbox kind (coreToLowE ctx value)) ], lowInt 0)
    // writing a FIELD of a by-value struct local writes its register
    | EFieldSet (EVar (sv, _), fname, _, value) when (dictTryFind ctx.StructVars (key sv)).IsSome ->
        let (tn, fmap) = optGet (dictTryFind ctx.StructVars (key sv))
        (match dictTryFind fmap fname with
         | Some r ->
             let kind =
                 match structAbiOf st tn with
                 | Some fs -> (match fs |> List.tryPick (fun (fn2, _, _, k) -> if fn2 = fname then Some k else None) with Some k -> k | None -> "int")
                 | None -> "int"
             let vty = vecGet ctx.RegTys r
             LDo ([ LSet ({ Id = r; RTy = vty }, storUnbox kind (coreToLowE ctx value)) ], lowInt 0)
         | None -> err st ("wasm-linear: no field " + fname + " to set on a by-value struct"); lowInt 0)
    // THE WRITE TWIN of the nested-chain READ below. `h.P.X <- v` where `P` is
    // a struct field laid out INLINE is one store at the summed offset.
    //
    // Without it the receiver `h.P` was lowered as a VALUE — and reading a
    // nested struct field COPIES its leaves into a fresh instance, which is
    // what a struct read means — so the store went into that temporary and the
    // object never changed. `h.P.X <- 42` then read back 1, and a copy-update
    // of the holder aliased. The reads were right all along, which is what made
    // it look like the write had happened.
    | EFieldSet (EField (_, _, _) as tgt, fname, owner, v) when
            (match podChain st (EField (tgt, fname, owner)) with
             | Some (_, _, ty) -> (storLTy ty).IsSome
             | None -> false) ->
        let (b, off, kind) = optGet (podChain st (EField (tgt, fname, owner)))
        let (sty, _) = optGet (storLTy kind)
        let vty = storValTy sty
        let fv = freshTmpT ctx vty
        let rr = freshTmp ctx
        LDo ([ LSet ({ Id = fv; RTy = vty }, storUnbox kind (coreToLowE ctx v))
               LSet (wReg rr, coreToLowE ctx b)
               LStore (sty, LGet (wReg rr), off, LGet { Id = fv; RTy = vty }) ], lowInt 0)
    | EFieldSet (r, fname, owner, v) when (podOf st owner).IsSome ->
        let (layout, _, _) = optGet (podOf st owner)
        let (off, kind) = optGet (dictTryFind layout fname)
        (match storLTy kind with
         | Some (sty, _) ->
             let vty = storValTy sty
             let fv = freshTmpT ctx vty
             let rr = freshTmp ctx
             LDo ([ LSet ({ Id = fv; RTy = vty }, storUnbox kind (coreToLowE ctx v))
                    LSet (wReg rr, coreToLowE ctx r)
                    LStore (sty, LGet (wReg rr), off, LGet { Id = fv; RTy = vty }) ], lowInt 0)
         | None ->
             // ref field of a (scalars-first) record: same stale-address hazard
             // as the general EFieldSet — root the receiver across an
             // allocating value (prune's `v.Link <- Some r` lives HERE).
             if gc then
                 let ra, rb, pre = evalRooted ctx r v
                 LDo (pre @ [ LStore (W, LGet (wReg ra), off, LGet (wReg rb)) ], lowInt 0)
             else LDo ([ LStore (W, coreToLowE ctx r, off, coreToLowE ctx v) ], lowInt 0))
    | EField (r, fname, owner) ->
        (match recFieldIdxE st owner fname with
         | Some i ->
             if System.Environment.GetEnvironmentVariable "FPP_FIELD_DUMP" = fname then
                 eprintfn "FIELD %s owner=%s idx=%d in %s [recFields=%s]" fname owner i curFnDbg
                          (match dictTryFind st.RecFields owner with Some o -> String.concat "," o | None -> "-")
             LLoad (W, coreToLowE ctx r, HDR + 4 * i)
         | None ->
             let cands =
                 match dictTryFind st.FieldOwnerOf fname with
                 | Some os -> os |> List.map (fun o -> o + "@" + (match recFieldIdxOpt st o fname with Some i -> string i | None -> "?")) |> String.concat ","
                 | None -> "-"
             vecAdd st.Warnings ("field-site trap: '" + fname + "' unresolved (owner '" + owner + "', candidates " + cands + ") in " + curFnDbg)
             LDo ([ LEval (coreToLowE ctx r); LTrap ], lowInt 0))
    | EFieldSet (r, fname, owner, v) ->
        // an LStore evaluates its ADDRESS before its VALUE. When the value can
        // allocate, that collection MOVES the receiver and the store writes the
        // field into the dead copy — the live object keeps its old (soon stale)
        // ref. Root the receiver across the value and store through the
        // GC-updated pointer. (This was prune's path compression going stale.)
        (match recFieldIdxE st owner fname with
         | Some i ->
             if gc then
                 let ra, rb, pre = evalRooted ctx r v
                 LDo (pre @ chkStoreStmts rb @ [ LStore (W, LGet (wReg ra), HDR + 4 * i, LGet (wReg rb)) ], lowInt 0)
             else LDo ([ LStore (W, coreToLowE ctx r, HDR + 4 * i, coreToLowE ctx v) ], lowInt 0)
         | None ->
             vecAdd st.Warnings ("field-site trap: '" + fname + "' unresolved (owner '" + owner + "') in " + curFnDbg)
             LDo ([ LEval (coreToLowE ctx r); LEval (coreToLowE ctx v); LTrap ], lowInt 0))
    // ---- arrays of inline value-type records (all-scalar elements) ----
    // elements are contiguous & HEADERLESS at ARRHDR + i*stride. A whole-element
    // read copies out to a fresh headed record; a whole-element write copies the
    // source record's fields into the slot. (The FUSED field access on an element
    // — `arr.[i].f` / `arr.[i].f <- v` — is matched earlier, ahead of the plain
    // POD field cases, so a field write hits the slot instead of a throwaway.)
    | EIndex (ek, arr, i) when (podArrOf st ek).IsSome ->
        let (layout, stride) = optGet (podArrOf st ek)
        let order = match dictTryFind st.RecFields ek with Some o -> o | None -> []
        let ar = freshTmp ctx
        let ir = freshTmp ctx
        let elemBase = LPrim (AddW, [ LGet (wReg ar); LPrim (MulW, [ LGet (wReg ir); LConstW stride ]) ])
        // LEAVES, not declared fields: a nested struct field has no storage type
        // of its own, its scalars do
        let items = podLayoutLeaves st layout |> List.map (fun (off, kind) ->
            let (sty, _) = optGet (storLTy kind)
            (off, sty, storValTy sty, false, LLoad (sty, elemBase, ARRHDR + off - HDR)))
        LDo ([ LSet (wReg ar, coreToLowE ctx arr); LSet (wReg ir, (coreToLowE ctx i)) ]
             @ boundsGuard ctx e ar ir, lowPodBuild ctx ek items)
    // the literal's fields go straight into the slot — no object to copy out of
    | EIndexSet (ek, arr, i, ERecord (_, flds)) when (podElemFlat st ek flds).IsSome ->
        let (_, stride) = optGet (podArrOf st ek)
        // each value lands in a typed local FIRST, so a field expression that
        // allocates cannot move the array between the base bind and the store
        let vals =
            optGet (podElemFlat st ek flds) |> List.map (fun (off, kind, fe) ->
                let (sty, _) = optGet (storLTy kind)
                let vty = storValTy sty
                let id = freshTmpT ctx vty
                (off, sty, LSet ({ Id = id; RTy = vty }, storUnbox kind (coreToLowE ctx fe)),
                 LGet { Id = id; RTy = vty }))
        let ar = freshTmp ctx
        let ir = freshTmp ctx
        let elemBase = LPrim (AddW, [ LGet (wReg ar); LPrim (MulW, [ LGet (wReg ir); LConstW stride ]) ])
        LDo ((vals |> List.map (fun (_, _, ev, _) -> ev))
             @ [ LSet (wReg ar, coreToLowE ctx arr); LSet (wReg ir, (coreToLowE ctx i)) ]
             @ boundsGuard ctx e ar ir
             @ (vals |> List.map (fun (off, sty, _, v) -> LStore (sty, elemBase, ARRHDR + off - HDR, v))),
             lowInt 0)
    | EIndexSet (ek, arr, i, v) when (podArrOf st ek).IsSome ->
        let (layout, stride) = optGet (podArrOf st ek)
        let order = match dictTryFind st.RecFields ek with Some o -> o | None -> []
        let vr = freshTmp ctx
        let ar = freshTmp ctx
        let ir = freshTmp ctx
        let elemBase = LPrim (AddW, [ LGet (wReg ar); LPrim (MulW, [ LGet (wReg ir); LConstW stride ]) ])
        let copies = podLayoutLeaves st layout |> List.map (fun (off, kind) ->
            let (sty, _) = optGet (storLTy kind)
            LStore (sty, elemBase, ARRHDR + off - HDR, LLoad (sty, LGet (wReg vr), off)))
        LDo ([ LSet (wReg vr, coreToLowE ctx v); LSet (wReg ar, coreToLowE ctx arr); LSet (wReg ir, (coreToLowE ctx i)) ]
             @ boundsGuard ctx e ar ir @ copies, lowInt 0)
    // `Array.zeroCreate` of a POD element: the elements are contiguous raw
    // bytes, so ONE memory.fill replaces a loop that wrote every field of every
    // element. On the shapes benchmark that loop was 761M instructions — more
    // than the read loop it was setting up for.
    | EArrayCreate (ek, n, init) when
            (podArrOf st ek).IsSome
            && (match init with EUnknown nm | EApp (EUnknown nm, _) -> nm.StartsWith "$zero" | _ -> false) ->
        let (_, stride) = optGet (podArrOf st ek)
        let cnt = freshTmp ctx
        let bs = freshTmp ctx
        let alloc =
            if gc then LCall ("$fpallocn", [ LConstW (gcArrTidReg ctx.LSt ("pa:" + ek) stride FK_SCALAR_ARRAY); LGet (wReg cnt) ])
            else LAlloc (LPrim (AddW, [ LConstW ARRHDR; LPrim (MulW, [ LGet (wReg cnt); LConstW stride ]) ]))
        LDo ([ LSet (wReg cnt, (coreToLowE ctx n))
               LSet (wReg bs, alloc) ]
             @ (if gc then [] else [ LStore (W, LGet (wReg bs), 0, LConstW CID_ARRAY); LStore (W, LGet (wReg bs), HDR, LGet (wReg cnt)) ])
             @ [ LMemFill (LPrim (AddW, [ LGet (wReg bs); LConstW ARRHDR ]), LConstW 0,
                           LPrim (MulW, [ LGet (wReg cnt); LConstW stride ])) ],
             LGet (wReg bs))
    | EArrayCreate (ek, n, init) when (podArrOf st ek).IsSome ->
        let (layout, stride) = optGet (podArrOf st ek)
        let order = match dictTryFind st.RecFields ek with Some o -> o | None -> []
        let cnt = freshTmp ctx
        let vr = freshTmp ctx
        let bs = freshTmp ctx
        let it = freshTmp ctx
        let elemBase = LPrim (AddW, [ LGet (wReg bs); LPrim (MulW, [ LGet (wReg it); LConstW stride ]) ])
        let copies = podLayoutLeaves st layout |> List.map (fun (off, kind) ->
            let (sty, _) = optGet (storLTy kind)
            LStore (sty, elemBase, ARRHDR + off - HDR, LLoad (sty, LGet (wReg vr), off)))
        let alloc = if gc then LCall ("$fpallocn", [ LConstW (gcArrTidReg ctx.LSt ("pa:" + ek) stride FK_SCALAR_ARRAY); LGet (wReg cnt) ]) else LAlloc (LPrim (AddW, [ LConstW ARRHDR; LPrim (MulW, [ LGet (wReg cnt); LConstW stride ]) ]))
        let stmts =
            [ LSet (wReg cnt, (coreToLowE ctx n)); LSet (wReg vr, coreToLowE ctx init) ]
            @ (if gc then [ LCallVoidS ("$spush", [ LGet (wReg vr) ]) ] else [])
            @ [ LSet (wReg bs, alloc) ]
            @ (if gc then [ LSet (wReg vr, LCall ("$spop", [])) ] else [])
            @ (if gc then [] else [ LStore (W, LGet (wReg bs), 0, LConstW CID_ARRAY); LStore (W, LGet (wReg bs), HDR, LGet (wReg cnt)) ])
            @ [ LSet (wReg it, LConstW 0)
                LWhile (LPrim (LtUW, [ LGet (wReg it); LGet (wReg cnt) ]), copies @ [ LSet (wReg it, LPrim (AddW, [ LGet (wReg it); LConstW 1 ])) ]) ]
        LDo (stmts, LGet (wReg bs))
    | EArray (ek, xs) when (podArrOf st ek).IsSome ->
        let (layout, stride) = optGet (podArrOf st ek)
        let order = match dictTryFind st.RecFields ek with Some o -> o | None -> []
        let n = List.length xs
        let bs = freshTmp ctx
        let alloc = if gc then LCall ("$fpallocn", [ LConstW (gcArrTidReg ctx.LSt ("pa:" + ek) stride FK_SCALAR_ARRAY); LConstW n ]) else LAlloc (LConstW (ARRHDR + n * stride))
        let copyFields eb vr = podLayoutLeaves st layout |> List.map (fun (off, kind) ->
            let (sty, _) = optGet (storLTy kind)
            LStore (sty, eb, ARRHDR + off - HDR, LLoad (sty, LGet (wReg vr), off)))
        if gc then
            // materialise + PUSH every element record BEFORE the array alloc (each
            // build may collect); alloc last, then pop each (LIFO) and copy its
            // fields into its slot — no allocation during the copies, so the array
            // base is stable and every element pointer was rooted across the alloc.
            let pushes = xs |> List.collect (fun x -> gcPushStmts (coreToLowE ctx x))
            let popCopy idx =
                let tr = freshTmp ctx
                let eb = LPrim (AddW, [ LGet (wReg bs); LConstW (idx * stride) ])
                LSetGlobal ("$sp", LPrim (SubW, [ LGetGlobal "$sp"; LConstW 4 ]))
                :: LSet (wReg tr, LLoad (W, LPrim (AddW, [ LGetGlobal "$roots"; LGetGlobal "$sp" ]), 0))
                :: copyFields eb tr
            let popCopies = List.init n (fun j -> n - 1 - j) |> List.collect popCopy
            LDo (pushes @ [ LSet (wReg bs, alloc) ] @ popCopies, LGet (wReg bs))
        else
            let copyElem idx x =
                let vr = freshTmp ctx
                LSet (wReg vr, coreToLowE ctx x) :: copyFields (LPrim (AddW, [ LGet (wReg bs); LConstW (idx * stride) ])) vr
            LDo ([ LSet (wReg bs, alloc); LStore (W, LGet (wReg bs), 0, LConstW CID_ARRAY); LStore (W, LGet (wReg bs), HDR, LConstW n) ] @ (xs |> List.mapi copyElem |> List.concat), LGet (wReg bs))
    // packed scalar arrays: `float[]`/`int64[]`/`float32[]`/`int16[]`/`byte[]`…
    // are scalar arrays [tag][len][elem x len] with elements inline at HDR+4,
    // stride = the element byte width — no per-element box, GC-invisible. The
    // value rides in a typed f64/i64/word local across the allocation (no
    // shadow-stack rooting). A read boxes (cancelled by unbox in arithmetic), a
    // write unboxes; storBox/storUnbox carry the per-kind tag / sign-extend /
    // f32-reinterpret. `int`/`char`/`bool`/`nativeint` stay generic tagged words.
    | EArray (k, xs) when (storLTy (storKindRes ctx.LSt k)).IsSome ->
        let k = storKindRes ctx.LSt k
        let (sty, w) = optGet (storLTy k)
        let vty = storValTy sty
        let n = List.length xs
        let vregs = xs |> List.map (fun _ -> freshTmpT ctx vty)
        let bs = freshTmp ctx
        let evals = List.map2 (fun vr x -> LSet ({ Id = vr; RTy = vty }, storUnbox k (coreToLowE ctx x))) vregs xs
        let alloc =
            if gc then LCall ("$fpallocn", [ LConstW (gcArrTidReg ctx.LSt (storShape k) w FK_SCALAR_ARRAY); LConstW n ])
            else LAlloc (LConstW (HDR + 4 + n * w))
        let hdr = if gc then [] else [ LStore (W, LGet (wReg bs), 0, LConstW CID_ARRAY); LStore (W, LGet (wReg bs), HDR, LConstW n) ]
        let stores = vregs |> List.mapi (fun i vr -> LStore (sty, LGet (wReg bs), HDR + 4 + i * w, LGet { Id = vr; RTy = vty }))
        LDo (evals @ [ LSet (wReg bs, alloc) ] @ hdr @ stores, LGet (wReg bs))
    | EIndex (k, arr, i) when (storLTy (storKindRes ctx.LSt k)).IsSome ->
        let k = storKindRes ctx.LSt k
        let (sty, w) = optGet (storLTy k)
        let vty = storValTy sty
        let ir = freshTmp ctx
        let fv = freshTmpT ctx vty
        // an ELIDED access emits exactly what it did before the checks
        // existed — binding the base into a register defeats the hoist that
        // lifts it out of a loop, and that cost shows up whether or not a
        // check is there to pay for it
        if List.isEmpty (boundsGuardPeek ctx e) then
            LDo ([ LSet (wReg ir, (coreToLowE ctx i))
                   LSet ({ Id = fv; RTy = vty }, LLoad (sty, LPrim (AddW, [ coreToLowE ctx arr; LPrim (MulW, [ LGet (wReg ir); LConstW w ]) ]), HDR + 4)) ],
                 storBox ctx k (LGet { Id = fv; RTy = vty }))
        else
        let ar = freshTmp ctx
        LDo ([ LSet (wReg ar, coreToLowE ctx arr)
               LSet (wReg ir, (coreToLowE ctx i)) ]
             @ boundsGuard ctx e ar ir
             @ [ LSet ({ Id = fv; RTy = vty }, LLoad (sty, LPrim (AddW, [ LGet (wReg ar); LPrim (MulW, [ LGet (wReg ir); LConstW w ]) ]), HDR + 4)) ],
             storBox ctx k (LGet { Id = fv; RTy = vty }))
    | EIndexSet (k, arr, i, v) when (storLTy (storKindRes ctx.LSt k)).IsSome ->
        let k = storKindRes ctx.LSt k
        let (sty, w) = optGet (storLTy k)
        let vty = storValTy sty
        let fv = freshTmpT ctx vty
        let ir = freshTmp ctx
        if List.isEmpty (boundsGuardPeek ctx e) then
            LDo ([ LSet ({ Id = fv; RTy = vty }, storUnbox k (coreToLowE ctx v))
                   LSet (wReg ir, (coreToLowE ctx i))
                   LStore (sty, LPrim (AddW, [ coreToLowE ctx arr; LPrim (MulW, [ LGet (wReg ir); LConstW w ]) ]), HDR + 4, LGet { Id = fv; RTy = vty }) ],
                 lowInt 0)
        else
        let ar = freshTmp ctx
        LDo ([ LSet ({ Id = fv; RTy = vty }, storUnbox k (coreToLowE ctx v))
               LSet (wReg ar, coreToLowE ctx arr)
               LSet (wReg ir, (coreToLowE ctx i)) ]
             @ boundsGuard ctx e ar ir
             @ [ LStore (sty, LPrim (AddW, [ LGet (wReg ar); LPrim (MulW, [ LGet (wReg ir); LConstW w ]) ]), HDR + 4, LGet { Id = fv; RTy = vty }) ],
             lowInt 0)
    | EArray (_, xs) -> lowObj ctx CID_ARRAY 0 (LConstW (List.length xs) :: List.map (coreToLowE ctx) xs)
    // `s.[i]` on a STRING: its element type comes through as a symbolic `#id`
    // (not "char"), so storLTy misses it and the general ref-array path below
    // would read a 4-byte WORD (two units) as a pointer — garbage char codes,
    // which broke every charAt and the whole lexer. A string's UTF-16 units sit
    // at HDR+4 with stride 2; read one, zero-extended (load16_u), and tag it.
    // `for c in s` marks its reads with the "$str" sentinel — the receiver
    // is a synthetic anon-typed loop temp, so shapeOfExpr cannot see the
    // string; the KIND says it
    | EIndex ("$str", arr, i) | EIndex (_, arr, i) when
            (match e with EIndex ("$str", _, _) -> true | _ -> shapeOfExpr arr = ShStr) ->
        let ir = freshTmp ctx
        if List.isEmpty (boundsGuardPeek ctx e) then
            LDo ([ LSet (wReg ir, (coreToLowE ctx i)) ],
                 (LLoad (I16, LPrim (AddW, [ coreToLowE ctx arr; LPrim (MulW, [ LGet (wReg ir); LConstW 2 ]) ]), HDR + 4)))
        else
        let ar = freshTmp ctx
        LDo ([ LSet (wReg ar, coreToLowE ctx arr)
               LSet (wReg ir, (coreToLowE ctx i)) ]
             @ boundsGuard ctx e ar ir,
             (LLoad (I16, LPrim (AddW, [ LGet (wReg ar); LPrim (MulW, [ LGet (wReg ir); LConstW 2 ]) ]), HDR + 4)))
    | EIndex (_, arr, i) ->
        if List.isEmpty (boundsGuardPeek ctx e) then
            LLoad (W, LPrim (AddW, [ coreToLowE ctx arr; LPrim (MulW, [ LPrim (AddW, [ (coreToLowE ctx i); LConstW 1 ]); LConstW 4 ]) ]), HDR)
        else
        let ar = freshTmp ctx
        let ir = freshTmp ctx
        let addr = LPrim (AddW, [ LGet (wReg ar); LPrim (MulW, [ LPrim (AddW, [ LGet (wReg ir); LConstW 1 ]); LConstW 4 ]) ])
        LDo ([ LSet (wReg ar, coreToLowE ctx arr); LSet (wReg ir, coreToLowE ctx i) ]
             @ boundsGuard ctx e ar ir,
             LLoad (W, addr, HDR))
    | EIndexSet (_, arr, i, v) ->
        // same stale-address hazard as EFieldSet: root the array across an
        // allocating value; the index is a raw int and needs no root.
        if gc then
            let ir = freshTmp ctx
            let rv = freshTmp ctx
            let ra = freshTmp ctx
            LDo ([ LCallVoidS ("$spush", [ coreToLowE ctx arr ])
                   LSet (wReg ir, coreToLowE ctx i)
                   LSet (wReg rv, coreToLowE ctx v)
                   LSet (wReg ra, LCall ("$spop", [])) ]
                 // the guard reads the length through the RE-POPPED base: a
                 // collection during the value's evaluation may have moved it
                 @ boundsGuard ctx e ra ir
                 @ [ LStore (W, LPrim (AddW, [ LGet (wReg ra); LPrim (MulW, [ LPrim (AddW, [ LGet (wReg ir); LConstW 1 ]); LConstW 4 ]) ]), HDR, LGet (wReg rv)) ], lowInt 0)
        else
        if List.isEmpty (boundsGuardPeek ctx e) then
            let addr = LPrim (AddW, [ coreToLowE ctx arr; LPrim (MulW, [ LPrim (AddW, [ (coreToLowE ctx i); LConstW 1 ]); LConstW 4 ]) ])
            LDo ([ LStore (W, addr, HDR, coreToLowE ctx v) ], lowInt 0)
        else
        let ar = freshTmp ctx
        let ir2 = freshTmp ctx
        let addr = LPrim (AddW, [ LGet (wReg ar); LPrim (MulW, [ LPrim (AddW, [ LGet (wReg ir2); LConstW 1 ]); LConstW 4 ]) ])
        LDo ([ LSet (wReg ar, coreToLowE ctx arr); LSet (wReg ir2, coreToLowE ctx i) ]
             @ boundsGuard ctx e ar ir2
             @ [ LStore (W, addr, HDR, coreToLowE ctx v) ], lowInt 0)
    | EArrayLen (_, arr) -> (LLoad (W, coreToLowE ctx arr, HDR))
    // Array.pin answers the element-data address (elements start after
    // [hdr][len]). Standalone: storage never moves, the address IS stable.
    // GC: fpprt_pin first — real under the mmc reactor (Immix per-object
    // pinning, the browser/product collector), an abort under semi (the
    // shakeout collector; a pin-using program belongs on mmc). Pinning is
    // TEMPORARY: Array.unpin clears it and the object may move at the next
    // collection (movement resumes when nothing holds it). Under the default
    // conservative mode nothing moves anyway, so pin/unpin are inert there.
    | EArrayPin (_, arr) ->
        if gc then
            let r = freshTmp ctx
            LDo ([ LSet (wReg r, coreToLowE ctx arr); LCallVoidS ("$fppin", [ LGet (wReg r) ]) ],
                 LPrim (AddW, [ LGet (wReg r); LConstW (HDR + 4) ]))
        else LPrim (AddW, [ coreToLowE ctx arr; LConstW (HDR + 4) ])
    // Array.unpin clears the pin so the object may move again at the next
    // collection (temporary per-object pinning under mmc). No-op standalone.
    | EArrayUnpin (_, arr) ->
        if gc then
            let r = freshTmp ctx
            LDo ([ LSet (wReg r, coreToLowE ctx arr); LCallVoidS ("$fppunpin", [ LGet (wReg r) ]) ], lowInt 0)
        else LDo ([ LEval (coreToLowE ctx arr) ], lowInt 0)
    | EArrayBytes (nm, arr) ->
        let w =
            match storLTy (storKindRes ctx.LSt nm) with
            | Some (_, ww) -> ww
            // a packed POD element's stride is its FIELD bytes — RecPod's
            // size includes the record header that packed elements drop
            | None -> (match dictTryFind ctx.LSt.RecPod nm with Some (_, size, _) -> size - HDR | None -> 4)
        LPrim (MulW, [ LLoad (W, coreToLowE ctx arr, HDR); LConstW w ])
    | EArrayCreate (k, n, init) when (storLTy (storKindRes ctx.LSt k)).IsSome ->
        let k = storKindRes ctx.LSt k
        let (sty, w) = optGet (storLTy k)
        let vty = storValTy sty
        let cnt = freshTmp ctx
        let fv = freshTmpT ctx vty
        let bs = freshTmp ctx
        let it = freshTmp ctx
        let alloc =
            if gc then LCall ("$fpallocn", [ LConstW (gcArrTidReg ctx.LSt (storShape k) w FK_SCALAR_ARRAY); LGet (wReg cnt) ])
            else LAlloc (LPrim (AddW, [ LConstW (HDR + 4); LPrim (MulW, [ LGet (wReg cnt); LConstW w ]) ]))
        // `Array.zeroCreate` keeps a `$zero` marker whose zero is per-storage —
        // fill the raw scalar zero, NOT a mis-unboxed tagged 0 (which would read
        // a bogus address as if the slot were boxed).
        let isZero = match init with EUnknown n | EApp (EUnknown n, _) -> n.StartsWith "$zero" | _ -> false
        let fill = if isZero then zeroOfTy vty else storUnbox k (coreToLowE ctx init)
        let header =
            [ LSet (wReg cnt, (coreToLowE ctx n))
              LSet ({ Id = fv; RTy = vty }, fill)
              LSet (wReg bs, alloc) ]
            @ (if gc then [] else [ LStore (W, LGet (wReg bs), 0, LConstW CID_ARRAY); LStore (W, LGet (wReg bs), HDR, LGet (wReg cnt)) ])
        // an all-zero fill is a byte pattern, whatever the element width
        let stmts =
            if isZero then
                header @ [ LMemFill (LPrim (AddW, [ LGet (wReg bs); LConstW (HDR + 4) ]), LConstW 0,
                                     LPrim (MulW, [ LGet (wReg cnt); LConstW w ])) ]
            else
                header
                @ [ LSet (wReg it, LConstW 0)
                    LWhile (LPrim (LtUW, [ LGet (wReg it); LGet (wReg cnt) ]),
                            [ LStore (sty, LPrim (AddW, [ LGet (wReg bs); LPrim (MulW, [ LGet (wReg it); LConstW w ]) ]), HDR + 4, LGet { Id = fv; RTy = vty })
                              LSet (wReg it, LPrim (AddW, [ LGet (wReg it); LConstW 1 ])) ]) ]
        LDo (stmts, LGet (wReg bs))
    | EArrayCreate (_, n, init) ->
        let cnt = freshTmp ctx
        let iv = freshTmp ctx
        let bs = freshTmp ctx
        let it = freshTmp ctx
        let stmts =
            [ LSet (wReg cnt, (coreToLowE ctx n))
              LSet (wReg iv, coreToLowE ctx init) ]
            // GC: the fill value may be a heap pointer live across the array
            // allocation — push it over the safepoint and read it back
            @ (if gc then [ LCallVoidS ("$spush", [ LGet (wReg iv) ]) ] else [])
            @ [ LSet (wReg bs, (if gc then LCall ("$fpallocn", [ LConstW (gcTid ctx.LSt "arr" 4 FK_REF_ARRAY 2); LGet (wReg cnt) ]) else LAlloc (LPrim (AddW, [ LConstW (HDR + 4); LPrim (MulW, [ LGet (wReg cnt); LConstW 4 ]) ])))) ]
            @ (if gc then [ LSet (wReg iv, LCall ("$spop", [])) ] else [])
            @ (if gc then [] else [ LStore (W, LGet (wReg bs), 0, LConstW CID_ARRAY); LStore (W, LGet (wReg bs), HDR, LGet (wReg cnt)) ])
            @ [ LSet (wReg it, LConstW 0)
                LWhile (LPrim (LtUW, [ LGet (wReg it); LGet (wReg cnt) ]),
                        [ LStore (W, LPrim (AddW, [ LGet (wReg bs); LPrim (MulW, [ LPrim (AddW, [ LGet (wReg it); LConstW 1 ]); LConstW 4 ]) ]), HDR, LGet (wReg iv))
                          LSet (wReg it, LPrim (AddW, [ LGet (wReg it); LConstW 1 ])) ]) ]
        LDo (stmts, LGet (wReg bs))
    | EApp (EUnknown n, _) when n.StartsWith "$zero" -> lowInt 0
    // `sizeof<T>` — the size the witness records. Reached the emitter as an
    // unsupported unknown before, so it was stubbed and TRAPPED for every type,
    // concrete ones included: accepted at compile time, dead at run time. For a
    // concrete T the layout answers statically; for a type PARAMETER the
    // witness this body was handed carries it, which is the whole point of
    // passing witnesses that say what the type is.
    // `typeName<T> ()` — the type's NAME. Concrete: the string constant. A type
    // PARAMETER: the witness IS the type's descriptor, and the descriptor holds
    // the root slot its name string lives in. The name is just the first thing
    // asked of it; the fields, the class id and the generic arguments are in
    // the same record.
    // `fixed &target` — THE LOCATION'S ADDRESS, pointer-wide. The whole-value
    // forms (`fixed arr`, `fixed str`) already go through Array.pin; this is
    // the `&` one, which was unimplemented here and stubbed the binding it
    // appeared in, silently.
    | EApp (EUnknown "$fixaddr", [ tgt ]) ->
        (match tgt with
         // an ELEMENT of a pod array: pin the array (a collection moves it)
         // and point at the element's bytes IN PLACE, so C writes land in the
         // array itself
         | EIndex (ek, arr, i) when (podArrOf ctx.LSt ek).IsSome ->
             let (_, stride) = optGet (podArrOf ctx.LSt ek)
             let ar = freshTmp ctx
             let ir = freshTmp ctx
             LDo ([ LSet (wReg ar, coreToLowE ctx arr); LSet (wReg ir, coreToLowE ctx i) ]
                  @ (if gc then [ LCallVoidS ("$fppin", [ LGet (wReg ar) ]) ] else []),
                  LPrim (AddW, [ LGet (wReg ar)
                                 LPrim (AddW, [ LConstW ARRHDR
                                                LPrim (MulW, [ LGet (wReg ir); LConstW stride ]) ]) ]))
         // A BY-VALUE STRUCT LOCAL HAS NO ADDRESS: its fields are registers,
         // which is the point of the by-value ABI. So it BOUNCES through a
         // pinned heap temp — the address C gets is that temp's first field,
         // and `$fixfree` copies the leaves back into the registers at scope
         // exit. (The C backend hands over `&local` directly; it has a real
         // stack slot to point at.)
         | (EVar (sv, _) | EVarI (sv, _, _)) when (dictTryFind ctx.StructVars (key sv)).IsSome ->
             let (tn, fmap) = optGet (dictTryFind ctx.StructVars (key sv))
             let fields = optGet (structAbiOf ctx.LSt tn)
             let items =
                 fields |> List.map (fun (fn, off, vty, kind) ->
                     let (sty, _) = optGet (storLTy kind)
                     (off, sty, vty, false,
                      LGet { Id = (match dictTryFind fmap fn with Some r -> r | None -> 0); RTy = vty }))
             let br = freshTmp ctx
             LDo ([ LSet (wReg br, lowPodBuild ctx tn items) ]
                  @ (if gc then [ LCallVoidS ("$fppin", [ LGet (wReg br) ]) ] else []),
                  LPrim (AddW, [ LGet (wReg br); LConstW HDR ]))
         | _ ->
             vecAdd ctx.LSt.Warnings ("wasm-linear: `fixed &` on an unsupported target in " + curFnDbg)
             LDo ([ LEval (coreToLowE ctx tgt); LTrap ], lowInt 0))
    // scope exit for `fixed &target`: unpin, and copy a bounced struct back
    | EApp (EUnknown "$fixfree", [ tgt; pe ]) ->
        (match tgt with
         | EIndex (ek, arr, _) when (podArrOf ctx.LSt ek).IsSome ->
             if gc then
                 let ar = freshTmp ctx
                 LDo ([ LSet (wReg ar, coreToLowE ctx arr)
                        LEval (coreToLowE ctx pe)
                        LCallVoidS ("$fppunpin", [ LGet (wReg ar) ]) ], lowInt 0)
             else LDo ([ LEval (coreToLowE ctx pe) ], lowInt 0)
         | (EVar (sv, _) | EVarI (sv, _, _)) when (dictTryFind ctx.StructVars (key sv)).IsSome ->
             let (tn, fmap) = optGet (dictTryFind ctx.StructVars (key sv))
             let fields = optGet (structAbiOf ctx.LSt tn)
             let pr = freshTmp ctx
             // the address points at the first FIELD; the object starts a
             // header earlier
             LDo ([ LSet (wReg pr, LPrim (SubW, [ coreToLowE ctx pe; LConstW HDR ])) ]
                  @ (fields |> List.map (fun (fn, off, vty, kind) ->
                        let (sty, _) = optGet (storLTy kind)
                        LSet ({ Id = (match dictTryFind fmap fn with Some r -> r | None -> 0); RTy = vty },
                              LLoad (sty, LGet (wReg pr), off))))
                  @ (if gc then [ LCallVoidS ("$fppunpin", [ LGet (wReg pr) ]) ] else []), lowInt 0)
         | _ -> LDo ([ LEval (coreToLowE ctx pe) ], lowInt 0))
    | EApp (EUnknown n, [ src ]) when n.StartsWith "$structcopy:" ->
        lowStructCopyE ctx (n.Substring 12) src
    | EUnknown n when n.StartsWith "$typename:" ->
        let tn = n.Substring 10
        // the witness route exists only under GC — there is no root table, no
        // type-name table and no witness register in the STANDALONE module, and
        // reaching for `$roots` there emitted a global the module never
        // declares (the whole `--lowir` mode died on it, at the prelude's own
        // Seq members). Standalone answers the static name.
        if gc && tn.Length > 1 && tn.[0] = '#' then
            match dictTryFind ctx.Witness (int (tn.Substring 1)) with
            | Some r ->
                // the witness IS the descriptor — no indirection through a
                // type id, and none through a pointer to one either
                let slot = LLoad (W, LGet (wReg r), 4 * TypeInfo.TIW_NAME)
                LLoad (W, LPrim (AddW, [ LGetGlobal "$roots"; LPrim (MulW, [ slot; LConstW 4 ]) ]), 0)
            | None -> lowStrConstRaw ctx.LSt "obj"
        elif tn.Length > 1 && tn.[0] = '#' then lowStrConstRaw ctx.LSt "obj"
        else lowStrConstRaw ctx.LSt tn
    | EUnknown n when n.StartsWith "$sizeof:" ->
        let tn = n.Substring 8
        if tn.Length > 1 && tn.[0] = '#' then
            match dictTryFind ctx.Witness (int (tn.Substring 1)) with
            | Some r -> LLoad (W, LGet (wReg r), 0)
            | None -> LConstW (layoutOf ctx.LSt (TCon ("obj", []))).Size
        else LConstW (layoutOf ctx.LSt (TCon (tn, []))).Size
    | EUnknown n when n.StartsWith "$zero" -> lowInt 0
    | EApp (EUnknown "fixed6", [ a ]) -> LCall ("$ftoa6", [ coreToLowE ctx a ])
    // OUT of a half: widen the bits, then narrow to the target
    | EApp (EUnknown n, [ a ]) when
        strLen n > 2 && n.EndsWith "#h" && not (n.StartsWith "$") && not (n.StartsWith "print") ->
        let wide = LPrim (PromF, [ LCall ("$h2f", [ coreToLowE ctx a ]) ])
        (match substr n 0 (strLen n - 2) with
         | "float" | "double" -> lowBoxF ctx wide
         | "float32" | "single" -> lowBoxF ctx (LPrim (PromF, [ LPrim (DemF, [ wide ]) ]))
         | "string" -> LCall ("$ftoa_s", [ lowBoxF ctx wide ])
         | "int64" | "uint64" -> lowBoxI ctx (LPrim (FToL, [ wide ]))
         | "byte" -> LPrim (AndW, [ LPrim (FToW, [ wide ]); LConstW 0xFF ])
         | "sbyte" -> LPrim (ShrSW, [ LPrim (ShlW, [ LPrim (FToW, [ wide ]); LConstW 24 ]); LConstW 24 ])
         | "uint16" -> LPrim (AndW, [ LPrim (FToW, [ wide ]); LConstW 0xFFFF ])
         | "int16" -> LPrim (ShrSW, [ LPrim (ShlW, [ LPrim (FToW, [ wide ]); LConstW 16 ]); LConstW 16 ])
         | _ -> LPrim (FToW, [ wide ]))
    | EApp (EUnknown n, [ a ]) when n.StartsWith "int#l" || n = "int#l" ->
        (LPrim (LToW, [ lowUnboxI (coreToLowE ctx a) ]))
    // uint64 shares int64's i64 box: `int u` wraps to the low 32 bits
    | EApp (EUnknown n, [ a ]) when n.StartsWith "int#v" ->
        (LPrim (LToW, [ lowUnboxI (coreToLowE ctx a) ]))
    // int64-of-FLOAT truncates the double; int64-of-int64 is the identity;
    // anything else sign-extends the i32 word (the old single form widened a
    // boxed-double POINTER for `int64 0.0`)
    | EApp (EUnknown n, [ a ]) when n.StartsWith "int64#f" || n.StartsWith "int64#s" ->
        lowBoxI ctx (LPrim (FToL, [ lowUnboxF (coreToLowE ctx a) ]))
    | EApp (EUnknown n, [ a ]) when n.StartsWith "int64#l" || n.StartsWith "int64#v" -> coreToLowE ctx a
    // int64-of-STRING parses ('t' is the string kind letter): the catchall
    // widened the string POINTER before
    // parse FROM a string: float/float32 through $atof, char = its first unit
    | EApp (EUnknown n, [ a ]) when n.StartsWith "float#t" || n.StartsWith "double#t" ->
        lowBoxF ctx (LCall ("$atof", [ coreToLowE ctx a ]))
    | EApp (EUnknown n, [ a ]) when n.StartsWith "float32#t" || n.StartsWith "single#t" ->
        lowBoxF ctx (LPrim (PromF, [ LPrim (DemF, [ LCall ("$atof", [ coreToLowE ctx a ]) ]) ]))
    | EApp (EUnknown n, [ a ]) when n.StartsWith "char#t" ->
        LLoad (I16, coreToLowE ctx a, 8)
    | EApp (EUnknown n, [ a ]) when n = "int#" || n.StartsWith "int#i" -> coreToLowE ctx a
    // BARE `int x` (the operand kind was not recorded — a `|> int` pipe):
    // route by the argument's static classification; a raw word is already
    // the int
    | EApp (EUnknown "int", [ a ]) ->
        (match printConOf ctx.LSt a with
         | "float" | "float32" | "double" | "single" -> LPrim (FToW, [ lowUnboxF (coreToLowE ctx a) ])
         | "int64" | "uint64" -> LPrim (LToW, [ lowUnboxI (coreToLowE ctx a) ])
         | "string" -> LCall ("$atoi", [ coreToLowE ctx a ])
         | _ -> coreToLowE ctx a)
    | EApp (EUnknown "uint32", [ a ]) ->
        (match printConOf ctx.LSt a with
         | "float" | "float32" | "double" | "single" -> LPrim (FToW, [ lowUnboxF (coreToLowE ctx a) ])
         | "int64" | "uint64" -> LPrim (LToW, [ lowUnboxI (coreToLowE ctx a) ])
         | _ -> coreToLowE ctx a)
    | EApp (EUnknown n, [ a ]) when n.StartsWith "int64#t" ->
        lowBoxI ctx (LCall ("$atol", [ coreToLowE ctx a ]))
    | EApp (EUnknown n, [ a ]) when n.StartsWith "int64#w" || n.StartsWith "int64#p" ->
        lowBoxI ctx (LPrim (WUToL, [ (coreToLowE ctx a) ]))
    | EApp (EUnknown n, [ a ]) when n = "int64#" || n.StartsWith "int64#" ->
        lowBoxI ctx (LPrim (WToL, [ (coreToLowE ctx a) ]))
    // a float32 rides the SAME boxed f64, so widening it is the identity —
    // the word conversion below read the box POINTER as an integer
    | EApp (EUnknown n, [ a ]) when
          n.StartsWith "float#f" || n.StartsWith "float#s"
          || n.StartsWith "double#f" || n.StartsWith "double#s" -> coreToLowE ctx a
    | EApp (EUnknown n, [ a ]) when n.StartsWith "float#h" || n.StartsWith "double#h" ->
        lowBoxF ctx (LPrim (PromF, [ LCall ("$h2f", [ coreToLowE ctx a ]) ]))
    // the WIDE and UNSIGNED sources: an int64/uint64 arrives BOXED, so the
    // word conversion read its pointer; a uint32 is a raw word whose top bit
    // is a magnitude, so the signed convert answered a negative
    | EApp (EUnknown n, [ a ]) when n.StartsWith "float#l" || n.StartsWith "double#l" ->
        lowBoxF ctx (LPrim (LToF, [ lowUnboxI (coreToLowE ctx a) ]))
    | EApp (EUnknown n, [ a ]) when n.StartsWith "float#v" || n.StartsWith "double#v" ->
        lowBoxF ctx (LPrim (LUToF, [ lowUnboxI (coreToLowE ctx a) ]))
    | EApp (EUnknown n, [ a ]) when n.StartsWith "float#w" || n.StartsWith "double#w" ->
        lowBoxF ctx (LPrim (WUToF, [ (coreToLowE ctx a) ]))
    | EApp (EUnknown n, [ a ]) when (n = "float#" || n.StartsWith "float#") && not (n.StartsWith "float32") ->
        lowBoxF ctx (LPrim (WToF, [ (coreToLowE ctx a) ]))
    // char and int share the tagged-int representation, so `int c` / `char i`
    // are the identity
    | EApp (EUnknown n, [ a ]) when n.StartsWith "int#c" || n.StartsWith "char" -> coreToLowE ctx a
    // uint32 shares the raw i32 word: int<->uint32 are identities; from a
    // float it truncates; from int64 it wraps the low word
    | EApp (EUnknown n, [ a ]) when n.StartsWith "uint32#f" || n.StartsWith "uint32#s" ->
        LPrim (FToW, [ lowUnboxF (coreToLowE ctx a) ])
    | EApp (EUnknown n, [ a ]) when n.StartsWith "uint32#l" || n.StartsWith "uint32#v" ->
        LPrim (LToW, [ lowUnboxI (coreToLowE ctx a) ])
    | EApp (EUnknown n, [ a ]) when n = "uint32#" || n.StartsWith "uint32#" -> coreToLowE ctx a
    | EApp (EUnknown n, [ a ]) when n.StartsWith "int#w" || n.StartsWith "int#p" -> coreToLowE ctx a
    // nativeint is the raw word: from an int/uint32 it is the identity, from
    // a float it truncates, from a wide int it wraps
    | EApp (EUnknown n, [ a ]) when n.StartsWith "nativeint#f" || n.StartsWith "nativeint#s" ->
        LPrim (FToW, [ lowUnboxF (coreToLowE ctx a) ])
    | EApp (EUnknown n, [ a ]) when n.StartsWith "nativeint#l" || n.StartsWith "nativeint#v" ->
        LPrim (LToW, [ lowUnboxI (coreToLowE ctx a) ])
    | EApp (EUnknown n, [ a ]) when n.StartsWith "nativeint#t" -> LCall ("$atoi", [ coreToLowE ctx a ])
    | EApp (EUnknown n, [ a ]) when n.StartsWith "nativeint#" -> coreToLowE ctx a
    // uint64 rides the boxed i64: from float truncates, from ints widens
    | EApp (EUnknown n, [ a ]) when n.StartsWith "uint64#f" || n.StartsWith "uint64#s" ->
        lowBoxI ctx (LPrim (FToL, [ lowUnboxF (coreToLowE ctx a) ]))
    | EApp (EUnknown n, [ a ]) when n.StartsWith "uint64#l" || n.StartsWith "uint64#v" -> coreToLowE ctx a
    | EApp (EUnknown n, [ a ]) when n.StartsWith "uint64#t" ->
        lowBoxI ctx (LCall ("$atol", [ coreToLowE ctx a ]))
    | EApp (EUnknown n, [ a ]) when n.StartsWith "uint64#w" || n.StartsWith "uint64#p" ->
        lowBoxI ctx (LPrim (WUToL, [ coreToLowE ctx a ]))
    | EApp (EUnknown n, [ a ]) when n = "uint64#" || n.StartsWith "uint64#" ->
        lowBoxI ctx (LPrim (WToL, [ coreToLowE ctx a ]))
    // int from float: unbox, truncate, tag
    // int of float OR float32 — a float32 value rides the same boxed f64
    | EApp (EUnknown n, [ a ]) when n.StartsWith "int#f" || n.StartsWith "int#s" -> (LPrim (FToW, [ lowUnboxF (coreToLowE ctx a) ]))
    // int from int (widen/identity in the tagged model) and int truncations
    // int-of-STRING parses ('t' is the string kind letter): the identity here
    // returned the string POINTER — the self-hosted BinDriver's
    // `int (l.Substring 5)` env-slot parse emitted heap addresses as slot
    // indices (145 diverging bodies vs the oracle)
    | EApp (EUnknown n, [ a ]) when n.StartsWith "int#t" -> LCall ("$atoi", [ coreToLowE ctx a ])
    // byte / narrow: mask the tagged value's payload to 8 bits
    // byte-of-FLOAT truncates first ('f'/'s' operand kind); the plain mask
    // AND'd a boxed-double POINTER before
    | EApp (EUnknown n, [ a ]) when n.StartsWith "byte#f" || n.StartsWith "byte#s" ->
        LPrim (AndW, [ LPrim (FToW, [ lowUnboxF (coreToLowE ctx a) ]); LConstW 0xFF ])
    // byte-of-int64 wraps the low 8 of the wide payload
    | EApp (EUnknown n, [ a ]) when n.StartsWith "byte#l" || n.StartsWith "byte#v" ->
        LPrim (AndW, [ LPrim (LToW, [ lowUnboxI (coreToLowE ctx a) ]); LConstW 0xFF ])
    | EApp (EUnknown n, [ a ]) when n.StartsWith "byte#" -> (LPrim (AndW, [ (coreToLowE ctx a); LConstW 0xFF ]))
    // the remaining NARROW conversions, by operand kind: sbyte sign-extends
    // the low byte, int16 the low half, uint16 masks it
    | EApp (EUnknown n, [ a ]) when n.StartsWith "sbyte#" || n.StartsWith "int16#" || n.StartsWith "uint16#" ->
        let w =
            if n.StartsWith "sbyte#f" || n.StartsWith "sbyte#s" || n.StartsWith "int16#f" || n.StartsWith "int16#s" || n.StartsWith "uint16#f" || n.StartsWith "uint16#s" then
                LPrim (FToW, [ lowUnboxF (coreToLowE ctx a) ])
            elif n.StartsWith "sbyte#l" || n.StartsWith "sbyte#v" || n.StartsWith "int16#l" || n.StartsWith "int16#v" || n.StartsWith "uint16#l" || n.StartsWith "uint16#v" then
                LPrim (LToW, [ lowUnboxI (coreToLowE ctx a) ])
            else coreToLowE ctx a
        if n.StartsWith "uint16#" then LPrim (AndW, [ w; LConstW 0xFFFF ])
        elif n.StartsWith "int16#" then LPrim (ShrSW, [ LPrim (ShlW, [ w; LConstW 16 ]); LConstW 16 ])
        else LPrim (ShrSW, [ LPrim (ShlW, [ w; LConstW 24 ]); LConstW 24 ])
    // the raw bits of a double, as int64 — read the boxed payload as i64
    | EApp (EUnknown "doubleBits", [ a ]) -> lowBoxI ctx (LPrim (D2Bits, [ lowUnboxF (coreToLowE ctx a) ]))
    // the other direction: the BITS of a double, as a double. Building a
    // float from its exponent and mantissa is how a correctly-rounded parse
    // ends, and there was no way to spell it.
    | EApp (EUnknown "bitsDouble", [ a ]) -> lowBoxF ctx (LPrim (Bits2D, [ lowUnboxI (coreToLowE ctx a) ]))
    // singleBits: a float32's raw i32 bits. float32 rides an f64 box here, so
    // re-demote to f32 and reinterpret (mirrors storUnbox for float32).
    | EApp (EUnknown "singleBits", [ a ]) -> (LPrim (F2Bits, [ LPrim (DemF, [ lowUnboxF (coreToLowE ctx a) ]) ]))
    // `float32 x`/`float16 x` FROM a float: round to f32 precision and keep the
    // value in its f64 box (demote then promote). Half rides the same box; f32
    // rounding is the closest we do without a dedicated f16 path.
    | EApp (EUnknown ("float32#f" | "single#f" | "float32#s" | "single#s"), [ a ]) ->
        lowBoxF ctx (LPrim (PromF, [ LPrim (DemF, [ lowUnboxF (coreToLowE ctx a) ]) ]))
    // from an INTEGER source: convert, then round to f32. These arms were
    // missing outright, and an unmatched conversion lowers to nothing — the
    // whole statement disappeared with no diagnostic.
    | EApp (EUnknown n, [ a ]) when n.StartsWith "float32#l" || n.StartsWith "single#l" ->
        lowBoxF ctx (LPrim (PromF, [ LPrim (DemF, [ LPrim (LToF, [ lowUnboxI (coreToLowE ctx a) ]) ]) ]))
    | EApp (EUnknown n, [ a ]) when n.StartsWith "float32#v" || n.StartsWith "single#v" ->
        lowBoxF ctx (LPrim (PromF, [ LPrim (DemF, [ LPrim (LUToF, [ lowUnboxI (coreToLowE ctx a) ]) ]) ]))
    | EApp (EUnknown n, [ a ]) when n.StartsWith "float32#w" || n.StartsWith "single#w" ->
        lowBoxF ctx (LPrim (PromF, [ LPrim (DemF, [ LPrim (WUToF, [ coreToLowE ctx a ]) ]) ]))
    | EApp (EUnknown n, [ a ]) when n.StartsWith "float32#h" || n.StartsWith "single#h" ->
        lowBoxF ctx (LPrim (PromF, [ LCall ("$h2f", [ coreToLowE ctx a ]) ]))
    | EApp (EUnknown n, [ a ]) when
          (n = "float32#" || n.StartsWith "float32#" || n = "single#" || n.StartsWith "single#")
          && not (n.StartsWith "float32#t") && not (n.StartsWith "single#t") ->
        lowBoxF ctx (LPrim (PromF, [ LPrim (DemF, [ LPrim (WToF, [ coreToLowE ctx a ]) ]) ]))
    // ---- float16: a half IS its 16 raw bits in a word ---------------------
    // INTO a half: round the value to half precision, keep the bits
    | EApp (EUnknown "float16#f", [ a ]) -> LCall ("$f2h64", [ lowUnboxF (coreToLowE ctx a) ])
    | EApp (EUnknown "float16#s", [ a ]) -> LCall ("$f2h64", [ lowUnboxF (coreToLowE ctx a) ])
    | EApp (EUnknown "float16#h", [ a ]) -> coreToLowE ctx a
    | EApp (EUnknown "float16#l", [ a ]) -> LCall ("$f2h64", [ LPrim (LToF, [ lowUnboxI (coreToLowE ctx a) ]) ])
    | EApp (EUnknown "float16#t", [ a ]) -> LCall ("$f2h64", [ LCall ("$atof", [ coreToLowE ctx a ]) ])
    | EApp (EUnknown n, [ a ]) when n.StartsWith "float16#" ->
        LCall ("$f2h64", [ LPrim (WToF, [ coreToLowE ctx a ]) ])
    // printh: a half prints as the f64 its bits widen to
    | EApp (EUnknown "printh", [ a ]) ->
        let v = LCall ("$ftoa_s", [ lowBoxF ctx (LPrim (PromF, [ LCall ("$h2f", [ coreToLowE ctx a ]) ])) ])
        LDo ([ LCallVoidS ("$prints", [ v ]); LCallVoidS ("$prints", [ LCall ("$str_of_char", [ LConstW 10 ]) ]) ], lowInt 0)
    // print / printraw: write a string to stdout (print's newline matters only
    // on the compiler's error paths, which the fixpoint success path never hits)
    // `print` writes the string THEN a newline (matching the GC backend's putc
    // '\n'); `printraw`/`printRaw` are the newline-free form.
    | EApp (EUnknown pn, [ a ]) when pn = "print" || pn.StartsWith "print#" ->
        // linear has no runtime value dispatch ($printval): a raw int is
        // indistinguishable from a pointer. Pick the path from the argument's
        // STATIC type — ints through $str_of_int, floats through the
        // shortest-form $ftoa_s, anything else prints as the string it must be.
        // the routed kind (Lower's "print#k") beats the local classifier
        let routed =
            if pn.StartsWith "print#" then
                match pn.Substring 6 with
                | "i" -> "int" | "f" -> "float" | "s" -> "float32" | "t" -> "string"
                | "l" -> "int64" | "v" -> "uint64" | "w" -> "uint32" | "b" -> "bool"
                | "c" -> "char" | "p" -> "nativeint" | _ -> ""
            else ""
        let con =
            if routed <> "" then routed else
            match printConOf ctx.LSt a with
            | "" -> (if refKindOfExpr a = RKRaw then "int" else "")
            | c -> c
        if System.Environment.GetEnvironmentVariable "FPP_PRINT_DUMP" = "1" then
            // no %A here: it lowers to showv, which the SELF-HOSTED backend
            // stubs — and a gap anywhere in this body stubs ALL of coreToLowE
            ewarn ("PRINTARG con=" + con + " a=" + Fpp.Core.Ir.printExpr a)
        let v =
            match con with
            | "int" | "int32" | "nativeint" | "byte" | "sbyte" | "int16" | "uint16" -> LCall ("$str_of_int", [ coreToLowE ctx a ])
            | "char" -> LCall ("$str_of_char", [ coreToLowE ctx a ])
            | "bool" ->
                let t = freshTmp ctx
                LDo ([ LIf (LPrim (EqW, [ coreToLowE ctx a; LConstW 0 ]),
                            [ LSet (wReg t, lowStrConst ctx.LSt "\"False\"") ],
                            [ LSet (wReg t, lowStrConst ctx.LSt "\"True\"") ]) ], LGet (wReg t))
            | "float" | "float32" | "double" | "single" -> LCall ("$ftoa_s", [ coreToLowE ctx a ])
            | "int64" -> LCall ("$ltoa_s", [ coreToLowE ctx a ])
            | "uint64" -> LCall ("$ultoa_s", [ coreToLowE ctx a ])
            // a raw uint32 zero-extends into the unsigned 64-bit formatter
            | "uint32" ->
                LCall ("$ultoa_s", [ lowBoxI ctx (LPrim (AndL, [ LPrim (WToL, [ coreToLowE ctx a ]); LConstL 4294967295L ])) ])
            // an unclassified operand is decided at RUNTIME by shape — a
            // generic `print x` handed $prints a boxed float otherwise
            | "" -> LCall ("$strv", [ coreToLowE ctx a ])
            | _ -> coreToLowE ctx a
        LDo ([ LCallVoidS ("$prints", [ v ]); LCallVoidS ("$prints", [ LCall ("$str_of_char", [ LConstW 10 ]) ]) ], lowInt 0)
    // an unsigned 32-bit value prints unsigned: zero-extend the raw word
    // into the unsigned 64-bit formatter (mirrors the GC backend's printu)
    | EApp (EUnknown "printu", [ a ]) ->
        let v = LCall ("$ultoa_s", [ lowBoxI ctx (LPrim (AndL, [ LPrim (WToL, [ coreToLowE ctx a ]); LConstL 4294967295L ])) ])
        LDo ([ LCallVoidS ("$prints", [ v ]); LCallVoidS ("$prints", [ LCall ("$str_of_char", [ LConstW 10 ]) ]) ], lowInt 0)
    // Boolean.ToString spells it with a capital
    | EApp (EUnknown "printb", [ a ]) ->
        let t = freshTmp ctx
        LDo ([ LIf (LPrim (EqW, [ coreToLowE ctx a; LConstW 0 ]),
                    [ LSet (wReg t, lowStrConst ctx.LSt "\"False\"") ],
                    [ LSet (wReg t, lowStrConst ctx.LSt "\"True\"") ])
               LCallVoidS ("$prints", [ LGet (wReg t) ])
               LCallVoidS ("$prints", [ LCall ("$str_of_char", [ LConstW 10 ]) ]) ], lowInt 0)
    // a char prints as the character, not its code
    | EApp (EUnknown "printc", [ a ]) ->
        LDo ([ LCallVoidS ("$prints", [ LCall ("$str_of_char", [ coreToLowE ctx a ]) ])
               LCallVoidS ("$prints", [ LCall ("$str_of_char", [ LConstW 10 ]) ]) ], lowInt 0)
    | EApp (EUnknown ("printraw" | "printRaw"), [ a ]) -> LDo ([ LCallVoidS ("$printraw", [ coreToLowE ctx a ]) ], lowInt 0)
    | EApp (EUnknown ("isNull" | "Unchecked.isNull"), [ x ]) -> (LPrim (EqW, [ coreToLowE ctx x; LConstW 0 ]))
    // `Unchecked.xxx` reaches here as a FIELD access on an unresolved module
    // (the adaptive port declares a member of that name, so it never binds to
    // the builtin): the runtime services under their real spellings.
    | EApp (EField (EUnknown "Unchecked", m, _), args) ->
        (match m, args with
         | "isNull", [ x ] -> LPrim (EqW, [ coreToLowE ctx x; LConstW 0 ])
         | "hash", [ x ] -> LCall ("$hashv", [ coreToLowE ctx x ])
         | "equals", [ a; b ] -> LCall ("$eqv", [ coreToLowE ctx a; coreToLowE ctx b ])
         | "compare", [ a; b ] -> LCall ("$cmpv", [ coreToLowE ctx a; coreToLowE ctx b ])
         | _ -> (for a in args do (coreToLowE ctx a) |> ignore); lowInt 0)
    | EField (EUnknown "Unchecked", _, _) -> lowInt 0
    // Unchecked.defaultof<T> at an unresolved type: the zero word, which is
    // null for a reference and 0 for a raw scalar
    | EUnknown "Unchecked.defaultof" -> lowInt 0
    | EApp (EUnknown n, [ x ]) when n.StartsWith "Unchecked.hash" -> LCall ("$hashv", [ coreToLowE ctx x ])
    | EPrim (op, [ a; b ]) when op.StartsWith "Unchecked.equals" ->
        LCall ("$eqv", [ coreToLowE ctx a; coreToLowE ctx b ])
    | EApp (EUnknown ("refEq" | "$refeq"), [ a; b ]) -> (LPrim (EqW, [ coreToLowE ctx a; coreToLowE ctx b ]))
    // a CLASS instance hashes by IDENTITY (DIVERGENCES.md): stable across
    // mutation and moves (fpprt keeps the table), distinct per object
    | EApp (EUnknown ("hash" | "$hash"), [ a ]) when
        (dictTryFind st.ClassNames (printConOf ctx.LSt a)).IsSome ->
        if gc then LCall ("$fpidh", [ coreToLowE ctx a ])
        else coreToLowE ctx a
    | EApp (EUnknown ("hash" | "$hash"), [ a ]) ->
        // route by the operand's witness when it is a type parameter: a RAW
        // element (refMask 0 — int/char/bool) IS its own hash (matches $hashv's
        // tagged-int path, which returns the untagged value); a ref element
        // hashes structurally via $hashv. Without a witness, $hashv as before.
        (match (match tyVarIdOfExpr a |> Option.bind (fun vid -> dictTryFind ctx.Witness vid) with Some w -> Some w | None -> ctx.ClassWit) with
         | Some w ->
             let at = freshTmp ctx
             let t = freshTmp ctx
             LDo ([ LSet (wReg at, coreToLowE ctx a)
                    LIf (LPrim (EqW, [ LLoad (W, LGet (wReg w), 8); LConstW 0 ]),
                         [ LSet (wReg t, LGet (wReg at)) ],
                         [ LSet (wReg t, LCall ("$hashv", [ LGet (wReg at) ])) ]) ], LGet (wReg t))
         | None -> LCall ("$hashv", [ coreToLowE ctx a ]))
    // cells: $cellof yields the cell POINTER (its storage, no deref); $cellget
    // reads through it; $cellset writes; $forcecell is a marker
    | EApp (EUnknown "$cellof", [ (EVar (v, _) | EVarI (v, _, _)) ]) -> lowVarStore ctx (key v)
    | EApp (EUnknown "$cellget", [ c ]) -> LLoad (W, coreToLowE ctx c, cellOff ())
    | EApp (EUnknown "$cellset", [ c; v ]) ->
        // stale-address hazard (see EFieldSet): root the cell across an
        // allocating value.
        if gc then
            let ra, rb, pre = evalRooted ctx c v
            LDo (pre @ chkStoreStmts rb @ [ LStore (W, LGet (wReg ra), cellOff (), LGet (wReg rb)) ], lowInt 0)
        else LDo ([ LStore (W, coreToLowE ctx c, cellOff (), coreToLowE ctx v) ], lowInt 0)
    | EApp (EUnknown "$forcecell", [ r ]) -> coreToLowE ctx r
    | EApp (EUnknown "$str.StartsWith", [ s; p ]) -> lowCallR ctx "$str_starts" [ s; p ]
    | EApp (EUnknown "$str.EndsWith", [ s; p ]) -> lowCallR ctx "$str_ends" [ s; p ]
    | EApp (EUnknown "$str.Contains", [ s; p ]) ->
        (LPrim (GeSW, [ lowCallR ctx "$str_find" [ s; p; ELit (LInt "0") ]; LConstW 0 ]))
    | EApp (EUnknown "$str.IndexOf", [ s; p ]) ->
        (lowCallR ctx "$str_find" [ s; p; ELit (LInt "0") ])
    | EApp (EUnknown "$str.IndexOf#2", [ s; c ]) ->
        (LCall ("$str_find_char", [ coreToLowE ctx s; (coreToLowE ctx c) ]))
    | EApp (EUnknown "$str.IndexOf#3", [ s; p; from ]) ->
        (lowCallR ctx "$str_find" [ s; p; from ])
    | EApp (EUnknown "$str.LastIndexOf", [ s; c ]) ->
        (LCall ("$str_last_find_char", [ coreToLowE ctx s; (coreToLowE ctx c) ]))
    | EApp (EUnknown "$str.LastIndexOf#2", [ s; p ]) ->
        (lowCallR ctx "$str_last_find" [ s; p ])
    | EApp (EUnknown "$str.Split", [ s; c ]) ->
        // returns a heap string array (an even pointer), not a tagged value
        LCall ("$str_split_char", [ coreToLowE ctx s; (coreToLowE ctx c) ])
    | EApp (EUnknown "$str.Contains#2", [ s; c ]) ->
        (LPrim (GeSW, [ LCall ("$str_find_char", [ coreToLowE ctx s; (coreToLowE ctx c) ]); LConstW 0 ]))
    | EApp (EUnknown "$str.StartsWith#2", [ s; c ]) ->
        (LPrim (EqW, [ LCall ("$str_find_char", [ coreToLowE ctx s; (coreToLowE ctx c) ]); LConstW 0 ]))
    | EApp (EUnknown "$str.EndsWith#2", [ s; c ]) ->
        // last occurrence index == len-1 (and >=0, which excludes the empty string)
        let sv = freshTmp ctx
        let nv = freshTmp ctx
        LDo ([ LSet (wReg sv, coreToLowE ctx s)
               LSet (wReg nv, LCall ("$str_last_find_char", [ LGet (wReg sv); (coreToLowE ctx c) ])) ],
             LPrim (AndW, [ LPrim (GeSW, [ LGet (wReg nv); LConstW 0 ]); LPrim (EqW, [ LGet (wReg nv); LPrim (SubW, [ LLoad (W, LGet (wReg sv), HDR); LConstW 1 ]) ]) ]))
    | EApp (EUnknown "$str.ToUpper", [ s ]) -> LCall ("$str_upper", [ coreToLowE ctx s ])
    | EApp (EUnknown "$str.ToLower", [ s ]) -> LCall ("$str_lower", [ coreToLowE ctx s ])
    | EApp (EUnknown "$str.ToCharArray", [ s ]) -> LCall ("$str_chars", [ coreToLowE ctx s ])
    | EApp (EUnknown "$str.PadLeft", [ s; w ]) ->
        LCall ("$str_pad", [ coreToLowE ctx s; (coreToLowE ctx w); LConstW 32; LConstW 0 ])
    | EApp (EUnknown "$str.PadRight", [ s; w ]) ->
        LCall ("$str_pad", [ coreToLowE ctx s; (coreToLowE ctx w); LConstW 32; LConstW 1 ])
    | EApp (EUnknown ("$str.TrimStart" | "$str.TrimStart#2"), [ s; cs ]) ->
        // the helper tells a char from an array by the LOW BIT — a raw char
        // is an even word, so a statically-char argument must arrive tagged
        (match printConOf ctx.LSt cs with
         | "char" ->
             let ts = freshTmp ctx
             LDo ([ LSet (wReg ts, coreToLowE ctx s) ],
                  LCall ("$str_trim_start_chars", [ LGet (wReg ts); lowTag (coreToLowE ctx cs) ]))
         | _ -> lowCallR ctx "$str_trim_start_chars" [ s; cs ])
    | EApp (EUnknown ("$str.TrimEnd" | "$str.TrimEnd#2"), [ s; cs ]) ->
        (match printConOf ctx.LSt cs with
         | "char" ->
             let ts = freshTmp ctx
             LDo ([ LSet (wReg ts, coreToLowE ctx s) ],
                  LCall ("$str_trim_end_chars", [ LGet (wReg ts); lowTag (coreToLowE ctx cs) ]))
         | _ -> lowCallR ctx "$str_trim_end_chars" [ s; cs ])
    | EApp (EUnknown "$str.Insert", [ s; i; v ]) ->
        lowCallR ctx "$str_insert" [ s; i; v ]
    | EApp (EUnknown "$str.Remove", [ s; i ]) ->
        LCall ("$strsub", [ coreToLowE ctx s; LConstW 0; (coreToLowE ctx i) ])
    | EApp (EUnknown "$str.Remove#2", [ s; i; n ]) ->
        LCall ("$str_remove2", [ coreToLowE ctx s; (coreToLowE ctx i); (coreToLowE ctx n) ])
    | EApp (EUnknown "$str.Trim", [ s ]) -> LCall ("$str_trim", [ coreToLowE ctx s ])
    | EApp (EUnknown "$str.Replace", [ s; a; b ]) -> lowCallR ctx "$str_replace" [ s; a; b ]
    | EApp (EUnknown ("$str.Substring#2" | "strsub"), [ s; start; len ]) ->
        LCall ("$strsub", [ coreToLowE ctx s; (coreToLowE ctx start); (coreToLowE ctx len) ])
    | EApp (EUnknown "$str.Substring", [ s; start ]) ->
        // one-arg Substring runs to the end: len = s.Length - start
        let ts = freshTmp ctx
        let ti = freshTmp ctx
        LDo ([ LSet (wReg ts, coreToLowE ctx s); LSet (wReg ti, (coreToLowE ctx start)) ],
             LCall ("$strsub", [ LGet (wReg ts); LGet (wReg ti); LPrim (SubW, [ LLoad (W, LGet (wReg ts), 4); LGet (wReg ti) ]) ]))
    | EApp (EUnknown "$listLength", [ l ]) ->
        // walk the cons cells ([cid][head][tail], null = 0) counting nodes
        let p = freshTmp ctx
        let n = freshTmp ctx
        LDo ([ LSet (wReg p, coreToLowE ctx l)
               LSet (wReg n, LConstW 0)
               LWhile (LPrim (NeW, [ LGet (wReg p); LConstW 0 ]),
                       [ LSet (wReg n, LPrim (AddW, [ LGet (wReg n); LConstW 1 ]))
                         LSet (wReg p, LLoad (W, LGet (wReg p), HDR + 4)) ]) ],
             (LGet (wReg n)))
    | EApp (EUnknown "failwith", [ msg ]) ->
        LDo ([ LThrow (lowFailure ctx (coreToLowE ctx msg)) ], lowInt 0)
    | EApp (EUnknown "raise", [ ex ]) ->
        st.UsesExn <- true
        LDo ([ LThrow (coreToLowE ctx ex) ], lowInt 0)
    | EApp (EUnknown ("invalidArg" | "invalidOp" | "nullArg"), args) ->
        // approximate as Failure(message): the last argument is the message
        let msg = match List.rev args with m :: _ -> coreToLowE ctx m | [] -> LConstW 0
        LDo ([ LThrow (lowFailure ctx msg) ], lowInt 0)
    // the monotonic clock in MILLISECONDS as a float: WASI writes 64-bit
    // nanoseconds into the low scratch slot, which nothing else uses between
    // the call and the read
    | EApp (EUnknown "monoms", [ u ]) ->
        LDo ([ LEval (coreToLowE ctx u)
               LEval (LCall ("$clock_time_get", [ LConstW 1; LConstL 1000000L; LConstW MONO_SCRATCH ])) ],
             lowBoxF ctx (LPrim (DivF, [ LPrim (LToF, [ LLoad (I64, LConstW MONO_SCRATCH, 0) ]); LConstF 1000000.0 ])))
    | EApp (EUnknown "showv", [ a ]) -> LCall ("$showv", [ coreToLowE ctx a ])
    // enum HasFlag: (a &&& b) = b on the raw int representation
    | EApp (EUnknown "$hasflag", [ a; b ]) ->
        let t = freshTmp ctx
        LDo ([ LSet (wReg t, coreToLowE ctx b) ],
             LPrim (EqW, [ LPrim (AndW, [ coreToLowE ctx a; LGet (wReg t) ]); LGet (wReg t) ]))
    // the REFERENCE hash: stable per object across collections (fpprt keeps
    // the side table); standalone never moves, so the address serves
    | EApp (EUnknown ("$idhash" | "idhash"), [ a ]) ->
        if gc then LCall ("$fpidh", [ coreToLowE ctx a ]) else coreToLowE ctx a
    | EApp (EUnknown "prints", [ a ]) -> LDo ([ LCallVoidS ("$prints", [ coreToLowE ctx a ]) ], lowInt 0)
    // the DEBUG channel: Lower expands eprintf/eprintfn to `eprints` (fd 2)
    | EApp (EUnknown "eprints", [ a ]) -> LDo ([ LCallVoidS ("$eprints", [ coreToLowE ctx a ]) ], lowInt 0)
    // a bare/unexpanded eprintfn reference still no-ops rather than gapping
    | EApp (EUnknown ("eprintfn" | "eprintf"), args) ->
        LDo (args |> List.map (fun a -> LEval (coreToLowE ctx a)), lowInt 0)
    // System.Environment.GetEnvironmentVariable: the debug-probe gate. A
    // null answer turns every probe OFF instead of stubbing the whole
    // function that carries it (which silently trap-stubbed the ENTIRE
    // linear emitter under self-host — gcTid, emitLowE, emitLinearImpl)
    | EApp (EField (EField (EUnknown "System", "Environment", _), "GetEnvironmentVariable", _), args) ->
        LDo (args |> List.map (fun a -> LEval (coreToLowE ctx a)), lowInt 0)
    // string of a char: a fresh one-unit string (NOT the decimal of its code)
    | EApp (EUnknown "string#c", [ a ]) -> LCall ("$str_of_char", [ (coreToLowE ctx a) ])
    // string of a string is the identity
    | EApp (EUnknown "string#t", [ a ]) -> coreToLowE ctx a
    // string of a float/float32: the shortest form, matching .NET ToString
    | EApp (EUnknown n, [ a ]) when n.StartsWith "string#f" || n.StartsWith "string#d" || n.StartsWith "string#s" ->
        LCall ("$ftoa_s", [ coreToLowE ctx a ])
    // string of an int64/uint64 box: decimal via the i64 digit writer
    | EApp (EUnknown n, [ a ]) when n.StartsWith "string#l" -> LCall ("$ltoa_s", [ coreToLowE ctx a ])
    | EApp (EUnknown n, [ a ]) when n.StartsWith "string#v" -> LCall ("$ultoa_s", [ coreToLowE ctx a ])
    // string of a bool spells True/False, as .NET's ToString does
    | EApp (EUnknown "string#b", [ a ]) ->
        let t = freshTmp ctx
        LDo ([ LIf (LPrim (EqW, [ coreToLowE ctx a; LConstW 0 ]),
                    [ LSet (wReg t, lowStrConst ctx.LSt "\"False\"") ],
                    [ LSet (wReg t, lowStrConst ctx.LSt "\"True\"") ]) ], LGet (wReg t))
    // string of a raw uint32: zero-extend into the unsigned 64-bit writer
    | EApp (EUnknown "string#w", [ a ]) ->
        LCall ("$ultoa_s", [ lowBoxI ctx (LPrim (AndL, [ LPrim (WToL, [ coreToLowE ctx a ]); LConstL 4294967295L ])) ])
    // `string x` with NO static kind (a generic body's `string x.V`): decide
    // at RUNTIME from the representation. Answering $str_of_int printed the
    // POINTER of a boxed float.
    | EApp (EUnknown ("string#" | "string" | "$strv"), [ a ]) -> LCall ("$strv", [ coreToLowE ctx a ])
    | EApp (EUnknown n, [ a ]) when n.StartsWith "string" -> LCall ("$str_of_int", [ coreToLowE ctx a ])
    // a call to an `extern` host import: no host env yet, so answer the null
    // default (readTextRaw null -> None), letting the pipeline RUN instead of
    // stubbing the caller. Args still evaluate for their side effects.
    // preludeSourceRaw returns the baked prelude text (empty unless a compiler is
    // being emitted); other host externs still answer null.
    | EApp ((EVar (v, _) | EVarI (v, _, _)), args) when v.Name = "preludeSourceRaw" && preludeSrc <> "" ->
        LDo (args |> List.map (fun a -> LEval (coreToLowE ctx a)), lowStrConstRaw st preludeSrc)
    // the FILE externs are real now, over WASI against the preopened dir —
    // what lets the SELF-HOSTED compiler load sources (the linear fixpoint)
    | EApp ((EVar (v, _) | EVarI (v, _, _)), [ a ]) when v.Name = "readTextRaw" ->
        LCall ("$readfile", [ coreToLowE ctx a ])
    | EApp ((EVar (v, _) | EVarI (v, _, _)), [ a ]) when v.Name = "existsRaw" ->
        LCall ("$fexists", [ coreToLowE ctx a ])
    | EApp ((EVar (v, _) | EVarI (v, _, _)), [ a ]) when v.Name = "canonicalizeRaw" ->
        coreToLowE ctx a
    // ---- the JS boundary (Js.* primitives; module "jslin") -----------------
    // Handles are raw i32 ids (JsObj is a raw scalar), ints/bools cross raw,
    // floats unbox to f64 at the boundary, strings cross as linear pointers
    // the glue decodes. Mirrors the wasm-GC jsx/js ABI minus externref.
    // String (REF) operands route through lowRootedArgsK: an import call can
    // re-enter wasm through a callback and collect mid-argument-list.
    | EApp (EUnknown "jsGlobal", [ k ]) -> lowJsi ctx "$jsi_global" "h" [ RKRef, W, coreToLowE ctx k ]
    | EApp (EUnknown "jsGet", [ o; k ]) -> lowJsi ctx "$jsi_get" "h" [ RKRaw, W, coreToLowE ctx o; RKRef, W, coreToLowE ctx k ]
    | EApp (EUnknown "jsSet", [ o; k; v ]) -> lowJsi ctx "$jsi_set" "u" [ RKRaw, W, coreToLowE ctx o; RKRef, W, coreToLowE ctx k; RKRaw, W, coreToLowE ctx v ]
    | EApp (EUnknown "jsGetNum", [ o; k ]) -> lowJsi ctx "$jsi_getNum" "d" [ RKRaw, W, coreToLowE ctx o; RKRef, W, coreToLowE ctx k ]
    | EApp (EUnknown "jsSetNum", [ o; k; v ]) -> lowJsi ctx "$jsi_setNum" "u" [ RKRaw, W, coreToLowE ctx o; RKRef, W, coreToLowE ctx k; RKRaw, F64, flatUnbox F64 (coreToLowE ctx v) ]
    | EApp (EUnknown "jsItem", [ o; i ]) -> lowJsi ctx "$jsi_item" "h" [ RKRaw, W, coreToLowE ctx o; RKRaw, W, coreToLowE ctx i ]
    | EApp (EUnknown "jsItemSet", [ o; i; v ]) -> lowJsi ctx "$jsi_itemSet" "u" [ RKRaw, W, coreToLowE ctx o; RKRaw, W, coreToLowE ctx i; RKRaw, W, coreToLowE ctx v ]
    | EApp (EUnknown "jsCallback", [ clo ]) -> lowJsi ctx "$jsi_mkFn" "h" [ RKRaw, W, LCall ("$cbreg", [ coreToLowE ctx clo ]) ]
    | EApp (EUnknown n, (o :: k :: rest)) when n.StartsWith "jsCall" ->
        lowJsi ctx ("$jsi_call" + n.Substring 6) "h"
            ((RKRaw, W, coreToLowE ctx o) :: (RKRef, W, coreToLowE ctx k)
             :: (rest |> List.map (fun a -> RKRaw, W, coreToLowE ctx a)))
    | EApp (EUnknown n, (c :: rest)) when (n = "jsNew0" || n = "jsNew1" || n = "jsNew2") ->
        lowJsi ctx ("$jsi_new" + n.Substring 5) "h"
            ((RKRaw, W, coreToLowE ctx c) :: (rest |> List.map (fun a -> RKRaw, W, coreToLowE ctx a)))
    | EApp (EUnknown "jsOfNum", [ a ]) -> lowJsi ctx "$jsi_num" "h" [ RKRaw, F64, flatUnbox F64 (coreToLowE ctx a) ]
    | EApp (EUnknown "jsToNum", [ a ]) -> lowJsi ctx "$jsi_toNum" "d" [ RKRaw, W, coreToLowE ctx a ]
    | EApp (EUnknown "jsOfBool", [ a ]) -> lowJsi ctx "$jsi_bool" "h" [ RKRaw, W, coreToLowE ctx a ]
    | EApp (EUnknown "jsToBool", [ a ]) -> lowJsi ctx "$jsi_toBool" "h" [ RKRaw, W, coreToLowE ctx a ]
    | EApp (EUnknown "jsOfString", [ a ]) -> lowJsi ctx "$jsi_str" "h" [ RKRef, W, coreToLowE ctx a ]
    | EApp (EUnknown "jsToString", [ a ]) -> lowJsi ctx "$jsi_tostr" "h" [ RKRaw, W, coreToLowE ctx a ]
    | EApp (EUnknown "jsUndefined", [ _ ]) -> LCall ("$jsi_undef", [])
    | EApp (EUnknown "jsNewObj", [ _ ]) -> LCall ("$jsi_obj", [])
    | EApp (EUnknown "jsNewArr", [ _ ]) -> LCall ("$jsi_arr", [])
    | EApp (EUnknown "jsPush", [ a; v ]) -> lowJsi ctx "$jsi_push" "u" [ RKRaw, W, coreToLowE ctx a; RKRaw, W, coreToLowE ctx v ]
    // a handle IS its id on linear: to/from int is the identity
    | EApp (EUnknown "jsHandle", [ i ]) -> coreToLowE ctx i
    | EApp (EUnknown "jsRegister", [ o ]) -> coreToLowE ctx o
    | EApp (EUnknown "jsWatch", [ w; i ]) ->
        // gc: watch the wrapper; its handle id queues (kind 0) when a
        // collection proves it dead, and the glue's drain frees the JS
        // table entry. Standalone has no collector — handles leak there.
        if gc then
            lowJsi ctx "$fpwatch" "u"
                [ RKRef, W, coreToLowE ctx w; RKRaw, W, coreToLowE ctx i; RKRaw, W, LConstW 0 ]
        else LDo ([ LEval (coreToLowE ctx w); LEval (coreToLowE ctx i) ], lowInt 0)
    // ---- deterministic cleanup (GC.OnCleanup / GC.Collect) -----------------
    | EApp (EUnknown "gcOnCleanup", [ o; f ]) ->
        // park the cleanup closure in a rooted slot, watch the object with
        // the SLOT as its tag (kind 1); $gcdrain invokes and recycles it
        if gc then
            lowJsi ctx "$fpwatch" "u"
                [ RKRef, W, coreToLowE ctx o
                  RKRaw, W, LCall ("$cbreg", [ coreToLowE ctx f ])
                  RKRaw, W, LConstW 1 ]
        else LDo ([ LEval (coreToLowE ctx o); LEval (coreToLowE ctx f) ], lowInt 0)
    // ---- weak references and ephemerons -----------------------------------
    // Only a real POINTER can be watched: a raw scalar (odd tag bit) and null
    // pass through unchanged, so `WeakReference 5` reads back 5 rather than
    // handing fpprt a non-object to trace.
    | EApp (EUnknown "gcWeakSupported", [ _ ]) -> lowInt (if gc then 1 else 0)
    | EApp (EUnknown "gcWeakNew", [ x ]) when gc -> lowWeakCall ctx "$fpweaknew" x
    | EApp (EUnknown "gcWeakGet", [ x ]) when gc -> lowWeakCall ctx "$fpweakget" x
    | EApp (EUnknown "gcEphKey", [ x ]) when gc -> lowWeakCall ctx "$fpephkey" x
    | EApp (EUnknown "gcEphValue", [ x ]) when gc -> lowWeakCall ctx "$fpephval" x
    | EApp (EUnknown "gcEphNew", [ k; v ]) when gc ->
        lowJsi ctx "$fpephnew" "i" [ RKRef, W, coreToLowE ctx k; RKRef, W, coreToLowE ctx v ]
    // no collector (the standalone bump-allocator module): nothing is ever
    // reclaimed, so a weak reference IS its target and the prelude falls back
    // to its strong table (gcWeakSupported answers false).
    | EApp (EUnknown gn, [ x ]) when
            gn = "gcWeakNew" || gn = "gcWeakGet" || gn = "gcEphKey" || gn = "gcEphValue" ->
        coreToLowE ctx x
    | EApp (EUnknown "gcEphNew", [ k; v ]) -> LDo ([ LEval (coreToLowE ctx k) ], coreToLowE ctx v)
    // the runtime's lifetime allocation counter. A struct that stays out of
    // the heap is a claim you can only CHECK with a number — "no collection
    // happened" does not mean "nothing allocated", because the heap grows
    // rather than collecting when it can.
    // the environment, through the runtime's getenv. The name is a string
    // object: its length is at HDR and its UTF-16 data at ARRHDR.
    | EApp (EUnknown "envGetLen", [ nameE ]) ->
        if gc then
            let nr = freshTmp ctx
            LDo ([ LSet (wReg nr, coreToLowE ctx nameE) ],
                 LCall ("$fpenvget",
                        [ LPrim (AddW, [ LGet (wReg nr); LConstW ARRHDR ])
                          LLoad (W, LGet (wReg nr), HDR) ]))
        else lowInt (-1)
    | EApp (EUnknown "envGetByte", [ i ]) ->
        if gc then LCall ("$fpenvbyte", [ coreToLowE ctx i ]) else lowInt 0
    | EApp (EUnknown "gcAllocatedBytes", [ _ ]) ->
        if gc then LCall ("$fpallocated", []) else lowInt 0
    | EApp (EUnknown "gcCollect", [ _ ]) ->
        // zero the shadow-stack REGION above $sp first: every popped slot
        // keeps its last value and the whole registered range is scanned,
        // so residue would keep just-dead objects alive one collection
        // longer — the fill is what makes GC.Collect the DETERMINISTIC
        // point. (Natural collections skip it: eventual cleanup is fine.)
        if gc then LDo ([ LCallVoidS ("$rootswipe", []); LCallVoidS ("$fpcollect", []); LCallVoidS ("$gcdrain", []) ], lowInt 0)
        else lowInt 0
    | EApp (EUnknown "jsNull", [ _ ]) -> lowInt 0
    | EApp (EUnknown "jsIsNull", [ a ]) -> LPrim (EqW, [ coreToLowE ctx a; LConstW 0 ])
    | EApp (EUnknown vn, [ p; n ]) when vn.StartsWith "jsView" ->
        lowJsi ctx ("$jsi_view" + vn.Substring 6) "h" [ RKRaw, W, coreToLowE ctx p; RKRaw, W, coreToLowE ctx n ]
    // ---- raw linear-memory access (the Mem module) -------------------------
    | EApp (EUnknown "memAlloc", [ n ]) -> LAlloc (coreToLowE ctx n)
    | EApp (EUnknown "memSize", [ _ ]) -> LCall ("$memsize", [])
    | EApp (EUnknown "memCopy", [ d; s; n ]) ->
        LDo ([ LCallVoidS ("$memcopy", [ coreToLowE ctx d; coreToLowE ctx s; coreToLowE ctx n ]) ], lowInt 0)
    | EApp (EUnknown "memLoadByte", [ p ]) -> LLoad (I8, coreToLowE ctx p, 0)
    | EApp (EUnknown "memStoreByte", [ p; v ]) -> LDo ([ LStore (I8, coreToLowE ctx p, 0, coreToLowE ctx v) ], lowInt 0)
    | EApp (EUnknown "memLoadInt", [ p ]) -> LLoad (W, coreToLowE ctx p, 0)
    | EApp (EUnknown "memStoreInt", [ p; v ]) -> LDo ([ LStore (W, coreToLowE ctx p, 0, coreToLowE ctx v) ], lowInt 0)
    | EApp (EUnknown "memLoadInt64", [ p ]) -> lowBoxI ctx (LLoad (I64, coreToLowE ctx p, 0))
    | EApp (EUnknown "memStoreInt64", [ p; v ]) -> LDo ([ LStore (I64, coreToLowE ctx p, 0, lowUnboxI (coreToLowE ctx v)) ], lowInt 0)
    | EApp (EUnknown "memLoadFloat", [ p ]) -> lowBoxF ctx (LLoad (F64, coreToLowE ctx p, 0))
    | EApp (EUnknown "memStoreFloat", [ p; v ]) -> LDo ([ LStore (F64, coreToLowE ctx p, 0, flatUnbox F64 (coreToLowE ctx v)) ], lowInt 0)
    // nativeint <-> int are the same raw word
    | EApp (EUnknown n, [ a ]) when n.StartsWith "nativeint#" || n = "nativeint" || n.StartsWith "int#p" ->
        coreToLowE ctx a
    // ---- [<JsImport>] typed externs (module "jsxl") ------------------------
    | EApp ((EVar (v, _) | EVarI (v, _, _)), args) when (dictTryFind jsxSigs (key v)).IsSome ->
        let fnm, _, pks, rk = optGet (dictTryFind jsxSigs (key v))
        // a unit param is evaluated for effect and dropped from the import's
        // argument list (matching the import signature's u-filter)
        let unitEvals =
            List.zip pks args |> List.filter (fun (k, _) -> k = "u")
            |> List.map (fun (_, a) -> LEval (coreToLowE ctx a))
        let ops =
            List.zip pks args |> List.filter (fun (k, _) -> k <> "u")
            |> List.map (fun (k, a) ->
                match k with
                | "s" -> RKRef, W, coreToLowE ctx a
                | "d" -> RKRaw, F64, flatUnbox F64 (coreToLowE ctx a)
                | _ -> RKRaw, W, coreToLowE ctx a)
        let call = lowJsi ctx fnm rk ops
        if List.isEmpty unitEvals then call else LDo (unitEvals, call)
    // the cleanup externs referenced from the prelude MEMBERS arrive as
    // EVars (same shape as readTextRaw) — route to the EUnknown lowering
    | EApp ((EVar (v, _) | EVarI (v, _, _)), [ o; f ]) when v.Name = "gcOnCleanup" ->
        coreToLowE ctx (EApp (EUnknown "gcOnCleanup", [ o; f ]))
    | EApp ((EVar (v, _) | EVarI (v, _, _)), [ u1 ]) when v.Name = "gcCollect" ->
        coreToLowE ctx (EApp (EUnknown "gcCollect", [ u1 ]))
    | EApp ((EVar (v, _) | EVarI (v, _, _)), [ u1 ]) when v.Name = "gcAllocatedBytes" ->
        coreToLowE ctx (EApp (EUnknown "gcAllocatedBytes", [ u1 ]))
    | EApp ((EVar (v, _) | EVarI (v, _, _)), [ a1 ]) when v.Name = "envGetLen" ->
        coreToLowE ctx (EApp (EUnknown "envGetLen", [ a1 ]))
    | EApp ((EVar (v, _) | EVarI (v, _, _)), [ a1 ]) when v.Name = "envGetByte" ->
        coreToLowE ctx (EApp (EUnknown "envGetByte", [ a1 ]))
    | EApp ((EVar (v, _) | EVarI (v, _, _)), [ a ]) when
            v.Name = "gcWeakNew" || v.Name = "gcWeakGet" || v.Name = "gcEphKey"
            || v.Name = "gcEphValue" || v.Name = "gcWeakSupported" ->
        coreToLowE ctx (EApp (EUnknown v.Name, [ a ]))
    | EApp ((EVar (v, _) | EVarI (v, _, _)), [ a; b ]) when v.Name = "gcEphNew" ->
        coreToLowE ctx (EApp (EUnknown "gcEphNew", [ a; b ]))
    | EApp ((EVar (v, _) | EVarI (v, _, _)), args) when (dictTryFind envSigs (key v)).IsSome ->
        let fnm, _, pks, rk = optGet (dictTryFind envSigs (key v))
        let unitEvals =
            List.zip pks args |> List.filter (fun (k, _) -> k = "u")
            |> List.map (fun (_, a) -> LEval (coreToLowE ctx a))
        let ops =
            List.zip pks args |> List.filter (fun (k, _) -> k <> "u")
            |> List.map (fun (k, a) ->
                match k with
                | "s" -> RKRef, W, coreToLowE ctx a
                | "d" -> RKRaw, F64, flatUnbox F64 (coreToLowE ctx a)
                | _ -> RKRaw, W, coreToLowE ctx a)
        let call = lowJsi ctx fnm rk ops
        if List.isEmpty unitEvals then call else LDo (unitEvals, call)
    // `$broff:<payload>` (the byref-as-stack-offset marker from
    // brOffPrepass): reserve an `$ssp` slot, spill the local's value into
    // it, and answer the slot's address TAGGED as a scalar — odd, so the
    // collector neither traces nor moves it. The reload and the release ride
    // ctx.BrPost to run after the enclosing call returns.
    //
    // Spill and reload go through the local's own representation: a typed
    // scalar register raw, a register-split struct leaf by leaf. The
    // fallbacks (a boxed scalar, an object-backed struct) stay correct but
    // re-box on the way back — rare shapes, and the price is what it was
    // before the pass existed.
    | EApp (EUnknown s, [ (EVar (tv, _) | EVarI (tv, _, _)) ]) when s.StartsWith "$broff:" ->
        let pay = substr s 7 (strLen s - 7)
        let reserve (size : int) (slot : int) : LStmt list =
            [ LSetGlobal ("$ssp", LPrim (SubW, [ LGetGlobal "$ssp"; LConstW size ]))
              LIf (LPrim (LtUW, [ LGetGlobal "$ssp"; LGetGlobal "$ssplim" ]), [ LTrap ], [])
              LSet (wReg slot, LGetGlobal "$ssp") ]
        let release (size : int) : LStmt =
            LSetGlobal ("$ssp", LPrim (AddW, [ LGetGlobal "$ssp"; LConstW size ]))
        let taggedOf (slot : int) : LExpr = LPrim (AddW, [ LGet (wReg slot); LConstW 1 ])
        (match pay with
         | "#w" ->
             (match dictTryFind ctx.Regs (key tv) with
              | Some tvReg ->
                  let slot = freshTmp ctx
                  ctx.BrPost <-
                      ctx.BrPost
                      @ [ LSet (wReg tvReg, LLoad (W, LGet (wReg slot), 0)); release 8 ]
                  LDo (reserve 8 slot @ [ LStore (W, LGet (wReg slot), 0, LGet (wReg tvReg)) ],
                       taggedOf slot)
              | None ->
                  err st "wasm-linear LowIR: $broff local has no register"
                  lowInt 0)
         | "#r" ->
             // a REFERENCE (or generic) payload: one uniform word in a slot
             // on the SCANNED shadow stack — `$roots + $sp` — so the
             // collector traces it and REWRITES it when the pointee moves.
             // This is what makes a byref of a ref-holding struct (a heap
             // object here) sound on the stack: the slot is a root, exactly
             // the fpprt_frame_pod idea one level up.
             //
             // A mutable REF local is SLOTTED already — its value lives in
             // a persistent root slot kept current by every write-through —
             // so there is nothing to spill and nothing to reload: the
             // callee aliases the local's own slot. Exact aliasing, for
             // free.
             //
             // The STANDALONE module has no collector and therefore no root
             // table: there is nothing to trace and no global to trace it
             // with, so the reference rides the raw `$ssp` scratch stack the
             // word payload uses. Reaching for `$roots` there emitted a
             // global the module never declares, and every program with a
             // byref of a reference died in the binary emitter
             // (~/claude/fpp-base-snags.md #43).
             (match dictTryFind ctx.Slotted (key tv) with
              | Some slotAddr -> LPrim (AddW, [ slotAddr; LConstW 1 ])
              | None ->
             match dictTryFind ctx.Regs (key tv) with
              | Some tvReg when not gc ->
                  let slot = freshTmp ctx
                  ctx.BrPost <-
                      ctx.BrPost
                      @ [ LSet (wReg tvReg, LLoad (W, LGet (wReg slot), 0)); release 8 ]
                  LDo (reserve 8 slot @ [ LStore (W, LGet (wReg slot), 0, LGet (wReg tvReg)) ],
                       taggedOf slot)
              | Some tvReg ->
                  let slot = freshTmp ctx
                  ctx.BrPost <-
                      ctx.BrPost
                      @ [ LSet (wReg tvReg, LLoad (W, LGet (wReg slot), 0))
                          LSetGlobal ("$sp", LPrim (SubW, [ LGetGlobal "$sp"; LConstW 4 ])) ]
                  LDo ([ LSet (wReg slot, LPrim (AddW, [ LGetGlobal "$roots"; LGetGlobal "$sp" ]))
                         LStore (W, LGet (wReg slot), 0, LGet (wReg tvReg))
                         LSetGlobal ("$sp", LPrim (AddW, [ LGetGlobal "$sp"; LConstW 4 ])) ],
                       taggedOf slot)
              | None ->
                  err st "wasm-linear LowIR: $broff local has no register"
                  lowInt 0)
         | "#f64" | "#i64" | "#f32" ->
             let sty = match pay with "#i64" -> I64 | "#f32" -> F32 | _ -> F64
             (match dictTryFind ctx.Regs (key tv) with
              | Some tvReg ->
                  let slot = freshTmp ctx
                  (match dictTryFind ctx.VarScalar (key tv) with
                   | Some vt when vt = sty ->
                       // the local rides a typed register: raw both ways
                       let treg = { Id = tvReg; RTy = sty }
                       ctx.BrPost <-
                           ctx.BrPost
                           @ [ LSet (treg, LLoad (sty, LGet (wReg slot), 0)); release 8 ]
                       LDo (reserve 8 slot @ [ LStore (sty, LGet (wReg slot), 0, LGet treg) ],
                            taggedOf slot)
                   | _ ->
                       // boxed representation: unbox to store (a load, no
                       // alloc), RE-BOX on reload (the rare shape that pays)
                       let jt = match sty with F32 -> F32 | x -> x
                       ctx.BrPost <-
                           ctx.BrPost
                           @ [ LSet (wReg tvReg,
                                     (match jt with
                                      | F32 -> lowBoxF ctx (LPrim (PromF, [ LLoad (F32, LGet (wReg slot), 0) ]))
                                      | I64 -> lowBoxI ctx (LLoad (I64, LGet (wReg slot), 0))
                                      | _ -> lowBoxF ctx (LLoad (F64, LGet (wReg slot), 0))))
                               release 8 ]
                       LDo (reserve 8 slot
                            @ [ LStore (sty, LGet (wReg slot), 0, flatUnbox sty (LGet (wReg tvReg))) ],
                            taggedOf slot))
              | None ->
                  err st "wasm-linear LowIR: $broff local has no register"
                  lowInt 0)
         | tn ->
             (match structAbiOf st tn, podOf st tn with
              | Some fields, Some (layout, size, firstRefWord) ->
                  let rsize = if size % 8 = 0 then size else size + (8 - size % 8)
                  let slot = freshTmp ctx
                  (match dictTryFind ctx.StructVars (key tv) with
                   | Some (_, fmap) ->
                       // register-split local: leaves straight in and out
                       let spill =
                           fields |> List.map (fun (fn2, off, vty, kind) ->
                               let r = match dictTryFind fmap fn2 with Some r -> r | None -> 0
                               let (sty, _) = optGet (storLTy kind)
                               LStore (sty, LGet (wReg slot), off, LGet { Id = r; RTy = vty }))
                       let reload =
                           fields |> List.map (fun (fn2, off, vty, kind) ->
                               let r = match dictTryFind fmap fn2 with Some r -> r | None -> 0
                               let (sty, _) = optGet (storLTy kind)
                               LSet ({ Id = r; RTy = vty }, LLoad (sty, LGet (wReg slot), off)))
                       ctx.BrPost <- ctx.BrPost @ reload @ [ release rsize ]
                       LDo (reserve rsize slot @ spill, taggedOf slot)
                   | None ->
                       (match dictTryFind ctx.Regs (key tv) with
                        | Some tvReg ->
                            // object-backed local: read leaves without
                            // materialising, REBUILD the object on reload
                            let k = "$broffs$" + string (freshTmp ctx)
                            let binds = lowStructBind ctx k tn (EVar (tv, mono (TCon (tn, []))))
                            let (_, fmap) = optGet (dictTryFind ctx.StructVars k)
                            dictRemove ctx.StructVars k
                            let spill =
                                fields |> List.map (fun (fn2, off, vty, kind) ->
                                    let r = match dictTryFind fmap fn2 with Some r -> r | None -> 0
                                    let (sty, _) = optGet (storLTy kind)
                                    LStore (sty, LGet (wReg slot), off, LGet { Id = r; RTy = vty }))
                            let items =
                                fields |> List.map (fun (_, off, vty, kind) ->
                                    let (sty, _) = optGet (storLTy kind)
                                    (off, sty, vty, false, LLoad (sty, LGet (wReg slot), off)))
                            let c = cidRec st tn
                            let rebuilt = lowPodBuildAt ctx (if c >= 0 then "inl:" + string c else "inl@" + tn) c layout size firstRefWord items
                            ctx.BrPost <-
                                ctx.BrPost @ [ LSet (wReg tvReg, rebuilt); release rsize ]
                            LDo (reserve rsize slot @ binds @ spill, taggedOf slot)
                        | None ->
                            err st "wasm-linear LowIR: $broff local has no register"
                            lowInt 0))
              | _ ->
                  err st ("wasm-linear LowIR: $broff payload has no layout: " + tn)
                  lowInt 0))
    | EApp ((EVar (v, _) | EVarI (v, _, _)), args) when (dictTryFind st.Externs v.Name).IsSome ->
        LDo (args |> List.map (fun a -> LEval (coreToLowE ctx a)), lowInt 0)
    | EApp (((EVar (v, vsch) | EVarI (v, vsch, _)) as hd), args0)
        when (dictTryFind st.Funcs (key v)) = Some (List.length args0) ->
        // byref-as-stack-offset: any `$broff` marker among the arguments
        // pushes its reload+release here; they run after THIS call returns.
        // Saved and scoped so a nested call drains only its own.
        let brSaved = ctx.BrPost
        ctx.BrPost <- []
        let brWrap (r : LExpr) : LExpr =
            let mine = ctx.BrPost
            ctx.BrPost <- brSaved
            if List.isEmpty mine then r
            else
                let rr = freshTmp ctx
                LDo ([ LSet (wReg rr, r) ] @ mine, LGet (wReg rr))
        // A RAW scalar passed where the parameter's type is a REFERENCE has to
        // be boxed — inference widened it without unifying, so the argument
        // kept its own scalar type and the callee would receive a bare word
        // where it expects an object it can ask questions of. Only CONCRETE
        // reference parameters: a quantified one is RKGen and rides a witness,
        // which already says whether the value is raw.
        let args = coerceToParams vsch args0
        // a generic callee takes hidden LEADING witness pointers, one per
        // quantified var, positionally matched to the call's type-arg names
        // (EVarI.inst, recorded by Infer): concrete name -> its static witness,
        // "#N" -> forward the enclosing witness param.
        let inst = match hd with EVarI (_, _, i) -> i | _ -> []
        // LAST RESORT, and it closes the largest gap left: derive the witness
        // from the CALL'S ARGUMENTS. A parameter whose declared type IS the
        // variable pins it, so the argument's own witness answers for it —
        // which is exactly a constructor, `ChangeableValue<'a>(x : 'a)`, and
        // constructors are where the instantiation is missing most often
        // (inference records one at a member site, not at every `new`).
        let witFromArgs (vid : int) (pid : int) : LExpr option =
            let rec peel (t : Type) (acc : Type list) =
                match prune t with
                | TFun (a2, r) -> peel r (acc @ [ a2 ])
                | _ -> acc
            // the use's scheme first; the DEFINITION's when the use carries
            // none (peeling `?` answers no parameters, and then nothing lines up)
            let ptys0 =
                match peel vsch.Body [] with
                | [] -> (match dictTryFind defSchemeOf (key v) with
                         | Some ds -> peel ds.Body []
                         | None -> [])
                | ps -> ps
            // a TUPLED callee takes one arrow over a tuple; the caller spreads it
            let ptys, argEs =
                match ptys0, args with
                | [ p0 ], [ ETuple xs ] ->
                    (match prune p0 with
                     | TTuple ts when List.length ts = List.length xs -> ts, xs
                     | _ -> ptys0, args)
                | _ -> ptys0, args
            let n = min (List.length ptys) (List.length argEs)
            let isTheVar (pv : Var) = pv.Id = vid || pv.Id = pid || prunedId pv = vid || prunedId pv = pid
            // the argument's STATIC type, where Core still carries one
            let rec argTy (e : Expr) : Type option =
                match e with
                | EVar (_, s) | EVarI (_, s, _) -> Some (prune s.Body)
                | ECast (tn, _, _) -> Some (TCon (layStripGen tn, []))
                | ELit (LInt _) -> Some (TCon ("int", []))
                | ELit (LFloat _) -> Some (TCon ("float", []))
                | ELit (LString _) -> Some (TCon ("string", []))
                | ELit (LBool _) -> Some (TCon ("bool", []))
                | ELit (LChar _) -> Some (TCon ("char", []))
                | EApp ((EVar (_, s) | EVarI (_, s, _)), ar) ->
                    let rec pl t k = if k <= 0 then Some (prune t) else (match prune t with TFun (_, r) -> pl r (k - 1) | _ -> None)
                    pl s.Body (List.length ar)
                | ELet (_, _, _, _, b2) -> argTy b2
                | ESeq xs -> (match List.tryLast xs with Some x -> argTy x | None -> None)
                | EIf (_, a2, b2) -> (match argTy a2 with Some t -> Some t | None -> argTy b2)
                | EMatch (_, cs) -> cs |> List.tryPick (fun (_, _, b2) -> argTy b2)
                | ERecord (n, _) | ERecordExt (n, _, _) -> Some (TCon (layStripGen n, []))
                | ECtor (_, s, _) ->
                    let rec res t = match prune t with TFun (_, r) -> res r | r -> r
                    Some (res s.Body)
                | _ -> None
            // where does the variable sit inside the parameter's type, and what
            // does the argument have there? Positional through matching heads —
            // no unification, so a shape that does not line up simply answers
            // nothing rather than guessing.
            let rec locate (pt : Type) (at : Type) : Type option =
                match prune pt, prune at with
                | TVar pv, a when isTheVar pv -> Some a
                | TCon (n1, ps), TCon (n2, xs) when n1 = n2 && List.length ps = List.length xs ->
                    List.zip ps xs |> List.tryPick (fun (p2, x2) -> locate p2 x2)
                | TFun (p1, p2), TFun (x1, x2) ->
                    (match locate p1 x1 with Some r -> Some r | None -> locate p2 x2)
                | TTuple ps, TTuple xs when List.length ps = List.length xs ->
                    List.zip ps xs |> List.tryPick (fun (p2, x2) -> locate p2 x2)
                | _ -> None
            let ofFound (t : Type) : LExpr option =
                match prune t with
                | TVar tv -> (match dictTryFind ctx.Witness tv.Id with Some r -> Some (LGet (wReg r)) | None -> None)
                | TCon (n, _) ->
                    let bare = layStripGen n
                    Some (witnessPtrRMKT st 4 4 (if rawReprName bare then 0 else 1) (cmpKindOfName bare) bare)
                | _ -> None
            List.zip (List.truncate n ptys) (List.truncate n argEs)
            |> List.tryPick (fun (pt, ae) ->
                match prune pt with
                | TVar pv when isTheVar pv ->
                    (match slotWitness ctx ae with
                     | Some w -> Some w
                     | None -> (match argTy ae with Some at -> ofFound at | None -> None))
                | _ ->
                    match argTy ae with
                    | Some at -> (match locate pt at with Some found -> ofFound found | None -> None)
                    | None -> None)
        // THE VALUE KNOWS ITS OWN TYPE ARGUMENTS, so a body with no witness
        // channel can still answer. A vtable row's signature is fixed — it
        // carries no hidden witness parameters — so an impl that calls a
        // generic function had nothing to forward and fell back to `obj`.
        // Every one of the nine such sites in the self-hosting compiler is the
        // same shape: the callee wants a witness for `'a` of `Map<'a,'b>` and
        // the RECEIVER, right there as the first argument, is a `Map<'a,'b>`.
        //
        // Its descriptor records its generic arguments, and a descriptor IS a
        // value witness — so the answer is a load. Only for a VARIABLE
        // argument, which is what these are: lowering an arbitrary expression
        // twice would run its effects twice.
        let witFromArgDescriptor (vsch : Scheme) (args : Expr list) (vid : int) (pid : int) : LExpr option =
            if not gc then None
            else
                let rec peelP (t : Type) (acc : Type list) =
                    match prune t with TFun (a2, r) -> peelP r (acc @ [ a2 ]) | _ -> acc
                let ps = peelP vsch.Body []
                let n = min (List.length ps) (List.length args)
                let mutable found = None
                for i in 0 .. n - 1 do
                    if found.IsNone then
                        match List.item i args, prune (List.item i ps) with
                        | ((EVar (_, _) | EVarI (_, _, _)) as a), TCon (_, targs) when not (List.isEmpty targs) ->
                            let mutable k = 0
                            for t2 in targs do
                                (match prune t2 with
                                 | TVar tv when found.IsNone && (tv.Id = vid || prunedId tv = pid) ->
                                     found <- Some (a, k)
                                 | _ -> ())
                                k <- k + 1
                        | _ -> ()
                match found with
                | None -> None
                | Some (a, k) ->
                    let r = freshTmp ctx
                    let tid = LPrim (ShrUW, [ LLoad (W, coreToLowE ctx a, 0); LConstW 1 ])
                    let desc = LLoad (W, LPrim (AddW, [ LGetGlobal "$tiidx"; LPrim (ShlW, [ tid; LConstW 2 ]) ]), 0)
                    Some (LDo ([ LSet (wReg r, LLoad (W, desc, 4 * TypeInfo.TIW_ARGS))
                                 // 0 = this type records no arguments (an
                                 // unstamped canonical instance); keep the
                                 // uniform answer rather than read from null
                                 LIf (LPrim (EqW, [ LGet (wReg r); LConstW 0 ]),
                                      [ LSet (wReg r, uniformWitnessWhy st "argdesc-noargs") ],
                                      [ LSet (wReg r, LLoad (W, LGet (wReg r), 4 * k)) ]) ],
                               LGet (wReg r)))
        let witnessArgs =
            match dictTryFind st.FuncWitness (key v) with
            | Some vids ->
                vids |> List.mapi (fun i (vid, pid) ->
                    match (match List.tryItem i inst with
                           | Some nm when nm <> "" -> witnessArgOfNameOpt ctx nm
                           | _ -> None) with
                    | Some w -> w
                    | None ->
                        // no instantiation on this use — a RECURSIVE self/group
                        // call (Infer records no EVarI on a monomorphic self-use).
                        // The callee's quantified var IS the caller's, so forward
                        // the caller's own witness for it; the old blanket ref
                        // default made every recursive generic call scan raw
                        // scalars as pointers (sortWith<int>'s sublists).
                        // This is also the fallback when the call DOES name the
                        // argument but names a variable this body holds none
                        // for — the id still matches on a self/group call.
                        match dictTryFind ctx.Witness vid with
                        | Some reg -> LGet (wReg reg)
                        | None ->
                            (match dictTryFind ctx.Witness pid with
                             | Some reg -> LGet (wReg reg)
                             | None ->
                                 match (match witFromArgs vid pid with
                                        | Some w -> Some w
                                        | None -> witFromArgDescriptor vsch args vid pid) with
                                 | Some w -> w
                                 | None ->
                                     let tag =
                                         match List.tryItem i inst with
                                         | Some nm when nm.Length > 1 && nm.[0] = '#' ->
                                             if List.contains (int (nm.Substring 1)) curFnQuantIds then "call-nochannel" else "call-notgeneric"
                                         | Some _ -> "call-named"
                                         | None -> "call-unnamed"
                                     (if System.Environment.GetEnvironmentVariable "FPP_WITWHY" = v.Name then
                                         let rec peel2 (t : Type) (acc : Type list) =
                                             match prune t with
                                             | TFun (a2, r) -> peel2 r (acc @ [ a2 ])
                                             | _ -> acc
                                         eprintfn "WITWHY %s i=%d vid=%d pid=%d body=%s quant=[%s] params=[%s] args=[%s] ctxwit=[%s]"
                                             v.Name i vid pid (typeString (prune vsch.Body))
                                             (vsch.Quantified |> List.map (fun q -> string q.Id) |> String.concat ",")
                                             (peel2 vsch.Body [] |> List.map typeString |> String.concat "; ")
                                             (args |> List.map (fun a ->
                                                 match a with
                                                 | EVar (_, s2) | EVarI (_, s2, _) -> "var:" + typeString (prune s2.Body)
                                                 | EField (_, fn2, _) -> "field:" + fn2
                                                 | _ -> "?") |> String.concat "; ")
                                             (dictPairs ctx.Witness |> List.map (fun (k2, _) -> string k2) |> String.concat ",")
                                         eprintfn "   host kind=%s stampargs=[%s] quantids=[%s]"
                                             curChannelKind (String.concat "," curStampArgs)
                                             (curFnQuantIds |> List.map string |> String.concat ","))
                                     uniformWitnessWhy st (tag + ":" + v.Name)))
            | None ->
                // a SLOT-witness member called DIRECTLY (its concrete type was
                // known here, so no dispatch): the hidden params are the
                // method's OWN variables, which are the TAIL of the scheme —
                // and `inst` names the whole scheme. Short of that, uniform:
                // guessing a position is how a witness ends up describing
                // another type.
                match dictTryFind st.SlotWitness (key v) with
                | Some vids ->
                    let idxs = match dictTryFind st.SlotWitIdx (key v) with Some xs -> xs | None -> []
                    vids |> List.mapi (fun i (vid, pid) ->
                        match (match List.tryItem i idxs with
                               | Some j when j >= 0 ->
                                   (match List.tryItem j inst with
                                    | Some nm when nm <> "" -> witnessArgOfNameOpt ctx nm
                                    | _ -> None)
                               | _ -> None) with
                        | Some w -> w
                        | None ->
                            match dictTryFind ctx.Witness vid with
                            | Some reg -> LGet (wReg reg)
                            | None ->
                                match dictTryFind ctx.Witness pid with
                                | Some reg -> LGet (wReg reg)
                                | None ->
                                    match witFromArgs vid pid with
                                    | Some w -> w
                                    | None -> uniformWitnessWhy st (if List.isEmpty inst then "slot-unnamed" else "slot-freevar"))
                | None -> []
        // a SELF call in tail position transfers via return_call: same
        // function, so the signature matches by construction. The result
        // needs no re-boxing — it IS this function's result.
        let isSelfTail =
            key v = tailFnKey && tailFnKey <> ""
            && (match refMapTryFind st.TailApp e with Some true -> true | _ -> false)
        // a TUPLED member takes its ELEMENTS: a literal tuple argument is
        // spelled out (so the tuple is never built), a tuple VALUE is read
        // field by field. Either way no tuple object crosses the call.
        let args =
            match dictTryFind st.TupleParam (key v), args with
            | Some binds, [ ETuple xs ] when List.length xs = List.length binds -> xs
            | _ -> args
        let tupleRead =
            match dictTryFind st.TupleParam (key v), args with
            | Some binds, [ one ] when List.length binds >= 2 -> Some (List.length binds, one)
            | _ -> None
        (match dictTryFind st.FuncSig (key v) with
         | Some (paramTys, retTy) ->
             let brBytesOut, tupPre, argVals =
                 match tupleRead with
                 | Some (n, one) ->
                     let tr = freshTmp ctx
                     // one slot per ELEMENT, and an element that expands
                     // contributes its fields off that slot — the signature
                     // is longer than the tuple when a struct element is
                     // passed by value, so walking paramTys positionally
                     // would read past the tuple
                     let plan =
                         match dictTryFind st.FuncParamPlan (key v) with
                         | Some pl when List.length pl = n -> pl
                         | _ -> List.replicate n None
                     let vals = vecNew<RefKind * LExpr option * LTy * LExpr> ()
                     let mutable rest = paramTys
                     plan |> List.iteri (fun i sTy ->
                         let slot = LLoad (W, LGet (wReg tr), HDR + 4 * i)
                         match sTy with
                         | Some tn ->
                             // the element contributes its FIELDS and not
                             // itself: the slot is the object, each field a
                             // load off it
                             let fields = optGet (structAbiOf st tn)
                             for _, off, vty, kind in fields do
                                 let (sty, _) = optGet (storLTy kind)
                                 vecAdd vals (RKRaw, None, vty, LLoad (sty, slot, off))
                             rest <- (if List.length rest >= List.length fields then List.skip (List.length fields) rest else [])
                         | None ->
                             (match rest with
                              | ty :: more ->
                                  let lowered = match ty with W -> slot | _ -> flatUnbox ty slot
                                  vecAdd vals ((if ty = W then RKRef else RKRaw), None, ty, lowered)
                                  rest <- more
                              | [] -> ()))
                     0, [ LSet (wReg tr, coreToLowE ctx one) ], vecToList vals
                 | None when List.length paramTys = List.length args ->
                     0, [], List.map2 (fun ty a ->
                             let lowered = match ty with W -> coreToLowE ctx a | _ -> flatUnbox ty (coreToLowE ctx a)
                             let kind = refKindOfExprC st a
                             let wit = if kind = RKGen then slotWitness ctx a else None
                             kind, wit, ty, lowered) paramTys args
                 | None ->
                     // a BY-VALUE struct argument contributes its FIELDS: a
                     // literal is spelled out (so no object is built), a
                     // by-value variable passes its registers, anything else
                     // reads the object's inline slots. WHICH arguments expand
                     // is the callee's plan, never a guess from the argument.
                     let plan =
                         match dictTryFind st.FuncParamPlan (key v) with
                         | Some pl when List.length pl = List.length args -> pl
                         | _ -> args |> List.map (fun _ -> None)
                     let brPlan =
                         match dictTryFind st.FuncParamByRef (key v) with
                         | Some bl when List.length bl = List.length args -> bl
                         | _ -> args |> List.map (fun _ -> false)
                     let pre = vecNew<LStmt> ()
                     let vals = vecNew<RefKind * LExpr option * LTy * LExpr> ()
                     let mutable rest = paramTys
                     // bytes reserved on the raw struct stack for BYREF
                     // arguments, given back as the last statement before the
                     // call: nothing is evaluated between that and the call,
                     // and the callee copies its leaves before it allocates
                     // anything of its own, so the slot cannot be clobbered
                     // while it is still live. Giving it back EARLIER would
                     // let a later argument's own call land on this slot.
                     let mutable brBytes = 0
                     for (a, sTy), isBr in List.zip (List.zip args plan) brPlan do
                         match sTy with
                         | Some tn when isBr ->
                             let fields = optGet (structAbiOf st tn)
                             let (_, size, _) = optGet (podOf st tn)
                             // the leaves first, by the same binder every other
                             // struct argument uses (it peels lets, seqs and a
                             // struct-returning call without building an object)
                             let k = "$brarg$" + string (freshTmp ctx)
                             for st2 in lowStructBind ctx k tn a do vecAdd pre st2
                             let (_, fmap) = optGet (dictTryFind ctx.StructVars k)
                             dictRemove ctx.StructVars k
                             let slot = freshTmp ctx
                             vecAdd pre (LSetGlobal ("$ssp", LPrim (SubW, [ LGetGlobal "$ssp"; LConstW size ])))
                             vecAdd pre (LIf (LPrim (LtUW, [ LGetGlobal "$ssp"; LGetGlobal "$ssplim" ]), [ LTrap ], []))
                             vecAdd pre (LSet (wReg slot, LGetGlobal "$ssp"))
                             for fn, off, vty, kind in fields do
                                 let r = match dictTryFind fmap fn with Some r -> r | None -> 0
                                 let (sty, _) = optGet (storLTy kind)
                                 vecAdd pre (LStore (sty, LGet (wReg slot), off, LGet { Id = r; RTy = vty }))
                             brBytes <- brBytes + size
                             vecAdd vals (RKRaw, None, W, LGet (wReg slot))
                             rest <- (match rest with _ :: more -> more | [] -> [])
                         | Some tn ->
                             let fields = optGet (structAbiOf st tn)
                             (match a with
                              | ERecord (_, fs) ->
                                  for fn, _, vty, kind in fields do
                                      let fe = fs |> List.tryPick (fun (n2, e2) -> if n2 = fn then Some e2 else None)
                                      let raw =
                                          match fe with
                                          | Some e2 -> storUnbox kind (coreToLowE ctx e2)
                                          | None -> zeroOfTy vty
                                      vecAdd vals (RKRaw, None, vty, raw)
                              | EVar (v, _) | EVarI (v, _, _) when (dictTryFind ctx.StructVars (key v)).IsSome ->
                                  let (_, fmap) = optGet (dictTryFind ctx.StructVars (key v))
                                  for fn, _, vty, _ in fields do
                                      let r = match dictTryFind fmap fn with Some r -> r | None -> 0
                                      vecAdd vals (RKRaw, None, vty, LGet { Id = r; RTy = vty })
                              | _ ->
                                  // everything else goes through the binder the
                                  // callee's own result uses. A literal with
                                  // COMPUTED fields is not an ERecord here — it
                                  // arrives wrapped in the lets that pre-evaluate
                                  // those fields — so the arm above never fired
                                  // for `f { X = g x; Y = h y }` and every such
                                  // argument built a heap object that the call
                                  // then read straight back out. lowStructBind
                                  // peels the lets, the seqs and a struct-
                                  // returning call, and only materialises an
                                  // object for an expression that really is one.
                                  let k = "$arg$" + string (freshTmp ctx)
                                  for s in lowStructBind ctx k tn a do vecAdd pre s
                                  let (_, fmap) = optGet (dictTryFind ctx.StructVars k)
                                  dictRemove ctx.StructVars k
                                  for fn, _, vty, _ in fields do
                                      let r = match dictTryFind fmap fn with Some r -> r | None -> 0
                                      vecAdd vals (RKRaw, None, vty, LGet { Id = r; RTy = vty }))
                             rest <- (if List.length rest >= List.length fields then List.skip (List.length fields) rest else [])
                         | None ->
                             (match rest with
                              | ty :: more ->
                                  let lowered = match ty with W -> coreToLowE ctx a | _ -> flatUnbox ty (coreToLowE ctx a)
                                  let kind = refKindOfExprC st a
                                  let wit = if kind = RKGen then slotWitness ctx a else None
                                  vecAdd vals (kind, wit, ty, lowered)
                                  rest <- more
                              | [] -> ())
                     brBytes, vecToList pre, vecToList vals
             let setup0, argGets = lowRootedArgsK ctx argVals
             let setup =
                 tupPre @ setup0
                 @ (if brBytesOut > 0 then
                        [ LSetGlobal ("$ssp", LPrim (AddW, [ LGetGlobal "$ssp"; LConstW brBytesOut ])) ]
                    else [])
             let loweredArgs = witnessArgs @ argGets
             let callE =
                 if isSelfTail then LTailCall (fn v, loweredArgs)
                 else
                 match dictTryFind st.FuncRetStruct (key v) with
                 // a BY-VALUE struct result arrives as its fields: park them
                 // in registers, then materialise an object only because this
                 // context wants one value — lowStructBind recognises the
                 // shape and takes the registers instead
                 | Some rn ->
                     // hand the callee a destination on the raw struct stack,
                     // then read the fields back out of it. Nothing the
                     // collector manages is involved.
                     let (layout, size, firstRefWord) = optGet (podOf st rn)
                     let fields = optGet (structAbiOf st rn)
                     let dst = freshTmp ctx
                     ctx.SretDst <- Some dst
                     let stmts =
                         [ LSetGlobal ("$ssp", LPrim (SubW, [ LGetGlobal "$ssp"; LConstW size ]))
                           // running off the low end would write over whatever
                           // follows, silently — the failure this region was
                           // moved to escape. One unsigned compare per call.
                           LIf (LPrim (LtUW, [ LGetGlobal "$ssp"; LGetGlobal "$ssplim" ]),
                                [ LTrap ], [])
                           LSet (wReg dst, LGetGlobal "$ssp")
                           LEval (LCall (fn v, loweredArgs @ [ LGet (wReg dst) ]))
                           LSetGlobal ("$ssp", LPrim (AddW, [ LGetGlobal "$ssp"; LConstW size ])) ]
                     // this context wants ONE value, so copy the fields into a
                     // real object — the scratch slot is reused by the next
                     // call and must never escape. A struct BINDING recognises
                     // the shape and takes the fields straight into registers.
                     let items =
                         fields |> List.map (fun (_, off, vty, kind) ->
                             let (sty, _) = optGet (storLTy kind)
                             (off, sty, vty, false, LLoad (sty, LGet (wReg dst), off)))
                     LDo (stmts, (let c = cidRec st rn in lowPodBuildAt ctx (if c >= 0 then "inl:" + string c else "inl@" + rn) c layout size firstRefWord items))
                 | None ->
                 match retTy with
                 | W -> LCall (fn v, loweredArgs)
                 // hold the scalar result in a typed local before boxing: the call
                 // is a safepoint, so a bare box-around-call would let the GC move
                 // the fresh box out from under the store. box-elim pushes through
                 // the LDo, so an arithmetic use still reduces to the raw call.
                 | _ -> let r = freshTmpT ctx retTy in LDo ([ LSet ({ Id = r; RTy = retTy }, LCall (fn v, loweredArgs)) ], flatBox ctx retTy (LGet { Id = r; RTy = retTy }))
             brWrap (if List.isEmpty setup then callE else LDo (setup, callE))
         | None ->
             let setup, argGets =
                 lowRootedArgsK ctx (args |> List.map (fun a ->
                     let kind = refKindOfExprC st a
                     let wit = if kind = RKGen then slotWitness ctx a else None
                     kind, wit, W, coreToLowE ctx a))
             let callE =
                 if isSelfTail then LTailCall (fn v, witnessArgs @ argGets)
                 else LCall (fn v, witnessArgs @ argGets)
             brWrap (if List.isEmpty setup then callE else LDo (setup, callE)))
    | ELam (_, _) ->
        (match refMapTryFind st.LamName e with
         | Some name -> lowClosure ctx name
         | None -> err st "wasm-linear LowIR: lambda not discovered"; lowInt 0)
    | EApp (g, args) -> lowApply ctx (coreToLowE ctx g) args
    | EMatch (scrut, clauses) ->
        let sc = freshTmp ctx
        // a match whose arms all answer a 64-bit scalar keeps the value RAW
        // across the join, exactly as an `if` does: the word result register
        // made every arm box and the consumer unbox again
        let joinTy =
            match printConOf ctx.LSt e with
            | "float" | "double" -> Some F64
            | "int64" | "uint64" -> Some I64
            | _ -> None
        let mr = match joinTy with Some t -> freshTmpT ctx t | None -> freshTmp ctx
        let mrReg = { Id = mr; RTy = (match joinTy with Some t -> t | None -> W) }
        // A clause GUARD can allocate (a safepoint): the collector moves the
        // scrutinee, and a FAILED guard falls to the next clause's tests, which
        // re-read the stale register (mapExpr's `| P when g e -> …` chain died
        // exactly there). Whenever any pattern dereferences the scrutinee — so
        // its value is a pointer at runtime whatever its static type says —
        // keep it in a shadow-stack slot for the whole match and reload the
        // register at each clause entry.
        let rec derefPat (p : Pat) =
            match p with
            // an enum case compares the RAW scrutinee value — never slotted
            // (a raw even int in a scanned root slot reads as a pointer)
            | PCtor (c, _, []) when (dictTryFind st.EnumConst c).IsSome -> false
            | PCtor _ | PTuple _ | PCons _ | PListLit _ | PArrLit _ | PAnd _ | PTypeTest _ -> true
            | PLit (LString _) | PLit LNull -> true
            | PAs (p, _, _) -> derefPat p
            | POr ps -> List.exists derefPat ps
            | _ -> false
        // …but only when something BETWEEN loading the scrutinee and finishing
        // the tests can actually reach a safepoint. That is a clause guard, or
        // a pattern whose own test calls (a string compare, a type test).
        // With neither — `match t with Nil -> … | Node (l, r) -> …`, the shape
        // every recursive function over a union has — the tests are loads and
        // compares, nothing moves, and the register is as good as the slot.
        let rec patCalls (p : Pat) =
            match p with
            | PLit (LString _) | PTypeTest _ -> true
            | PAs (p2, _, _) -> patCalls p2
            | POr ps -> List.exists patCalls ps
            | PAnd (a, b) -> patCalls a || patCalls b
            | PTuple ps -> List.exists patCalls ps
            | PListLit ps -> List.exists patCalls ps
            | PArrLit (_, ps) -> List.exists patCalls ps
            | PCtor (_, _, ps) -> List.exists patCalls ps
            | PCons (a, b) -> patCalls a || patCalls b
            | _ -> false
        let slotScrut = gc && List.exists (fun (p, _, _) -> derefPat p) clauses
        // Matching a variable that ALREADY has a slot — `match t with …` on a
        // rooted parameter, the shape every recursive function over a union has
        // — can read that slot rather than root the same pointer twice.
        let existingSlot =
            if not slotScrut then None
            else
                match scrut with
                // NOT a cell var: its slot holds the CELL, not the value
                | EVar (sv, _) | EVarI (sv, _, _) when (dictTryFind ctx.LSt.CellVars (key sv)).IsNone ->
                    dictTryFind ctx.Slotted (key sv)
                | _ -> None
        let scAddr = if slotScrut && existingSlot.IsNone then freshTmp ctx else 0
        let scAddrE = match existingSlot with Some a -> a | None -> LGet (wReg scAddr)
        let scPush =
            if slotScrut && existingSlot.IsNone then
                [ LSet (wReg scAddr, LPrim (AddW, [ LGetGlobal "$roots"; LGetGlobal "$sp" ]))
                  LStore (W, LGet (wReg scAddr), 0, LGet (wReg sc))
                  LSetGlobal ("$sp", LPrim (AddW, [ LGetGlobal "$sp"; LConstW 4 ])) ]
            else []
        let scPop = if slotScrut && existingSlot.IsNone then [ LSetGlobal ("$sp", LPrim (SubW, [ LGetGlobal "$sp"; LConstW 4 ])) ] else []
        let clauseStmts =
            clauses |> List.map (fun (pat, guard, body) ->
                let reload = if slotScrut then [ LSet (wReg sc, LLoad (W, scAddrE, 0)) ] else []
                let tests = lowPatTest ctx sc "$mnext" pat
                // root the arm's ref binders across the GUARD and the body: the
                // guard itself can allocate, and both the matched path (binders
                // read after it) and the fail path would otherwise see pre-GC
                // values. Copy each from its register into a shadow-stack slot,
                // read through the slot from here on.
                let slotRegs = (if gc then patRefBinders ctx pat else []) |> List.map (fun (v, _) -> v, freshTmp ctx)
                let pushes = slotRegs |> List.collect (fun (v, addrReg) ->
                    [ LSet (wReg addrReg, LPrim (AddW, [ LGetGlobal "$roots"; LGetGlobal "$sp" ]))
                      LStore (W, LGet (wReg addrReg), 0, LGet (wReg (regOf ctx (key v))))
                      LSetGlobal ("$sp", LPrim (AddW, [ LGetGlobal "$sp"; LConstW 4 ])) ])
                for v, addrReg in slotRegs do dictSet ctx.Slotted (key v) (LGet (wReg addrReg))
                // generic (RKGen) binders: active across the arm body, rooted
                // conditionally at each safepoint via their element witness.
                let genB = patGenBinders ctx pat |> List.map (fun (v, w) -> regOf ctx (key v), w)
                // UNRESOLVED binders: ask the scrutinee object's scan map at
                // runtime and root conditionally (see patCondBinders)
                let condB =
                    if gc then
                        patCondBinders ctx pat |> List.map (fun (v, off) ->
                            v, off, freshTmp ctx, freshTmp ctx, freshTmp ctx)
                    else []
                let condSetup =
                    condB |> List.collect (fun (v, off, flagR, witR, slotR) ->
                        let w0 = witnessPtrRM ctx.LSt 4 4 0
                        let w1 = witnessPtrRM ctx.LSt 4 4 1
                        [ LSet (wReg flagR, LCall ("$tidscans", [ LPrim (ShrUW, [ LLoad (W, LGet (wReg sc), 0); LConstW 1 ]); LConstW off ]))
                          // wit = flag ? w1 : w0, branchless
                          LSet (wReg witR, LPrim (XorW, [ w0; LPrim (AndW, [ LPrim (XorW, [ w0; w1 ]); LPrim (SubW, [ LConstW 0; LGet (wReg flagR) ]) ]) ]))
                          gcSlotPush (regOf ctx (key v)) witR slotR ])
                let condPop = condB |> List.rev |> List.map (fun (_, _, _, witR, _) -> gcSlotPop witR)
                let pop = if List.isEmpty slotRegs then [] else [ LSetGlobal ("$sp", LPrim (SubW, [ LGetGlobal "$sp"; LConstW (4 * List.length slotRegs) ])) ]
                let savedGen = ctx.ActiveGen
                ctx.ActiveGen <- genB @ ctx.ActiveGen
                let savedSG = ctx.SlottedGen
                ctx.SlottedGen <- (condB |> List.map (fun (v, _, _, witR, slotR) -> regOf ctx (key v), witR, slotR)) @ ctx.SlottedGen
                // the guard runs AFTER the binder slots are live (its safepoints
                // are covered); a failing guard pops what this clause pushed
                // before breaking to the next clause's tests.
                let guardStmt =
                    match guard with
                    | Some g when List.isEmpty condPop && List.isEmpty pop ->
                        [ LBreakIf ("$mnext", LPrim (EqW, [ (coreToLowE ctx g); LConstW 0 ])) ]
                    | Some g ->
                        let gr = freshTmp ctx
                        [ LSet (wReg gr, coreToLowE ctx g)
                          LIf (LPrim (EqW, [ LGet (wReg gr); LConstW 0 ]),
                               condPop @ pop @ [ LBreak "$mnext" ], []) ]
                    | None -> []
                let bodyLow = coreToLowE ctx body
                ctx.SlottedGen <- savedSG
                ctx.ActiveGen <- savedGen
                for v, _ in slotRegs do dictRemove ctx.Slotted (key v)
                let armVal = match joinTy with Some t -> flatUnbox t bodyLow | None -> bodyLow
                LBlock ("$mnext", reload @ tests @ pushes @ condSetup @ guardStmt @ [ LSet (mrReg, armVal) ] @ condPop @ pop @ [ LBreak "$mdone" ]))
        let result =
            match joinTy with
            | Some t -> flatBox ctx t (LGet mrReg)
            | None -> LGet mrReg
        LDo ([ LSet (wReg sc, coreToLowE ctx scrut) ] @ scPush
             @ [ LBlock ("$mdone", clauseStmts @ [ LTrap ]) ] @ scPop, result)
    // `box e`: a RAW scalar gets a real box (header + word), anything else is
    // already a reference and passes straight through. float and int64 are
    // boxes of their own, so they take the second path.
    | EPrim ("$unbox", [ x ]) -> lowUnboxW (coreToLowE ctx x)
    | EPrim ("$box", [ x ]) ->
        // the USE's scheme is not the last word inside a LIFTED LAMBDA: a
        // capture whose declared type is a type parameter rides RAW storage in
        // the env slot, and the binder that decided that was specialized in
        // this stamped clone. Ask the capture's recorded type before concluding
        // there is nothing to box.
        // The BINDER'S type, not the use's. In a stamped clone the binder was
        // specialized to a scalar while every use kept naming the
        // declaration's variable, and a lifted lambda's env slot holds such a
        // capture as RAW storage — so `refKindOfExpr` saw a type parameter,
        // skipped the box, and `unbox<int>` threw on a raw word. This decides
        // ONLY whether to box: the capture's recorded type still drives the env
        // layout and its GC kind, because taking the binder's word THERE
        // changes representations and cost `seqmod` two tests.
        let capName =
            match x with
            | EVar (v, _) | EVarI (v, _, _) ->
                (match dictTryFind ctx.LSt.BinderTys (v.Path + ":" + string v.Offset) with
                 | Some ty -> (match prune ty with TCon (n, []) when rawScalarName n -> n | _ -> "")
                 | None -> "")
            | _ -> ""
        if refKindOfExpr x = RKRaw then
            let nm = rawScalarNameOfExpr x
            lowBoxW ctx (scalarKindOf (if nm = "" then "int" else nm)) (coreToLowE ctx x)
        elif capName <> "" then lowBoxW ctx (scalarKindOf capName) (coreToLowE ctx x)
        else coreToLowE ctx x
    | ETypeTest (tn, e2) -> (lowTypeTest ctx tn (coreToLowE ctx e2))
    | ECast (tn, e2, true) when
          not (List.isEmpty (typeTestIds st tn))
          || (let b = (if tn.Contains "$<" then tn.Substring (0, tn.IndexOf "$<") else tn) in
              List.contains b [ "int"; "bool"; "char"; "byte"; "sbyte"; "int16"; "uint16"; "uint32"
                                "float"; "int64"; "uint64"; "string" ]) ->
        // `:?>` downcast to a type we carry a class-id for: check the header
        // and trap on a mismatch, then yield the value unchanged
        // a failed `:?>` THROWS (an InvalidCastException in F#), it does not
        // trap: `try (o :?> B).N with _ -> ...` has to catch it. A trap is
        // uncatchable and killed the whole module.
        // NULL downcasts to anything (as in .NET): `downcast x.SetNext` at the
        // end of a linked chain is a null, and rejecting it threw where the
        // reference implementation walks off the end normally. A failed cast
        // of a NON-null value THROWS (an InvalidCastException), it does not
        // trap — `try (o :?> B).N with _ -> ...` has to catch it.
        let t = freshTmp ctx
        LDo ([ LSet (wReg t, coreToLowE ctx e2)
               LIf (LPrim (AndW, [ LPrim (NeW, [ LGet (wReg t); LConstW 0 ])
                                   LPrim (EqW, [ lowTypeTest ctx tn (LGet (wReg t)); LConstW 0 ]) ]),
                    [ LThrow (lowFailure ctx (lowStrConst ctx.LSt "\"invalid cast\"")) ], []) ],
             // a 32-bit scalar is a BOX, so the cast yields its payload —
             // the pointer itself is not the int
             (let bare = if tn.Contains "$<" then tn.Substring (0, tn.IndexOf "$<") else tn
              if boxedScalarName bare then lowUnboxW (LGet (wReg t)) else LGet (wReg t)))
    | ECast (tn, e2, _) ->
        // `:>` widening, and `:?>` to a type without a class-id. Usually the
        // identity — but a RAW scalar widening to a reference type has to be
        // BOXED, exactly as `box` does: `(3 :> obj)` left a raw 3 in an obj,
        // and the type test then read its header from address 3.
        // ONLY to `obj`. Any other reference target cannot receive a scalar
        // anyway, and a blanket "target is not a raw scalar" test boxed
        // float16 — which IS a raw word but is not in rawScalarName.
        let bare = if tn.Contains "$<" then tn.Substring (0, tn.IndexOf "$<") else tn
        if bare = "obj" && refKindOfExpr e2 = RKRaw then
            let nm = rawScalarNameOfExpr e2
            lowBoxW ctx (scalarKindOf (if nm = "" then "int" else nm)) (coreToLowE ctx e2)
        else coreToLowE ctx e2
    | EIfaceCall (iface, method0, recv, args) ->
        let bi = bareIfaceOf iface
        // the name may carry the call's instantiation; the SLOT is the bare one
        let method = bareMemberOf method0
        let t = freshTmp ctx
        // dispatch through the vtable: the receiver's class-id header indexes a
        // row, the slot the column; the word there is the impl's table index.
        // Under GC the vtable is a fpprt array in a root slot (data past the
        // [tag][len] header), read fresh so a collection's move is seen.
        // A MISS IS LOUD. The slot table holds what the program dispatches, so
        // a call naming a pair that is not in it means the pair was SYNTHESIZED
        // after the table was built — and slot 0 is Equals, so answering 0
        // quietly would call the wrong member with the wrong arity.
        let slotIdx =
            match dictTryFind st.SlotOf (bi + "|" + method) with
            | Some s -> s
            | None ->
                vecAdd st.Warnings ("stubbed no vtable slot for " + bi + "." + method)
                0
        // THE SLOT WITNESS ABI: k leading witnesses, the method's OWN type
        // arguments, which are the TAIL of the instantiation the dispatch name
        // carries (the receiver's come first and `self` already supplies them).
        // Short of k names, uniform — a guessed position would describe another
        // type, and every impl of the slot reads these at fixed indices.
        let slotWits =
            let k = match dictTryFind st.SlotWitN slotIdx with Some x -> x | None -> 0
            if k = 0 then []
            else
                let inst = snd (splitInstName method0)
                let tail = if List.length inst >= k then List.skip (List.length inst - k) inst else []
                List.init k (fun i ->
                    match List.tryItem i tail with
                    | Some nm when nm <> "" -> witnessArgOfName ctx nm
                    | _ -> uniformWitnessWhy st "slotwit-dispatch")
        let vtDispatchWith (argEs : LExpr list) =
            let slot = slotIdx
            // the row hangs off the TYPE: header -> tid -> descriptor -> row.
            // One load fewer than the matrix, which needed the class id read
            // out of the descriptor first and then a base out of the roots.
            let entry =
                if gc then
                    let tid = LPrim (ShrUW, [ LLoad (W, LGet (wReg t), 0); LConstW 1 ])
                    let desc = LLoad (W, LPrim (AddW, [ LGetGlobal "$tiidx"; LPrim (ShlW, [ tid; LConstW 2 ]) ]), 0)
                    LLoad (W, LLoad (W, desc, 4 * TypeInfo.TIW_VTABLE), 4 * slot)
                else
                    let cid = lowHeaderCid (wReg t)
                    LLoad (W, LPrim (AddW, [ LConstW st.VtBase
                                             LPrim (MulW, [ LPrim (AddW, [ LPrim (MulW, [ cid; LConstW st.NSlots ]); LConstW slot ]); LConstW 4 ]) ]), 0)
            LCallIdx (List.length slotWits + 1 + List.length args, entry,
                      slotWits @ (LGet (wReg t) :: argEs))
        let vtDispatch () = vtDispatchWith (List.map (coreToLowE ctx) args)
        // a list has no IEnumerable vtable row, so route the enumerator protocol
        // to the built-in iterator when the receiver IS a built-in seq / iterator,
        // else fall through to the vtable (an object-expression IEnumerator).
        let iterHdr = if gc then (gcIterTid <<< 1) ||| 1 else CID_ITER
        let arrIterHdr = if gc then (gcArrIterTid <<< 1) ||| 1 else CID_ARRITER
        // the receiver is one of OUR built-in iterators (list or array) -> route
        // MoveNext/Current to the linear helper; else it is an object-expression
        // IEnumerator and goes through the vtable.
        let isBuiltinIter () =
            let h = LLoad (W, LGet (wReg t), 0)
            LPrim (OrW, [ LPrim (EqW, [ h; LConstW iterHdr ]); LPrim (EqW, [ h; LConstW arrIterHdr ]) ])
        let branch (builtin : LExpr) (cond : LExpr) =
            let res = freshTmp ctx
            LDo ([ LSet (wReg t, coreToLowE ctx recv)
                   LIf (cond, [ LSet (wReg res, builtin) ], [ LSet (wReg res, vtDispatch ()) ]) ],
                 LGet (wReg res))
        (if bi = "IEnumerable" && method = "GetEnumerator" then
                branch (LCall ("$literNew", [ LGet (wReg t) ])) (LCall ("$isBuiltinSeq", [ LGet (wReg t) ]))
             elif bi = "IEnumerator" && method = "MoveNext" then
                branch (LCall ("$literNext", [ LGet (wReg t) ])) (isBuiltinIter ())
             elif bi = "IEnumerator" && method = "Current" then
                branch (LCall ("$literCur", [ LGet (wReg t) ])) (isBuiltinIter ())
             elif bi = "IEnumerator" && method = "Dispose" then
                // the BUILT-IN iterator holds no resource: disposing it is a
                // no-op. It has no vtable row, so without this `use e =
                // xs.GetEnumerator ()` dispatched through a row of 0.
                branch (lowInt 0) (isBuiltinIter ())
             elif gc && not (List.isEmpty args) then
                // ROOT the receiver and every argument across each other's
                // (possibly allocating) evaluations: register t and the wasm
                // operand stack are invisible to the collector, so the old
                // shape (set t, then evaluate args) read a STALE receiver —
                // and an earlier arg went stale across a later allocating
                // one. This was the wandering `ctx.Regs.[key v]` garbage-
                // register corruption in the self-hosted linear emitter.
                let setup, gets =
                    lowRootedArgsK ctx ((RKRef, None, W, coreToLowE ctx recv)
                                        :: (args |> List.map (fun a ->
                                                let kind = refKindOfExprC st a
                                                let wit = if kind = RKGen then slotWitness ctx a else None
                                                kind, wit, W, coreToLowE ctx a)))
                (match gets with
                 | recvG :: argGs -> LDo (setup @ [ LSet (wReg t, recvG) ], vtDispatchWith argGs)
                 | [] -> LDo ([ LSet (wReg t, coreToLowE ctx recv) ], vtDispatch ()))
             else
                LDo ([ LSet (wReg t, coreToLowE ctx recv) ], vtDispatch ()))
    | ETry (body, clauses) ->
        // run body; a throw is caught into `exn` and matched against the
        // clauses (each a block that binds and breaks to $tdone on a match);
        // no match re-throws. Same clause shape as a match, over the exn value.
        st.UsesExn <- true
        let res = freshTmp ctx
        let exn = freshTmp ctx
        let catchStmts =
            clauses |> List.map (fun (pat, guard, handler) ->
                let tests = lowPatTest ctx exn "$cnext" pat
                let guardStmt =
                    match guard with
                    | Some g -> [ LBreakIf ("$cnext", LPrim (EqW, [ (coreToLowE ctx g); LConstW 0 ])) ]
                    | None -> []
                LBlock ("$cnext", tests @ guardStmt @ [ LSet (wReg res, coreToLowE ctx handler); LBreak "$tdone" ]))
        // GC: an exception unwinds the body's wasm frames WITHOUT running their
        // shadow-stack pops (a lifted lambda's env root, or any in-flight spush),
        // so restore $sp to its try-entry value before the handler runs — else
        // every caught exception leaks roots until the shadow stack overflows.
        if gc then
            let spSave = freshTmp ctx
            let restore = LSetGlobal ("$sp", LGet (wReg spSave))
            let catchStmts = restore :: catchStmts
            LDo ([ LSet (wReg spSave, LGetGlobal "$sp")
                   LTryStmt (coreToLowE ctx body, wReg res, wReg exn, catchStmts) ], LGet (wReg res))
        else
            LDo ([ LTryStmt (coreToLowE ctx body, wReg res, wReg exn, catchStmts) ], LGet (wReg res))
    | _ ->
        let what =
            match e with
            | EUnknown n -> "unknown " + n
            | EField (EUnknown o, fnm, _) -> "field-unknown " + o + "." + fnm
            | EApp (EUnknown n, _) -> "apply-unknown " + n
            | EPrim (op, _) -> "prim " + op
            | EArrayPin _ -> "arraypin" | EArrayUnpin _ -> "arrayunpin" | EArrayBytes _ -> "arraybytes"
            | ELit _ -> "lit" | _ -> "node"
        err st ("wasm-linear LowIR: unsupported " + what); lowInt 0

// evaluate two comparison operands into fresh registers, keeping the FIRST
// rooted (GC shadow stack) across the SECOND's evaluation — the second operand
// may allocate and, under the moving collector, relocate the first. Without
// this a `compare (f x) (g y)` on heap values reads a STALE first operand.
and private evalRooted (ctx : LowCtx) (a : Expr) (b : Expr) : int * int * LStmt list =
    let ra = freshTmp ctx
    let rb = freshTmp ctx
    let stmts =
        if gc then
            [ LCallVoidS ("$spush", [ coreToLowE ctx a ])
              LSet (wReg rb, coreToLowE ctx b)
              LSet (wReg ra, LCall ("$spop", [])) ]
        else
            [ LSet (wReg ra, coreToLowE ctx a); LSet (wReg rb, coreToLowE ctx b) ]
    ra, rb, stmts

and private coreToLowS (ctx : LowCtx) (e : Expr) : LStmt list =
    match e with
    | ESeq xs -> List.collect (coreToLowS ctx) xs
    // byref-as-stack-offset: a dispatch shape on a MARKED param in STATEMENT
    // position must go through the expression path's interception — the
    // statement EIf arm below lowers the ORIGINAL cell code, which against a
    // tagged offset stores through an odd address into nowhere. Found as a
    // byref write that silently VANISHED whenever any statement followed it
    // (final-expression writes took the expression path and worked).
    | EIf (ETypeTest ("ByRefView", (EVar (pv, _) | EVarI (pv, _, _))), _, _) when
          (dictTryFind ctx.BrPays (key pv)).IsSome
          && (dictTryFind ctx.Regs (key pv)).IsSome
          && (brReadShape (pv.Path, pv.Offset) e || (brWriteShape (pv.Path, pv.Offset) e).IsSome) ->
        [ LEval (coreToLowE ctx e) ]
    // a `let rec f = fun … and g = fun …` group in STATEMENT position needs the
    // same cell treatment as in expression position (coreToLowE): bind every
    // member to a cell FIRST so a member's closure can capture its siblings,
    // then fill the cells. Without this the statement path bound each member in
    // turn, so an earlier member captured a later one before it existed and the
    // reference lowered to an unresolved variable (a stub that traps when the
    // enclosing function runs — a `let rec quoteTy …` in `lower` did exactly this).
    | ELet (true, _, _, ELam _, _) ->
        let members, body = recGroupOf e
        let regs = members |> List.map (fun (v, lam) -> v, lam, freshReg ctx (key v))
        for v, _, _ in regs do dictSet ctx.LSt.CellVars (key v) true
        if gc then
            // same slot treatment as the expression-position group above
            let withA = regs |> List.map (fun (v, lam, id) -> v, lam, id, freshTmp ctx)
            let allocPush = withA |> List.collect (fun (_, _, id, aR) ->
                [ LSet (wReg id, lowMkCell ctx RKRef (lowInt 0))
                  LSet (wReg aR, LPrim (AddW, [ LGetGlobal "$roots"; LGetGlobal "$sp" ]))
                  LStore (W, LGet (wReg aR), 0, LGet (wReg id))
                  LSetGlobal ("$sp", LPrim (AddW, [ LGetGlobal "$sp"; LConstW 4 ])) ])
            for v, _, _, aR in withA do dictSet ctx.Slotted (key v) (LGet (wReg aR))
            let fills = withA |> List.collect (fun (_, lam, _, aR) ->
                // fresh temp for the closure value: the member's own register
                // keeps the cell pointer (pre-lowered eta references read it)
                let cv = freshTmp ctx
                [ LSet (wReg cv, coreToLowE ctx lam)
                  LStore (W, LLoad (W, LGet (wReg aR), 0), cellOff (), LGet (wReg cv)) ])
            let bodyStmts = coreToLowS ctx body
            for v, _, _, _ in withA do dictRemove ctx.Slotted (key v)
            allocPush @ fills @ bodyStmts
            @ [ LSetGlobal ("$sp", LPrim (SubW, [ LGetGlobal "$sp"; LConstW (4 * List.length withA) ])) ]
        else
        let allocs = regs |> List.map (fun (_, _, id) -> LSet (wReg id, lowMkCell ctx RKRef (lowInt 0)))
        let fills = regs |> List.map (fun (_, lam, id) -> LStore (W, LGet (wReg id), cellOff (), coreToLowE ctx lam))
        allocs @ fills @ coreToLowS ctx body
    | ELet (_, v, sch, rhs, body) when shouldSlot ctx v sch ->
        let addrReg = freshTmp ctx
        let addr = LGet (wReg addrReg)
        let initVal = lowSlotInit ctx v sch rhs
        // The value is ALREADY in a live slot — the binder is a copy of one
        // (`match t with …` re-binds the parameter it scrutinises). A second
        // slot roots the same pointer twice: the collector updates the first,
        // so this binder can simply name it. Every recursive function that
        // matches on its own argument paid the extra push, pop and indirection.
        // Excluded when the binder is ASSIGNED — aliasing would write through
        // to the binding it was copied from.
        let aliasOf =
            match rhs with
            | EVar (sv, _) | EVarI (sv, _, _) ->
                (match dictTryFind ctx.Slotted (key sv) with
                 // ... and the SOURCE must not be a cell either. A cell var's
                 // slot holds the POINTER TO THE CELL, not the value, so
                 // aliasing a binder to it hands the binder a cell where a
                 // value belongs — `let mutable got` filled through
                 // `f (&got)`, then read as `got.N`, returned a field of the
                 // cell object. Only the new binder was checked, so the bug
                 // needed the receiver to be address-taken AND the member to
                 // be inlined, which is why it appeared the day inlining
                 // became the default.
                 | Some a when not (assignsTo (key v) body) && not (assignsTo (key sv) body)
                               && (dictTryFind ctx.LSt.CellVars (key v)).IsNone
                               && (dictTryFind ctx.LSt.CellVars (key sv)).IsNone -> Some a
                 | _ -> None)
            | _ -> None
        match aliasOf with
        | Some a ->
            dictSet ctx.Slotted (key v) a
            let bodyStmts = coreToLowS ctx body
            dictRemove ctx.Slotted (key v)
            bodyStmts
        | None ->
        dictSet ctx.Slotted (key v) addr
        let bodyStmts = coreToLowS ctx body
        dictRemove ctx.Slotted (key v)
        [ LSet (wReg addrReg, LPrim (AddW, [ LGetGlobal "$roots"; LGetGlobal "$sp" ]))
          LStore (W, addr, 0, initVal)
          LSetGlobal ("$sp", LPrim (AddW, [ LGetGlobal "$sp"; LConstW 4 ])) ]
        @ bodyStmts
        @ [ LSetGlobal ("$sp", LPrim (SubW, [ LGetGlobal "$sp"; LConstW 4 ])) ]
    | ELet (_, v, sch, rhs, body) when (genWitOf ctx v sch).IsSome && assignsTo (key v) body ->
        // a REASSIGNED generic mutable: persistent witness-conditional slot with
        // write-through (ActiveGen's snapshot/restore would undo its `<-`).
        let bind = lowLetBind ctx v sch rhs
        let reg = regOf ctx (key v)
        let wit = optGet (genWitOf ctx v sch)
        let slotReg = freshTmp ctx
        let saved = ctx.SlottedGen
        ctx.SlottedGen <- (reg, wit, slotReg) :: ctx.SlottedGen
        let bodyStmts = coreToLowS ctx body
        ctx.SlottedGen <- saved
        (bind :: gcSlotPush reg wit slotReg :: bodyStmts) @ [ gcSlotPop wit ]
    | ELet (_, v, sch, rhs, body) when (genWitOf ctx v sch).IsSome ->
        let bind = lowLetBind ctx v sch rhs
        let saved = ctx.ActiveGen
        ctx.ActiveGen <- (regOf ctx (key v), optGet (genWitOf ctx v sch)) :: ctx.ActiveGen
        let bodyStmts = coreToLowS ctx body
        ctx.ActiveGen <- saved
        bind :: bodyStmts
    | ELet (_, v, sch, rhs, body) ->
        lowLetBind ctx v sch rhs :: coreToLowS ctx body
    // assigning a BY-VALUE struct writes its FIELD registers — no object, no
    // copy through the heap
    | EAssign (v, rhs) when (dictTryFind ctx.StructVars (key v)).IsSome ->
        let (tn, _) = optGet (dictTryFind ctx.StructVars (key v))
        lowStructBind ctx (key v) tn rhs
    | EAssign (v, rhs) when (dictTryFind ctx.LSt.CellVars (key v)).IsSome ->
        // A SCANNED CELL ASSIGNED A RAW SCALAR is the same crash as a
        // mis-created one, arriving later: the cell's kind was fixed when it
        // was built, and nothing checks what is stored into it afterwards.
        (if System.Environment.GetEnvironmentVariable "FPP_CELLCHK" = "1" then
            match dictTryFind ctx.LSt.CellKind (key v), refKindOfExpr rhs with
            | Some RKRef, RKRaw ->
                eprintfn "CELLASSIGN in %s: cell is SCANNED, assigned a RAW %s"
                    curFnDbg (rawScalarNameOfExpr rhs)
            | Some RKGen, RKRaw ->
                eprintfn "CELLASSIGN in %s: cell %s is WITNESS-KINDED, assigned a RAW %s (rhs %s) stamp=[%s]"
                    curFnDbg v.Name (rawScalarNameOfExpr rhs)
                    (match rhs with
                     | EVar (sv, s2) | EVarI (sv, s2, _) -> "var " + sv.Name + " : " + typeString (prune s2.Body)
                     | EPrim (op, _) -> "prim " + op
                     | ELit _ -> "lit"
                     | EApp _ -> "app"
                     | _ -> "?")
                    (String.concat "," curStampArgs)
            | _ -> ())
        // a captured mutable: store into its cell (shared with the closure).
        // The VALUE is evaluated first — it can allocate and move the cell —
        // and the cell pointer is read after (a Slotted read sees the GC-updated
        // address), so the store never hits the cell's dead pre-GC copy.
        let t = freshTmp ctx
        [ LSet (wReg t, coreToLowE ctx rhs)
          LStore (W, lowVarStore ctx (key v), cellOff (), LGet (wReg t)) ]
    | EAssign (v, rhs) when (dictTryFind ctx.Slotted (key v)).IsSome ->
        // a shadow-stack-rooted ref local: write the new value into its root slot
        if consCheckOn () then
            let t = freshTmp ctx
            [ LSet (wReg t, coreToLowE ctx rhs) ]
            @ chkStoreStmts t
            @ [ LStore (W, optGet (dictTryFind ctx.Slotted (key v)), 0, LGet (wReg t)) ]
        else
        [ LStore (W, optGet (dictTryFind ctx.Slotted (key v)), 0, coreToLowE ctx rhs) ]
    | EAssign (v, rhs) ->
        (match dictTryFind ctx.Regs (key v) with
         | Some id ->
             (match dictTryFind ctx.VarScalar (key v) with
              | Some ty -> [ LSet ({ Id = id; RTy = ty }, flatUnbox ty (coreToLowE ctx rhs)) ]
              | None ->
                  match ctx.SlottedGen |> List.tryFind (fun (r, _, _) -> r = id) with
                  | Some (_, wit, slotReg) ->
                      // reassigned generic ref mutable: write BOTH the register and
                      // its persistent root slot (ref witness only), so a later GC
                      // sees the current value and the reload restores it.
                      let t = freshTmp ctx
                      [ LSet (wReg t, coreToLowE ctx rhs)
                        LSet (wReg id, LGet (wReg t))
                        LIf (slotGenRaw wit, [], [ LStore (W, LGet (wReg slotReg), 0, LGet (wReg t)) ]) ]
                  | None -> [ LSet (wReg id, coreToLowE ctx rhs) ])
         // a module-level mutable STRUCT: its fields live in per-field globals
         // and there is NO global under the binding's own name, so the general
         // arm below emitted `global.set` for a name that was never declared —
         // the emitter looked it up, got null, and the COMPILER crashed with a
         // NullReferenceException (KNOWN-ISSUES #25). Assign the fields.
         | None when (dictTryFind ctx.LSt.Globals (key v)).IsSome
                     && (dictTryFind globalStructTy (gl v)).IsSome ->
             let tn = optGet (dictTryFind globalStructTy (gl v))
             let k = "$gset$" + string (freshTmp ctx)
             let stmts = lowStructBind ctx k tn rhs
             let (_, fmap) = optGet (dictTryFind ctx.StructVars k)
             dictRemove ctx.StructVars k
             stmts
             @ (optGet (structAbiOf ctx.LSt tn)
                |> List.map (fun (fn, _, vty, _) ->
                        let r = match dictTryFind fmap fn with Some rr -> rr | None -> 0
                        LSetGlobal (gl v + "$" + fn, LGet { Id = r; RTy = vty })))
         | None when (dictTryFind ctx.LSt.Globals (key v)).IsSome ->
             (match dictTryFind globalScalarTy (gl v) with
              | Some ty -> [ LSetGlobal (gl v, flatUnbox ty (coreToLowE ctx rhs)) ]
              | None -> [ LSetGlobal (gl v, coreToLowE ctx rhs) ])
         | None -> err ctx.LSt ("wasm-linear LowIR: assignment to unbound " + v.Name); [ LEval (coreToLowE ctx rhs) ])
    | EIf (c, a, b) -> [ LIf (coreToLowE ctx c, coreToLowS ctx a, coreToLowS ctx b) ]
    | EWhile (c, b) -> [ LWhile (coreToLowE ctx c, coreToLowS ctx b) ]
    | ELit LUnit -> []
    | EApp (EUnknown "prints", [ a ]) -> [ LCallVoidS ("$prints", [ coreToLowE ctx a ]) ]
    | _ -> [ LEval (coreToLowE ctx e) ]

// allocate an object: the class-id descriptor at offset 0, then each slot at
// HDR + 4*i. A fresh register holds the base, so nesting is safe with no
// scratch pool — the IR gives every allocation its own register.
// allocate a heap object of `n = List.length slots` words, `raw` of which are
// leading non-pointer metadata (the union tag, a closure's kind+code-index)
// that a GC trace must skip. Standalone: a bump alloc + a class-id header we
// write. GC: fpprt_alloc writes the (tid<<1)|1 header itself, so we only store
// the slots; the shape gets an fpprt type-id whose TAGGED tracer scans from the
// first real word. CID_ARRAY is the variable-length REF_ARRAY case.
and private lowObj (ctx : LowCtx) (cid : int) (raw : int) (slots : LExpr list) : LExpr =
    lowObjR ctx cid raw slots None []
// a cons cell whose head is a GENERIC element: its ref-ness is only known at
// runtime, from the element type's witness refMask. Branch on it — a RAW head
// (refMask 0) uses CONS_RAW and is stored directly (an unboxed int, never
// shadow-stacked); a REF head uses CONS_REF and is rooted across the alloc. The
// tail is a list pointer, rooted in both. Head/tail are evaluated ONCE.
/// A cons cell whose head's ref-ness is only known at runtime. `refMask` is
/// the element witness's mask when one is in scope — and NONE when there is no
/// witness at all, in which case the HEAD ITSELF answers.
///
/// A generic slot holds a uniform word: a TAGGED scalar (odd) or a heap
/// pointer (even). That is a complete description, so testing the low bit at
/// construction time picks a precise shape — CONS_RAW or CONS_REF — where the
/// alternative was the scanned form, which the collector walks word by word.
/// Sound because a cons cell's head is immutable: the word cannot later become
/// the other kind.
and private lowGenericCons (ctx : LowCtx) (refMask : LExpr option) (hExpr : LExpr) (tExpr : LExpr) : LExpr =
    if System.Environment.GetEnvironmentVariable "FPP_GENCONS" = "1" then
        eprintfn "GENCONS in %s" curFnDbg
    let b = freshTmp ctx
    let ht = freshTmp ctx
    let tt = freshTmp ctx
    let r = freshTmp ctx
    let rawBuild =
        gcPushStmts (LGet (wReg tt))
        @ [ LSet (wReg b, lowAllocSized ctx gcConsRawTid (HDR + 8)) ]
        @ gcPopInto (LGet (wReg b)) (HDR + 4)
        @ [ LStore (W, LGet (wReg b), HDR, LGet (wReg ht)); LSet (wReg r, LGet (wReg b)) ]
    let refBuild =
        gcPushStmts (LGet (wReg ht))
        @ gcPushStmts (LGet (wReg tt))
        @ [ LSet (wReg b, lowAllocSized ctx gcConsRefTid (HDR + 8)) ]
        @ gcPopInto (LGet (wReg b)) (HDR + 4)
        @ gcPopInto (LGet (wReg b)) HDR
        @ [ LSet (wReg r, LGet (wReg b)) ]
    // Evaluate the head, then the tail. The tail's evaluation may allocate and
    // collect; a REF head sitting in `ht` would be left stale (its object moved,
    // the register not updated), so root it across the tail eval — but only when
    // the element witness says it is a pointer (a raw `'a` head is an even int the
    // shadow-stack scanner must not chase). Materialise the refMask once.
    let mreg = freshTmp ctx
    let popHt =
        [ LSetGlobal ("$sp", LPrim (SubW, [ LGetGlobal "$sp"; LConstW 4 ]))
          LSet (wReg ht, LLoad (W, LPrim (AddW, [ LGetGlobal "$roots"; LGetGlobal "$sp" ]), 0)) ]
    // FPP_CONSCHECK=1 debug: a REF head whose target header word is EVEN is a
    // FORWARDING pointer — the head went stale (its object moved while the
    // value sat un-rooted). Trap HERE, at the cons, with the guilty function
    // in the backtrace — instead of at the next collection's trace.
    let chk =
        if System.Environment.GetEnvironmentVariable "FPP_CONSCHECK" = "1" then
            fun (guarded : bool) (reg : int) ->
                let t = [ LIf (LPrim (EqW, [ LCall ("$fpdbglive", [ LGet (wReg reg) ]); LConstW 0 ]), [ LTrap ], []) ]
                if guarded then [ LIf (LPrim (EqW, [ LGet (wReg mreg); LConstW 0 ]), [], t) ] else t
        else fun _ _ -> []
    let seed =
        match refMask with
        | Some m -> [ LSet (wReg mreg, m); LSet (wReg ht, hExpr) ]
        // no witness: the head's own tag decides. Even (a pointer) -> 1, odd
        // (a tagged scalar) -> 0, which is what `mreg` means below.
        | None ->
            [ LSet (wReg ht, hExpr)
              LSet (wReg mreg, LPrim (XorW, [ LPrim (AndW, [ LGet (wReg ht); LConstW 1 ]); LConstW 1 ])) ]
    LDo (seed
         @ chk true ht
         @ [ LIf (LPrim (EqW, [ LGet (wReg mreg); LConstW 0 ]),
                  [ LSet (wReg tt, tExpr) ],
                  gcPushStmts (LGet (wReg ht)) @ [ LSet (wReg tt, tExpr) ] @ popHt) ]
         @ chk true ht
         @ chk false tt
         @ [ LIf (LPrim (EqW, [ LGet (wReg mreg); LConstW 0 ]), rawBuild, refBuild) ], LGet (wReg r))
// as lowObj, but with a per-slot ref-kind classification (when every slot's
// kind is statically known). A fully-concrete shape registers FK_STRUCT with a
// ref-map: raw scalar slots are stored inline and NEVER pushed to the shadow
// stack, so an unboxed int in a tuple/union is invisible to the collector.
and private lowObjR (ctx : LowCtx) (cid : int) (raw : int) (slots : LExpr list) (refKinds0 : RefKind list option) (genWits : (int * LExpr) list) : LExpr =
    let n = List.length slots
    let b = freshTmp ctx
    let st = ctx.LSt
    let witOf i = genWits |> List.tryPick (fun (j, w) -> if j = i then Some w else None)
    // THE DECLARED TYPE ANSWERS FOR ITS OWN SLOTS. A slot's ref-ness was taken
    // from the EXPRESSION stored into it, and an expression whose type the
    // backend could not read classified RKGen — which puts the whole object on
    // the scanned form. But the field's DECLARED type already says what lives
    // there, for every field that is not a bare type variable, and that is a
    // fact about the type rather than about one construction site.
    //
    // This is what a precise collector needs: a scanned shape is one the
    // compiler could not describe, and most of them could be described all
    // along.
    let refKinds =
        match refKinds0 with
        | None -> None
        | Some ks when List.length ks <> n -> Some ks
        | Some ks ->
            if not (List.exists (fun k -> k = RKGen) ks) then Some ks
            else
                let declared =
                    match dictTryFind classNameOfCid cid with
                    | Some nm ->
                        (match dictTryFind st.RecFieldTypes nm with
                         | Some fs -> fs |> List.map (fun (_, ty) -> ty)
                         | None -> [])
                    | None -> []
                // the payload may carry a leading TAG word (a union case), so
                // the declared fields line up with the LAST `List.length
                // declared` slots
                let off = n - List.length declared
                Some (ks |> List.mapi (fun i k ->
                    if k <> RKGen || i < off then k
                    else
                        match List.tryItem (i - off) declared with
                        | Some ty when ty <> "" && not (ty.StartsWith "'") && not (ty.StartsWith "#")
                                       && not (ty.StartsWith "?") ->
                            if rawReprName ty then RKRaw else RKRef
                        | _ -> k))
    // generic slots that a witness resolves at runtime (RKGen with a witness in
    // scope); an RKGen slot with NO witness leaves the whole object on the safe
    // tagged form (its scalars must be tagged, the pre-raw-int fallback)
    let genIdx =
        match refKinds with
        | Some ks when List.length ks = n -> [ 0 .. n - 1 ] |> List.filter (fun i -> List.item i ks = RKGen && (witOf i).IsSome)
        | _ -> []
    let unresolvedGen =
        match refKinds with
        | Some ks when List.length ks = n -> [ 0 .. n - 1 ] |> List.exists (fun i -> List.item i ks = RKGen && (witOf i).IsNone)
        | _ -> false
    (if gc && unresolvedGen then
        witBump "obj" curFnDbg
        if System.Environment.GetEnvironmentVariable "FPP_WITDET" = "1" then
            let nm = st.ClassId |> dictPairs |> List.tryPick (fun (n2, c2) -> if c2 = cid then Some n2 else None)
            let unres = match refKinds with Some ks -> [ 0 .. n - 1 ] |> List.filter (fun i -> List.item i ks = RKGen && (witOf i).IsNone) | None -> []
            eprintfn "WITDETOBJ %s cid=%d name=%s unresolved=[%s]" curFnDbg cid (match nm with Some s -> s | None -> "?") (unres |> List.map string |> String.concat ","))
    if gc && cid = CID_ARRAY then
        // [tag][len][elems]: fpprt_alloc_array writes tag@0 and len@4; we store
        // the elements from offset 8. Each element is pushed to the shadow stack
        // BEFORE the allocation (which may collect) and popped back after — a
        // move updates the pushed pointer, so nothing in flight is lost.
        let tid = gcTid st "arr" 4 FK_REF_ARRAY 2
        let len = List.head slots
        let elems = List.tail slots
        // a constant element is not a heap pointer (and an even raw constant must
        // NOT reach the pointer-scanned shadow stack) — store it directly; push
        // only the potential pointers across the allocation safepoint
        let isConst e = match e with LConstW _ -> true | _ -> false
        let idx = elems |> List.mapi (fun i v -> i, v)
        let pushes = idx |> List.filter (fun (_, v) -> not (isConst v)) |> List.collect (fun (_, v) -> gcPushStmts v)
        let pops = idx |> List.filter (fun (_, v) -> not (isConst v)) |> List.rev |> List.collect (fun (i, _) -> gcPopInto (LGet (wReg b)) (8 + 4 * i))
        let consts = idx |> List.filter (fun (_, v) -> isConst v) |> List.map (fun (i, v) -> LStore (W, LGet (wReg b), 8 + 4 * i, v))
        LDo (pushes @ [ LSet (wReg b, LCall ("$fpallocn", [ LConstW tid; len ])) ] @ pops @ consts, LGet (wReg b))
    elif gc && not (List.isEmpty genIdx) && not unresolvedGen then
        // GENERIC aggregate in a generic body: every slot's witness is in scope,
        // so build PRECISE refoffs even though some slots are type parameters.
        // A raw generic slot (witness refMask 0) is EXCLUDED from refoffs — the
        // collector never chases its unboxed even int — and a ref one is included
        // and rooted across the alloc. With g generic slots there are 2^g possible
        // ref-slot sets; intern an FK_STRUCT tid per set and pick it at runtime
        // from the witness refMasks. (This is lowGenericCons generalised past the
        // list-cons binary case to records/tuples/unions with N generic fields.)
        let ks = optGet refKinds
        let isConst e = match e with LConstW _ -> true | _ -> false
        let staticRef i = List.item i ks = RKRef
        let staticRaw i = List.item i ks = RKRaw
        let refMaskOf (w : LExpr) = LLoad (W, w, 8)
        let g = List.length genIdx
        let staticRefOffs = [ 0 .. n - 1 ] |> List.filter staticRef |> List.map (fun i -> HDR + 4 * i)
        let pat = ks |> List.map (fun k -> match k with RKRef -> "r" | RKRaw -> "s" | RKGen -> "g") |> String.concat ""
        let tidForMask (mask : int) : int =
            let extra =
                genIdx |> List.mapi (fun j i -> (mask >>> j) &&& 1, i)
                |> List.filter (fun (bit, _) -> bit = 1) |> List.map (fun (_, i) -> HDR + 4 * i)
            let offs = List.sort (staticRefOffs @ extra)
            // intern under the CONCRETE path's canonical key for the RESOLVED
            // shape (not a separate "sg:…:mask" key): a `(string, int)` tuple
            // built here and one built with static types must share ONE tid —
            // $cmpv orders differing headers as unequal, so a second tid for
            // the same shape made equal dict keys miss (task #69's stub class).
            let rpat =
                [ 0 .. n - 1 ]
                |> List.map (fun i -> if List.contains (HDR + 4 * i) offs then "r" else "s")
                |> String.concat ""
            let sk = "s:" + string cid + ":" + string n + ":" + string raw + ":" + rpat
            let isNew = (dictTryFind st.Tids sk).IsNone
            let t = gcTidRef st sk (HDR + 4 * n) offs
            // register the tid->cid mapping whenever the cid is KNOWN, not only
            // the first time this shape key is interned: a tid first created by
            // another path stayed unmapped, its cid read 0, and every `:?` /
            // union-case test against it failed — a match on such a value hit
            // its `unreachable` (the adaptive suite's voption arms).
            if cid >= CID_FIRST_USER || cid = CID_LIST then vecAdd st.TidCid (t, cid)
            t
        let tidTmp = freshTmp ctx
        // an UNKNOWN witness (refMask bit 1 set — the sentinel for a slot the
        // compiler could not resolve) forces the CONSERVATIVE tagged tid: the
        // object's scanned words are then VALIDATED (not chased) under the
        // conservative collector, so a raw scalar in an unresolved slot is safe.
        // Building it PRECISE with a default `ref` witness scanned that raw
        // scalar and the collector chased it (int-valued maps trapped at scale).
        (if g > 6 then tagWhyTooManyGen <- tagWhyTooManyGen + 1 else tagWhyGenGuard <- tagWhyGenGuard + 1)
        let taggedTid = gcTid st ("s:" + string cid + ":" + string n + ":" + string raw) (HDR + 4 * n) FK_TAGGED (1 + raw)
        (if cid >= CID_FIRST_USER || cid = CID_LIST then vecAdd st.TidCid (taggedTid, cid))
        let anyUnknownExpr =
            genIdx |> List.fold (fun acc i -> LPrim (OrW, [ acc; LPrim (AndW, [ refMaskOf (optGet (witOf i)); LConstW 2 ]) ])) (LConstW 0)
        let rec selTid (j : int) (accMask : int) : LStmt list =
            if j = g then [ LSet (wReg tidTmp, LConstW (tidForMask accMask)) ]
            else
                let w = optGet (witOf (List.item j genIdx))
                // an unknown witness (refMask 2) takes the ELSE arm here (bit-set),
                // but the object-level anyUnknown guard below overrides tidTmp with
                // the tagged tid, so this precise pick is only used when EVERY
                // witness is a clean 0/1.
                [ LIf (LPrim (EqW, [ LPrim (AndW, [ refMaskOf w; LConstW 1 ]); LConstW 0 ]),
                       selTid (j + 1) accMask,
                       selTid (j + 1) (accMask ||| (1 <<< j))) ]
        // The pick above is a decision TREE over the generic slots: 2^g leaves,
        // each interning its own tid. A record with 16 generic fields asked for
        // 65536 of them and the build died on the tid table ("too many shapes")
        // — which is one of the reasons fpp.base abandoned its `V3<'a>`/`M44<'a>`
        // design and generates per scalar instead (~/claude/fpp-base-snags.md
        // #12). Past a handful of generic slots the precise pick is not worth
        // its size, so the shape falls back to the same CONSERVATIVE tagged tid
        // an unresolved witness takes: its scanned words are validated rather
        // than chased. Precision is kept where it pays — a cons cell, a tuple,
        // an ordinary record — and 6 slots is already 64 tids.
        let selTidGuarded =
            if g > 6 then [ LSet (wReg tidTmp, LConstW taggedTid) ]
            else [ LIf (anyUnknownExpr, [ LSet (wReg tidTmp, LConstW taggedTid) ], selTid 0 0) ]
        let idx = slots |> List.mapi (fun i v -> i, v)
        let tempOf = idx |> List.map (fun (i, v) -> i, (if isConst v then None else Some (freshTmp ctx)))
        let tregOf i = match List.tryPick (fun (j, t) -> if j = i then Some t else None) tempOf with Some (Some tr) -> tr | _ -> freshTmp ctx
        let tval i = match List.tryPick (fun (j, t) -> if j = i then Some t else None) tempOf with Some (Some tr) -> LGet (wReg tr) | _ -> List.item i slots
        // Evaluate each non-const slot and, if it holds a pointer, push it to the
        // shadow stack IMMEDIATELY — before the NEXT slot's (possibly collecting)
        // evaluation. Evaluating all slots into temps first and pushing afterwards
        // left an earlier ref operand stale when a later operand allocated (a heap
        // ref-slot then held a moved/wild pointer, and the collector traced garbage).
        // A generic slot pushes only when its witness refMask says ref.
        let evalAndPush =
            idx |> List.collect (fun (i, v) ->
                if isConst v then []
                else
                    let tr = tregOf i
                    let ev = [ LSet (wReg tr, v) ]
                    let push =
                        if staticRef i then gcPushStmts (LGet (wReg tr))
                        elif List.contains i genIdx then [ LIf (LPrim (EqW, [ refMaskOf (optGet (witOf i)); LConstW 0 ]), [], gcPushStmts (LGet (wReg tr))) ]
                        else []
                    ev @ push)
        // pops mirror the pushes in descending slot order (LIFO). A raw slot (static
        // or a generic one whose witness said raw) was never pushed — store its temp.
        let popsAndStores =
            [ 0 .. n - 1 ] |> List.rev |> List.collect (fun i ->
                if isConst (List.item i slots) then []
                elif staticRef i then gcPopInto (LGet (wReg b)) (HDR + 4 * i)
                elif List.contains i genIdx then
                    [ LIf (LPrim (EqW, [ refMaskOf (optGet (witOf i)); LConstW 0 ]),
                           [ LStore (W, LGet (wReg b), HDR + 4 * i, tval i) ],
                           gcPopInto (LGet (wReg b)) (HDR + 4 * i)) ]
                else [ LStore (W, LGet (wReg b), HDR + 4 * i, tval i) ])
        let consts = idx |> List.filter (fun (_, v) -> isConst v) |> List.map (fun (i, v) -> LStore (W, LGet (wReg b), HDR + 4 * i, v))
        LDo (evalAndPush @ selTidGuarded
             @ [ LSet (wReg b, LCall ("$fpalloc", [ LGet (wReg tidTmp) ])) ]
             @ popsAndStores @ consts, LGet (wReg b))
    elif gc then
        // every slot's ref-kind known and none generic -> FK_STRUCT with a ref-
        // map. Otherwise the uniform tagged form (scan by low-bit tag from the
        // first payload word), which needs its scalars TAGGED — the pre-raw-int
        // world, still the fallback for a generic slot.
        let concrete = match refKinds with Some ks -> List.length ks = n && not (List.contains RKGen ks) | None -> false
        let isRefSlot (i : int) : bool =
            match refKinds with Some ks when concrete -> (List.item i ks) = RKRef | _ -> true
        let sk =
            if concrete then
                let pat = optGet refKinds |> List.map (fun k -> if k = RKRef then "r" else "s") |> String.concat ""
                "s:" + string cid + ":" + string n + ":" + string raw + ":" + pat
            else "s:" + string cid + ":" + string n + ":" + string raw
        // record the tid->cid mapping the first time a shape is allocated, so
        // `:?`/dispatch recover the class-id (covers classes, which the eager
        // record/union pass does not enumerate)
        let isNew = (dictTryFind st.Tids sk).IsNone
        let tid =
            if concrete then
                let refOffs = [ 0 .. n - 1 ] |> List.filter isRefSlot |> List.map (fun i -> HDR + 4 * i)
                gcTidRef st sk (HDR + 4 * n) refOffs
            else
                (if List.isEmpty genIdx then tagWhyNotConcrete <- tagWhyNotConcrete + 1
                 else tagWhyUnresolvedGen <- tagWhyUnresolvedGen + 1)
                (if System.Environment.GetEnvironmentVariable "FPP_SCANWHY" = "1" then
                    let what =
                        if cid = CID_TUPLE then "tuple"
                        elif cid = CID_LIST then "list"
                        elif cid < CID_FIRST_USER then "builtin:" + string cid
                        else (match dictTryFind classNameOfCid cid with Some nm -> nm | None -> "cid:" + string cid)
                    let kinds =
                        match refKinds with
                        | Some ks -> ks |> List.map (fun k -> match k with RKRef -> "r" | RKRaw -> "s" | RKGen -> "g") |> String.concat ""
                        | None -> "-"
                    eprintfn "SCANWHY %s n=%d kinds=%s in %s" what n kinds curFnDbg)
                gcTid st sk (HDR + 4 * n) FK_TAGGED (1 + raw)
        // built-in cids skip the tid->cid table, EXCEPT CID_LIST: $isBuiltinSeq
        // recovers a cons cell's class-id from it, so every FK_STRUCT cons variant
        // must map back to CID_LIST.
        if cid >= CID_FIRST_USER || cid = CID_LIST then vecAdd st.TidCid (tid, cid)
        let isConst e = match e with LConstW _ -> true | _ -> false
        let idx = slots |> List.mapi (fun i v -> i, v)
        // REF slots are live pointers: evaluate and push to the shadow stack
        // before the (collecting) alloc, pop back after. RAW non-const slots are
        // materialised into a temp before the alloc and stored after — a raw
        // scalar must NEVER reach the pointer-scanned shadow stack. Consts store
        // directly.
        let refIdx = idx |> List.filter (fun (i, v) -> isRefSlot i && not (isConst v))
        let rawIdx = idx |> List.filter (fun (i, v) -> not (isRefSlot i) && not (isConst v))
        let pushes = refIdx |> List.collect (fun (_, v) -> gcPushStmts v)
        let pops = refIdx |> List.rev |> List.collect (fun (i, _) -> gcPopInto (LGet (wReg b)) (HDR + 4 * i))
        let rawTemps = rawIdx |> List.map (fun (i, v) -> i, freshTmp ctx, v)
        let rawEvals = rawTemps |> List.map (fun (_, t, v) -> LSet (wReg t, v))
        let rawStores = rawTemps |> List.map (fun (i, t, _) -> LStore (W, LGet (wReg b), HDR + 4 * i, LGet (wReg t)))
        let consts = idx |> List.filter (fun (_, v) -> isConst v) |> List.map (fun (i, v) -> LStore (W, LGet (wReg b), HDR + 4 * i, v))
        LDo (rawEvals @ pushes @ [ LSet (wReg b, lowAllocSized ctx tid (HDR + 4 * n)) ] @ pops @ rawStores @ consts, LGet (wReg b))
    else
        let stores =
            LStore (W, LGet (wReg b), 0, LConstW cid)
            :: (slots |> List.mapi (fun i v -> LStore (W, LGet (wReg b), HDR + 4 * i, v)))
        LDo (LSet (wReg b, LAlloc (LConstW (HDR + 4 * n))) :: stores, LGet (wReg b))

// build an inline value-type record: items is (byte offset, store type, value
// type, isRef, value expr) per field. A SCALAR value rides a typed f64/i64/word
// local across the allocation (the GC never scans it); a REF pointer is pushed
// to the shadow stack across the alloc and popped into its slot (a constant word
// is stored directly, never scan-pushed). So a struct mixing scalars and refs
// builds with the scalars unboxed inline and every live pointer correctly rooted.
and private lowPodBuild (ctx : LowCtx) (name : string) (items : (int * LTy * LTy * bool * LExpr) list) : LExpr =
    let cid = cidRec ctx.LSt name
    let (podLayout, size, firstRefWord) = optGet (podOf ctx.LSt name)
    // an UNDECLARED (synthesized) name has no class id, so key its type-id by
    // the name — two different synthesized tuples must not share one tid
    let tidKey = if cid >= 0 then "inl:" + string cid else "inl@" + name
    lowPodBuildAt ctx tidKey cid podLayout size firstRefWord items

/// the same builder over an EXPLICIT layout — a union case brings its own
/// (its tid is keyed by the CASE, not by the class id its whole union shares).
/// The allocator's bump-pointer fast path, emitted INLINE: load hp, add the
/// size, compare against the limit, write the alloc-table byte(s) and the
/// header. `fpprt_alloc` is 85 instructions behind a cross-module call, and a
/// tree program spends a quarter of its time there; this is about fifteen.
///
/// Everything the write depends on is a compile-time constant because the SIZE
/// is: the granule count, and so whether the object's metadata takes one byte
/// (begin|end) or two (begin, and end at the last granule). If the collector is
/// not the one these constants describe, `$ahp`/`$alim` point at a pair of
/// words that fail the limit test for every size, and each allocation takes the
/// ordinary call — see fpprt_inline_hp_addr.
and private lowAllocSized (ctx : LowCtx) (tid : int) (size : int) : LExpr =
    let slow = LCall ("$fpalloc", [ LConstW tid ])
    if not gc || size <= 0 || size > 8192 then slow
    else
        let granules = (size + 15) / 16
        let rounded = granules * 16
        let hpR = freshTmp ctx
        let newR = freshTmp ctx
        let mR = freshTmp ctx
        let res = freshTmp ctx
        let meta =
            LSet (wReg mR,
                  LPrim (AddW, [ LPrim (AndW, [ LGet (wReg hpR); LConstW (0 - (4 * 1024 * 1024)) ])
                                 LPrim (ShrUW, [ LPrim (AndW, [ LGet (wReg hpR); LConstW (4 * 1024 * 1024 - 1) ]); LConstW 4 ]) ]))
            :: (if granules = 1 then [ LStore (I8, LGet (wReg mR), 0, LConstW 33) ]
                else [ LStore (I8, LGet (wReg mR), 0, LConstW 1)
                       LStore (I8, LGet (wReg mR), granules - 1, LConstW 32) ])
        LDo ([ LSet (wReg hpR, LLoad (W, LGetGlobal "$ahp", 0))
               LSet (wReg newR, LPrim (AddW, [ LGet (wReg hpR); LConstW rounded ]))
               LIf (LPrim (GtUW, [ LGet (wReg newR); LLoad (W, LGetGlobal "$alim", 0) ]),
                    [ LSet (wReg res, slow) ],
                    [ LStore (W, LGetGlobal "$ahp", 0, LGet (wReg newR)) ]
                    @ meta
                    @ [ LStore (W, LGet (wReg hpR), 0, LConstW ((tid * 2) + 1))
                        LSet (wReg res, LGet (wReg hpR)) ]) ],
             LGet (wReg res))

and private lowPodBuildAt (ctx : LowCtx) (tidKey : string) (cid : int) (podLayout : Dict<string, int * string>) (size : int) (firstRefWord : int) (items : (int * LTy * LTy * bool * LExpr) list) : LExpr =
    let bs = freshTmp ctx
    let alloc =
        if gc then lowAllocSized ctx (podTid ctx.LSt tidKey podLayout size firstRefWord) size
        else LAlloc (LConstW size)
    let hdr = if gc then [] else [ LStore (W, LGet (wReg bs), 0, LConstW cid) ]
    let scalars = items |> List.filter (fun (_, _, _, r, _) -> not r)
    let refs = items |> List.filter (fun (_, _, _, r, _) -> r)
    let svregs = scalars |> List.map (fun (_, _, vty, _, _) -> freshTmpT ctx vty)
    let scalarEvals = List.map2 (fun vr (_, _, vty, _, ve) -> LSet ({ Id = vr; RTy = vty }, ve)) svregs scalars
    let scalarStores = List.map2 (fun vr (off, sty, vty, _, _) -> LStore (sty, LGet (wReg bs), off, LGet { Id = vr; RTy = vty })) svregs scalars
    if gc then
        let isConst e = match e with LConstW _ -> true | _ -> false
        let refDyn = refs |> List.filter (fun (_, _, _, _, ve) -> not (isConst ve))
        let refCst = refs |> List.filter (fun (_, _, _, _, ve) -> isConst ve)
        let pushes = refDyn |> List.collect (fun (_, _, _, _, ve) -> gcPushStmts ve)
        let pops = refDyn |> List.rev |> List.collect (fun (off, _, _, _, _) -> gcPopInto (LGet (wReg bs)) off)
        let csts = refCst |> List.map (fun (off, _, _, _, ve) -> LStore (W, LGet (wReg bs), off, ve))
        LDo (scalarEvals @ pushes @ [ LSet (wReg bs, alloc) ] @ pops @ csts @ scalarStores, LGet (wReg bs))
    else
        let refStores = refs |> List.map (fun (off, _, _, _, ve) -> LStore (W, LGet (wReg bs), off, ve))
        LDo (scalarEvals @ [ LSet (wReg bs, alloc) ] @ hdr @ refStores @ scalarStores, LGet (wReg bs))

and private lowList (ctx : LowCtx) (xs : Expr list) : LExpr =
    match xs with
    | [] -> LConstW 0
    | x :: rest ->
        (match refKindOfElemC ctx x with
         | RKGen ->
             (match tyVarIdOfExpr x |> Option.bind (fun vid -> dictTryFind ctx.Witness vid) with
              | Some wreg -> lowGenericCons ctx (Some (LLoad (W, LGet (wReg wreg), 8))) (coreToLowE ctx x) (lowList ctx rest)
              // no witness: the element's own tag decides — see lowGenericCons
              // (GC only; the standalone module has no root table)
              | None when gc -> lowGenericCons ctx None (coreToLowE ctx x) (lowList ctx rest)
              | None -> lowObjR ctx CID_LIST 0 [ coreToLowE ctx x; lowList ctx rest ] (Some [ RKGen; RKRef ]) [])
         | k -> lowObjR ctx CID_LIST 0 [ coreToLowE ctx x; lowList ctx rest ] (Some [ k; RKRef ]) [])

// a boxed 64-bit payload: the class-id header then an 8-byte payload at HDR;
// the wide type on the LStore/LLoad picks f64/i64 access. GC: a no-ref STRUCT
// (size 12); fpprt writes the header, we store the payload at HDR.
and private lowBox64 (ctx : LowCtx) (shape : string) (cid : int) (ty : LTy) (v : LExpr) : LExpr =
    let b = freshTmp ctx
    let alloc =
        if gc then lowAllocSized ctx (gcTid ctx.LSt shape (HDR + 8) FK_STRUCT 0) (HDR + 8)
        else LAlloc (LConstW (HDR + 8))
    let hdr = if gc then [] else [ LStore (W, LGet (wReg b), 0, LConstW cid) ]
    LDo (LSet (wReg b, alloc) :: hdr @ [ LStore (ty, LGet (wReg b), HDR, v) ], LGet (wReg b))

and private lowBoxF (ctx : LowCtx) (fv : LExpr) : LExpr = lowBox64 ctx "f64" CID_FLOAT F64 fv

/// a boxed 32-bit scalar: header, then the word at HDR. Same shape as
/// lowBox64, four bytes instead of eight.
and private lowBoxW (ctx : LowCtx) (kind : int) (wv : LExpr) : LExpr =
    let b = freshTmp ctx
    let k = if kind >= 1 && kind <= 9 then kind else 1
    let alloc =
        if gc then lowAllocSized ctx (gcTid ctx.LSt ("w32k" + string k) (HDR + 4) FK_STRUCT 0) (HDR + 4)
        else LAlloc (LConstW (HDR + 4))
    let hdr = if gc then [] else [ LStore (W, LGet (wReg b), 0, LConstW (CID_BOX_BASE + k)) ]
    LDo (LSet (wReg b, alloc) :: hdr @ [ LStore (W, LGet (wReg b), HDR, wv) ], LGet (wReg b))

and private lowUnboxW (p : LExpr) : LExpr = LLoad (W, p, HDR)

/// Does a register appear anywhere in these statements / this expression?
/// The unbox peephole below elides a box whose ONLY consumer is the unbox, so
/// it has to prove the pointer is read nowhere else.
and private regInE (id : int) (e : LExpr) : bool =
    match e with
    | LGet r -> r.Id = id
    | LConstW _ | LConstL _ | LConstF _ | LGetGlobal _ -> false
    | LLoad (_, a, _) -> regInE id a
    | LPrim (_, xs) -> xs |> List.exists (regInE id)
    | LAlloc a -> regInE id a
    | LCall (_, xs) -> xs |> List.exists (regInE id)
    | LCallIndirect (_, f, xs) -> regInE id f || (xs |> List.exists (regInE id))
    | LCallIdx (_, ix, xs) -> regInE id ix || (xs |> List.exists (regInE id))
    | LTailCall (_, xs) -> xs |> List.exists (regInE id)
    | LDo (ss, v) -> (ss |> List.exists (regInS id)) || regInE id v

and private regInS (id : int) (st : LStmt) : bool =
    match st with
    | LStore (_, a, _, v) -> regInE id a || regInE id v
    | LMemFill (d, v, n) -> regInE id d || regInE id v || regInE id n
    | LSet (r, v) -> r.Id = id || regInE id v
    | LSetMany (rs, v) -> (rs |> List.exists (fun r -> r.Id = id)) || regInE id v
    | LSetGlobal (_, v) -> regInE id v
    | LEval v -> regInE id v
    | LCallVoidS (_, xs) -> xs |> List.exists (regInE id)
    | LIf (c, a, b) -> regInE id c || (a |> List.exists (regInS id)) || (b |> List.exists (regInS id))
    | LWhile (c, b) -> regInE id c || (b |> List.exists (regInS id))
    | LBlock (_, b) -> b |> List.exists (regInS id)
    | LBreakIf (_, c) -> regInE id c
    | LBreak _ | LTrap -> false
    | LReturn v -> regInE id v
    | LThrow v -> regInE id v
    | LTryStmt (b, r, x, hs) -> regInE id b || r.Id = id || x.Id = id || (hs |> List.exists (regInS id))

/// The general box-then-unbox cancellation: a box built inside this LDo whose
/// pointer is read by NOTHING but the unbox itself. The narrow form below
/// only sees a payload store in LAST position, which the RETURN path breaks —
/// a function answering a raw f64 ends with the shadow-stack pop after the
/// store, so every such return allocated a box and immediately read it back.
and private cancelBox (ty : LTy) (p : LExpr) : LExpr option =
    match p with
    | LDo (stmts0, LGet rb0) ->
        // the value may reach the tail through COPIES (`r11 = r10`) — the
        // scope-exit shape puts one between the box and the result. Follow
        // the chain, and drop the copies with the box.
        let copies = vecNew<int> ()
        let mutable rb = rb0
        let mutable go = true
        while go do
            go <- false
            let mutable at = -1
            let mutable src = None
            stmts0 |> List.iteri (fun i st ->
                match st with
                | LSet (r, LGet s2) when r.Id = rb.Id && at < 0 -> at <- i; src <- Some s2
                | _ -> ())
            match src with
            | Some s2 ->
                // the copy target must be written ONCE and read only here
                let others =
                    stmts0 |> List.mapi (fun i st -> i, st)
                           |> List.filter (fun (i, _) -> i <> at && not (List.contains i (vecToList copies)))
                           |> List.map snd
                if not (others |> List.exists (regInS rb.Id)) then
                    vecAdd copies at
                    rb <- s2
                    go <- true
            | None -> ()
        let stmts = stmts0 |> List.mapi (fun i st -> i, st)
                           |> List.filter (fun (i, _) -> not (List.contains i (vecToList copies)))
                           |> List.map snd
        cancelBoxIn ty stmts rb (fun rest v ->
            // the dropped copies never held anything but the box pointer
            LDo (rest, v))
    | _ -> None

and private cancelBoxIn (ty : LTy) (stmts : LStmt list) (rb : LReg) (mk : LStmt list -> LExpr -> LExpr) : LExpr option =
    match LDo (stmts, LGet rb) with
    | LDo (stmts, LGet rb) ->
        // the payload the box was given, and the two statements that built it
        let mutable payload = None
        let mutable allocAt = -1
        let mutable storeAt = -1
        stmts |> List.iteri (fun i st ->
            match st with
            | LSet (r, _) when r.Id = rb.Id && allocAt < 0 -> allocAt <- i
            | LStore (t, LGet r, off, v) when
                  r.Id = rb.Id && off = HDR && t = ty && storeAt < 0 && allocAt >= 0 ->
                storeAt <- i
                payload <- Some v
            | _ -> ())
        match payload with
        | Some v when allocAt >= 0 && storeAt > allocAt
                      // only a cheap, position-independent payload moves past
                      // the statements that followed the store
                      && (match v with LGet _ | LConstF _ | LConstL _ | LConstW _ -> true | _ -> false) ->
            let rest = stmts |> List.mapi (fun i st -> i, st)
                             |> List.filter (fun (i, _) -> i <> allocAt && i <> storeAt)
                             |> List.map snd
            if rest |> List.exists (regInS rb.Id) then None
            elif regInE rb.Id v then None
            else Some (mk rest v)
        | _ -> None
    | _ -> None

// box elimination: unbox(box(v)) is just v — a box built here (an LDo whose
// value is its own register and whose last store is the payload) is cancelled
// on the spot, so a float/int64 chain (a+b, arr.[i]+c) never materialises the
// intermediate heap box. Correct because the elided alloc is side-effect free.
and private lowUnboxF (p : LExpr) : LExpr =
    match p with
    // a box built here is (…stmts…; store payload) with the register as its
    // value — cancel to the payload. The load-into-an-f64-local-then-box shape
    // (LDo whose value is itself a box) needs the unbox pushed through the LDo,
    // so a `float[]` read in arithmetic reduces to the bare f64 load.
    | LDo (stmts, LGet rb) when (match List.tryLast stmts with Some (LStore (F64, LGet rb2, off, _)) -> rb2 = rb && off = HDR | _ -> false) ->
        (match List.tryLast stmts with Some (LStore (_, _, _, v)) -> v | _ -> LLoad (F64, p, HDR))
    | LDo (_, LGet _) when (cancelBox F64 p).IsSome -> (cancelBox F64 p).Value
    | LDo (stmts, tail) -> LDo (stmts, lowUnboxF tail)
    | _ -> LLoad (F64, p, HDR)

and private lowBoxI (ctx : LowCtx) (iv : LExpr) : LExpr = lowBox64 ctx "i64" CID_INT64 I64 iv

and private lowUnboxI (p : LExpr) : LExpr =
    match p with
    | LDo (stmts, LGet rb) when (match List.tryLast stmts with Some (LStore (I64, LGet rb2, off, _)) -> rb2 = rb && off = HDR | _ -> false) ->
        (match List.tryLast stmts with Some (LStore (_, _, _, v)) -> v | _ -> LLoad (I64, p, HDR))
    | LDo (_, LGet _) when (cancelBox I64 p).IsSome -> (cancelBox I64 p).Value
    | LDo (stmts, tail) -> LDo (stmts, lowUnboxI tail)
    | _ -> LLoad (I64, p, HDR)

// box/unbox picked by the flat-scalar type (F64 vs I64) — for locals/ABI, where
// only the 64-bit scalars are unboxed.
and private flatBox (ctx : LowCtx) (ty : LTy) (v : LExpr) : LExpr =
    match ty with
    | F64 -> lowBoxF ctx v
    // a float32 in a UNIFORM slot rides the ordinary float box, widened: the
    // widening is exact, so one box shape serves both and the runtime
    // comparator needs no new class id
    | F32 -> lowBoxF ctx (LPrim (PromF, [ v ]))
    | _ -> lowBoxI ctx v
and private flatUnbox (ty : LTy) (p : LExpr) : LExpr =
    match ty with
    | F64 -> lowUnboxF p
    | F32 -> demoteS (lowUnboxF p)
    | _ -> lowUnboxI p

/// f32 <- f64, with the promote/demote pair cancelled: `DemF (PromF x)` is
/// x exactly (widening a single loses nothing), so a value that never left
/// single precision costs no instructions at the boundary.
and private demoteS (e : LExpr) : LExpr =
    match e with
    | LPrim (PromF, [ inner ]) -> inner
    | LDo (stmts, tail) -> LDo (stmts, demoteS tail)
    | _ -> LPrim (DemF, [ e ])

// a raw packed slot value -> the uniform tagged word, per element KIND: a wide
// scalar boxes; a narrow int sign/zero-extends then tags; float32 widens its
// stored bits to the f64 a float rides in.
and private storBox (ctx : LowCtx) (k : string) (raw : LExpr) : LExpr =
    match k with
    | "float" | "double" -> lowBoxF ctx raw
    | "int64" | "uint64" -> lowBoxI ctx raw
    | "float32" | "single" -> lowBoxF ctx (LPrim (PromF, [ raw ]))
    | "sbyte" -> (LPrim (ShrSW, [ LPrim (ShlW, [ raw; LConstW 24 ]); LConstW 24 ]))
    | "int16" -> (LPrim (ShrSW, [ LPrim (ShlW, [ raw; LConstW 16 ]); LConstW 16 ]))
    | _ -> raw   // byte / uint16: the unsigned load already zero-extended; raw at rest
// the uniform tagged word -> the raw packed slot value (store8/store16 truncate,
// so a narrow int just needs its low bits untagged).
and private storUnbox (k : string) (word : LExpr) : LExpr =
    match k with
    | "float" | "double" -> lowUnboxF word
    | "int64" | "uint64" -> lowUnboxI word
    | "float32" | "single" -> LPrim (DemF, [ lowUnboxF word ])
    | _ -> word

// test `pat` against the value in register `scrutReg`; produce statements that
// LBreak to `fail` on mismatch and bind pattern variables on the matching
// path. Sub-values load into fresh registers — again no scratch pool.
and private lowPatTest (ctx : LowCtx) (scrutReg : int) (fail : string) (pat : Pat) : LStmt list =
    let st = ctx.LSt
    let sc = LGet (wReg scrutReg)
    match pat with
    | PWild -> []
    | PVar (v, _) -> [ LSet (wReg (freshReg ctx (key v)), sc) ]
    // `:? int as i` binds the INT, not the box carrying it — and the test has
    // to run FIRST, since unboxing a value that is not a box reads rubbish
    | PAs (PTypeTest tn, v, _) when boxedScalarName (if tn.Contains "$<" then tn.Substring (0, tn.IndexOf "$<") else tn) ->
        lowPatTest ctx scrutReg fail (PTypeTest tn)
        @ [ LSet (wReg (freshReg ctx (key v)), lowUnboxW sc) ]
    | PAs (p, v, _) -> LSet (wReg (freshReg ctx (key v)), sc) :: lowPatTest ctx scrutReg fail p
    // an INT64 literal pattern (`0L`, `9223372036854775807L`) tests a BOXED
    // payload: compared as a word it tested the pointer against the truncated
    // constant and matched nothing at all
    | PLit (LInt s) when
            strLen s > 1 && (let c = charAt s (strLen s - 1) in c = 'L' || c = 'l') ->
        let digits =
            let mutable cut = strLen s
            while cut > 1 && (let c = charAt s (cut - 1) in c = 'L' || c = 'l' || c = 'u' || c = 'U') do
                cut <- cut - 1
            substr s 0 cut
        [ LBreakIf (fail, LPrim (NeL, [ lowUnboxI sc; LConstL (parseI64Lit digits) ])) ]
    | PLit (LInt s) -> [ LBreakIf (fail, LPrim (NeW, [ sc; LConstW (parseI32Lit s) ])) ]
    | PLit (LBool b) -> [ LBreakIf (fail, LPrim (NeW, [ sc; LConstW (if b then 1 else 0) ])) ]
    | PLit LUnit -> []
    // an enum case pattern is a raw integer compare — no heap object to tag-test
    | PCtor (case, _, []) when (dictTryFind ctx.LSt.EnumConst case).IsSome ->
        [ LBreakIf (fail, LPrim (NeW, [ sc; LConstW (optGet (dictTryFind ctx.LSt.EnumConst case)) ])) ]
    | PCtor (case, _, subs) ->
        // a MISSING case is not tag 0: that silently made two arms of one match
        // test the same tag, so a value with any other tag matched NEITHER and
        // fell into the match's `unreachable`
        let tag =
            match dictTryFind st.UnionTag case with
            | Some t -> t
            | None ->
                vecAdd st.Warnings ("union case with no tag: " + case)
                0
        // a union case is [cid/tid][tag][payload…]. A union's cases do not all
        // share one class-id: they land in several groups, and the tag is
        // numbered PER GROUP, so two cases in different groups can carry the
        // same tag — the `Type` union's `TFun` and `TApp` both come out tag 2
        // (headers 225 vs 227), and a tag-only test then reads a `TFun` as a
        // `TApp`. Test the class-id too whenever the case is a real user union.
        let cid = cidCase st case
        let cidTest =
            if cid >= CID_FIRST_USER && not (caseTagUnique st case) then
                [ LBreakIf (fail, LPrim (NeW, [ lowHeaderCid (wReg scrutReg); LConstW cid ])) ]
            else []
        let tagTest = LBreakIf (fail, LPrim (NeW, [ LLoad (W, sc, HDR); LConstW tag ]))
        // an INLINE payload reads each slot at its own width. A binder over a
        // wide slot becomes a TYPED local (VarScalar), so the value never
        // takes a box on the way out of the match either.
        match casePodOf st case with
        | Some (layout, _, _) ->
            // INLINE payload. A multi-field case's payload is ONE sub-pattern
            // — the tuple it is declared as — so its elements are the slot
            // patterns; a binder over the payload as a WHOLE is the only shape
            // that still needs the tuple built.
            let nslots = (List.length (dictPairs layout)) - 1
            let slotPats =
                if List.length subs = nslots then Some subs
                else
                    match subs with
                    | [ PTuple ps ] when List.length ps = nslots -> Some ps
                    | _ -> None
            let slotOf (i : int) = optGet (dictTryFind layout ("Item" + string (i + 1)))
            let readSlot (i : int) : LExpr =
                let (off, kind) = slotOf i
                match storLTy kind with
                | Some (sty, _) ->
                    let vty = storValTy sty
                    let fv = freshTmpT ctx vty
                    LDo ([ LSet ({ Id = fv; RTy = vty }, LLoad (sty, sc, off)) ], storBox ctx kind (LGet { Id = fv; RTy = vty }))
                | None -> LLoad (W, sc, off)
            match slotPats with
            | Some ps ->
                cidTest @ tagTest :: List.concat (ps |> List.mapi (fun i sub ->
                    let (off, kind) = slotOf i
                    match storLTy kind, sub with
                    // the binder takes the slot's own machine type only when
                    // its OWN scheme agrees: an or-pattern binder is typed `?`
                    // and rides the conditional-rooting path as a word
                    | Some (sty, _), PVar (v, sch) when
                            (match storValTy sty with F64 | I64 -> true | _ -> false)
                            && scalarLTy sch.Body = Some (storValTy sty) ->
                        let vty = storValTy sty
                        let id = freshReg ctx (key v)
                        vecSet ctx.RegTys id vty
                        dictSet ctx.VarScalar (key v) vty
                        [ LSet ({ Id = id; RTy = vty }, LLoad (sty, sc, off)) ]
                    | _ ->
                        let t = freshTmp ctx
                        LSet (wReg t, readSlot i) :: lowPatTest ctx t fail sub))
            | None when List.length subs = 1 && nslots > 1 ->
                // the payload is bound WHOLE (`| Rect pair ->`): materialise
                // the tuple the flat slots stand for, then match against it
                let elems = List.init nslots readSlot
                let t = freshTmp ctx
                cidTest @ tagTest
                :: [ LSet (wReg t, lowObjR ctx CID_TUPLE 0 elems None []) ]
                @ List.concat (subs |> List.map (fun sub -> lowPatTest ctx t fail sub))
            | None -> cidTest @ [ tagTest ]
        | _ ->
        cidTest @ tagTest :: List.concat (subs |> List.mapi (fun i sub ->
            let t = freshTmp ctx
            LSet (wReg t, LLoad (W, sc, HDR + 4 * (i + 1))) :: lowPatTest ctx t fail sub))
    | PTuple subs ->
        List.concat (subs |> List.mapi (fun i sub ->
            let t = freshTmp ctx
            LSet (wReg t, LLoad (W, sc, HDR + 4 * i)) :: lowPatTest ctx t fail sub))
    | PCons (h, tl) ->
        let th = freshTmp ctx
        let tt = freshTmp ctx
        LBreakIf (fail, LPrim (EqW, [ sc; LConstW 0 ]))
        :: (LSet (wReg th, LLoad (W, sc, HDR)) :: lowPatTest ctx th fail h)
        @ (LSet (wReg tt, LLoad (W, sc, HDR + 4)) :: lowPatTest ctx tt fail tl)
    // `[| p; q |]`: an array of exactly that LENGTH whose elements match. The
    // element kind (recorded by inference, carried like EIndex's) says how
    // wide a slot is and how to read it — a packed float array holds raw f64s,
    // a reference array holds words, a POD-record array holds inline structs.
    | PArrLit (kind, ps) ->
        let n = List.length ps
        let lenOk = [ LBreakIf (fail, LPrim (EqW, [ sc; LConstW 0 ]))
                      LBreakIf (fail, LPrim (NeW, [ LLoad (W, sc, HDR); LConstW n ])) ]
        let ar = freshTmp ctx
        let elemAt (i : int) : LStmt list =
            let er = freshTmp ctx
            let baseP = LGet (wReg ar)
            let load =
                match podArrOf st kind with
                | Some (layout, stride) ->
                    // an inline STRUCT element: rebuild it, the way an index
                    // expression does, and match against the value
                    let order = match dictTryFind st.RecFields kind with Some o -> o | None -> []
                    let elemBase = LPrim (AddW, [ baseP; LConstW (stride * i) ])
                    let items =
                        order |> List.map (fun fnm ->
                            let (off, fk) = optGet (dictTryFind layout fnm)
                            let (sty, _) = optGet (storLTy fk)
                            (off, sty, storValTy sty, false, LLoad (sty, elemBase, ARRHDR + off - HDR)))
                    lowPodBuild ctx kind items
                | None ->
                    match storLTy kind with
                    | Some (F64, w) -> lowBoxF ctx (LLoad (F64, baseP, ARRHDR + w * i))
                    | Some (I64, w) -> lowBoxI ctx (LLoad (I64, baseP, ARRHDR + w * i))
                    | Some (sty, w) -> LLoad (sty, baseP, ARRHDR + w * i)
                    | None -> LLoad (W, baseP, ARRHDR + 4 * i)
            LSet (wReg er, load) :: lowPatTest ctx er fail (List.item i ps)
        (LSet (wReg ar, sc) :: lenOk) @ (List.collect elemAt [ 0 .. n - 1 ])
    // `p1 & p2`: both tests run against the SAME scrutinee, in order
    | PAnd (a, b) -> lowPatTest ctx scrutReg fail a @ lowPatTest ctx scrutReg fail b
    | PListLit [] -> [ LBreakIf (fail, LPrim (NeW, [ sc; LConstW 0 ])) ]
    | PListLit (x :: rest) ->
        // an exact list literal [a; b; …] is a :: b :: … :: []
        lowPatTest ctx scrutReg fail (PCons (x, PListLit rest))
    | PLit (LChar raw) -> [ LBreakIf (fail, LPrim (NeW, [ sc; LConstW (Fpp.Backend.StrLit.charCode raw) ])) ]
    | PLit LNull -> [ LBreakIf (fail, LPrim (NeW, [ sc; LConstW 0 ])) ]
    | PLit (LFloat s) -> [ LBreakIf (fail, LPrim (NeF, [ lowUnboxF sc; LConstF (parseFloatLit s) ])) ]
    | PLit (LString raw) ->
        // a string pattern is a value compare: $streq returns 1 when equal
        [ LBreakIf (fail, LPrim (EqW, [ LCall ("$streq", [ sc; lowStrConst st raw ]); LConstW 0 ])) ]
    | POr alts ->
        // try each alternative in its own block; a match breaks past the rest
        // to $por, a mismatch falls to the next. All alternatives bind the same
        // identities, and freshReg's per-VarId reuse makes their slots agree.
        let n = List.length alts
        let nonLast =
            alts |> List.mapi (fun j alt -> j, alt) |> List.filter (fun (j, _) -> j < n - 1)
            |> List.map (fun (_, alt) -> LBlock ("$palt", lowPatTest ctx scrutReg "$palt" alt @ [ LBreak "$por" ]))
        let last = match List.rev alts with a :: _ -> lowPatTest ctx scrutReg fail a | [] -> []
        [ LBlock ("$por", nonLast @ last) ]
    | PTypeTest tn -> [ LBreakIf (fail, LPrim (EqW, [ lowTypeTest ctx tn sc; LConstW 0 ])) ]
    | _ -> [ LTrap ]

// the raw STORAGE a variable occupies: a local/param register, an env slot (in
// a lifted lambda body), or a module global. For a cell var this content is the
// CELL POINTER; for an ordinary var it is the value itself.
/// a runtime call whose operands are refs: root every operand across the
/// LATER operands' (possibly allocating) evaluations — operand-stack values
/// and plain registers are invisible to the collector. The generalized `+t`
/// shape; tagged scalars are scan-safe, so uniform args root unconditionally.
and private lowCallR (ctx : LowCtx) (fn : string) (args : Expr list) : LExpr =
    let n = List.length args
    if not gc || n <= 1 then LCall (fn, args |> List.map (coreToLowE ctx))
    else
        let regs = args |> List.map (fun _ -> freshTmp ctx)
        let pairs = List.zip args regs
        let head = List.truncate (n - 1) pairs
        let lastA, lastR = List.item (n - 1) pairs
        LDo ((head |> List.map (fun (a, _) -> LCallVoidS ("$spush", [ coreToLowE ctx a ])))
             @ [ LSet (wReg lastR, coreToLowE ctx lastA) ]
             @ (head |> List.rev |> List.map (fun (_, r) -> LSet (wReg r, LCall ("$spop", [])))),
             LCall (fn, regs |> List.map (fun r -> LGet (wReg r))))

/// FPP_CONSCHECK debug: validate a LOADED ref-looking value at the READ —
/// a stale env/slot/register edge traps HERE, the reader in the backtrace,
/// after naming the variable and site on stderr
and private chkReadE (ctx : LowCtx) (tag : string) (e : LExpr) : LExpr =
    if consCheckOn () then
        let t = freshTmp ctx
        chkSite <- chkSite + 1
        let site = chkSite
        eprintfn "CCHKSITE %d = %s in %s" site tag curFnDbg
        let fail =
            [ LCallVoidS ("$eprints", [ LCall ("$str_of_int", [ LConstW site ]) ])
              LTrap ]
        LDo ([ LSet (wReg t, e)
               LIf (LPrim (EqW, [ LPrim (AndW, [ LGet (wReg t); LConstW 1 ]); LConstW 0 ]),
                    [ LIf (LPrim (NeW, [ LGet (wReg t); LConstW 0 ]),
                           [ LIf (LPrim (EqW, [ LCall ("$fpdbglive", [ LGet (wReg t) ]); LConstW 0 ]), fail, []) ], []) ], []) ],
             LGet (wReg t))
    else e

and private lowVarStore (ctx : LowCtx) (k : string) : LExpr =
    let st = ctx.LSt
    match dictTryFind ctx.StructVars k with
    // the WHOLE value of a by-value struct: build the object here. This is
    // the only place a struct costs an allocation, and it is the same place
    // .NET boxes one — crossing into code that wants a uniform value.
    // ... and only when every field IS a scalar slot. A field that is itself
    // a struct has no `storLTy`, and rebuilding read it as one anyway: the
    // compiler died with "optGet: None" rather than compiling the program.
    // Nested structs are exactly what a Box/Range is (`{ Min : V; Max : V }`),
    // so every `fun` inside one of their members crashed the build. Declining
    // here falls through to the general path, which is slower and correct.
    // Rebuilt from the FLATTENED leaves, not the top-level fields. A field
    // that is itself a struct has no scalar `storLTy`, and reading it as one
    // killed the compiler with "optGet: None" — so every `fun` inside a
    // member of a nested struct (a Box is `{ Min : V; Max : V }`) crashed the
    // build. `structAbiOf` already walks into inner structs and is what
    // `fmap` is keyed by, dotted names and absolute offsets included.
    | Some (tn, fmap) when tn <> "" && (podOf st tn).IsSome && (structAbiOf st tn).IsSome ->
        let (layout, size, firstRefWord) = optGet (podOf st tn)
        let items =
            optGet (structAbiOf st tn)
            |> List.map (fun (fn, off, vty, kind) ->
                let (sty, _) = optGet (storLTy kind)
                let r = match dictTryFind fmap fn with Some r -> r | None -> 0
                (off, sty, vty, false, LGet { Id = r; RTy = vty }))
        (let c = cidRec st tn in lowPodBuildAt ctx (if c >= 0 then "inl:" + string c else "inl@" + tn) c layout size firstRefWord items)
    | _ ->
    match dictTryFind ctx.Slotted k with
    | Some addr -> chkReadE ctx ("slot:" + k) (LLoad (W, addr, 0))   // a shadow-stack-rooted ref local: read the current (post-GC) value
    | None ->
    match dictTryFind ctx.Regs k with
    | Some id -> chkReadE ctx ("reg:" + k) (LGet (wReg id))
    | None ->
        match dictTryFind st.Captures k with
        | Some slot when ctx.EnvReg >= 0 ->
            // read the env through its rooted slot when the body roots it, so a
            // GC that relocated the env mid-body is reflected; else the wasm-local.
            let envPtr = chkReadE ctx ("envp:" + k) (match ctx.EnvAddr with Some a -> LLoad (W, a, 0) | None -> LGet (wReg ctx.EnvReg))
            chkReadE ctx ("env:" + k) (LLoad (W, envPtr, HDR + 8 + 4 * slot))
        | _ ->
            match st.Globals |> dictPairs |> List.tryFind (fun (gk, _) -> gk = k) with
            | Some _ ->
                let g = uniqueName "$g" k
                (match dictTryFind globalStructTy g, dictTryFind globalScalarTy g with
                 // the WHOLE value of a by-value struct global: build an object
                 // from the field globals (the one place it costs anything)
                 | Some tn, _ when (podOf st tn).IsSome ->
                     let (layout, size, firstRefWord) = optGet (podOf st tn)
                     let items =
                         optGet (structAbiOf st tn)
                         |> List.map (fun (fn2, off, vty, kind) ->
                             let (sty, _) = optGet (storLTy kind)
                             (off, sty, vty, false, LGetGlobal (g + "$" + fn2)))
                     (let c = cidRec st tn in lowPodBuildAt ctx (if c >= 0 then "inl:" + string c else "inl@" + tn) c layout size firstRefWord items)
                 | _, Some ty -> flatBox ctx ty (LGetGlobal g)
                 | _, None -> LGetGlobal g)
            | None -> err st ("wasm-linear LowIR: unresolved variable " + k + " name=" + (match dictTryFind nameOf k with Some n -> n | None -> "?")); lowInt 0

// the initial value a shouldSlot binder's shadow-stack slot holds: for a cell
// var the CELL itself (the heap box around the rhs — its pointer is what the
// slot roots and reads dereference), else the rhs value. Mirrors lowLetBind's
// cell-kind resolution.
/// A STRUCT THE REGISTERS CANNOT HOLD IS STILL A STRUCT.
///
/// `structAbiOf` refuses a struct with a REFERENCE field — those cannot ride
/// the by-value ABI, which passes leaves in registers. But refusing that ABI
/// is not the same as being a reference type, and the binding then copied the
/// POINTER: `let q = r` aliased for `{ Name : string; K : int }`, and mutating
/// `r` afterwards changed `q`. Reading one out of an array aliased the element.
/// F# copies, and so did the C backend — which is why only its gates saw this.
///
/// The copy is the one a nested-field read already performs: the leaves out
/// into a fresh instance.
and private structCopyTyOf (st : St) (sch : Scheme) (rhs : Expr) : string option =
    let isCopyable (n : string) =
        n <> "" && (dictTryFind st.RecFieldTys n).IsSome && (structAbiOf st n).IsNone
        && (podOf st n).IsSome
    let ofTy (t : Type) = match prune t with TCon (_, _) -> typeConName (prune t) | _ -> ""
    // the binder's own type first — but a `let` with no annotation carries the
    // anonymous `?`, so the RIGHT-HAND SIDE has to name it: an array index
    // carries its element type, and a variable has its recorded binder type.
    let fromRhs () =
        match rhs with
        | EIndex (ek, _, _) -> ek
        | EVar (sv, s2) | EVarI (sv, s2, _) ->
            let a = ofTy s2.Body
            if a <> "" then a
            else (match dictTryFind st.BinderTys (key sv) with Some t -> ofTy t | None -> "")
        | EField (_, fname, owner) ->
            (match dictTryFind st.RecFieldTypes owner with
             | Some fs -> (match fs |> List.tryPick (fun (n2, t2) -> if n2 = fname then Some t2 else None) with
                           | Some t2 -> t2
                           | None -> "")
             | None -> "")
        | _ -> ""
    let a = ofTy sch.Body
    if isCopyable a then Some a
    else (let b = fromRhs () in if isCopyable b then Some b else None)

/// the COPY itself: the struct's leaves out into a fresh instance
and private lowStructCopyE (ctx : LowCtx) (tn : string) (src : Expr) : LExpr =
    let (layout, _, _) = optGet (podOf ctx.LSt tn)
    let br = freshTmp ctx
    let items =
        podLayoutLeaves ctx.LSt layout |> List.map (fun (ioff, ity) ->
            let (isty, vty, isRef) = podLeafTy ity
            (ioff, isty, vty, isRef, LLoad (isty, LGet (wReg br), ioff)))
    LDo ([ LSet (wReg br, coreToLowE ctx src) ], lowPodBuild ctx tn items)

/// the value a binder receives: a struct is COPIED, everything else is itself
and private lowBindValue (ctx : LowCtx) (sch : Scheme) (rhs : Expr) : LExpr =
    match structCopyTyOf ctx.LSt sch rhs with
    | Some tn -> lowStructCopyE ctx tn rhs
    | None -> coreToLowE ctx rhs

/// A MODULE-LEVEL binder wants the same copy, and its initialiser is lowered
/// through a different path entirely — so the request travels as a marker the
/// expression lowering understands, rather than as a fourth copy of the rule.
and private structCopyMark (st : St) (sch : Scheme) (rhs : Expr) : Expr =
    match structCopyTyOf st sch rhs with
    | Some tn -> EApp (EUnknown ("$structcopy:" + tn), [ rhs ])
    | None -> rhs

and private lowSlotInit (ctx : LowCtx) (v : VarId) (sch : Scheme) (rhs : Expr) : LExpr =
    let k = key v
    if (dictTryFind ctx.LSt.CellVars k).IsSome then
        // THE ANONYMOUS `?` IS NOT A REFERENCE TYPE — it is no type at all. A
        // `let mutable` desugar records none, and `refKindOfTy` saw a TCon that
        // is not a raw scalar NAME and answered "pointer", so the cell took the
        // SCANNED shape and a raw int went into it. The collector then follows
        // that int as a pointer, at the next collection, in another function
        // entirely: `BADFIELD tid=cell kind=tagged val=0x64`.
        //
        // With no declared type the INITIALISER decides, which is sound for the
        // same reason it is at `lowLetBind`: the binder has one type, so every
        // later assignment to it has the initialiser's kind.
        let ck =
            match prune sch.Body with
            | TCon ("?", _) -> refKindOfExpr rhs
            | _ -> match refKindOfTy sch.Body with RKGen -> refKindOfExpr rhs | kk -> kk
        // A SCANNED CELL HOLDING A RAW SCALAR is the crash the collector's
        // BADFIELD check reports, hours later and somewhere else. The cell's
        // kind comes from its DECLARED type; if the initialiser is a raw
        // scalar and the declared type says "pointer", they disagree here,
        // where the function is still named.
        (if System.Environment.GetEnvironmentVariable "FPP_CELLCHK" = "1"
            && ck = RKRef && refKindOfExpr rhs = RKRaw then
            eprintfn "CELLMISMATCH in %s: declared=%s says REF, initialiser is RAW (%s)"
                curFnDbg (typeString (prune sch.Body)) (rawScalarNameOfExpr rhs))
        dictSet ctx.LSt.CellKind k ck
        // a still-generic cell with the element WITNESS in scope selects its
        // tid at runtime: raw 'a -> unscanned cell$s, ref 'a -> scanned cell
        (if System.Environment.GetEnvironmentVariable "FPP_CELLDBG" = "1" then
            eprintfn "CELLMK in %s ty=%s kind=%A wit=%b" curFnDbg (typeString (prune sch.Body)) ck
                ((match prune sch.Body with TVar tv -> dictTryFind ctx.Witness tv.Id | _ -> None)).IsSome)
        match ck, (match prune sch.Body with TVar tv -> dictTryFind ctx.Witness tv.Id | _ -> None) with
        | RKGen, Some wreg when gc -> lowMkCellW ctx (LGet (wReg wreg)) (coreToLowE ctx rhs)
        | _ -> lowMkCell ctx ck (coreToLowE ctx rhs)
    else lowBindValue ctx sch rhs

// bind a local `let`: a monomorphic scalar rides unboxed in a typed local
// (recorded in VarScalar, read/captured through a re-box), everything else a
// tagged word — wrapped in a cell when captured-and-mutable.
/// A field access that names a SCALAR LEAF of a by-value struct expression:
/// the base expression, the struct type it has, and the dotted leaf path.
/// `(nest v).Max.X` is one access to the leaf "Max.X" of a B2, not two
/// accesses through an intermediate object — reading it as two makes the
/// nested struct a heap value. A base that is a VARIABLE or a GLOBAL has its
/// own arms (its leaves are already registers or globals), so those are left
/// alone here.
and private structLeafOf (st : St) (e : Expr) : (Expr * string * string) option =
    let rec peel (x : Expr) (acc : string list) : (Expr * string * string) option =
        match x with
        | EField (inner, fn, ow) ->
            (match inner with
             | EField (_, _, _) -> peel inner (fn :: acc)
             | EVar _ | EVarI _ -> None
             | _ when ow <> "" -> Some (inner, ow, String.concat "." (fn :: acc))
             | _ -> None)
        | _ -> None
    match peel e [] with
    | Some (base_, owner, path) ->
        (match structAbiOf st owner with
         | Some leaves ->
             if leaves |> List.exists (fun (fn2, _, _, k2) -> fn2 = path && (storLTy k2).IsSome)
             then Some (base_, owner, path) else None
         | None -> None)
    | None -> None

/// a dotted leaf path, split into its segments
and private splitDots (s : string) : string list =
    let acc = vecNew<string> ()
    let mutable start = 0
    for i in 0 .. strLen s - 1 do
        if s.[i] = '.' then
            vecAdd acc (s.Substring (start, i - start))
            start <- i + 1
    vecAdd acc (s.Substring (start, strLen s - start))
    vecToList acc

/// the expression a literal supplies for a leaf path, walking nested literals
and private litLeaf (flds : (string * Expr) list) (path : string list) : Expr option =
    match path with
    | [] -> None
    | [ p ] -> flds |> List.tryPick (fun (n, e) -> if n = p then Some e else None)
    | p :: rest ->
        (match flds |> List.tryPick (fun (n, e) -> if n = p then Some e else None) with
         | Some (ERecord (_, inner)) -> litLeaf inner rest
         | _ -> None)

/// the literal a struct expression really is, with the `let`s that pre-evaluate
/// its fields peeled off — SYNTACTICALLY, so this can guard the literal path
/// before anything is emitted. A nested literal whose own fields are computed
/// (`{ Min = { X = if .. then .. else ..; .. } }`) reaches here as ELet-wrapped
/// and read as "a value, not a literal", which sent every such construction
/// through the heap.
and private peelLit (e : Expr) : Expr =
    match e with
    | ELet (false, _, _, _, body) -> peelLit body
    | ESeq xs when not (List.isEmpty xs) -> peelLit (List.item (List.length xs - 1) xs)
    | ERecord (rn, fs) -> ERecord (rn, fs |> List.map (fun (n, fe) -> n, peelLit fe))
    | _ -> e

/// the same peel, EMITTING the bindings it strips. Only run once the shape
/// above has confirmed the literal path applies, so nothing is emitted twice.
and private peelLitEmit (ctx : LowCtx) (pre : Vec<LStmt>) (e : Expr) : Expr =
    match e with
    | ELet (false, lv, lsch, lrhs, body) ->
        vecAdd pre (lowLetBind ctx lv lsch lrhs)
        peelLitEmit ctx pre body
    | ESeq xs when not (List.isEmpty xs) ->
        let n = List.length xs
        List.iteri (fun i y -> if i < n - 1 then for s in coreToLowS ctx y do vecAdd pre s) xs
        peelLitEmit ctx pre (List.item (n - 1) xs)
    | ERecord (rn, fs) -> ERecord (rn, fs |> List.map (fun (n, fe) -> n, peelLitEmit ctx pre fe))
    | _ -> e

/// every leaf this literal must fill is reachable — as a nested literal, or as
/// a by-value struct VARIABLE already living in field registers. The second is
/// the shape Core actually produces: `{ B | Min = { X = a; Y = b }; ... }` is
/// lifted to `let _rf0 = { X = a; Y = b } in { B | Min = _rf0; ... }`, so the
/// literal walk met a variable, gave up, and every nested-struct construction
/// went through the heap — the whole cost of a Box3d returned from a member.
and private litLeafOk (ctx : LowCtx) (flds : (string * Expr) list) (path : string list) : bool =
    match path with
    | [] -> false
    | [ p ] -> flds |> List.exists (fun (n, _) -> n = p)
    | p :: rest ->
        (match flds |> List.tryPick (fun (n, e) -> if n = p then Some e else None) with
         | Some (ERecord (_, inner)) -> litLeafOk ctx inner rest
         | Some (EVar (sv, _)) | Some (EVarI (sv, _, _)) ->
             (match dictTryFind ctx.StructVars (key sv) with
              | Some (_, fmap) -> (dictTryFind fmap (String.concat "." rest)).IsSome
              | None -> false)
         | _ -> false)

/// the raw value for one leaf, under the same two shapes
and private litLeafRaw (ctx : LowCtx) (flds : (string * Expr) list) (path : string list) (vty : LTy) (kind : string) : LExpr option =
    match path with
    | [] -> None
    | [ p ] ->
        (match flds |> List.tryPick (fun (n, e) -> if n = p then Some e else None) with
         | Some e2 -> Some (storUnbox kind (coreToLowE ctx e2))
         | None -> None)
    | p :: rest ->
        (match flds |> List.tryPick (fun (n, e) -> if n = p then Some e else None) with
         | Some (ERecord (_, inner)) -> litLeafRaw ctx inner rest vty kind
         | Some (EVar (sv, _)) | Some (EVarI (sv, _, _)) ->
             (match dictTryFind ctx.StructVars (key sv) with
              | Some (_, fmap) ->
                  (match dictTryFind fmap (String.concat "." rest) with
                   | Some r -> Some (LGet { Id = r; RTy = vty })
                   | None -> None)
              | None -> None)
         | _ -> None)

and private litLeavesOk (ctx : LowCtx) (flds : (string * Expr) list) (fields : (string * int * LTy * string) list) : bool =
    fields |> List.forall (fun (fn, _, _, _) ->
        let path = splitDots fn
        List.length path = 1 || litLeafOk ctx flds path)

/// bind a BY-VALUE struct into field registers, and fill them from the rhs
/// without ever building an object when the rhs is a literal or another
/// by-value struct
and private lowStructBind (ctx : LowCtx) (k : string) (tn : string) (rhs : Expr) : LStmt list =

    let st = ctx.LSt
    let fields = optGet (structAbiOf st tn)
    let fmap =
        match dictTryFind ctx.StructVars k with
        | Some (_, m) -> m
        | None ->
            let m = dictNew<string, int> ()
            for fn, _, vty, _ in fields do dictSet m fn (freshTmpT ctx vty)
            dictSet ctx.StructVars k (tn, m)
            m
    let regOfField (fn : string) (vty : LTy) = { Id = (match dictTryFind fmap fn with Some r -> r | None -> 0); RTy = vty }
    match rhs with
    // the literal is usually reached through the lets that pre-evaluate its
    // fields: bind those, then keep looking for the record
    | ELet (false, lv, lsch, lrhs, lbody) ->
        lowLetBind ctx lv lsch lrhs :: lowStructBind ctx k tn lbody
    | ESeq xs when not (List.isEmpty xs) ->
        let rec split (ys : Expr list) : LStmt list =
            match ys with
            | [ last ] -> lowStructBind ctx k tn last
            | y :: more -> coreToLowS ctx y @ split more
            | [] -> []
        split xs
    // a leaf's value is reached by walking the literal's NESTED literals:
    // `{ Lo = { PX = 1.0 } }` fills the register named "Lo.PX"
    | ERecord (rn, _) when
            (rn = tn || (structAbiOf st rn).IsSome)
            && (match peelLit rhs with ERecord (_, fs2) -> litLeavesOk ctx fs2 fields | _ -> false) ->
        let pre = vecNew<LStmt> ()
        let fs = match peelLitEmit ctx pre rhs with ERecord (_, fs2) -> fs2 | _ -> []
        vecToList pre
        @ (fields |> List.map (fun (fn, _, vty, kind) ->
                let raw =
                    match litLeafRaw ctx fs (splitDots fn) vty kind with
                    | Some e2 -> e2
                    | None -> zeroOfTy vty
                LSet (regOfField fn vty, raw)))
    // a by-value struct GLOBAL keeps its fields in per-field globals — read
    // those. A single FIELD of one was already a global read; the whole value
    // was not, so passing one by value rebuilt the object on the heap and the
    // caller read it straight back, once per call. That is what the loop over
    // a module-level `Box3d.Invalid` paid.
    | (EVar (sv, _) | EVarI (sv, _, _)) when
            (dictTryFind ctx.LSt.Globals (key sv)).IsSome
            && (dictTryFind globalStructTy (uniqueName "$g" (key sv))).IsSome ->
        let g = uniqueName "$g" (key sv)
        fields |> List.map (fun (fn, _, vty, _) ->
            LSet (regOfField fn vty, LGetGlobal (g + "$" + fn)))
    // an ELEMENT of a POD array. The element is raw bytes inside the array, so
    // its leaves load straight into the field registers — the generic EIndex
    // path builds an OBJECT for it, which is right for a one-value context and
    // pure waste here. `let p = pts.[i]` and `f pts.[i]` each cost 32 bytes on
    // the heap per iteration before this, which is what made a struct loop
    // allocate 20M times and run 4.7x the same loop written in C.
    | EIndex (ek, arr, ix) when ek = tn && (podArrOf st ek).IsSome ->
        let (_, stride) = optGet (podArrOf st ek)
        let ar = freshTmp ctx
        let ir = freshTmp ctx
        let elemBase = LPrim (AddW, [ LGet (wReg ar); LPrim (MulW, [ LGet (wReg ir); LConstW stride ]) ])
        [ LSet (wReg ar, coreToLowE ctx arr); LSet (wReg ir, coreToLowE ctx ix) ]
        @ boundsGuard ctx rhs ar ir
        @ (fields |> List.map (fun (fn, off, vty, kind) ->
                let (sty, _) = optGet (storLTy kind)
                LSet (regOfField fn vty, LLoad (sty, elemBase, ARRHDR + off - HDR))))
    | (EVar (sv, _) | EVarI (sv, _, _)) when (dictTryFind ctx.StructVars (key sv)).IsSome ->
        let (_, srcMap) = optGet (dictTryFind ctx.StructVars (key sv))
        fields |> List.map (fun (fn, _, vty, _) ->
            let sr = match dictTryFind srcMap fn with Some r -> r | None -> 0
            LSet (regOfField fn vty, LGet { Id = sr; RTy = vty }))
    // a NESTED STRUCT FIELD of a by-value struct variable — `let d = r.Direction`,
    // where `r` is a Ray3d held in six registers and `d` is the three of them
    // named `Direction.*`. Re-associate those registers; do not build anything.
    //
    // Without this arm the read fell through to the materialising arm in
    // `coreToLowE` ("reading a WHOLE nested struct field out of registers
    // materialises a copy"), which is the right answer only when the context
    // genuinely wants one value. A binding does not: `Ray3d.IntersectTriangle`
    // allocated a V3d for every one of `e1, e2, pv, tv, qv` — 110 bytes an
    // iteration, 220 MB over the ray/triangle benchmark, and 4.96x .NET while
    // the same arithmetic over flat V3d structs was 0.9x. Every nested-struct
    // type in fpp.base paid it: Box3d (two V3d), Trafo3d (two M44d).
    //
    // Arguments come through here too: the by-value argument path lowers
    // anything that is not a literal or a plain struct var with
    // `lowStructBind`, so `r.Direction.Cross e2` stops materialising as well.
    | EField (_, _, _) when
            (match structVarPath rhs with
             | Some (v, path) ->
                 (match dictTryFind ctx.StructVars (key v) with
                  | Some (_, m) ->
                      // the path must name a nested STRUCT, not a leaf: a leaf
                      // is already a register read and belongs to the arm above
                      (dictTryFind m path).IsNone
                      && (dictPairs m |> List.exists (fun (n, _) -> n.StartsWith (path + ".")))
                  | None -> false)
             | None -> false) ->
        let (v, path) = optGet (structVarPath rhs)
        let (_, srcMap) = optGet (dictTryFind ctx.StructVars (key v))
        fields |> List.map (fun (fn, _, vty, _) ->
            let sr = match dictTryFind srcMap (path + "." + fn) with Some r -> r | None -> 0
            LSet (regOfField fn vty, LGet { Id = sr; RTy = vty }))
    | _ ->
        // a struct-returning CALL wrote its fields into the destination it was
        // handed: read them straight into these registers and drop the object
        // it built for a one-value context. The destination is the one the
        // CALL recorded (ctx.SretDst) — see the field's note for why scanning
        // the lowered statements for it cannot be right.
        // Collect the LDo layers up to and INCLUDING the one that reserves the
        // destination, and no further. Flattening every layer would sweep in
        // the statements of the object the call built for a one-value context
        // — the very allocation this path exists to drop, kept while its
        // pointer was discarded.
        let rec flatDo (e : LExpr) (dst : int) (acc : LStmt list) : LStmt list option =
            match e with
            | LDo (stmts, tail) ->
                if stmts |> List.exists (fun st2 -> match st2 with LSet (r, _) -> r.Id = dst | _ -> false)
                then Some (acc @ stmts)
                else flatDo tail dst (acc @ stmts)
            | _ -> None
        let outer = ctx.SretDst
        ctx.SretDst <- None
        let lowered0 = coreToLowE ctx rhs
        let mine = ctx.SretDst
        ctx.SretDst <- outer
        match lowered0 with
        | lowered when mine.IsSome && (flatDo lowered (optGet mine) []).IsSome ->
            let stmts = optGet (flatDo lowered (optGet mine) [])
            let dstR = wReg (optGet mine)
            stmts
            @ (fields |> List.map (fun (fn, off, vty, kind) ->
                    let (sty, _) = optGet (storLTy kind)
                    LSet (regOfField fn vty, LLoad (sty, LGet dstR, off))))
        | lowered ->
            // an object: read its inline fields once into the registers
            let objR = freshTmp ctx
            LSet (wReg objR, lowered)
            :: (fields |> List.map (fun (fn, off, vty, kind) ->
                    let (sty, _) = optGet (storLTy kind)
                    LSet (regOfField fn vty, LLoad (sty, LGet (wReg objR), off))))

and private lowLetBind (ctx : LowCtx) (v : VarId) (sch : Scheme) (rhs : Expr) : LStmt =
    let st = ctx.LSt
    let k = key v
    let isCell = (dictTryFind st.CellVars k).IsSome
    // the binder's scheme can be the anonymous `?` (a `let mutable` desugar
    // writes no type), so a struct literal on the right names the type
    let structTn =
        match structTyName st sch.Body with
        | Some tn -> Some tn
        | None ->
            (match rhs with
             | ERecord (rn, _) when (structAbiOf st rn).IsSome -> Some rn
             | _ -> None)
    // A STRUCT THE REGISTERS CANNOT HOLD IS STILL A STRUCT. `structAbiOf`
    // refuses a struct with a reference field — those cannot ride the by-value
    // ABI — but refusing the ABI is not the same as being a reference, and the
    // binding fell through to copying the POINTER. So `let q = r` aliased for
    // `{ Name : string; K : int }`, and mutating `r` afterwards changed `q`.
    // Same for reading one out of an array. F# copies; so does the C backend.
    //
    // The copy is the one the nested-field read already does: the leaves out
    // into a fresh instance.
    match (if isCell then None else (match structTn with Some _ -> None | None -> scalarLTy sch.Body)) with
    | _ when not isCell && structTn.IsSome ->
        // a BY-VALUE struct local lives in field registers
        (match lowStructBind ctx k (optGet structTn) rhs with
         | [ one ] -> one
         | many -> LIf (LConstW 1, many, []))
    | Some ty ->
        let id = freshReg ctx k
        vecSet ctx.RegTys id ty
        dictSet ctx.VarScalar k ty
        LSet ({ Id = id; RTy = ty }, flatUnbox ty (coreToLowE ctx rhs))
    | None ->
        // a non-cell local whose initialiser produced a RAW even word (a stamped
        // narrow int, arithmetic, an array length): record it so a later use as a
        // generic aggregate element reads RKRaw and the aggregate excludes it from
        // its scan map. Keyed on the STORED representation, so a tagged/uniform
        // rhs is never listed and the tagged fallback stays sound.
        (if not isCell then
            match refKindOfExprC st rhs with
            | RKGen -> ()
            | rk -> dictSet ctx.VarKind k rk)
        let id = freshReg ctx k
        let init =
            if isCell then
                // the cell's declared TYPE is authoritative for raw-vs-ref: a
                // mutable `int`/`bool` cell holds a RAW even word even when its
                // initialiser is a generic call (refKindOfExpr rhs = RKGen) that
                // monomorphises to a scalar — the tagged form would scan that raw
                // int as a pointer. Only fall back to the rhs when the type itself
                // is unresolved (a genuinely generic mutable).
                let ck = match refKindOfTy sch.Body with RKGen -> refKindOfExpr rhs | k -> k
                dictSet ctx.LSt.CellKind k ck
                (if System.Environment.GetEnvironmentVariable "FPP_CELLDBG" = "1" then
                    eprintfn "CELLMK2 in %s ty=%s kind=%A wit=%b" curFnDbg (typeString (prune sch.Body)) ck
                        ((match prune sch.Body with TVar tv -> dictTryFind ctx.Witness tv.Id | _ -> None)).IsSome)
                // runtime-witnessed tid for a generic cell (see lowSlotInit)
                match ck, (match prune sch.Body with TVar tv -> dictTryFind ctx.Witness tv.Id | _ -> None) with
                | RKGen, Some wreg when gc -> lowMkCellW ctx (LGet (wReg wreg)) (coreToLowE ctx rhs)
                | _ -> lowMkCell ctx ck (coreToLowE ctx rhs)
            else coreToLowE ctx rhs
        LSet (wReg id, init)

// read a variable: an unboxed scalar re-boxes to a word; a captured mutable
// dereferences its cell; else the storage content directly
and private lowVarByKey (ctx : LowCtx) (k : string) : LExpr =
    match dictTryFind ctx.VarScalar k with
    | Some ty -> (match dictTryFind ctx.Regs k with Some id -> flatBox ctx ty (LGet { Id = id; RTy = ty }) | None -> lowVarStore ctx k)
    | None ->
        let store = lowVarStore ctx k
        if (dictTryFind ctx.LSt.CellVars k).IsSome then LLoad (W, store, cellOff ()) else store

// a fresh 1-word cell holding `v` (headerless — cells are internal, never
// type-tested or dispatched on). `kind` is the ref-kind of the value the cell
// holds: a RAW-scalar cell (a mutable int/bool) registers FK_STRUCT with no
// ref-map and stores its word directly — never scanned, never shadow-stacked,
// so an even int in the cell is not chased as a pointer. A ref/generic cell
// keeps the tagged form (scan the word, push across the alloc).
/// a cell for a GENERIC ('a-typed) mutable whose element witness is in scope:
/// pick the tid at RUNTIME from the witness refMask — a raw 'a (a stamped int)
/// lands in the UNSCANNED cell$s, a ref in the scanned cell. The static
/// fallback minted every generic cell FK_TAGGED, and a raw int key stored
/// through the canonical SetLeaf ctor was then chased by the collector
/// (the adaptive suite's mmc trace_edge crash).
and private lowMkCellW (ctx : LowCtx) (witExpr : LExpr) (v : LExpr) : LExpr =
    let b = freshTmp ctx
    let t = freshTmp ctx
    let wr = freshTmp ctx
    let tidS = gcTidRef ctx.LSt "cell$s" (HDR + 4) []
    // FPP_CELLDBG=1: name the tid after the creating function, as lowMkCell
    // does — without it every witness-selected cell shares one tid and a
    // mis-kinded one cannot be traced back to its builder.
    let tidT =
        gcTid ctx.LSt
            (if System.Environment.GetEnvironmentVariable "FPP_CELLDBG" = "1" then "cellW@" + curFnDbg else "cell")
            (HDR + 4) FK_TAGGED 1
    let rawBuild =
        [ LSet (wReg b, lowAllocSized ctx tidS (HDR + 4))
          LStore (W, LGet (wReg b), HDR, LGet (wReg t)) ]
    let refBuild =
        // FPP_CONSCHECK=1: the witness said this cell holds a POINTER. If the
        // value is an even word that is not a live object, it is a raw scalar
        // and the cell is about to become the crash the collector reports much
        // later and elsewhere. Trap HERE, with the creating function in the
        // backtrace.
        chkStoreStmts t
        @ gcPushStmts (LGet (wReg t))
        @ [ LSet (wReg b, lowAllocSized ctx tidT (HDR + 4)) ]
        @ gcPopInto (LGet (wReg b)) HDR
    LDo ([ LSet (wReg t, v); LSet (wReg wr, witExpr)
           LIf (LPrim (EqW, [ LLoad (W, LGet (wReg wr), 8); LConstW 0 ]),
                rawBuild, refBuild) ],
         LGet (wReg b))

and private lowMkCell (ctx : LowCtx) (kind : RefKind) (v : LExpr) : LExpr =
    (if gc && kind = RKGen then witBump "cell" curFnDbg)
    let b = freshTmp ctx
    if gc then
        if kind = RKRaw then
            let tid = gcTidRef ctx.LSt "cell$s" (HDR + 4) []
            let t = freshTmp ctx
            LDo ([ LSet (wReg t, v); LSet (wReg b, lowAllocSized ctx tid (HDR + 4)); LStore (W, LGet (wReg b), HDR, LGet (wReg t)) ], LGet (wReg b))
        else
            // FPP_CELLDBG=1: one tid per (creating fn) so a runtime trace of a
            // mis-kinded cell names its creator via FPP_TIDDUMP
            let key = if System.Environment.GetEnvironmentVariable "FPP_CELLDBG" = "1" then "cell@" + curFnDbg else "cell"
            let tid = gcTid ctx.LSt key (HDR + 4) FK_TAGGED 1
            LDo ([ LCallVoidS ("$spush", [ v ]); LSet (wReg b, lowAllocSized ctx tid (HDR + 4)); LStore (W, LGet (wReg b), HDR, LCall ("$spop", [])) ], LGet (wReg b))
    else
        LDo ([ LSet (wReg b, LAlloc (LConstW 4)); LStore (W, LGet (wReg b), 0, v) ], LGet (wReg b))

// build a closure object [kind=2][code-index][captures…]; its layout and the
// (env, arg) calling convention match the hand path, so a LowIR-built closure
// interoperates with a lifted body emitted by `lower` and vice versa
and private lowClosure (ctx : LowCtx) (name : string) : LExpr =
    let st = ctx.LSt
    let caps =
        st.Lams |> vecToList |> List.tryPick (fun (n, _, _, c) -> if n = name then Some c else None)
        |> Option.defaultValue []
    // capture the STORAGE, not the dereferenced value: for a cell var that is
    // the shared pointer, so mutation is visible on both sides. An unboxed
    // scalar has no word storage to grab, so re-box it into the env slot (the
    // lambda body reads it back as an ordinary boxed word).
    let capVals =
        caps |> List.map (fun (p, o, _) ->
            let k = p + ":" + string o
            match dictTryFind ctx.VarScalar k with
            | Some ty -> (match dictTryFind ctx.Regs k with Some id -> flatBox ctx ty (LGet { Id = id; RTy = ty }) | None -> lowVarStore ctx k)
            | None -> lowVarStore ctx k)
    // the env slot's GC nature: a VarScalar rides a boxed pointer (flatBox), a
    // cell is a pointer, and any other capture is its var's own storage — a raw
    // i32 for an int/bool/char, a pointer otherwise. Slots 0/1 (kind, code idx)
    // are raw words.
    let capKinds =
        caps |> List.map (fun (p, o, ty) ->
            let k = p + ":" + string o
            if (dictTryFind ctx.VarScalar k).IsSome then RKRef
            elif (dictTryFind ctx.LSt.CellVars k).IsSome then RKRef
            else refKindOfTy ty)
    // a capture whose type is a TYPE PARAMETER rides its raw storage in the env
    // slot (an unboxed int for 'a=int); resolve its GC nature at runtime from the
    // enclosing body's witness, so a captured even int is not chased as a pointer.
    // Env slots 0/1 are the kind/code words, so a capture at position i is slot 2+i.
    let capGenWits =
        caps |> List.mapi (fun i (p, o, ty) ->
            let k = p + ":" + string o
            if (dictTryFind ctx.VarScalar k).IsSome || (dictTryFind ctx.LSt.CellVars k).IsSome then None
            else
                match prune ty with
                | TVar v -> (match dictTryFind ctx.Witness v.Id with Some w -> Some (2 + i, LGet (wReg w)) | None -> None)
                | _ -> None)
        |> List.choose id
    // capture the ENCLOSING generic fn's witnesses (ctx.Witness) as trailing
    // RKRaw env slots, so the lambda body's own generic aggregates (a tuple of
    // its type-param params, e.g. zip's `fun x y -> (x,y)`) resolve raw-vs-ref.
    // Sorted by id for a deterministic layout. Only fires when the enclosing is
    // generic (non-empty Witness); non-generic closures are unchanged.
    let encWits = ctx.Witness |> dictPairs |> Seq.sortBy fst |> Seq.toList
    let ncaps = List.length caps
    (if not (List.isEmpty encWits) then
        dictSet st.LamWits name (encWits |> List.mapi (fun j (tvId, _) -> (tvId, ncaps + j))))
    let witVals = encWits |> List.map (fun (_, r) -> LGet (wReg r))
    let witKinds = encWits |> List.map (fun _ -> RKRaw)
    // a closure with NO captures and NO enclosing witnesses is a CONSTANT —
    // `[CLO_KIND, code-idx]`, the same bytes every time. Build it ONCE at
    // startup into a root slot and read that slot, so every reification of a
    // bare top-level function is the SAME object (stable identity for
    // `box f` / `Effect.ofFunction f`), and no per-use allocation. Under the
    // standalone (non-gc) backend there is no root table, so it falls back
    // to the fresh build — identity is not a concern there (no collector).
    if gc && List.isEmpty caps && List.isEmpty encWits then
        let slot =
            match dictTryFind st.CloSlot name with
            | Some sl -> sl
            | None ->
                let sl = st.RootNext
                st.RootNext <- sl + 1
                dictSet st.CloSlot name sl
                // the SAME tid lowObjR interns for a 2-slot all-raw object
                // (cid=3 CLO, n=2, raw=2, no ref offsets) — no captures, so
                // nothing is scanned
                let tid = gcTidRef st "s:3:2:2:ss" (HDR + 8) []
                vecAdd st.GcCloData (sl, tid, tblIdx st.M name)
                sl
        LLoad (W, LPrim (AddW, [ LGetGlobal "$roots"; LConstW (4 * slot) ]), 0)
    else
    lowObjR ctx CID_CLOSURE 2
        (LConstW CLO_KIND :: LConstW (tblIdx st.M name) :: (capVals @ witVals))
        (Some (RKRaw :: RKRaw :: (capKinds @ witKinds))) capGenWits

// Root ref-typed call ARGUMENTS across the evaluation of later args. Evaluating
// `f(a, b)` leaves a's pointer on the wasm operand stack — which the GC never
// scans — so if b's evaluation allocates and collects, a is left stale before
// the call lands. Each ref arg that is followed by another arg is pushed to the
// shadow stack across the remaining evaluations and popped back into its temp;
// the last arg (consumed immediately by the call) and raw args ride a temp
// directly. Returns (setup stmts, per-arg value exprs) — emit the call inside an
// LDo over the setup. This is the n-ary form of `evalRooted`.
and private lowRootedArgs (ctx : LowCtx) (args : (bool * LTy * LExpr) list) : LStmt list * LExpr list =
    lowRootedArgsK ctx (args |> List.map (fun (isRef, ty, e) -> (if isRef then RKRef else RKRaw), None, ty, e))

/// kind-aware operand rooting for a call: each operand is rooted across the
/// LATER operands' (possibly allocating) evaluations. A REF roots
/// unconditionally; a GENERIC with a WITNESS roots conditionally on its
/// refMask (a raw 'a must never reach the pointer scanner); a GENERIC with
/// no witness is on the canonical TAGGED form and roots unconditionally; a
/// RAW value never roots — W lanes DO carry raw evens in stamped code (the
/// hash argument of dictSlotH), so root-everything scanned raw ints as
/// pointers and the stale-edge tolerance NULLED them.
and private lowRootedArgsK (ctx : LowCtx) (args : (RefKind * LExpr option * LTy * LExpr) list) : LStmt list * LExpr list =
    let n = List.length args
    let ts =
        args |> List.mapi (fun i (kind, wit, ty, e) ->
            let mode =
                if not gc || ty <> W || i = n - 1 then 0
                elif kind = RKRef then 1
                elif kind = RKGen then (match wit with Some _ -> 2 | None -> 1)
                else 0
            mode, wit, { Id = freshTmpT ctx ty; RTy = ty }, e,
            (if mode = 2 then Some (freshTmp ctx, freshTmp ctx) else None))
    let eval = ts |> List.collect (fun (mode, wit, r, e, aux) ->
        LSet (r, e)
        :: (match mode, wit, aux with
            | 1, _, _ -> gcPushStmts (LGet r)
            | 2, Some wexpr, Some (wR, slotR) ->
                [ LSet (wReg wR, wexpr); gcSlotPush r.Id wR slotR ]
            | _ -> []))
    let pops =
        ts |> List.rev
        |> List.collect (fun (mode, _, r, _, aux) ->
            match mode, aux with
            | 1, _ ->
                [ LSetGlobal ("$sp", LPrim (SubW, [ LGetGlobal "$sp"; LConstW 4 ]))
                  LSet (r, LLoad (W, LPrim (AddW, [ LGetGlobal "$roots"; LGetGlobal "$sp" ]), 0)) ]
            | 2, Some (wR, slotR) ->
                [ LIf (slotGenRaw wR, [],
                       [ LSet (r, LLoad (W, LGet (wReg slotR), 0))
                         LSetGlobal ("$sp", LPrim (SubW, [ LGetGlobal "$sp"; LConstW 4 ])) ]) ]
            | _ -> [])
    (eval @ pops, ts |> List.map (fun (_, _, r, _, _) -> LGet r))

/// one JS-boundary import call: operands as (kind, lane, lowered) triples,
/// routed through the rooted-args machinery (a string operand is a heap
/// pointer live across the LATER operands' evaluations — and the import
/// itself can re-enter wasm through a callback and collect). `ret` is the
/// jsx kind of the result: "d" boxes the f64 through a temp (the box
/// allocation is a safepoint), "u" answers unit, anything else passes the
/// raw i32 (handle / string pointer / int / bool) straight through.
and private lowJsi (ctx : LowCtx) (fname : string) (ret : string) (args : (RefKind * LTy * LExpr) list) : LExpr =
    let setup, vals = lowRootedArgsK ctx (args |> List.map (fun (k, ty, e) -> k, None, ty, e))
    let call =
        match ret with
        | "u" -> LDo ([ LCallVoidS (fname, vals) ], lowInt 0)
        | "d" ->
            let r = freshTmpT ctx F64
            LDo ([ LSet ({ Id = r; RTy = F64 }, LCall (fname, vals)) ], flatBox ctx F64 (LGet { Id = r; RTy = F64 }))
        | _ -> LCall (fname, vals)
    if List.isEmpty setup then call else LDo (setup, call)

/// a one-argument fpprt weak/ephemeron call, guarded so only a real pointer
/// reaches the runtime: an odd (tagged scalar) or null word is its own answer.
and private lowWeakCall (ctx : LowCtx) (fname : string) (x : Expr) : LExpr =
    let setup, vals = lowRootedArgsK ctx [ RKRef, None, W, coreToLowE ctx x ]
    let v = List.head vals
    let r = freshTmp ctx
    LDo (setup
         @ [ LIf (LPrim (AndW, [ LPrim (EqW, [ LPrim (AndW, [ v; LConstW 1 ]); LConstW 0 ])
                                 LPrim (NeW, [ v; LConstW 0 ]) ]),
                  [ LSet (wReg r, LCall (fname, [ v ])) ],
                  [ LSet (wReg r, v) ]) ],
         LGet (wReg r))

and private lowApply (ctx : LowCtx) (cloE : LExpr) (args : Expr list) : LExpr =
    match args with
    | [] -> cloE
    | _ when not gc ->
        // bind the closure to a register so LCallIndirect can read it twice
        // (as env and to load the code index) without re-evaluating it
        let rec chain (clo : LExpr) (rem : Expr list) : LExpr =
            match rem with
            | [] -> clo
            | a :: rest ->
                let tclo = freshTmp ctx
                chain (LDo ([ LSet (wReg tclo, clo) ], LCallIndirect ([ W ], LGet (wReg tclo), [ coreToLowE ctx a ]))) rest
        chain cloE args
    | _ ->
        // GC: EVERY step of a curried chain allocates (the partial closure), so
        // a register read after an earlier step sees pre-GC addresses. The outer
        // rootActiveGen wrap reloads registers only AFTER the whole chain — too
        // late for the mid-chain arg reads (forall2's `f x y`: apply(f,x)
        // allocated, then y's register was read stale — the measured 16 MB fault
        // in prune-under-compatible). Evaluate the closure and every argument
        // UP FRONT, left to right, slotting the closure and each ref arg (a
        // generic arg by its witness); the chain then reads each value through
        // its GC-updated slot and no step can see a stale word.
        let tclo = freshTmp ctx
        let cloA = freshTmp ctx
        let push valReg addrReg =
            [ LSet (wReg addrReg, LPrim (AddW, [ LGetGlobal "$roots"; LGetGlobal "$sp" ]))
              LStore (W, LGet (wReg addrReg), 0, LGet (wReg valReg))
              LSetGlobal ("$sp", LPrim (AddW, [ LGetGlobal "$sp"; LConstW 4 ])) ]
        let setupClo = LSet (wReg tclo, cloE) :: push tclo cloA
        let infos =
            args |> List.map (fun a ->
                let r = freshTmp ctx
                match refKindOfExprC ctx.LSt a with
                | RKRef -> a, r, Some (freshTmp ctx), None
                | RKGen ->
                    (match slotWitness ctx a with
                     | Some wexpr -> a, r, Some (freshTmp ctx), Some (freshTmp ctx, wexpr)
                     | None -> a, r, None, None)
                | _ -> a, r, None, None)
        let setupArgs =
            infos |> List.collect (fun (a, r, addrOpt, witOpt) ->
                LSet (wReg r, coreToLowE ctx a)
                :: (match addrOpt, witOpt with
                    | Some aR, None -> push r aR
                    | Some aR, Some (wR, wexpr) -> [ LSet (wReg wR, wexpr); gcSlotPush r wR aR ]
                    | _ -> []))
        let pops =
            (infos |> List.rev |> List.collect (fun (_, _, addrOpt, witOpt) ->
                match addrOpt, witOpt with
                | Some _, None -> [ LSetGlobal ("$sp", LPrim (SubW, [ LGetGlobal "$sp"; LConstW 4 ])) ]
                | Some _, Some (wR, _) -> [ gcSlotPop wR ]
                | _ -> []))
            @ [ LSetGlobal ("$sp", LPrim (SubW, [ LGetGlobal "$sp"; LConstW 4 ])) ]
        let argVal (r, addrOpt, witOpt) =
            match addrOpt, witOpt with
            | Some aR, None -> LLoad (W, LGet (wReg aR), 0)
            | Some aR, Some (wR, _) ->
                LDo ([ LIf (slotGenRaw wR, [], [ LSet (wReg r, LLoad (W, LGet (wReg aR), 0)) ]) ], LGet (wReg r))
            | _ -> LGet (wReg r)
        let rec chain (clo : LExpr) (rem : (Expr * int * int option * (int * LExpr) option) list) : LExpr =
            match rem with
            | [] -> clo
            | (_, r, addrOpt, witOpt) :: rest ->
                let t = freshTmp ctx
                chain (LDo ([ LSet (wReg t, clo) ], LCallIndirect ([ W ], LGet (wReg t), [ argVal (r, addrOpt, witOpt) ]))) rest
        let res = freshTmp ctx
        LDo (setupClo @ setupArgs
             @ [ LSet (wReg res, chain (LLoad (W, LGet (wReg cloA), 0)) infos) ]
             @ pops,
             LGet (wReg res))

// `failwith msg` raises Failure(msg) so `with Failure m` catches it; if the
// prelude's Failure case is not in scope, throw the bare message instead
/// Checks are ON. `FPP_NO_BOUNDS=1` removes them, which exists so the cost
/// can be MEASURED against the same binary — not as a shipping mode.
/// counters for FPP_BOUNDS_STATS — wall-clock on these benchmarks moves by
/// 10% between runs, so "did the pass fire" is answered by counting, not by
/// timing
and private boundsOn : bool =
    System.Environment.GetEnvironmentVariable "FPP_NO_BOUNDS" <> "1"

/// FPP_NO_PROOF=1: emit EVERY check, trusting nothing the proof pass marked.
/// A diagnostic, not a mode — it separates "the analysis proved something
/// false" from "the emitted code is wrong for another reason".
and private noProof : bool =
    System.Environment.GetEnvironmentVariable "FPP_NO_PROOF" = "1"

/// The bounds check: one UNSIGNED compare against the length word, which
/// rejects a negative index in the same test. The array must already be in
/// a register — every access site binds it before computing the address, so
/// the length load and the element load share one evaluation.
/// Would this access carry a check? Asked BEFORE the address shape is
/// chosen, so it must not move the counters — boundsGuard does that.
and private boundsGuardPeek (ctx : LowCtx) (node : Expr) : LStmt list =
    if not boundsOn || ((not noProof) && (refMapTryFind safeIdx node).IsSome) then [] else [ LTrap ]

and private boundsGuard (ctx : LowCtx) (node : Expr) (baseR : int) (idxR : int) : LStmt list =
    if not boundsOn then []
    elif (not noProof) && (refMapTryFind safeIdx node).IsSome then
        boundsElided <- boundsElided + 1
        []
    else
        boundsEmitted <- boundsEmitted + 1
        dictSet boundsSites (printExpr node) true
        if System.Environment.GetEnvironmentVariable "FPP_BOUNDS_DUMP" = "1" then
            eprintfn "OOBSITE %s" (printExpr node)
        ctx.OobUsed <- true
        // The throw is INLINE, and both alternatives measured worse. A call
        // to one shared thrower is 1771 -> 2132 ms on sort: an untaken call
        // still makes the engine spill live registers around it, every
        // iteration. A branch to one throw per function is wrong outright —
        // it leaves an enclosing `try`'s scope before throwing, so the
        // handler never sees it.
        [ LIf (LPrim (GeUW, [ LGet (wReg idxR); LLoad (W, LGet (wReg baseR), HDR) ]),
               [ LThrow (lowFailure ctx (lowStrConst ctx.LSt "\"Index was outside the bounds of the array.\"")) ],
               []) ]

/// Integer `/` and `%` guarded against a zero divisor. wasm's `div_s` TRAPS
/// on zero, and a trap is not catchable — so `try 1/0 with _ -> ...` ran the
/// handler in F# and killed the program here. Raised instead, exactly the way
/// a bounds failure is, so the same `with` sees it.
///
/// A non-zero literal divisor needs no guard, which covers the constant
/// divisors (`/ 2`, `% 10`) that most divisions actually are. Both operands
/// are bound first so the guard cannot reorder their evaluation.
and private divGuarded (ctx : LowCtx) (isLong : bool) (op : LOp) (ta : LExpr) (tb : LExpr) : LExpr =
    let nonZeroConst =
        match tb with
        | LConstW n -> n <> 0
        | LConstL n -> n <> 0L
        | _ -> false
    if nonZeroConst then LPrim (op, [ ta; tb ])
    else
        // the temps must be declared at the RIGHT width: freshTmp is always a
        // word, so an i64 divisor stored into one fails validation — and the
        // prelude divides i64s, so every build broke, not just i64 code
        let at = if isLong then freshTmpT ctx I64 else freshTmp ctx
        let bt = if isLong then freshTmpT ctx I64 else freshTmp ctx
        let reg r = if isLong then lReg r else wReg r
        let isZero =
            if isLong then LPrim (EqL, [ LGet (reg bt); LConstL 0L ])
            else LPrim (EqW, [ LGet (reg bt); LConstW 0 ])
        LDo ([ LSet (reg at, ta)
               LSet (reg bt, tb)
               LIf (isZero,
                    [ LThrow (lowFailure ctx (lowStrConst ctx.LSt "\"Attempted to divide by zero.\"")) ],
                    []) ],
             LPrim (op, [ LGet (reg at); LGet (reg bt) ]))

/// Box each argument whose own representation is a raw scalar but whose
/// PARAMETER is a concrete reference type. The scheme's arrow chain carries
/// the parameter types; a `TVar` parameter is generic and left alone.
/// Box a body whose declared RESULT is a reference type but whose value is a
/// raw scalar: `let f () : obj = 8` widened at the annotation, so the body kept
/// its own int type.
and private lowFailure (ctx : LowCtx) (msg : LExpr) : LExpr =
    ctx.LSt.UsesExn <- true
    match dictTryFind ctx.LSt.UnionTag "Failure" with
    // THE SHAPE IS KNOWN: a raw tag word and a string. Built through the
    // kind-less entry it was the single biggest source of SCANNED objects in
    // the compiler — 246 of its 311 scanned construction sites — because a
    // shape with no ref-kinds falls to the tagged form, which the collector
    // walks word by word instead of following a map.
    | Some tag -> lowObjR ctx (cidCase ctx.LSt "Failure") 1 [ LConstW tag; msg ] (Some [ RKRaw; RKRef ]) []
    | None -> msg

// a RAW i32 (0/1): is `v` a heap object whose class-id header is one of those
// `tn` accepts (its own, a subclass', an implementor')? Guards the header load
// behind an even-and-nonzero pointer test, so a tagged int or a null answers 0
// without dereferencing.
and private lowTypeTest (ctx : LowCtx) (tn : string) (v : LExpr) : LExpr =
    let bare = if tn.Contains "$<" then tn.Substring (0, tn.IndexOf "$<") else tn
    // boxed SCALARS: an odd word IS a tagged 31-bit int (bool/char/byte
    // share the tag — `box true :? int` is true here where F# says false,
    // the shared-scalar divergence); floats, 64-bit ints and strings are
    // heap boxes with their own class-id headers
    let scalarCids =
        match bare with
        // the 32-bit scalars share ONE box, so `box true :? int` is true here
        // where F# says false (the shared-scalar divergence, DIVERGENCES.md).
        // What is no longer true is that the test read a tag bit: it checks
        // the box's header, so every value answers the same way.
        | _ when scalarKindOf bare > 0 -> [ CID_BOX_BASE + scalarKindOf bare ]
        | "float" -> [ CID_FLOAT ]
        | "int64" | "uint64" -> [ CID_INT64 ]
        | "string" -> [ CID_STRING ]
        // the BUILT-IN collections answer by representation: a cons cell
        // carries CID_LIST, an array CID_ARRAY (the tid->cid table maps every
        // witness-selected cons/array variant back to them). Without these
        // `o :? list<int>` had no ids at all and answered false for a list.
        | "list" | "seq" | "[]" -> [ CID_LIST ]
        | "array" -> [ CID_ARRAY ]
        | _ -> []
    let ids = if List.isEmpty scalarCids then typeTestIds ctx.LSt tn else scalarCids
    // NIL is the null word, not a cons cell: the empty list is still a list,
    // so `([] : int list) :? list<int>` answers true (the pointer test below
    // rejects 0)
    let nilIsMatch = (match bare with "list" | "seq" | "[]" -> true | _ -> false)
    let t = freshTmp ctx
    let r = freshTmp ctx
    let h = freshTmp ctx
    let isPtr =
        LPrim (AndW, [ LPrim (EqW, [ LPrim (AndW, [ LGet (wReg t); LConstW 1 ]); LConstW 0 ])
                       LPrim (NeW, [ LGet (wReg t); LConstW 0 ]) ])
    let matchAny = ids |> List.fold (fun acc id -> LPrim (OrW, [ acc; LPrim (EqW, [ LGet (wReg h); LConstW id ]) ])) (LConstW 0)
    LDo ([ LSet (wReg t, v)
           LIf (isPtr,
                [ LSet (wReg h, lowHeaderCid (wReg t)); LSet (wReg r, matchAny) ],
                [ LSet (wReg r, (if nilIsMatch then LPrim (EqW, [ LGet (wReg t); LConstW 0 ]) else LConstW 0)) ]) ],
         LGet (wReg r))

let private lowOpIns (op : LOp) : string =
    match op with
    | SelV -> "select"
    | AddW -> "i32.add"
    | SubW -> "i32.sub"
    | MulW -> "i32.mul"
    | DivSW -> "i32.div_s"
    | RemSW -> "i32.rem_s"
    | AndW -> "i32.and"
    | OrW -> "i32.or"
    | XorW -> "i32.xor"
    | ShlW -> "i32.shl"
    | ShrSW -> "i32.shr_s"
    | ShrUW -> "i32.shr_u"
    | EqW -> "i32.eq"
    | NeW -> "i32.ne"
    | LtSW -> "i32.lt_s"
    | GtSW -> "i32.gt_s"
    | LeSW -> "i32.le_s"
    | GeSW -> "i32.ge_s"
    | LtUW -> "i32.lt_u"
    | GtUW -> "i32.gt_u"
    | LeUW -> "i32.le_u"
    | DivUW -> "i32.div_u"
    | RemUW -> "i32.rem_u"
    | GeUW -> "i32.ge_u"
    | AddL -> "i64.add"
    | SubL -> "i64.sub"
    | MulL -> "i64.mul"
    | DivSL -> "i64.div_s"
    | RemSL -> "i64.rem_s"
    | DivUL -> "i64.div_u"
    | RemUL -> "i64.rem_u"
    | AndL -> "i64.and"
    | OrL -> "i64.or"
    | XorL -> "i64.xor"
    | ShlL -> "i64.shl"
    | ShrSL -> "i64.shr_s"
    | ShrUL -> "i64.shr_u"
    | EqL -> "i64.eq"
    | NeL -> "i64.ne"
    | LtSL -> "i64.lt_s"
    | GtSL -> "i64.gt_s"
    | LeSL -> "i64.le_s"
    | GeSL -> "i64.ge_s"
    | LtUL -> "i64.lt_u"
    | GtUL -> "i64.gt_u"
    | LeUL -> "i64.le_u"
    | GeUL -> "i64.ge_u"
    | AddF -> "f64.add"
    | SubF -> "f64.sub"
    | MulF -> "f64.mul"
    | DivF -> "f64.div"
    | NegF -> "f64.neg"
    | AbsF -> "f64.abs"
    | SqrtF -> "f64.sqrt"
    | TruncF -> "f64.trunc"
    | EqF -> "f64.eq"
    | NeF -> "f64.ne"
    | LtF -> "f64.lt"
    | GtF -> "f64.gt"
    | LeF -> "f64.le"
    | GeF -> "f64.ge"
    | WToL -> "i64.extend_i32_s"
    | LToW -> "i32.wrap_i64"
    | WToF -> "f64.convert_i32_s"
    | FToW -> "i32.trunc_f64_s"
    | LToF -> "f64.convert_i64_s"
    | FToL -> "i64.trunc_f64_s"
    | WUToL -> "i64.extend_i32_u"
    | WUToF -> "f64.convert_i32_u"
    | LUToF -> "f64.convert_i64_u"
    | PromF -> "f64.promote_f32"
    | DemF -> "f32.demote_f64"
    | Bits2F -> "f32.reinterpret_i32"
    | AddS -> "f32.add" | SubS -> "f32.sub" | MulS -> "f32.mul" | DivS -> "f32.div"
    | NegS -> "f32.neg" | AbsS -> "f32.abs" | SqrtS -> "f32.sqrt"
    | EqS -> "f32.eq" | NeS -> "f32.ne" | LtS -> "f32.lt" | GtS -> "f32.gt"
    | LeS -> "f32.le" | GeS -> "f32.ge"
    | Bits2D -> "f64.reinterpret_i64"
    | D2Bits -> "i64.reinterpret_f64"
    | F2Bits -> "i32.reinterpret_f32"

// the wasm value type a local of this LTy is declared as: I64 is a real i64
// local, F64 an f64; the packed byte widths live inside i32.
let private wtyName (ty : LTy) : string =
    match ty with
    | I64 -> "i64"
    | F64 -> "f64"
    | F32 -> "f32"
    | _ -> "i32"

let private loadIns (ty : LTy) : string =
    match ty with
    | F32 -> "f32.load"
    | F64 -> "f64.load"
    | I64 -> "i64.load"
    | I8 -> "i32.load8_u"
    | I16 -> "i32.load16_u"
    | _ -> "i32.load"

let private storeIns (ty : LTy) : string =
    match ty with
    | F32 -> "f32.store"
    | F64 -> "f64.store"
    | I64 -> "i64.store"
    | I8 -> "i32.store8"
    | I16 -> "i32.store16"
    | _ -> "i32.store"

/// A comparison's negation, when it has one: `<` is `>=`, `=` is `<>`, and
/// so on for every width. Used for a loop's exit test, which is the guard
/// inverted — without this every loop pays an `i32.eqz` per iteration.
/// ---- loop unrolling and strength reduction (LowIR -> LowIR) ------------
/// Both OFF by default and switched on with FPP_UNROLL=1 / FPP_STRENGTH=1,
/// so their worth can be measured against the same compiler rather than
/// argued about. Read the numbers in CLAUDE.md before turning either on.

let rec private sizeS (st : LStmt) : int =
    match st with
    | LIf (_, a, b) -> 1 + List.sumBy sizeS a + List.sumBy sizeS b
    | LWhile (_, b) | LBlock (_, b) -> 1 + List.sumBy sizeS b
    | LTryStmt (_, _, _, hs) -> 1 + List.sumBy sizeS hs
    | _ -> 1

let rec private hasLoopS (st : LStmt) : bool =
    match st with
    | LWhile _ -> true
    | LIf (_, a, b) -> List.exists hasLoopS a || List.exists hasLoopS b
    | LBlock (_, b) -> List.exists hasLoopS b
    | LTryStmt (_, _, _, hs) -> List.exists hasLoopS hs
    | _ -> false

/// every register the statement assigns
let rec private setRegsS (st : LStmt) : int list =
    match st with
    | LSet (r, _) -> [ r.Id ]
    | LSetMany (rs, _) -> rs |> List.map (fun r -> r.Id)
    | LIf (_, a, b) -> List.collect setRegsS a @ List.collect setRegsS b
    | LWhile (_, b) | LBlock (_, b) -> List.collect setRegsS b
    | LTryStmt (_, r1, r2, hs) -> r1.Id :: r2.Id :: List.collect setRegsS hs
    | _ -> []

/// `while i < bound` whose body ends by bumping `i` by exactly one, where
/// nothing else touches `i` and `bound` cannot move. Answers the counter and
/// the bound.
let private countedLoop (c : LExpr) (body : LStmt list) : (LReg * LExpr) option =
    match c with
    | LPrim (LtSW, [ LGet r; bound ]) ->
        let boundOk =
            match bound with
            | LConstW _ -> true
            | LGet br -> not (body |> List.collect setRegsS |> List.contains br.Id)
            | _ -> false
        let bumps =
            match List.tryLast body with
            | Some (LSet (r2, LPrim (AddW, [ LGet r3; LConstW 1 ]))) ->
                r2.Id = r.Id && r3.Id = r.Id
            | _ -> false
        // the FINAL bump is the only write to the counter
        let writes = body |> List.collect setRegsS |> List.filter (fun x -> x = r.Id) |> List.length
        if boundOk && bumps && writes = 1 then Some (r, bound) else None
    | _ -> None

/// Two iterations per turn, with the remainder loop catching the last. The
/// guard is the condition with `i + 1` in place of `i`, so the doubled body
/// runs only when two are genuinely left — no trip count, and no arithmetic
/// that could overflow where the original would not.
let rec private unrollStmts (ss : LStmt list) : LStmt list =
    ss |> List.collect (fun st ->
        match st with
        | LWhile (c, body) ->
            let body = unrollStmts body
            (match countedLoop c body with
             | Some (r, bound) when
                   not (List.exists hasLoopS body) && List.sumBy sizeS body <= 60 ->
                 let c2 = LPrim (LtSW, [ LPrim (AddW, [ LGet r; LConstW 1 ]); bound ])
                 [ LWhile (c2, body @ body); LWhile (c, body) ]
             | _ -> [ LWhile (c, body) ])
        | LIf (c, a, b) -> [ LIf (c, unrollStmts a, unrollStmts b) ]
        | LBlock (l, b) -> [ LBlock (l, unrollStmts b) ]
        | other -> [ other ])

/// Strength reduction: `i * k` inside a counted loop becomes a register the
/// loop advances by k, so the multiply leaves the body. The bump rides
/// beside EVERY increment of the counter, which is what keeps it correct in
/// an unrolled body — there the counter moves twice per turn.
let rec private mapE (f : LExpr -> LExpr) (e : LExpr) : LExpr =
    let g = mapE f
    f (match e with
       | LPrim (op, xs) -> LPrim (op, List.map g xs)
       | LLoad (t, a, o) -> LLoad (t, g a, o)
       | LCall (n, xs) -> LCall (n, List.map g xs)
       | LTailCall (n, xs) -> LTailCall (n, List.map g xs)
       | LCallIndirect (ts, fp, xs) -> LCallIndirect (ts, g fp, List.map g xs)
       | LCallIdx (n, fi, xs) -> LCallIdx (n, g fi, List.map g xs)
       | LAlloc a -> LAlloc (g a)
       | LDo (ss, t) -> LDo (List.map (mapS f) ss, g t)
       | other -> other)

and private mapS (f : LExpr -> LExpr) (st : LStmt) : LStmt =
    let g = mapE f
    match st with
    | LSet (r, v) -> LSet (r, g v)
    | LSetMany (rs, v) -> LSetMany (rs, g v)
    | LSetGlobal (n, v) -> LSetGlobal (n, g v)
    | LEval v -> LEval (g v)
    | LStore (t, a, o, v) -> LStore (t, g a, o, g v)
    | LMemFill (a, b, c) -> LMemFill (g a, g b, g c)
    | LIf (c, a, b) -> LIf (g c, List.map (mapS f) a, List.map (mapS f) b)
    | LWhile (c, b) -> LWhile (g c, List.map (mapS f) b)
    | LBlock (l, b) -> LBlock (l, List.map (mapS f) b)
    | LBreakIf (l, c) -> LBreakIf (l, g c)
    | LReturn v -> LReturn (g v)
    | LThrow v -> LThrow (g v)
    | LTryStmt (b, r1, r2, hs) -> LTryStmt (g b, r1, r2, List.map (mapS f) hs)
    | other -> other

/// the distinct strides `i` is multiplied by anywhere in these statements
let rec private stridesOfS (rid : int) (st : LStmt) : int list =
    let rec inE (e : LExpr) : int list =
        match e with
        | LPrim (MulW, [ LGet r; LConstW k ]) when r.Id = rid -> [ k ]
        | LPrim (MulW, [ LConstW k; LGet r ]) when r.Id = rid -> [ k ]
        | LPrim (_, xs) -> List.collect inE xs
        | LLoad (_, a, _) -> inE a
        | LCall (_, xs) | LTailCall (_, xs) -> List.collect inE xs
        | LCallIndirect (_, fp, xs) -> inE fp @ List.collect inE xs
        | LCallIdx (_, fi, xs) -> inE fi @ List.collect inE xs
        | LAlloc a -> inE a
        | LDo (ss, t) -> List.collect (stridesOfS rid) ss @ inE t
        | _ -> []
    match st with
    | LSet (_, v) | LSetMany (_, v) | LSetGlobal (_, v) | LEval v
    | LBreakIf (_, v) | LReturn v | LThrow v -> inE v
    | LStore (_, a, _, v) -> inE a @ inE v
    | LMemFill (a, b, c) -> inE a @ inE b @ inE c
    | LIf (c, a, b) -> inE c @ List.collect (stridesOfS rid) a @ List.collect (stridesOfS rid) b
    | LWhile (c, b) -> inE c @ List.collect (stridesOfS rid) b
    | LBlock (_, b) -> List.collect (stridesOfS rid) b
    | LTryStmt (b, _, _, hs) -> inE b @ List.collect (stridesOfS rid) hs
    | _ -> []

let rec private strengthStmts (ctx : LowCtx) (ss : LStmt list) : LStmt list =
    ss |> List.collect (fun st ->
        match st with
        | LWhile (c, body) ->
            let body = strengthStmts ctx body
            (match countedLoop c body with
             | Some (r, _) ->
                 // the index is COPIED into a temp before the address is
                 // built, so the multiply names that temp and not the
                 // counter. Follow the copies, or nothing is ever found.
                 let rec aliasesOf (acc : int list) (sts : LStmt list) : int list =
                     let acc2 =
                         sts |> List.fold (fun a st2 ->
                             match st2 with
                             | LSet (t, LGet c) when List.contains c.Id a && not (List.contains t.Id a) -> t.Id :: a
                             | LIf (_, x, y) -> aliasesOf (aliasesOf a x) y
                             | LBlock (_, x) -> aliasesOf a x
                             | _ -> a) acc
                     if List.length acc2 = List.length acc then acc else aliasesOf acc2 sts
                 let alias = aliasesOf [ r.Id ] body
                 let strides =
                     alias |> List.collect (fun rid -> body |> List.collect (stridesOfS rid)) |> List.distinct
                 if List.isEmpty strides then [ LWhile (c, body) ]
                 else
                     let mutable pre = []
                     let mutable b2 = body
                     for k in strides do
                         let t = wReg (freshTmp ctx)
                         pre <- pre @ [ LSet (t, LPrim (MulW, [ LGet r; LConstW k ])) ]
                         // the substitution, and a bump beside every counter bump
                         let subst (e : LExpr) : LExpr =
                             match e with
                             | LPrim (MulW, [ LGet r2; LConstW k2 ]) when List.contains r2.Id alias && k2 = k -> LGet t
                             | LPrim (MulW, [ LConstW k2; LGet r2 ]) when List.contains r2.Id alias && k2 = k -> LGet t
                             | other -> other
                         b2 <- b2 |> List.map (mapS subst)
                         b2 <- b2 |> List.collect (fun s2 ->
                                   match s2 with
                                   | LSet (rr, LPrim (AddW, [ LGet r3; LConstW 1 ])) when rr.Id = r.Id && r3.Id = r.Id ->
                                       [ s2; LSet (t, LPrim (AddW, [ LGet t; LConstW k ])) ]
                                   | other -> [ other ])
                     pre @ [ LWhile (c, b2) ]
             | None -> [ LWhile (c, body) ])
        | LIf (c, a, b) -> [ LIf (c, strengthStmts ctx a, strengthStmts ctx b) ]
        | LBlock (l, b) -> [ LBlock (l, strengthStmts ctx b) ]
        | other -> [ other ])

let private negateCmp (e : LExpr) : LExpr option =
    match e with
    | LPrim (op, args) ->
        let inv =
            match op with
            | EqW -> Some NeW  | NeW -> Some EqW
            | LtSW -> Some GeSW | GeSW -> Some LtSW
            | GtSW -> Some LeSW | LeSW -> Some GtSW
            | LtUW -> Some GeUW | GeUW -> Some LtUW
            | GtUW -> Some LeUW | LeUW -> Some GtUW
            | EqL -> Some NeL  | NeL -> Some EqL
            | LtSL -> Some GeSL | GeSL -> Some LtSL
            | GtSL -> Some LeSL | LeSL -> Some GtSL
            | LtUL -> Some GeUL | GeUL -> Some LtUL
            | GtUL -> Some LeUL | LeUL -> Some GtUL
            // NOT the float comparisons: with a NaN operand both a compare
            // and its "opposite" are false, so swapping them is wrong
            | _ -> None
        (match inv with Some o -> Some (LPrim (o, args)) | None -> None)
    | _ -> None

let rec private emitLowE (f : Fn) (e : LExpr) : unit =
    match e with
    | LConstW n -> ic f n
    | LConstL n -> lc f n
    // bare `doubleBits`, not the Fpp.Prelude path: the name is BACKEND-OWNED
    // under self-host and only the unqualified use lowers to the builtin
    | LConstF x -> fc f (doubleBits x)
    | LGet r when r.Id > 100000000 -> failwith ("bad reg " + string r.Id + " while emitting " + curFnDbg)
    | LGet r -> lg f (regNm r)
    | LGetGlobal g ->
        // GC: a top-level global lives in the root table — load its slot
        match (if gc then dictTryFind gcGlobalSlots g else None) with
        | Some slot -> gg f "$roots"; ic f (4 * slot); ins f "i32.add"; mem f "i32.load"
        | None -> gg f g
    | LLoad (ty, a, off) ->
        emitLowE f a
        if off >= 0 then memOff f (loadIns ty) off
        else (ic f off; ins f "i32.add"; mem f (loadIns ty))
    | LPrim (op, args) ->
        for a in args do emitLowE f a
        ins f (lowOpIns op)
    | LAlloc n -> emitLowE f n; callf f "$lalloc"
    | LCall (sym, args) ->
        for a in args do emitLowE f a
        callf f sym
    | LTailCall (sym, args) ->
        // args ride the wasm VALUE stack; restoring $sp after evaluating
        // them is safe (the shadow stack is memory, not the value stack) and
        // discharges every push return_call would otherwise skip
        for a in args do emitLowE f a
        (if gc && tailSpReg >= 0 then (lg f (regNm (wReg tailSpReg)); gs f "$sp"))
        retCall f sym
    | LCallIndirect (_, fp, args) ->
        // (env, arg) -> result through table 0: the closure IS the env, and
        // the code index is the word at closure + HDR + 4 (after the class-id
        // header and the kind word). `fp` must be a pure LGet (Core->LowIR
        // binds the closure into a register first), so emitting it twice — once
        // as env, once for the index load — is side-effect free. Stack: env,
        // arg, table-index, then call_indirect.
        emitLowE f fp
        for a in args do emitLowE f a
        emitLowE f (LLoad (W, fp, HDR + 4))
        callIndirect f "$lclo"
    | LCallIdx (nparams, fnidx, args) ->
        // interface dispatch: the args (receiver first), then the table index,
        // then call_indirect with the arity's signature
        for a in args do emitLowE f a
        emitLowE f fnidx
        callIndirect f ("$lfn" + string nparams)
    | LDo (ss, v) ->
        for s in ss do emitLowS f s
        emitLowE f v

/// Does anything here reach a GC safepoint (a call, or an allocation)? An
/// object may MOVE at one, so a pointer read before it is stale after it.
and private hasSafepointE (e : LExpr) : bool =
    match e with
    | LAlloc _ | LCall _ | LTailCall _ | LCallIndirect _ | LCallIdx _ -> true
    | LPrim (_, xs) -> xs |> List.exists hasSafepointE
    | LLoad (_, a, _) -> hasSafepointE a
    | LDo (ss, t) -> hasSafepointE t || ss |> List.exists hasSafepointS
    | _ -> false

and private hasSafepointS (st : LStmt) : bool =
    match st with
    | LCallVoidS _ -> true
    | LSet (_, v) | LSetGlobal (_, v) | LEval v | LBreakIf (_, v) | LReturn v | LThrow v | LSetMany (_, v) -> hasSafepointE v
    | LStore (_, a, _, v) -> hasSafepointE a || hasSafepointE v
    | LMemFill (d, v, n) -> hasSafepointE d || hasSafepointE v || hasSafepointE n
    | LIf (c, a, b) -> hasSafepointE c || List.exists hasSafepointS a || List.exists hasSafepointS b
    | LWhile (c, b) -> hasSafepointE c || List.exists hasSafepointS b
    | LBlock (_, b) -> List.exists hasSafepointS b
    | LTryStmt _ -> true
    | LBreak _ | LTrap -> false

/// Does this branch always LEAVE — throw, trap or return? Nothing after it
/// runs, and for the HOIST that is the whole point: a safepoint on a path
/// that abandons the loop cannot make a hoisted pointer stale for a later
/// iteration, because there is no later iteration. Without this, the
/// allocation inside a bounds check's throw marked every array loop unsafe
/// and the array was re-read from its root slot on every access — which cost
/// more than the compare the check exists for.
and private escapesS (ss : LStmt list) : bool =
    match List.tryLast ss with
    | Some (LThrow _) | Some LTrap | Some (LReturn _) -> true
    | _ -> false

/// hasSafepointS for the hoist: a branch that escapes is not counted. The
/// expression form has to be mirrored too — a statement list reaches the
/// walk through `LDo`, and routing that back to the plain predicate put the
/// throw's allocation back in view.
and private hasSafepointEH (e : LExpr) : bool =
    match e with
    | LAlloc _ | LCall _ | LTailCall _ | LCallIndirect _ | LCallIdx _ -> true
    | LPrim (_, xs) -> xs |> List.exists hasSafepointEH
    | LLoad (_, a, _) -> hasSafepointEH a
    | LDo (ss, t) -> hasSafepointEH t || ss |> List.exists hasSafepointH
    | _ -> false

and private hasSafepointH (st : LStmt) : bool =
    match st with
    | LIf (c, a, b) ->
        hasSafepointEH c
        || (not (escapesS a) && List.exists hasSafepointH a)
        || (not (escapesS b) && List.exists hasSafepointH b)
    | LWhile (c, b) -> hasSafepointEH c || List.exists hasSafepointH b
    | LBlock (_, b) -> List.exists hasSafepointH b
    | LCallVoidS _ -> true
    | LSet (_, v) | LSetGlobal (_, v) | LEval v | LBreakIf (_, v) | LReturn v | LThrow v | LSetMany (_, v) -> hasSafepointEH v
    | LStore (_, a, _, v) -> hasSafepointEH a || hasSafepointEH v
    | LMemFill (d, v, n) -> hasSafepointEH d || hasSafepointEH v || hasSafepointEH n
    | LTryStmt _ -> true
    | LBreak _ | LTrap -> false

/// a store whose address is built from the shadow stack could write the very
/// root slot a hoisted pointer was read from
and private touchesRoots (e : LExpr) : bool =
    match e with
    | LGetGlobal g -> g = "$roots" || g = "$sp"
    | LPrim (_, xs) -> xs |> List.exists touchesRoots
    | LLoad (_, a, _) -> touchesRoots a
    | LDo (ss, t) -> touchesRoots t || ss |> List.exists (fun st -> match st with LSet (_, v) -> touchesRoots v | _ -> true)
    | _ -> false

and private storesRoots (st : LStmt) : bool =
    match st with
    | LStore (_, a, _, _) -> touchesRoots a
    | LMemFill (d, _, _) -> touchesRoots d
    | LIf (_, a, b) -> List.exists storesRoots a || List.exists storesRoots b
    | LWhile (_, b) -> List.exists storesRoots b
    | LBlock (_, b) -> List.exists storesRoots b
    | _ -> false

and private setsGlobalIn (g : string) (st : LStmt) : bool =
    match st with
    | LSetGlobal (g2, _) -> g2 = g
    | LIf (_, a, b) -> List.exists (setsGlobalIn g) a || List.exists (setsGlobalIn g) b
    | LWhile (_, b) -> List.exists (setsGlobalIn g) b
    | LBlock (_, b) -> List.exists (setsGlobalIn g) b
    | _ -> false

/// every `LLoad (W, LGetGlobal g, off)` in here — the shape an array held in a
/// module-level binding takes, read once per element inside a loop
and private globalLoadsE (e : LExpr) (acc : Vec<string * int>) : unit =
    match e with
    // a slot-backed global is not a `global.get`: it emits a LOAD from the root
    // table, which is what makes it worth hoisting at all
    | LGetGlobal g when gc && (dictTryFind gcGlobalSlots g).IsSome -> vecAdd acc (g, 0 - 1)
    | LLoad (W, LGetGlobal g, off) -> vecAdd acc (g, off)
    | LLoad (_, a, _) -> globalLoadsE a acc
    | LPrim (_, xs) | LCall (_, xs) | LTailCall (_, xs) -> for x in xs do globalLoadsE x acc
    | LAlloc a -> globalLoadsE a acc
    | LCallIndirect (_, a, xs) | LCallIdx (_, a, xs) -> globalLoadsE a acc; (for x in xs do globalLoadsE x acc)
    | LDo (ss, t) -> (for st in ss do globalLoadsS st acc); globalLoadsE t acc
    | _ -> ()

and private globalLoadsS (st : LStmt) (acc : Vec<string * int>) : unit =
    match st with
    | LSet (_, v) | LSetGlobal (_, v) | LEval v | LBreakIf (_, v) | LReturn v | LThrow v | LSetMany (_, v) -> globalLoadsE v acc
    | LStore (_, a, _, v) -> globalLoadsE a acc; globalLoadsE v acc
    | LMemFill (d, v, n) -> globalLoadsE d acc; globalLoadsE v acc; globalLoadsE n acc
    | LCallVoidS (_, xs) -> for x in xs do globalLoadsE x acc
    | LIf (c, a, b) -> globalLoadsE c acc; (for x in a do globalLoadsS x acc); (for x in b do globalLoadsS x acc)
    | LWhile (c, b) -> globalLoadsE c acc; (for x in b do globalLoadsS x acc)
    | LBlock (_, b) -> for x in b do globalLoadsS x acc
    | _ -> ()

and private substLoadE (g : string) (off : int) (r : LReg) (e : LExpr) : LExpr =
    match e with
    | LGetGlobal g2 when off = 0 - 1 && g2 = g -> LGet r
    | LLoad (W, LGetGlobal g2, off2) when g2 = g && off2 = off -> LGet r
    | LLoad (ty, a, o) -> LLoad (ty, substLoadE g off r a, o)
    | LPrim (op, xs) -> LPrim (op, xs |> List.map (substLoadE g off r))
    | LCall (f2, xs) -> LCall (f2, xs |> List.map (substLoadE g off r))
    | LTailCall (f2, xs) -> LTailCall (f2, xs |> List.map (substLoadE g off r))
    | LAlloc a -> LAlloc (substLoadE g off r a)
    | LCallIndirect (t, a, xs) -> LCallIndirect (t, substLoadE g off r a, xs |> List.map (substLoadE g off r))
    | LCallIdx (t, a, xs) -> LCallIdx (t, substLoadE g off r a, xs |> List.map (substLoadE g off r))
    | LDo (ss, t) -> LDo (ss |> List.map (substLoadS g off r), substLoadE g off r t)
    | _ -> e

and private substLoadS (g : string) (off : int) (r : LReg) (st : LStmt) : LStmt =
    let se = substLoadE g off r
    match st with
    | LSet (a, v) -> LSet (a, se v)
    | LSetGlobal (a, v) -> LSetGlobal (a, se v)
    | LSetMany (a, v) -> LSetMany (a, se v)
    | LEval v -> LEval (se v)
    | LBreakIf (l, v) -> LBreakIf (l, se v)
    | LReturn v -> LReturn (se v)
    | LThrow v -> LThrow (se v)
    | LStore (ty, a, o, v) -> LStore (ty, se a, o, se v)
    | LMemFill (d, v, n) -> LMemFill (se d, se v, se n)
    | LCallVoidS (f2, xs) -> LCallVoidS (f2, xs |> List.map se)
    | LIf (c, a, b) -> LIf (se c, a |> List.map (substLoadS g off r), b |> List.map (substLoadS g off r))
    | LWhile (c, b) -> LWhile (se c, b |> List.map (substLoadS g off r))
    | LBlock (l, b) -> LBlock (l, b |> List.map (substLoadS g off r))
    | other -> other

/// Hoist a loop-invariant array-pointer read out of a loop that cannot reach a
/// safepoint. A module-level array lives in a root-table slot, so every element
/// access re-loaded the pointer from memory — once per element, on the
/// dependency chain ahead of the element load itself. Nothing inside such a
/// loop can move the object or rewrite the slot, so one read before the loop
/// answers for all of them.
and private hoistE (ctx : LowCtx) (e : LExpr) : LExpr =
    match e with
    | LDo (ss, t) -> LDo (hoistStmts ctx ss, hoistE ctx t)
    | LPrim (op, xs) -> LPrim (op, xs |> List.map (hoistE ctx))
    | LCall (f2, xs) -> LCall (f2, xs |> List.map (hoistE ctx))
    | LTailCall (f2, xs) -> LTailCall (f2, xs |> List.map (hoistE ctx))
    | LLoad (ty, a, o) -> LLoad (ty, hoistE ctx a, o)
    | LAlloc a -> LAlloc (hoistE ctx a)
    | LCallIndirect (t, a, xs) -> LCallIndirect (t, hoistE ctx a, xs |> List.map (hoistE ctx))
    | LCallIdx (t, a, xs) -> LCallIdx (t, hoistE ctx a, xs |> List.map (hoistE ctx))
    | _ -> e

and private hoistStmts (ctx : LowCtx) (ss : LStmt list) : LStmt list =
    ss |> List.collect (fun st ->
        match st with
        | LWhile (c, body) ->
            let body = hoistStmts ctx body
            let safe =
                not (hasSafepointEH c) && not (List.exists hasSafepointH body)
                && not (List.exists storesRoots body)
            if not safe then [ LWhile (hoistE ctx c, body) ]
            else
                let cands = vecNew<string * int> ()
                for st2 in body do globalLoadsS st2 cands
                globalLoadsE c cands
                let uniq =
                    vecToList cands
                    |> List.filter (fun (g, _) -> not (List.exists (setsGlobalIn g) body))
                    |> List.distinct
                if List.isEmpty uniq then [ LWhile (hoistE ctx c, body) ]
                else
                    let mutable pre = []
                    let mutable c2 = c
                    let mutable b2 = body
                    for (g, off) in uniq do
                        let r = wReg (freshTmp ctx)
                        let src = if off = 0 - 1 then LGetGlobal g else LLoad (W, LGetGlobal g, off)
                        pre <- pre @ [ LSet (r, src) ]
                        c2 <- substLoadE g off r c2
                        b2 <- b2 |> List.map (substLoadS g off r)
                    pre @ [ LWhile (c2, b2) ]
        | LIf (c, a, b) -> [ LIf (hoistE ctx c, hoistStmts ctx a, hoistStmts ctx b) ]
        | LBlock (l, b) -> [ LBlock (l, hoistStmts ctx b) ]
        | LSet (r, v) -> [ LSet (r, hoistE ctx v) ]
        | LSetGlobal (g, v) -> [ LSetGlobal (g, hoistE ctx v) ]
        | LEval v -> [ LEval (hoistE ctx v) ]
        | LStore (ty, a, o, v) -> [ LStore (ty, hoistE ctx a, o, hoistE ctx v) ]
        | other -> [ other ])

/// `LLoad (W, LGet slot, 0)` -> `LGet src`: undo a slot read, for a slot that
/// turned out not to be needed.
and private substSlotRead (slot : LReg) (src : LReg) (e : LExpr) : LExpr =
    match e with
    | LLoad (W, LGet r, 0) when r.Id = slot.Id -> LGet src
    | LLoad (ty, a, o) -> LLoad (ty, substSlotRead slot src a, o)
    | LPrim (op, xs) -> LPrim (op, xs |> List.map (substSlotRead slot src))
    | LCall (f2, xs) -> LCall (f2, xs |> List.map (substSlotRead slot src))
    | LTailCall (f2, xs) -> LTailCall (f2, xs |> List.map (substSlotRead slot src))
    | LAlloc a -> LAlloc (substSlotRead slot src a)
    | LCallIndirect (t, a, xs) -> LCallIndirect (t, substSlotRead slot src a, xs |> List.map (substSlotRead slot src))
    | LCallIdx (t, a, xs) -> LCallIdx (t, substSlotRead slot src a, xs |> List.map (substSlotRead slot src))
    | LDo (ss, t) -> LDo (ss |> List.map (substSlotReadS slot src), substSlotRead slot src t)
    | _ -> e

and private substSlotReadS (slot : LReg) (src : LReg) (st : LStmt) : LStmt =
    let se = substSlotRead slot src
    match st with
    | LSet (a, v) -> LSet (a, se v)
    | LSetGlobal (a, v) -> LSetGlobal (a, se v)
    | LSetMany (a, v) -> LSetMany (a, se v)
    | LEval v -> LEval (se v)
    | LBreakIf (l, v) -> LBreakIf (l, se v)
    | LReturn v -> LReturn (se v)
    | LThrow v -> LThrow (se v)
    | LStore (ty, a, o, v) -> LStore (ty, se a, o, se v)
    | LMemFill (d, v, n) -> LMemFill (se d, se v, se n)
    | LCallVoidS (f2, xs) -> LCallVoidS (f2, xs |> List.map se)
    | LIf (c, a, b) -> LIf (se c, a |> List.map (substSlotReadS slot src), b |> List.map (substSlotReadS slot src))
    | LWhile (c, b) -> LWhile (se c, b |> List.map (substSlotReadS slot src))
    | LBlock (l, b) -> LBlock (l, b |> List.map (substSlotReadS slot src))
    | other -> other

/// Is this slot READ after a safepoint? A value only needs rooting if it is
/// live ACROSS one — `check t = match t with Leaf -> 1 | Node (l, r) -> 1 +
/// check l + check r` reads `t` only to pull `l` and `r` out, well before the
/// recursive calls, so rooting it buys nothing.
///
/// Walked in evaluation order with a "a safepoint has happened" flag. A LOOP is
/// conservative: a read at the top of the body follows the previous iteration's
/// safepoint, so any read inside a loop that can collect counts.
and private readAfterSafepoint (slot : int) (body : LExpr) : bool =
    let mutable hit = false
    let rec goE (e : LExpr) (seen : bool) : bool =
        if hit then true
        else
        match e with
        | LLoad (W, LGet r, 0) when r.Id = slot -> (if seen then hit <- true); seen
        | LLoad (_, a, _) -> goE a seen
        | LPrim (_, xs) -> List.fold (fun sn x -> goE x sn) seen xs
        | LCall (_, xs) | LTailCall (_, xs) -> (List.fold (fun sn x -> goE x sn) seen xs) |> ignore; true
        | LAlloc a -> goE a seen |> ignore; true
        | LCallIndirect (_, a, xs) | LCallIdx (_, a, xs) ->
            (List.fold (fun sn x -> goE x sn) (goE a seen) xs) |> ignore; true
        | LDo (ss, t) -> goE t (List.fold (fun sn st -> goS st sn) seen ss)
        | _ -> seen
    and goS (st : LStmt) (seen : bool) : bool =
        if hit then true
        else
        match st with
        | LSet (_, v) | LSetGlobal (_, v) | LEval v | LBreakIf (_, v) | LReturn v | LThrow v | LSetMany (_, v) -> goE v seen
        | LStore (_, a, _, v) -> goE v (goE a seen)
        | LMemFill (d, v, n) -> goE n (goE v (goE d seen))
        | LCallVoidS (_, xs) -> (List.fold (fun sn x -> goE x sn) seen xs) |> ignore; true
        | LIf (c, a, b) ->
            let sc = goE c seen
            let sa = List.fold (fun sn x -> goS x sn) sc a
            let sb = List.fold (fun sn x -> goS x sn) sc b
            sa || sb
        | LWhile (c, b) ->
            // the body may run again after its own safepoint
            let loops = List.exists hasSafepointS b || hasSafepointE c
            let s0 = goE c (seen || loops)
            List.fold (fun sn x -> goS x sn) s0 b
        | LBlock (_, b) -> List.fold (fun sn x -> goS x sn) seen b
        | LTryStmt (v, _, _, hs) -> (goE v true) |> ignore; List.fold (fun sn x -> goS x sn) true hs
        | _ -> seen
    goE body false |> ignore
    hit

/// Collect the registers a shadow-stack slot ADDRESS is bound to: the idiom is
/// `r = $roots + $sp`, then `[r] = value`, then `$sp += 4`.
and private slotAddrRegs (e : LExpr) (acc : Dict<int, bool>) : unit =
    match e with
    | LDo (ss, t) -> (for st in ss do slotAddrRegsS st acc); slotAddrRegs t acc
    | LPrim (_, xs) -> for x in xs do slotAddrRegs x acc
    | LLoad (_, a, _) -> slotAddrRegs a acc
    | _ -> ()

and private slotAddrRegsS (st : LStmt) (acc : Dict<int, bool>) : unit =
    match st with
    | LSet (r, LPrim (AddW, [ LGetGlobal "$roots"; LGetGlobal "$sp" ])) -> dictSet acc r.Id true
    | LSet (_, v) | LSetGlobal (_, v) | LEval v | LBreakIf (_, v) | LReturn v | LThrow v | LSetMany (_, v) -> slotAddrRegs v acc
    | LStore (_, a, _, v) -> slotAddrRegs a acc; slotAddrRegs v acc
    | LIf (c, a, b) -> slotAddrRegs c acc; (for x in a do slotAddrRegsS x acc); (for x in b do slotAddrRegsS x acc)
    | LWhile (c, b) -> slotAddrRegs c acc; (for x in b do slotAddrRegsS x acc)
    | LBlock (_, b) -> for x in b do slotAddrRegsS x acc
    | _ -> ()

/// A function body that cannot reach a safepoint cannot have anything moved
/// under it, so its shadow-stack slots buy nothing: the push, the `$sp` bump
/// and — the part that actually costs — every read going through memory rather
/// than a register. `height t = match t with Nil -> 0 | Node (_,_,_,_,h) -> h`
/// rooted its argument TWICE for a body that cannot collect, and stood at 24%
/// of the avl benchmark.
///
/// The slot register is repurposed to hold the VALUE: `[r] = v` becomes
/// `r = v` and every `[r]` read becomes `r`. `$sp` updates are dropped in
/// matched pairs — nothing in a safepoint-free body can observe them.
and private stripLeafRoots (body : LExpr) : LExpr =
    if hasSafepointE body then body
    else
        let marks = dictNew<int, bool> ()
        slotAddrRegs body marks
        if List.isEmpty (dictPairs marks) then body
        else
            let isSlot (id : int) = (dictTryFind marks id).IsSome
            let rec goE (e : LExpr) : LExpr =
                match e with
                | LLoad (W, LGet r, 0) when isSlot r.Id -> LGet r
                | LLoad (ty, a, o) -> LLoad (ty, goE a, o)
                | LPrim (op, xs) -> LPrim (op, xs |> List.map goE)
                | LCall (f2, xs) -> LCall (f2, xs |> List.map goE)
                | LTailCall (f2, xs) -> LTailCall (f2, xs |> List.map goE)
                | LAlloc a -> LAlloc (goE a)
                | LCallIndirect (t, a, xs) -> LCallIndirect (t, goE a, xs |> List.map goE)
                | LCallIdx (t, a, xs) -> LCallIdx (t, goE a, xs |> List.map goE)
                | LDo (ss, t) -> LDo (goS ss, goE t)
                | _ -> e
            and goS (ss : LStmt list) : LStmt list =
                ss |> List.collect (fun st ->
                    match st with
                    | LSet (r, LPrim (AddW, [ LGetGlobal "$roots"; LGetGlobal "$sp" ])) when isSlot r.Id -> []
                    | LSetGlobal ("$sp", _) -> []
                    | LStore (W, LGet r, 0, v) when isSlot r.Id -> [ LSet (r, goE v) ]
                    | LSet (r, v) -> [ LSet (r, goE v) ]
                    | LSetGlobal (g, v) -> [ LSetGlobal (g, goE v) ]
                    | LSetMany (rs, v) -> [ LSetMany (rs, goE v) ]
                    | LEval v -> [ LEval (goE v) ]
                    | LBreakIf (l, v) -> [ LBreakIf (l, goE v) ]
                    | LReturn v -> [ LReturn (goE v) ]
                    | LThrow v -> [ LThrow (goE v) ]
                    | LStore (ty, a, o, v) -> [ LStore (ty, goE a, o, goE v) ]
                    | LMemFill (d, v, n) -> [ LMemFill (goE d, goE v, goE n) ]
                    | LIf (c, a, b) -> [ LIf (goE c, goS a, goS b) ]
                    | LWhile (c, b) -> [ LWhile (goE c, goS b) ]
                    | LBlock (l, b) -> [ LBlock (l, goS b) ]
                    | other -> [ other ])
            goE body

and private emitLowS (f : Fn) (s : LStmt) : unit =
    match s with
    | LMemFill (d, v, n) -> emitLowE f d; emitLowE f v; emitLowE f n; memFill f
    | LStore (ty, a, off, v) ->
        emitLowE f a
        (if off < 0 then (ic f off; ins f "i32.add"))
        emitLowE f v
        if off >= 0 then memOff f (storeIns ty) off else mem f (storeIns ty)
    | LSet (r, e) -> emitLowE f e; ls f (regNm r)
    // the results land on the stack left to right, so the LAST register is
    // filled first
    | LSetMany (rs, e) ->
        emitLowE f e
        for r in List.rev rs do ls f (regNm r)
    | LSetGlobal (g, e) ->
        match (if gc then dictTryFind gcGlobalSlots g else None) with
        | Some slot -> gg f "$roots"; ic f (4 * slot); ins f "i32.add"; emitLowE f e; mem f "i32.store"
        | None -> emitLowE f e; gs f g
    | LEval e -> emitLowE f e; ins f "drop"
    | LCallVoidS (sym, args) ->
        for a in args do emitLowE f a
        callf f sym
    // a CONSTANT-TRUE if with no else is a statement GROUP, not a branch:
    // `lowStructBind` answers a list where one statement is wanted, and
    // `LIf (LConstW 1, many, [])` is how that list travels. Emitting a real
    // wasm block for it cost every by-value struct binding a branch — ten of
    // them per iteration in the box-extend loop.
    | LIf (LConstW 1, t, []) ->
        for s in t do emitLowS f s
    | LIf (c, t, el) ->
        emitLowE f c; ifE f
        for s in t do emitLowS f s
        elseB f
        for s in el do emitLowS f s
        endB f
    | LWhile (c, body) ->
        blockE f "$wb"; loopE f "$wl"
        // the exit test is the guard NEGATED. Emitting `cond; i32.eqz` spends
        // an instruction per iteration on every loop in the language; a
        // comparison negates by swapping the opcode, which costs nothing.
        (match negateCmp c with
         | Some c2 -> emitLowE f c2
         | None -> emitLowE f c; ins f "i32.eqz")
        brIf f "$wb"
        for s in body do emitLowS f s
        br f "$wl"; endB f; endB f
    | LBlock (lbl, body) ->
        blockE f lbl
        for s in body do emitLowS f s
        endB f
    | LBreakIf (lbl, c) -> emitLowE f c; brIf f lbl
    | LBreak lbl -> br f lbl
    | LTrap -> ins f "unreachable"
    | LReturn e -> emitLowE f e; ins f "return"
    | LThrow e -> emitLowE f e; throwExn f
    | LTryStmt (body, res, exn, catchStmts) ->
        // block $tdone { block $tcatch (i32) { try_table (i32) (catch → $tcatch)
        //   <body:i32> } res := ·; br $tdone } exn := ·; <handler>; rethrow }
        blockE f "$tdone"
        blockI f "$tcatch"
        tryTableI f "$tcatch"
        emitLowE f body
        endB f                       // end try_table — body value on stack
        ls f (regNm res)
        br f "$tdone"
        endB f                       // end $tcatch — caught value on stack
        ls f (regNm exn)
        for s in catchStmts do emitLowS f s
        lg f (regNm exn); throwExn f  // no handler matched: re-throw outward
        endB f                       // end $tdone

// emit one function (or init) through LowIR: allocate a register per param and
// per let, declare the wasm locals for them, then the body. `finish` stores a
// global for an init and does nothing for an ordinary function.
// Pre-assign a register and cell mark to every `let rec f = fun … and …` member
// anywhere in a body BEFORE it is lowered. The rec-group lowering does this too,
// but only when it REACHES the group; eta-expansion can lift a bare member
// reference (`List.map quoteTy xs` -> `… (fun a -> quoteTy a) …`) to a position
// that lowers earlier, and then the reference found no register and stubbed the
// whole function (a `let rec … and quoteTy` in `lower` did exactly this under
// self-host). freshReg is idempotent, so the group lowering reuses these slots.
// Pre-assign a register and cell mark to every `let rec f = fun … and …` member
// reachable from a body BEFORE it is lowered. The rec-group lowering does this
// too, but only when it REACHES the group; eta-expansion can lift a bare member
// reference (`List.map quoteTy xs`) to a spot that lowers earlier, and the
// reference then finds no register and stubs the whole function (a `let rec …
// and quoteTy` inside `lower` did exactly this under self-host). freshReg is
// idempotent, so the group lowering reuses these slots.
let rec private preRecGroups (ctx : LowCtx) (e : Expr) : unit =
    match e with
    | ELet (true, _, _, ELam _, _) ->
        let members, body = recGroupOf e
        for v, _ in members do
            freshReg ctx (key v) |> ignore
            dictSet ctx.LSt.CellVars (key v) true
        for _, lam in members do preRecGroups ctx lam
        preRecGroups ctx body
    | ELam (_, b) -> preRecGroups ctx b
    | ELet (_, _, _, a, b) | EWhile (a, b) | EIndex (_, a, b) | EArrayCreate (_, a, b) -> preRecGroups ctx a; preRecGroups ctx b
    | EApp (f, xs) -> preRecGroups ctx f; List.iter (preRecGroups ctx) xs
    | EIf (a, b, c) | EIndexSet (_, a, b, c) -> preRecGroups ctx a; preRecGroups ctx b; preRecGroups ctx c
    | EMatch (s, cs) | ETry (s, cs) -> preRecGroups ctx s; for _, gd, b in cs do (match gd with Some x -> preRecGroups ctx x | None -> ()); preRecGroups ctx b
    | ESeq xs | EPrim (_, xs) | ETuple xs | EListLit xs | ECtor (_, _, xs) | EArray (_, xs) -> List.iter (preRecGroups ctx) xs
    | ERecord (_, fs) -> for _, x in fs do preRecGroups ctx x
    | ERecordExt (_, b, fs) -> preRecGroups ctx b; for _, x in fs do preRecGroups ctx x
    | EField (r, _, _) | EArrayLen (_, r) | ECast (_, r, _) | ETypeTest (_, r) | EArrayPin (_, r) | EArrayUnpin (_, r) | EArrayBytes (_, r) | EAssign (_, r) -> preRecGroups ctx r
    | EFieldSet (r, _, _, x) -> preRecGroups ctx r; preRecGroups ctx x
    | EIfaceCall (_, _, r, xs) -> preRecGroups ctx r; List.iter (preRecGroups ctx) xs
    | _ -> ()

/// A LowIR body as text — the debug view behind FPP_TREE_DUMP. Registers are
/// `g<id>`, a set is `s<id>=`, so a tree that names a register nothing binds
/// (or a global the module never declares) is legible at a glance.
let rec dumpLowE (e : LExpr) : string =
    match e with
    | LConstW n -> "w" + string n
    | LConstL _ -> "l"
    | LConstF _ -> "f"
    | LGet r -> "g" + string r.Id
    | LGetGlobal n -> "G(" + n + ")"
    | LLoad (_, a, o) -> "ld[" + dumpLowE a + "+" + string o + "]"
    | LPrim (_, xs) -> "p(" + String.concat " " (List.map dumpLowE xs) + ")"
    | LCall (n, xs) -> "c:" + n + "(" + String.concat " " (List.map dumpLowE xs) + ")"
    | LTailCall (n, xs) -> "tc:" + n + "(" + String.concat " " (List.map dumpLowE xs) + ")"
    | LAlloc a -> "al(" + dumpLowE a + ")"
    | LCallIndirect (_, a, xs) -> "ci(" + dumpLowE a + ";" + String.concat " " (List.map dumpLowE xs) + ")"
    | LCallIdx (i, a, xs) -> "cx" + string i + "(" + dumpLowE a + ";" + String.concat " " (List.map dumpLowE xs) + ")"
    | LDo (ss, e2) -> "do{" + String.concat "; " (List.map dumpS ss) + "}" + dumpLowE e2
and dumpS (st2 : LStmt) : string =
    match st2 with
    | LStore (_, a, o, b) -> "st[" + dumpLowE a + "+" + string o + "]=" + dumpLowE b
    | LMemFill (d, v, n) -> "fill[" + dumpLowE d + "]=" + dumpLowE v + "*" + dumpLowE n
    | LSet (r, e2) -> "s" + string r.Id + "=" + dumpLowE e2
    | LSetMany (rs, e2) -> "sm[" + String.concat "," (rs |> List.map (fun r -> string r.Id)) + "]=" + dumpLowE e2
    | LSetGlobal (n, e2) -> "SG(" + n + ")=" + dumpLowE e2
    | LEval e2 -> "ev " + dumpLowE e2
    | LCallVoidS (n, xs) -> "cv:" + n + "(" + String.concat " " (List.map dumpLowE xs) + ")"
    | LIf (c, a, b) -> "if(" + dumpLowE c + "){" + String.concat "; " (List.map dumpS a) + "}{" + String.concat "; " (List.map dumpS b) + "}"
    | LWhile (c, b) -> "wh(" + dumpLowE c + "){" + String.concat "; " (List.map dumpS b) + "}"
    | LBlock (n, b) -> "bl:" + n + "{" + String.concat "; " (List.map dumpS b) + "}"
    | LBreakIf (n, e2) -> "bi:" + n + "(" + dumpLowE e2 + ")"
    | LBreak n -> "br:" + n
    | LTrap -> "trap"
    | LReturn e2 -> "ret " + dumpLowE e2
    | LThrow e2 -> "th " + dumpLowE e2
    | LTryStmt (b, r1, r2, hs) -> "try{" + dumpLowE b + "}r" + string r1.Id + ",r" + string r2.Id + "{" + String.concat "; " (List.map dumpS hs) + "}"

let private emitFuncLow (st : St) (m : Mod) (dbgName : string) (brPays : Dict<string, string>) (isInit : bool) (sig_ : (LTy list * LTy) option) (structPlan : string option list) (byrefPlan : bool list) (retStruct : string option) (witnessVars : (int * int) list) (selfWits : (int * int) list) (constWits : (int * LExpr) list) (ps : VarId list) (paramTypes : Type list) (body : Expr) (finish : Fn -> unit) : unit =
    curFnDbg <- dbgName
    (if System.Environment.GetEnvironmentVariable "FPP_FNWIT" = dbgName then
        eprintfn "FNWIT %s witnessVars=[%s] paramVars=[%s] selfWits=[%s]" dbgName
            (witnessVars |> List.map (fun (a,b) -> string a + "/" + string b) |> String.concat ",")
            (paramTypes |> List.map (fun t -> match prune t with TVar v -> "tv" + string v.Id | TCon (n,_) -> n | _ -> "?") |> String.concat ",")
            (selfWits |> List.map (fun (v,o) -> string v + "@" + string o) |> String.concat ","))
    let ctx = { LSt = st; Regs = dictNew (); EnvReg = -1; RegTys = vecNew (); VarScalar = dictNew (); VarKind = dictNew (); StructVars = dictNew (); Witness = dictNew (); ClassCtorWits = []; SretDst = None; BrPays = brPays; BrPost = []; OobUsed = false; ClassWit = None; EnvAddr = None; Slotted = dictNew (); ActiveGen = []; SlottedGen = []; NReg = 0 }
    // hidden witness-pointer params come FIRST (i32), one per quantified type
    // var, recorded in ctx.Witness so a generic aggregate can read the element
    // type's witness. Regular params follow.
    let wnames = witnessVars |> List.mapi (fun i (vid, pid) -> let r = freshReg ctx ("$w" + string i) in dictSet ctx.Witness vid r; (if pid <> vid then dictSet ctx.Witness pid r); regNm (wReg r))
    // a BY-VALUE struct parameter arrives as its FIELDS, each in its own
    // typed register: no object, nothing for the collector to manage. Only a
    // use of the whole value materialises one.
    // the plan comes from the REGISTERED signature, never from the binder
    // schemes: a stamped generic's binders can still read `'a` where the
    // function's own scheme says the struct, and the two ends must agree on
    // how many values cross the call
    let paramPlan0 =
        if List.length structPlan = List.length ps then
            List.map2 (fun pv tn ->
                pv, (match tn with Some n -> structAbiOf st n | None -> None)) ps structPlan
        else ps |> List.map (fun pv -> pv, None)
    // expand ONLY when the declared signature says so: a vtable-reachable
    // member keeps the uniform one-pointer-per-parameter shape, and emitting
    // fields into it would read parameters the type does not have
    // a BYREF parameter is ONE value wide (its pointer), not its leaves. This
    // width is checked against the registered signature, and counting leaves
    // for a byref parameter made the two disagree — the fallback then dropped
    // EVERY struct parameter back to one word while the signature still said
    // four, so the locals and the wasm parameter types drifted apart.
    let planWidth =
        paramPlan0
        |> List.mapi (fun i (_, sfs) ->
            let isBr =
                List.length byrefPlan = List.length paramPlan0
                && (match List.tryItem i byrefPlan with Some b -> b | None -> false)
            match sfs with
            | Some _ when isBr -> 1
            | Some fs -> List.length fs
            | None -> 1)
        |> List.sum
    let paramPlan =
        match sig_ with
        | Some (paramTys, _) when List.length paramTys = planWidth -> paramPlan0
        | _ -> ps |> List.map (fun pv -> pv, None)
    // a BYREF parameter arrives as ONE pointer; its leaves are copied into
    // registers by the preamble below. They cannot be allocated here: wasm
    // wants every parameter before any local, and these are locals.
    let byrefBinds = vecNew<VarId * (string * int * LTy * string) list * int> ()
    let pnames =
        paramPlan |> List.mapi (fun i (pv, sfs) ->
            let isBr =
                List.length byrefPlan = List.length paramPlan
                && (match List.tryItem i byrefPlan with Some b -> b | None -> false)
            match sfs with
            | Some fields when isBr ->
                let pr = freshReg ctx (key pv + "$ptr")
                vecAdd byrefBinds (pv, fields, pr)
                [ regNm (wReg pr) ]
            | Some fields ->
                let fmap = dictNew<string, int> ()
                let names =
                    fields |> List.map (fun (fn, _, vty, _) ->
                        let r = freshTmpT ctx vty
                        dictSet fmap fn r
                        regNm { Id = r; RTy = vty })
                dictSet ctx.StructVars (key pv) ((match structTyName st (List.item (List.findIndex (fun (p2, _) -> key p2 = key pv) paramPlan) paramTypes) with Some tn -> tn | None -> ""), fmap)
                names
            | None -> [ regNm (wReg (freshReg ctx (key pv))) ])
        |> List.concat
    // the sret DESTINATION is a real parameter, so it must own a register:
    // without one the register numbering and the wasm local indices drift
    // apart and the first temp lands on a slot nobody declared
    let sretReg = match retStruct with Some _ when not isInit -> Some (freshReg ctx "$sret") | _ -> None
    let pnames = wnames @ pnames @ (match sretReg with Some r -> [ regNm (wReg r) ] | None -> [])
    // THE COPY, in the preamble: one load per leaf out of the caller's slot.
    // After this the callee owns its value exactly as the flattened ABI gave
    // it — the pointer is dead, so nothing can alias through it, a store into
    // the caller's struct cannot be observed, and every existing field-read
    // path keeps working unchanged because StructVars still maps to registers.
    let byrefPreamble =
        vecToList byrefBinds
        |> List.collect (fun (pv, fields, pr) ->
            let fmap = dictNew<string, int> ()
            let stmts =
                fields |> List.map (fun (fn, off, vty, kind) ->
                    let r = freshTmpT ctx vty
                    dictSet fmap fn r
                    let (sty, _) = optGet (storLTy kind)
                    LSet ({ Id = r; RTy = vty }, LLoad (sty, LGet (wReg pr), off)))
            let tn =
                match List.tryFindIndex (fun (p2, _) -> key p2 = key pv) paramPlan with
                | Some idx ->
                    (match List.tryItem idx paramTypes with
                     | Some pt -> (match structTyName st pt with Some n -> n | None -> "")
                     | None -> "")
                | None -> ""
            dictSet ctx.StructVars (key pv) (tn, fmap)
            stmts)
    // this ctor's class-param witnesses (for the class ERecord it builds).
    ctx.ClassCtorWits <- witnessVars
    // a method of a Canon generic class reads its class-param witnesses off
    // `self` (ps[0]) at construction-time trailing slots, seeding ctx.Witness so
    // the same routing (cmpv/hash/generic-cons) that serves function type vars
    // serves the class' type vars. (int off) is the byte offset of slot j.
    let selfPreamble =
        match ps with
        | self0 :: _ when not (List.isEmpty selfWits) ->
            let selfReg = regOf ctx (key self0)
            let wbReg = freshTmp ctx
            let tblPtr = LLoad (W, LGetGlobal "$roots", 4 * gcWitOffSlot)
            let wbInit = LSet (wReg wbReg, LLoad (W, LPrim (AddW, [ tblPtr; LPrim (MulW, [ lowHeaderCid (wReg selfReg); LConstW 4 ]) ]), 8))
            wbInit ::
            (selfWits |> List.collect (fun (vid, j) ->
                let r = freshTmp ctx
                dictSet ctx.Witness vid r
                // The slot holds the witness TAGGED (see the construction), so no
                // tracer ever follows it; untag to get the pointer back. ZERO
                // means the receiver carries no witness area after all — a class
                // whose cid has a WitOff entry but whose construction stored
                // none — and the honest answer there is the UNKNOWN witness, not
                // a wild pointer computed from 0.
                [ LSet (wReg r, LLoad (W, LPrim (AddW, [ LGet (wReg selfReg); LPrim (AddW, [ LGet (wReg wbReg); LConstW (4 * j) ]) ]), 0))
                  LIf (LPrim (EqW, [ LGet (wReg r); LConstW 0 ]),
                       [ LSet (wReg r, witnessPtrRMK ctx.LSt 4 4 2 5) ],
                       [ LSet (wReg r, LPrim (SubW, [ LGet (wReg r); LConstW 1 ])) ]) ]))
        // NO WITNESS AREA: read the receiver's type arguments off its
        // DESCRIPTOR instead. A class that stores an area keeps it — the area
        // records what was passed AT CONSTRUCTION, which for a canonical
        // instance says more than its type name can, since the canonical type
        // is one shape for every instantiation. This is the other case: a
        // class that never got an area, whose methods therefore had NO witness
        // channel at all and fell back to `obj` at every generic call.
        //
        // A stamped instance's descriptor names its arguments exactly. Where
        // it records none, the answer is the UNKNOWN witness — conservative,
        // and strictly better than the uniform one those sites used to get,
        // which claims "this word is a pointer" of something that may be a raw
        // scalar.
        | self0 :: _ when gc && List.isEmpty selfWits ->
            let argWits =
                match paramTypes with
                | pt0 :: _ ->
                    (match prune pt0 with
                     | TCon (_, targs) when not (List.isEmpty targs) ->
                         targs
                         |> List.mapi (fun j a -> match prune a with TVar vv -> Some (vv.Id, j) | _ -> None)
                         |> List.choose id
                         |> List.filter (fun (vid, _) -> (dictTryFind ctx.Witness vid).IsNone)
                     | _ -> [])
                | [] -> []
            if List.isEmpty argWits then []
            else
                let selfReg = regOf ctx (key self0)
                let argsReg = freshTmp ctx
                let tid = LPrim (ShrUW, [ LLoad (W, LGet (wReg selfReg), 0); LConstW 1 ])
                let desc = LLoad (W, LPrim (AddW, [ LGetGlobal "$tiidx"; LPrim (ShlW, [ tid; LConstW 2 ]) ]), 0)
                LSet (wReg argsReg, LLoad (W, desc, 4 * TypeInfo.TIW_ARGS)) ::
                (argWits |> List.collect (fun (vid, j) ->
                    let r = freshTmp ctx
                    dictSet ctx.Witness vid r
                    [ LIf (LPrim (EqW, [ LGet (wReg argsReg); LConstW 0 ]),
                           [ LSet (wReg r, witnessPtrRMK ctx.LSt 4 4 2 5) ],
                           [ LSet (wReg r, LLoad (W, LGet (wReg argsReg), 4 * j)) ]) ]))
        | _ -> []
    // a STAMPED generic-class member: its class type param is concrete here, so
    // seed a CONSTANT static witness for it (the receiver is fully concrete, so
    // there is no `self` slot to read — the type is known at stamp time). The
    // residual `'k` op then routes by that refMask instead of $cmpv/$hashv.
    let constPreamble =
        constWits |> List.map (fun (vid, witExpr) ->
            let r = freshTmp ctx
            dictSet ctx.Witness vid r
            (if List.length constWits = 1 then ctx.ClassWit <- Some r)
            LSet (wReg r, witExpr))
    // a specialized scalar ABI: each scalar param arrives UNBOXED in a typed
    // local (registered in VarScalar so reads re-box, just like a scalar let);
    // a scalar return is unboxed off the body's boxed word before the return.
    let retTy =
        match sig_ with
        | Some (paramTys, ret) ->
            // walk the plan and the ABI together: a struct parameter already
            // owns its typed field registers, an ordinary scalar one gets its
            // register retyped here
            let mutable rest = paramTys
            // a BYREF struct parameter consumes ONE abi slot (its pointer),
            // not its leaves — walking it as leaves shifted every following
            // parameter's type by N-1 and retyped locals that were already
            // correct (the validator caught it as an f64 local used as a
            // store address)
            let brIdx = ref 0
            for pv, sfs in paramPlan do
                let isBr =
                    List.length byrefPlan = List.length paramPlan
                    && (match List.tryItem brIdx.Value byrefPlan with Some b -> b | None -> false)
                brIdx.Value <- brIdx.Value + 1
                match sfs with
                | Some _ when isBr -> rest <- (match rest with _ :: more -> more | [] -> [])
                | Some fields -> rest <- List.skip (min (List.length fields) (List.length rest)) rest
                | None ->
                    (match rest with
                     | ty :: more ->
                         (match ty with
                          | W -> ()
                          | _ -> let id = regOf ctx (key pv) in vecSet ctx.RegTys id ty; dictSet ctx.VarScalar (key pv) ty)
                         rest <- more
                     | [] -> ())
            ret
        | None -> W
    // GC: root each ref-typed (non-scalar) parameter on the shadow stack for the
    // body's duration — a param is a wasm local the collector never scans, so a
    // pointer param used after an allocating call would go stale (the tokenizer's
    // `loop` cons'd onto its `acc` after an allocating scan moved it). Reads go
    // through the slot's stable address (ctx.Slotted). Witness-pointer params are
    // static, never rooted.
    // a concretely-typed PARAMETER records its kind so a use as a generic
    // aggregate element classifies precisely even where the use-site scheme is
    // still `'a` (a stamped clone's binder schemes are substituted; its use
    // sites are not).
    (if gc then
        List.zip ps paramTypes |> List.iter (fun (pv, ty) ->
            if (scalarLTy ty).IsNone && (dictTryFind ctx.StructVars (key pv)).IsNone then
                match refKindOfTy ty with
                | RKGen -> ()
                | k -> dictSet ctx.VarKind (key pv) k))
    let rootParams =
        if gc then
            List.zip ps paramTypes
            // a REF param roots in a plain slot; a GENERIC param with NO
            // witness is on the canonical TAGGED form and roots the same
            // way (the Dictionary's dictSlotH key went stale un-rooted);
            // a GENERIC with a witness stays on ActiveGen's conditional
            // rooting (at a raw stamp its W lane holds a raw even int the
            // scanner must never chase); RAW/scalar params never root.
            |> List.filter (fun (pv, ty) ->
                // a BY-VALUE struct param is fields in registers: no pointer,
                // nothing to root (and no register of its own to read)
                (dictTryFind ctx.StructVars (key pv)).IsNone
                && (scalarLTy ty).IsNone && (dictTryFind ctx.VarScalar (key pv)).IsNone
                && (match refKindOfTy ty with
                    | RKRef -> true
                    | RKGen -> (match prune ty with
                                | TVar tv -> (dictTryFind ctx.Witness tv.Id).IsNone
                                | _ -> true)
                    | RKRaw -> false))
            |> List.map (fun (pv, _) -> pv, freshTmp ctx)
        else []
    for pv, slotReg in rootParams do dictSet ctx.Slotted (key pv) (LGet (wReg slotReg))
    // GC: a GENERIC (`'a`) param whose element witness is in scope is rooted
    // conditionally across safepoints (a raw 'a must not reach the pointer scanner),
    // for the whole body — its register is its scope. Fixes a stale generic head in
    // `x :: rest` where `x` is a param held across an allocating call.
    ctx.ActiveGen <-
        (if gc then
            List.zip ps paramTypes
            |> List.choose (fun (pv, ty) ->
                match prune ty with
                // a BY-VALUE struct param has no register of its own — its
                // fields do — and holds no pointer to root
                | TVar tv when (dictTryFind ctx.StructVars (key pv)).IsNone
                               && (dictTryFind ctx.VarScalar (key pv)).IsNone && (dictTryFind ctx.LSt.CellVars (key pv)).IsNone ->
                    (match dictTryFind ctx.Witness tv.Id with Some w -> Some (regOf ctx (key pv), w) | None -> None)
                | _ -> None)
         else [])
    let sink = vecNew ()
    st.GapSink <- Some sink
    preRecGroups ctx body
    // SELF-tail-calls: mark the body's tail applications; a full-arity call
    // to THIS function there lowers to LTailCall (wasm return_call). The
    // entry $sp is saved (gc) so the transfer can discharge every
    // outstanding shadow-stack push in one restore.
    tailFnName <- (if isInit || not (isNull (System.Environment.GetEnvironmentVariable "FPP_NO_TAILCALL")) then "" else dbgName)
    // the KEY is set by the caller (it has the VarId); clear it wherever the
    // name is cleared, so the two never disagree
    if tailFnName = "" then tailFnKey <- ""
    tailSpReg <- -1
    if tailFnName <> "" then
        markTails st body
        if gc then tailSpReg <- freshTmp ctx
    // Mark the accesses this body can prove, against the body emission will
    // actually lower — node identity does not survive the transforms between
    // the precondition fixpoint's view and this one.
    if boundsOn && System.Environment.GetEnvironmentVariable "FPP_NO_BOUNDS_ELIDE" <> "1" then
        let pks = ps |> List.map key
        provenWalk safeIdx callArity (entryBoundsWith paramInRange pks) body |> ignore
    let bodyLow1 = coreToLowE ctx body
    // the entry-$sp save must come BEFORE the rootParams pushes (they wrap
    // the whole body below) — saving after them made every return_call
    // restore to the post-push level, leaking one frame of pushes per tail
    // transfer until the shadow stack ran off the end of memory
    let preamble =
        (if tailSpReg >= 0 && List.isEmpty rootParams then [ LSet (wReg tailSpReg, LGetGlobal "$sp") ] else [])
        @ byrefPreamble @ selfPreamble @ constPreamble
    let bodyLow0 = if List.isEmpty preamble then bodyLow1 else LDo (preamble, bodyLow1)
    // a SCALAR result leaves the body unboxed and is parked in a typed
    // register across the scope exit. Parking it as a word meant boxing the
    // value, popping, and loading the payload straight back — the return path
    // of every float/int64 function that roots a parameter.
    let scalarRet = retTy <> W
    let mutable retUnboxed = false
    // the statements that WRAP every body: the preamble (self/const witnesses)
    // and the parameter rooting. The struct-return path emits its own tail, so
    // it needs these by name rather than folded into one expression.
    let mutable wrapPre : LStmt list = preamble
    let mutable wrapPost : LStmt list = []
    let bodyLow2 =
        if List.isEmpty rootParams then bodyLow0
        else
            let resReg = if scalarRet then freshTmpT ctx retTy else freshTmp ctx
            let reg = { Id = resReg; RTy = (if scalarRet then retTy else W) }
            let spSave = if tailSpReg >= 0 then [ LSet (wReg tailSpReg, LGetGlobal "$sp") ] else []
            let pushes = spSave @ (rootParams |> List.collect (fun (pv, slotReg) ->
                let pvReg = match dictTryFind ctx.Regs (key pv) with Some i -> i | None -> 0 - 1
                [ LSet (wReg slotReg, LPrim (AddW, [ LGetGlobal "$roots"; LGetGlobal "$sp" ]))
                  LStore (W, LGet (wReg slotReg), 0, LGet (wReg pvReg))
                  LSetGlobal ("$sp", LPrim (AddW, [ LGetGlobal "$sp"; LConstW 4 ])) ]))
            let pop = LSetGlobal ("$sp", LPrim (SubW, [ LGetGlobal "$sp"; LConstW (4 * List.length rootParams) ]))
            let inner = if scalarRet then flatUnbox retTy bodyLow0 else bodyLow0
            retUnboxed <- scalarRet
            wrapPre <- preamble @ pushes
            wrapPost <- [ pop ]
            LDo (pushes @ [ LSet (reg, inner); pop ], LGet reg)
    // FPP_CONSCHECK: the shadow-stack pointer must be BALANCED across the
    // body (pushes = pops on every path) — an imbalance desyncs every later
    // frame's slots and the collector scans junk
    let bodyLow2 =
        if consCheckOn () then
            let spSave = freshTmp ctx
            let r2 = if retUnboxed then freshTmpT ctx retTy else freshTmp ctx
            chkSite <- chkSite + 1
            let site = chkSite
            eprintfn "SPSITE %d = %s" site dbgName
            let r2Reg = { Id = r2; RTy = (if retUnboxed then retTy else W) }
            LDo ([ LSet (wReg spSave, LGetGlobal "$sp")
                   LSet (r2Reg, bodyLow2)
                   LIf (LPrim (NeW, [ LGetGlobal "$sp"; LGet (wReg spSave) ]),
                        [ LCallVoidS ("$eprints", [ LCall ("$str_of_int", [ LConstW site ]) ]); LTrap ], []) ],
                 LGet r2Reg)
        else bodyLow2
    let bodyLow =
        if retTy = W || retUnboxed then bodyLow2 else flatUnbox retTy bodyLow2
    let bodyLow = hoistE ctx bodyLow
    // Unroll first, then strength-reduce: the reducer bumps its register
    // beside EVERY counter bump, so it handles the doubled body correctly,
    // whereas reducing first would leave the second copy reading a stale
    // offset. Both off unless asked for — see CLAUDE.md for what they are
    // worth.
    // every LDo in the tree, not just one at the top — a function body is
    // rarely an LDo at its root, and matching only there applied the passes
    // to nothing at all while still reporting a clean build
    let bodyLow =
        if System.Environment.GetEnvironmentVariable "FPP_UNROLL" = "1" then
            mapE (fun x -> match x with LDo (ss, t) -> LDo (unrollStmts ss, t) | o -> o) bodyLow
        else bodyLow
    let bodyLow =
        if System.Environment.GetEnvironmentVariable "FPP_STRENGTH" = "1" then
            mapE (fun x -> match x with LDo (ss, t) -> LDo (strengthStmts ctx ss, t) | o -> o) bodyLow
        else bodyLow
    let bodyLow = if gc then stripLeafRoots bodyLow else bodyLow
    // TEMP DEBUG: validate the freshly-lowered tree — every register it
    // names must be below ctx.NReg. Corrupt-at-build vs corrupt-at-walk.
    let mutable maxReg = -1
    let seeR (r : LReg) = if r.Id > maxReg then maxReg <- r.Id
    let rec seeE (e : LExpr) : unit =
        match e with
        | LConstW _ | LConstL _ | LConstF _ | LGetGlobal _ -> ()
        | LGet r -> seeR r
        | LLoad (_, a, _) -> seeE a
        | LPrim (_, xs) | LCall (_, xs) | LTailCall (_, xs) -> for x in xs do seeE x
        | LAlloc a -> seeE a
        | LCallIndirect (_, a, xs) | LCallIdx (_, a, xs) -> seeE a; (for x in xs do seeE x)
        | LDo (ss, e2) -> (for st2 in ss do seeS st2); seeE e2
    and seeS (st2 : LStmt) : unit =
        match st2 with
        | LStore (_, a, _, b) -> seeE a; seeE b
        | LMemFill (d, v, n) -> seeE d; seeE v; seeE n
        | LSet (r, e2) -> seeR r; seeE e2
        | LSetMany (rs, e2) -> (for r in rs do seeR r); seeE e2
        | LSetGlobal (_, e2) | LEval e2 | LBreakIf (_, e2) | LThrow e2 | LReturn e2 -> seeE e2
        | LCallVoidS (_, xs) -> for x in xs do seeE x
        | LIf (c, a, b) -> seeE c; (for x in a do seeS x); (for x in b do seeS x)
        | LWhile (c, b) -> seeE c; for x in b do seeS x
        | LBlock (_, b) -> for x in b do seeS x
        | LBreak _ | LTrap -> ()
        | LTryStmt (b, r1, r2, hs) -> seeE b; seeR r1; seeR r2; for x in hs do seeS x
    seeE bodyLow
    if maxReg >= ctx.NReg then
        // corrupt-at-build sanity: a register the lowering never allocated
        // in this function's tree means state corruption (the self-host GC
        // staleness class) — fail LOUDLY, never emit a bad module
        err st ("lowered tree of " + dbgName + " names register " + string maxReg
                + " of " + string ctx.NReg + " — corrupt lowering state; tree: "
                + (let d = dumpLowE bodyLow in if d.Length > 2000 then d.Substring (0, 2000) else d))
    if System.Environment.GetEnvironmentVariable "FPP_TREE_DUMP" = dbgName then
        eprintfn "TREE %s %s" dbgName (dumpLowE bodyLow)
    st.GapSink <- None
    let f = beginFn m pnames
    if vecLen sink > 0 then
        // a gap in this body: emit an unreachable STUB (mirrors the wasm-GC
        // driver's per-function probe). The gap becomes a warning; the function
        // traps if ever reached. Dead prelude/backend members survive DCE.
        // A SYMBOLIC class marker ("#N") sits only in an unstamped TEMPLATE
        // whose stamps carry the real instantiation — expected, kept quiet.
        let e0 = vecGet sink 0
        if not (isNull (System.Environment.GetEnvironmentVariable "FPP_GAP_DUMP")) then
            eprintfn "GAP %s (%s)" dbgName e0
        // NAME THE SOURCE, not just the emitted symbol. `$g1450715935` is a
        // hash of the definition's key and does not even correlate between a
        // strict and a non-strict build, so a stub line whose message carried
        // no path of its own was unattributable — and a gate filtering stubs
        // by path let those through as false green (~/claude/fpp-base-snags.md
        // #52). `keyOfName` already holds "<prefix><path>:<offset>".
        let where =
            match dictTryFind keyOfName dbgName with
            | Some k ->
                let i = k.IndexOf ':'
                if i > 0 then " at " + (if k.StartsWith "$" then k.Substring 2 else k) else ""
            | None -> ""
        if not (e0.Contains "$class:" && e0.Contains "#") then
            vecAdd st.Warnings ("stubbed " + dbgName + where + " (" + e0 + ")")
        else
            vecAdd st.Warnings ("quietstub " + dbgName + where + " (" + e0 + ")")
        localsDone f
        // a stubbed INIT (a .NET-only top-level `let`, e.g. an Encoding object)
        // must NOT trap: _start runs every init at startup, so store a harmless
        // 0 instead — the value is only ever touched by already-stubbed .NET
        // methods. A stubbed FUNCTION still traps loudly if it is ever called.
        if isInit && (dictTryFind st.StmtInits dbgName).IsNone then (ic f 0; finish f)
        else ins f "unreachable"
    else
        // the PARAMETER registers are pnames — with a by-value struct that is
        // more than one per Core parameter, and declaring one of them as a
        // local again would shadow the incoming value
        // a BY-VALUE struct result: bind the body into field registers and
        // leave those on the stack — the object is never built
        let retBind =
            match retStruct with
            | Some rn ->
                let stmts = lowStructBind ctx "$sret" rn body
                let (_, fmap) = optGet (dictTryFind ctx.StructVars "$sret")
                let fields = optGet (structAbiOf st rn)
                Some (stmts, fields |> List.map (fun (fn2, off, vty, kind) ->
                                        let (sty, _) = optGet (storLTy kind)
                                        off, sty, { Id = (match dictTryFind fmap fn2 with Some r -> r | None -> 0); RTy = vty }))
            | None -> None
        let np = List.length pnames
        for id in np .. ctx.NReg - 1 do local f (regNm (wReg id)) (wtyName (vecGet ctx.RegTys id))
        localsDone f
        (match retBind with
         | Some (stmts, slots) ->
             // the same wrappers the ordinary body gets: without them `self`
             // is read from a slot nothing ever filled
             for st2 in wrapPre do emitLowS f st2
             for st2 in stmts do emitLowS f st2
             for st2 in wrapPost do emitLowS f st2
             // write the fields through the caller's destination pointer, and
             // answer that pointer
             (match sretReg with
              | Some sr ->
                  let dstName = regNm (wReg sr)
                  for off, sty, r in slots do
                      lg f dstName
                      (if off <> 0 then (ic f off; ins f "i32.add"))
                      lg f (regNm r)
                      mem f (storeIns sty)
                  lg f dstName
              // an INIT: leave the field values for the finish callback to
              // store into this global's per-field globals
              | None -> for _, _, r in slots do lg f (regNm r))
         | None -> emitLowE f bodyLow)
        finish f
    endFn f

// a lifted lambda body: params are (env, arg); captured free variables read
// from the env at 8+4*slot (st.Captures is set by the driver). Register 0 is
// the env, register 1 the argument.
let private emitLambdaLow (st : St) (m : Mod) (lamName : string) (pv : VarId) (psch : Scheme) (body : Expr) : unit =
    // A LIFTED LAMBDA has no witness channel: it takes no hidden witness
    // parameters and its captures reach it through the closure environment,
    // which is a heap object of uniform slots. So a type variable its enclosing
    // definition was generic in — correctly left symbolic there — cannot be
    // forwarded here. It does not need to be: everything crossing the closure
    // ABI is a tagged scalar or a pointer, so the uniform witness is the answer.
    curNoWitnessChannel <- true
    curChannelKind <- "lambda"
    // A LIFTED LAMBDA IS ITS OWN FUNCTION. Left as the enclosing definition's,
    // a call to that definition in tail position here emitted `return_call` —
    // a tail call across functions, which wasm requires to agree on the RESULT
    // type and these need not. Cleared, so a lambda emits an ordinary call.
    tailFnName <- ""
    tailFnKey <- ""
    // a lifted lambda has no scheme of its own: what it can forward is exactly
    // what the enclosing body captured into its env (LamWits), so the enclosing
    // list stays. Cleared rather than left STALE from the last top-level
    // function, which made the diagnostic name the wrong owner's variables.
    curFnQuantIds <- []
    curStampArgs <- []
    // FPP_LAM_DUMP=<$blamN>: the CORE body of one lifted lambda, for finding
    // which construct in it lowered to a trap
    if System.Environment.GetEnvironmentVariable "FPP_LAM_DUMP" = lamName then
        eprintfn "LAM %s = %s" lamName (printExpr body)
    let ctx = { LSt = st; Regs = dictNew (); EnvReg = 0; RegTys = vecNew (); VarScalar = dictNew (); VarKind = dictNew (); StructVars = dictNew (); Witness = dictNew (); ClassCtorWits = []; SretDst = None; BrPays = dictNew (); BrPost = []; OobUsed = false; ClassWit = None; EnvAddr = None; Slotted = dictNew (); ActiveGen = []; SlottedGen = []; NReg = 0 }
    let envId = freshTmp ctx
    let argId = freshReg ctx (key pv)
    // GC: root the env AND a ref-typed argument on the shadow stack for the body's
    // duration. A collection triggered by any allocation in the body can relocate
    // either; the wasm-locals `envId`/`argId` are then stale, so a capture read
    // (`[env+8+4*slot]`) or a use of the arg after a call would hit a moved object.
    // Storing them in scanned root slots lets the collector update them in place;
    // reads go through each slot's stable address (ctx.EnvAddr / ctx.Slotted).
    // Self-host: blam14 rebuilt its env from a stale env; the tokenizer's `loop`
    // consed onto its `acc` arg after an allocating scan that had moved it.
    let rootEnv = gc && not (dictPairs st.Captures |> List.isEmpty)
    let envSlotReg = if rootEnv then Some (freshTmp ctx) else None
    (match envSlotReg with Some r -> ctx.EnvAddr <- Some (LGet (wReg r)) | None -> ())
    let rootArg = gc && refKindOfTy psch.Body = RKRef && (scalarLTy psch.Body).IsNone
    let argSlotReg = if rootArg then Some (freshTmp ctx) else None
    (match argSlotReg with Some r -> dictSet ctx.Slotted (key pv) (LGet (wReg r)) | None -> ())
    // a concretely-schemed arg records its kind so a use as a generic
    // aggregate element classifies precisely (raw excluded from the scan map,
    // ref included) even where the use-site scheme is still `'a`.
    (if gc && (scalarLTy psch.Body).IsNone then
        match refKindOfTy psch.Body with
        | RKGen -> ()
        | k -> dictSet ctx.VarKind (key pv) k)
    let sink = vecNew ()
    st.GapSink <- Some sink
    preRecGroups ctx body
    // read the enclosing fn's captured witnesses out of the env ONCE at entry
    // (before any body allocation, so the env param is fresh) into stable regs,
    // and seed ctx.Witness so the body's generic aggregates resolve. Witnesses
    // point into immortal g_witnesses, so they never relocate.
    let witLoads =
        match dictTryFind st.LamWits lamName with
        | Some wits -> wits |> List.map (fun (tvId, slot) -> let r = freshTmp ctx in dictSet ctx.Witness tvId r; LSet (wReg r, LLoad (W, LGet (wReg envId), HDR + 8 + 4 * slot)))
        | None -> []
    // an UNRESOLVED (`'a`-typed) arg with a captured witness in scope: root it
    // conditionally on the witness refMask, exactly like a generic let (a raw
    // `'a` must NOT be pushed; a ref `'a` unrooted goes stale across the
    // body's safepoints — the substVars-walk lambdas hit this).
    let condArg =
        if gc && not rootArg && (scalarLTy psch.Body).IsNone && refKindOfTy psch.Body <> RKRaw then
            match prune psch.Body with
            | TVar tv -> (match dictTryFind ctx.Witness tv.Id with
                          | Some witR -> Some (witR, freshTmp ctx)
                          | None -> None)
            | _ -> None
        else None
    (match condArg with
     | Some (witR, slotR) -> ctx.SlottedGen <- (argId, witR, slotR) :: ctx.SlottedGen
     | None -> ())
    // a GENERIC arg with NO witness in scope rides the canonical TAGGED form
    // (closure args always do) — root it UNCONDITIONALLY, exactly as
    // rootParams does for top-level functions. DROPPING it was the
    // stamped-member miscompile: `keep`'s un-annotated Scheme arg (a TVar
    // with no captured witness) went stale across $key's allocation, prune
    // walked a moved object, and every gen binder of the arm vanished —
    // rootActiveGen sequences missing from the self-hosted output.
    let rootArgGen =
        gc && not rootArg && condArg.IsNone
        && (scalarLTy psch.Body).IsNone && refKindOfTy psch.Body = RKGen
    let argGenSlotReg = if rootArgGen then Some (freshTmp ctx) else None
    (match argGenSlotReg with Some r -> dictSet ctx.Slotted (key pv) (LGet (wReg r)) | None -> ())
    let bodyLow0 = coreToLowE ctx body
    st.GapSink <- None
    // roots to establish at entry: (slot register, initial value). Pushed in
    // order (distinct slots), all popped together at the single fall-through exit.
    let entryRoots =
        (match envSlotReg with Some r -> [ r, LGet (wReg envId) ] | None -> [])
        @ (match argSlotReg with Some r -> [ r, LGet (wReg argId) ] | None -> [])
        @ (match argGenSlotReg with Some r -> [ r, LGet (wReg argId) ] | None -> [])
    let bodyLow =
        if List.isEmpty entryRoots && condArg.IsNone then bodyLow0
        else
            let resReg = freshTmp ctx
            let pushes = entryRoots |> List.collect (fun (r, v) ->
                [ LSet (wReg r, LPrim (AddW, [ LGetGlobal "$roots"; LGetGlobal "$sp" ]))
                  LStore (W, LGet (wReg r), 0, v)
                  LSetGlobal ("$sp", LPrim (AddW, [ LGetGlobal "$sp"; LConstW 4 ])) ])
            let condPush = match condArg with Some (witR, slotR) -> [ gcSlotPush argId witR slotR ] | None -> []
            let condPop = match condArg with Some (witR, _) -> [ gcSlotPop witR ] | None -> []
            let pop = if List.isEmpty entryRoots then [] else [ LSetGlobal ("$sp", LPrim (SubW, [ LGetGlobal "$sp"; LConstW (4 * List.length entryRoots) ])) ]
            LDo (pushes @ condPush @ [ LSet (wReg resReg, bodyLow0) ] @ condPop @ pop, LGet (wReg resReg))
    let bodyLow = if List.isEmpty witLoads then bodyLow else LDo (witLoads, bodyLow)
    let bodyLow = if gc then stripLeafRoots bodyLow else bodyLow
    // the same view emitFuncLow offers, for a LIFTED lambda: FPP_TREE_DUMP=<lam>
    if System.Environment.GetEnvironmentVariable "FPP_TREE_DUMP" = lamName then
        eprintfn "TREE %s %s" lamName (dumpLowE bodyLow)
    let f = beginFn m [ regNm (wReg envId); regNm (wReg argId) ]
    if vecLen sink > 0 then
        if not (isNull (System.Environment.GetEnvironmentVariable "FPP_GAP_DUMP")) then
            eprintfn "GAPLAM %s (%s)" lamName (vecGet sink 0)
        vecAdd st.Warnings ("stubbed lambda " + lamName + " (" + vecGet sink 0 + ")")
        localsDone f
        ins f "unreachable"
    else
        for id in 2 .. ctx.NReg - 1 do local f (regNm (wReg id)) (wtyName (vecGet ctx.RegTys id))
        localsDone f
        emitLowE f bodyLow
    endFn f

// ---- driver ---------------------------------------------------------------
// Eta-expand a top-level function used as a VALUE (a bare reference, or an
// under-applied call) into explicit nested single-argument lambdas, so the
// ordinary closure machinery lowers it. `f` (arity N) alone becomes
// `fun a1 -> … -> fun aN -> f a1 … aN`; a partial `f x` fills the rest.
// Over-application `f a…(>N)` splits into a saturated call applied to the tail.
// Definitions (DLet heads) are never touched — only EVar/EVarI references.
let mutable private etaCtr = 0
/// eta lambdas built for a BARE function value, memoized so every use of the
/// same function reifies the SAME lambda node — discover keys a lifted
/// closure by node reference, so one node means one lifted closure, which
/// with the capture-free singleton means STABLE IDENTITY (`box f` twice is
/// reference-equal). Keyed by function key + instantiation; a captured or
/// partially-applied eta is NOT memoized (it has real captures / a distinct
/// shape per site).
let private etaValueMemo = dictNew<string, Expr> ()
let private etaExpand (funcs : Dict<string, int>) (caseArity : Dict<string, int>) : Expr -> Expr =
    let fresh (sch : Scheme) : VarId * Scheme =
        etaCtr <- etaCtr + 1
        { Path = "(eta)"; Offset = etaCtr; Name = "$e" + string etaCtr }, sch
    // The type of a synthetic eta param: the `idx`-th argument type of `sch`
    // AFTER `skip` already-applied arrows. A synthetic param must carry its OWN
    // type, NOT the whole function scheme — a function type is RKRef, so giving a
    // raw param (an `int`) the fn scheme classified it as a pointer, and the eta
    // closure rooted a raw int on the GC shadow stack for the collector to chase
    // as a wild pointer (only when a collection landed inside the call).
    let peelArg (sch : Scheme) (skip : int) (idx : int) : Scheme =
        let rec peel t n = if n <= 0 then t else (match prune t with TFun (_, r) -> peel r (n - 1) | _ -> t)
        let rec argAt t j = match prune t with TFun (a, r) -> (if j = 0 then a else argAt r (j - 1)) | _ -> t
        { sch with Body = argAt (peel sch.Body skip) idx }
    // `hd` is the ORIGINAL head node — an EVarI must survive the wrap: the call
    // lowering resolves the hidden witness arguments from EVarI.inst, and a
    // rebuilt bare EVar made every witness fall back to the ref-claiming
    // default, so a raw-scalar type param (distinctBy's 'k = int) was consed
    // onto a REF-scanned list and the collector chased the raw ints.
    let wrap (hd : Expr) (sch : Scheme) (pre : Expr list) (need : int) : Expr =
        // an EVarI head carries the INSTANTIATION: substitute it into the eta
        // params' peeled types so a `'a`-typed param resolves concrete and the
        // lambda machinery can classify (root/skip) it — an unresolved param
        // can be neither rooted nor skipped and goes stale across the body.
        let instSub : (Type -> Type) =
            match hd with
            | EVarI (_, hsch, inst) when not (List.isEmpty inst) && not (List.isEmpty hsch.Quantified) ->
                let m = dictNew<int, Type> ()
                (List.zip (List.truncate (List.length inst) hsch.Quantified)
                          (List.truncate (List.length hsch.Quantified) inst)
                 |> List.iter (fun (qv, nm) ->
                        if nm <> "" && not (nm.StartsWith "#") && nm <> "obj" then
                            dictSet m qv.Id (TCon (nm, []))
                            dictSet m (prunedId qv) (TCon (nm, []))))
                let rec sub t =
                    match prune t with
                    | TVar v -> (match dictTryFind m v.Id with Some c -> c | None -> TVar v)
                    | TCon (n, args) -> TCon (n, List.map sub args)
                    | TFun (x, y) -> TFun (sub x, sub y)
                    | TTuple ts -> TTuple (List.map sub ts)
                    | TApp (h, args) -> TApp (sub h, List.map sub args)
                sub
            | _ -> id
        let ps = List.init need (fun i -> let s0 = peelArg sch (List.length pre) i in fresh { s0 with Body = instSub s0.Body })
        let call = EApp (hd, pre @ (ps |> List.map (fun (p, s) -> EVar (p, s))))
        List.foldBack (fun p body -> ELam ([ p ], body)) ps call
    let rec go (e : Expr) : Expr =
        match e with
        // an APPLIED builtin `compare`: keep the head (do not eta it — that is
        // only for the bare-value use), recurse into the arguments
        | EApp ((EVar (v, _) | EVarI (v, _, _)) as h, args) when v.Path = "(builtin)" && v.Name.StartsWith "compare" ->
            EApp (h, List.map go args)
        | EApp ((EVar (v, sch) | EVarI (v, sch, _)) as h, args) when (dictTryFind funcs (key v)).IsSome ->
            let n = optGet (dictTryFind funcs (key v))
            let args = List.map go args
            let k = List.length args
            if k = n then EApp (h, args)
            elif k < n then wrap h sch args (n - k)
            else EApp (EApp (h, List.truncate n args), List.skip n args)
        // the builtin `compare` used as a value: eta so the applied handler
        // fires (operand shapes drive it; opaque operands degrade to scalar)
        | (EVar (v, sch) | EVarI (v, sch, _)) as hd when v.Path = "(builtin)" && v.Name.StartsWith "compare" ->
            // operands take compare's ARGUMENT type, not its whole `'a -> 'a -> int`
            // scheme — else a raw operand rode the shadow stack as a wild pointer.
            // Route through `wrap`: it peels each operand's own type AND
            // substitutes an EVarI head's instantiation into it, so the
            // applied-compare handler sees typed operands and picks the
            // scalar/string/shape comparator. The old direct eta left the
            // params at compare's own quantified var — the body fell to the
            // generic $cmpv, whose odd/even int-vs-pointer discrimination is
            // WRONG for raw full-width ints (compare 3 2 = -1), which
            // mis-sorted every `List.sort` of ints — including the
            // emitter's own vArities sort, the last 881 bytes vs the oracle.
            wrap hd sch [] 2
        | (EVar (v, sch) | EVarI (v, sch, _)) as hd ->
            match dictTryFind funcs (key v) with
            | Some n when n > 0 ->
                let inst = match hd with EVarI (_, _, i) -> String.concat "," i | _ -> ""
                let mk = "eta:" + key v + "/" + string n + "/" + inst
                (match dictTryFind etaValueMemo mk with
                 | Some node -> node
                 | None ->
                     let node = wrap hd sch [] n
                     dictSet etaValueMemo mk node
                     node)
            | _ -> e
        // `compare` used as a VALUE (List.sortWith compare, …): eta to
        // `fun a b -> compare a b` so the applied handler fires; the operand
        // types come from the dispatch NAME, so the params' schemes are moot
        | EUnknown n when n.StartsWith "$class:Ordered:compare:" ->
            let av, asch = fresh (mono tInt)
            let bv, bsch = fresh (mono tInt)
            ELam ([ (av, asch) ], ELam ([ (bv, bsch) ], EApp (EUnknown n, [ EVar (av, asch); EVar (bv, bsch) ])))
        | EUnknown _ -> e
        // a case constructor used as a VALUE (`List.map TVar ps`, `xs |> List.map Some`):
        // the plain ECtor lowering builds the case OBJECT, which has no code
        // index — calling it read past the object and call_indirect'ed through
        // garbage. Wrap it into a lambda building the saturated case, so it
        // lifts and lowers like any closure. The ctor value is TUPLED (one
        // arrow); a multi-payload case takes its tuple apart in a match.
        | ECtor (cn, sch, []) when (match dictTryFind caseArity cn with Some ar -> ar > 0 | None -> false) ->
            let ar = optGet (dictTryFind caseArity cn)
            (match prune sch.Body with
             | TFun (dom, _) ->
                 (match prune dom with
                  | TTuple ts when ar > 1 && List.length ts = ar ->
                      let pv, psch = fresh { sch with Body = dom }
                      let elems = ts |> List.map (fun t -> fresh { sch with Body = t })
                      let pat = PTuple (elems |> List.map PVar)
                      ELam ([ (pv, psch) ],
                            EMatch (EVar (pv, psch), [ pat, None, ECtor (cn, sch, elems |> List.map EVar) ]))
                  | _ ->
                      let pv, psch = fresh { sch with Body = dom }
                      ELam ([ (pv, psch) ], ECtor (cn, sch, [ EVar (pv, psch) ])))
             | _ -> e)
        | ELam (ps, b) -> ELam (ps, go b)
        | EApp (h, args) -> EApp (go h, List.map go args)
        | ELet (r, v, s, a, b) -> ELet (r, v, s, go a, go b)
        | EIf (a, b, c) -> EIf (go a, go b, go c)
        | EMatch (s, cs) -> EMatch (go s, cs |> List.map (fun (p, g, b) -> p, Option.map go g, go b))
        | ETry (b, cs) -> ETry (go b, cs |> List.map (fun (p, g, bd) -> p, Option.map go g, go bd))
        | ETuple xs -> ETuple (List.map go xs)
        | EListLit xs -> EListLit (List.map go xs)
        | ECtor (n, s, xs) -> ECtor (n, s, List.map go xs)
        | ERecord (n, fs) -> ERecord (n, fs |> List.map (fun (nm, x) -> nm, go x))
        | ERecordExt (n, b, fs) -> ERecordExt (n, go b, fs |> List.map (fun (nm, x) -> nm, go x))
        | EField (r, n, o) -> EField (go r, n, o)
        | EFieldSet (r, n, o, v) -> EFieldSet (go r, n, o, go v)
        | EPrim (op, xs) -> EPrim (op, List.map go xs)
        | ESeq xs -> ESeq (List.map go xs)
        | EWhile (a, b) -> EWhile (go a, go b)
        | EAssign (v, x) -> EAssign (v, go x)
        | EArray (t, xs) -> EArray (t, List.map go xs)
        | EIndex (t, a, b) -> EIndex (t, go a, go b)
        | EIndexSet (t, a, b, c) -> EIndexSet (t, go a, go b, go c)
        | EArrayLen (t, a) -> EArrayLen (t, go a)
        | EArrayCreate (t, a, b) -> EArrayCreate (t, go a, go b)
        | EArrayPin (t, a) -> EArrayPin (t, go a)
        | EArrayUnpin (t, a) -> EArrayUnpin (t, go a)
        | EArrayBytes (t, a) -> EArrayBytes (t, go a)
        | EIfaceCall (i, m, r, xs) -> EIfaceCall (i, m, go r, List.map go xs)
        | ECast (t, a, d) -> ECast (t, go a, d)
        | ETypeTest (t, a) -> ETypeTest (t, go a)
        | _ -> e
    go

// keys of every top-level binding that is ASSIGNED somewhere: a `let mutable`
// function must be a mutable GLOBAL holding a closure, not a fixed Func — its
// value changes at run time, and it is both read and reassigned as a value.
let private collectAssigned (decls : Decl list) : Dict<string, bool> =
    let s = dictNew<string, bool> ()
    let rec go (e : Expr) : unit =
        match e with
        | EAssign (v, x) -> dictSet s (key v) true; go x
        | ELam (_, b) -> go b
        | EApp (h, xs) -> go h; List.iter go xs
        | ELet (_, _, _, a, b) -> go a; go b
        | EIf (a, b, c) -> go a; go b; go c
        | EMatch (sc, cs) | ETry (sc, cs) -> go sc; for _, g, b in cs do (match g with Some x -> go x | None -> ()); go b
        | ETuple xs | EListLit xs | ESeq xs | EArray (_, xs) | EPrim (_, xs) | ECtor (_, _, xs) -> List.iter go xs
        | ERecord (_, fs) -> for _, x in fs do go x
        | ERecordExt (_, b, fs) -> go b; (for _, x in fs do go x)
        | EField (r, _, _) | EArrayLen (_, r) | EArrayPin (_, r) | EArrayUnpin (_, r) | EArrayBytes (_, r) | ECast (_, r, _) | ETypeTest (_, r) -> go r
        | EFieldSet (r, _, _, v) -> go r; go v
        | EWhile (a, b) | EIndex (_, a, b) | EArrayCreate (_, a, b) -> go a; go b
        | EIndexSet (_, a, b, c) -> go a; go b; go c
        | EIfaceCall (_, _, r, xs) -> go r; List.iter go xs
        | _ -> ()
    for d in decls do match d with DLet (_, _, _, e) -> go e | _ -> ()
    s

// record/type NAMES a single-field collapse must NOT touch: a field-mutated
// record (mutation needs the object's identity), or a type-tested / downcast
// type (the test reads the object's class-id header, which a raw value lacks).
// Class NAMES are excluded separately by the caller (they carry a vtable).
let private scanNoCollapse (decls : Decl list) : Dict<string, bool> =
    let m = dictNew<string, bool> ()
    let rec go (e : Expr) : unit =
        match e with
        | EFieldSet (r, _, owner, v) -> dictSet m owner true; go r; go v
        | ETypeTest (tn, r) -> dictSet m tn true; go r
        | ECast (tn, r, _) -> dictSet m tn true; go r
        | EAssign (_, x) -> go x
        | ELam (_, b) -> go b
        | EApp (h, xs) -> go h; List.iter go xs
        | ELet (_, _, _, a, b) -> go a; go b
        | EIf (a, b, c) -> go a; go b; go c
        | EMatch (sc, cs) | ETry (sc, cs) -> go sc; for _, g, b in cs do (match g with Some x -> go x | None -> ()); go b
        | ETuple xs | EListLit xs | ESeq xs | EArray (_, xs) | EPrim (_, xs) | ECtor (_, _, xs) -> List.iter go xs
        | ERecord (_, fs) -> for _, x in fs do go x
        | ERecordExt (_, b, fs) -> go b; (for _, x in fs do go x)
        | EField (r, _, _) | EArrayLen (_, r) | EArrayPin (_, r) | EArrayUnpin (_, r) | EArrayBytes (_, r) -> go r
        | EWhile (a, b) | EIndex (_, a, b) | EArrayCreate (_, a, b) -> go a; go b
        | EIndexSet (_, a, b, c) -> go a; go b; go c
        | EIfaceCall (_, _, r, xs) -> go r; List.iter go xs
        | _ -> ()
    for d in decls do match d with DLet (_, _, _, e) -> go e | _ -> ()
    m

let mutable private linWarnings : string list = []
/// One-instruction wrappers, inlined at their call sites.
///
/// A class member that IS a machine instruction — `sqrt`, `abs`, `truncate`
/// on a float — has no body in the instance, so Link generates one:
/// `fun x -> sqrtf x`. Calling it costs three things, and the third is the
/// expensive one: a call, a BOXED result (the uniform ABI means the wrapper
/// allocates a 16-byte box for every result), and — because a call is a
/// safepoint — the loop-invariant hoist for the whole enclosing loop, so
/// every array base around it is re-read from its root slot per access.
/// nbody called sqrt 30M times and paid all three.
///
/// The wrapper itself stays: `List.map sqrt xs` still needs a function.
let private inlinePrimWrappers (decls : Decl list) : Decl list =
    let triv = dictNew<string, string> ()
    for d in decls do
        match d with
        | DLet (_, v, _, ELam ([ (pv, _) ], EPrim (op, [ EVar (a, _) ]))) when key a = key pv ->
            dictSet triv (key v) op
        | _ -> ()
    if List.isEmpty (dictPairs triv) then decls
    else
        let rec go (e : Expr) : Expr =
            match e with
            | EApp (EVar (f, _), [ arg ]) | EApp (EVarI (f, _, _), [ arg ]) ->
                (match dictTryFind triv (key f) with
                 | Some op -> EPrim (op, [ go arg ])
                 | None -> mapChildren go e)
            | _ -> mapChildren go e
        decls |> List.map (fun d ->
            match d with
            | DLet (r, v, sch, b) -> DLet (r, v, sch, go b)
            | other -> other)

let private brOffPrepass (decls0 : Decl list) : Decl list * Dict<string, Dict<string, string>> =
    let recs = dictNew<string, (string * string) list> ()
    for d in decls0 do
        match d with
        | DRecord (n, _, fs, _) -> dictSet recs n fs
        | _ -> ()
    // 1. eligible callees, to a FIXPOINT: forwarding makes eligibility
    // mutually recursive (`bumpTwice` forwards to `bump`), so start from
    // every byref-payload param as a candidate and drop the ones whose body
    // walk fails under the CURRENT set, until nothing changes. Monotone
    // shrinking, so it terminates.
    let candidates = dictNew<string, (int * VarId * string) list> ()
    let bodies = dictNew<string, Expr> ()
    // a TUPLED function destructures one argument: `λ_arg. match _arg with
    // (b, p) -> ...` — the byref is a PATTERN BINDER, and the caller passes
    // a literal tuple whose elements the backend spreads. Entries are keyed
    // by ELEMENT index; `tupled` says which convention the call uses.
    let tupled = dictNew<string, bool> ()
    for d in decls0 do
        match d with
        | DLet (_, v, _, ELam ([ (argV, _) ], EMatch ((EVar (mv, _) | EVarI (mv, _, _)), [ (PTuple pats, None, mbody) ]))) when
              key mv = key argV ->
            let entries =
                pats
                |> List.mapi (fun i pat ->
                    match pat with
                    | PVar (pv, psch) ->
                        (match brPayloadOf recs psch.Body with
                         | Some pay -> Some (i, pv, pay)
                         | None -> None)
                    | _ -> None)
                |> List.choose (fun x -> x)
            if not (List.isEmpty entries) then
                dictSet candidates (key v) entries
                dictSet bodies (key v) mbody
                dictSet tupled (key v) true
        | DLet (_, v, _, ELam (ps, body)) ->
            let entries =
                ps
                |> List.mapi (fun i (pv, psch) ->
                    match brPayloadOf recs psch.Body with
                    | Some pay -> Some (i, pv, pay)
                    | None -> None)
                |> List.choose (fun x -> x)
            if not (List.isEmpty entries) then
                dictSet candidates (key v) entries
                dictSet bodies (key v) body
        | _ -> ()
    let elig = dictNew<string, (int * string) list> ()
    for k, es in dictPairs candidates do
        dictSet elig k (es |> List.map (fun (i, _, pay) -> (i, pay)))
    let mutable eligChanged = true
    while eligChanged do
        eligChanged <- false
        for k, es in dictPairs candidates do
            match dictTryFind elig k with
            | Some cur when not (List.isEmpty cur) ->
                let body = optGet (dictTryFind bodies k)
                let fwdOk (fe : Expr) (i : int) : bool =
                    match fe with
                    | EVar (g, _) | EVarI (g, _, _) ->
                        (match dictTryFind elig (key g) with
                         | Some ges -> ges |> List.exists (fun (j, _) -> j = i)
                         | None -> false)
                    | _ -> false
                let keep =
                    es
                    |> List.filter (fun (i, pv, _) ->
                        cur |> List.exists (fun (j, _) -> j = i)
                        && brParamOk fwdOk (pv.Path, pv.Offset) body)
                    |> List.map (fun (i, _, pay) -> (i, pay))
                if List.length keep <> List.length cur then
                    eligChanged <- true
                    if List.isEmpty keep then dictRemove elig k
                    else dictSet elig k keep
            | _ -> ()
    // forwarded payloads must MATCH: byref<T> unifies the two ends, so a
    // mismatch cannot type — but a mismatch here would be silent memory
    // corruption, so it is verified rather than assumed
    let mutable payChanged = true
    while payChanged do
        payChanged <- false
        for k, _ in dictPairs elig do
            let body = optGet (dictTryFind bodies k)
            let es = optGet (dictTryFind candidates k)
            let cur = optGet (dictTryFind elig k)
            let mine = es |> List.filter (fun (i, _, _) -> cur |> List.exists (fun (j, _) -> j = i))
            for (_, pv, pay) in mine do
                let rec chk (e : Expr) : unit =
                    (match e with
                     | EApp (((EVar (g, _) | EVarI (g, _, _))), args) ->
                         args
                         |> List.iteri (fun i a ->
                             match a with
                             | (EVar (av, _) | EVarI (av, _, _)) when key av = key pv ->
                                 (match dictTryFind elig (key g) with
                                  | Some ges ->
                                      (match ges |> List.tryPick (fun (j, gp) -> if j = i then Some gp else None) with
                                       | Some gp when gp <> pay ->
                                           // demote the RECEIVER'S param —
                                           // the sound direction either way
                                           dictSet elig (key g) (ges |> List.filter (fun (j, _) -> j <> i))
                                           payChanged <- true
                                       | _ -> ())
                                  | None -> ())
                             | _ -> ())
                     | _ -> ())
                    mapChildren (fun c -> chk c; c) e |> ignore
                chk body
    let paramPay = dictNew<string, Dict<string, string>> ()
    for k, es in dictPairs candidates do
        match dictTryFind elig k with
        | Some cur ->
            let d2 = dictNew<string, string> ()
            for (i, pv, pay) in es do
                if cur |> List.exists (fun (j, _) -> j = i) then dictSet d2 (key pv) pay
            if vecLen (vecOfList (dictPairs d2)) > 0 then dictSet paramPay k d2
        | None -> ()
    // 2. rewrite callers: a hoisted view over a LOCAL whose every use is an
    // argument at an eligible position becomes a `$broff` marker, and the
    // view binding is dropped — BEFORE cellScan runs, so the local is never
    // cell-ified for the view's sake
    let occurs (k : string) (e : Expr) : int =
        let n = vecNew<int> ()
        vecAdd n 0
        let rec go (x : Expr) : unit =
            (match x with
             | EVar (v, _) | EVarI (v, _, _) when key v = k -> vecSet n 0 (vecGet n 0 + 1)
             | _ -> ())
            mapChildren (fun c -> go c; c) x |> ignore
        go e
        vecGet n 0
    let capturedElsewhere (tvKey : string) (e : Expr) : bool =
        let hit = vecNew<bool> ()
        vecAdd hit false
        let rec go (inLam : bool) (x : Expr) : unit =
            (match x with
             | (EVar (v, _) | EVarI (v, _, _)) when inLam && key v = tvKey -> vecSet hit 0 true
             | _ -> ())
            match x with
            | ELam (_, b) -> go true b
            | _ -> mapChildren (fun c -> go inLam c; c) x |> ignore
        go false e
        vecGet hit 0
    let rewriteBody (fnKey : string) (top : Expr) : Expr =
        let rec rw (locals : Dict<string, bool>) (e : Expr) : Expr =
            match e with
            | ELet (r, vw, vsch,
                    (ERecord ("ByRefView",
                              [ ("Get", ELam ([ _ ], ((EVar (tv, _) | EVarI (tv, _, _)) as getBody)))
                                ("Set", ELam ([ (nv, _) ], EAssign (tv2, (EVar (nv2, _) | EVarI (nv2, _, _))))) ]) as viewRec),
                    body) when
                  key tv = key tv2 && key nv = key nv2
                  && (dictTryFind locals (key tv)).IsSome
                  && not (capturedElsewhere (key tv) body)
                  // the VIEW under a lambda would become a capture of the
                  // local after substitution — the exact cell-ification the
                  // rewrite exists to avoid
                  && not (capturedElsewhere (key vw) body) ->
                // dispatch ON THE KNOWN VIEW beta-reduces to the local
                // itself: an INLINED byref callee leaves its dispatch shapes
                // in the caller operating on the view var — through the
                // ALIAS the inliner bound for the parameter (`let b = _brl1`)
                // — where each Get materialised the payload (31 B per access
                // on a V3). The view IS `{Get=λ.tv; Set=λv.tv<-v}`, so the
                // read is tv and the write is an assignment — sound whether
                // or not the view survives for other uses.
                let aliases = dictNew<string, bool> ()
                dictSet aliases (key vw) true
                let mutable grew = true
                while grew do
                    grew <- false
                    let rec scan (x : Expr) : unit =
                        (match x with
                         | ELet (_, av, _, (EVar (src, _) | EVarI (src, _, _)), _) when
                               (dictTryFind aliases (key src)).IsSome
                               && (dictTryFind aliases (key av)).IsNone ->
                             dictSet aliases (key av) true
                             grew <- true
                         | _ -> ())
                        mapChildren (fun c -> scan c; c) x |> ignore
                    scan body
                let isAlias (k : string) = (dictTryFind aliases k).IsSome
                let readAny (x : Expr) =
                    match x with
                    | EIf (ETypeTest ("ByRefView", (EVar (v1, _) | EVarI (v1, _, _))), _, _) when isAlias (key v1) ->
                        brReadShape (v1.Path, v1.Offset) x
                    | _ -> false
                let writeAny (x : Expr) =
                    match x with
                    | EIf (ETypeTest ("ByRefView", (EVar (v1, _) | EVarI (v1, _, _))), _, _) when isAlias (key v1) ->
                        brWriteShape (v1.Path, v1.Offset) x
                    | _ -> None
                let rec reduce (x : Expr) : Expr =
                    if readAny x then getBody
                    else
                        match writeAny x with
                        | Some (_, rhs2) -> EAssign (tv, reduce rhs2)
                        | None -> mapChildren reduce x
                let body = reduce body
                // an alias binding whose binder no longer occurs is dead —
                // left in place it keeps the view alive and captured
                let rec dropDead (x : Expr) : Expr =
                    match x with
                    | ELet (_, av, _, (EVar (src, _) | EVarI (src, _, _)), inner) when
                          isAlias (key av) && isAlias (key src) ->
                        let inner2 = dropDead inner
                        if occurs (key av) inner2 = 0 then inner2
                        else
                            match x with
                            | ELet (r2, _, sc2, rhs2, _) -> ELet (r2, av, sc2, rhs2, inner2)
                            | _ -> x
                    | other -> mapChildren dropDead other
                let body = dropDead body
                // every REMAINING use of the view must be a direct argument
                // at an eligible position of a DIFFERENT function (a self
                // tail call never returns, so there is no frame to reload
                // into)
                let total = occurs (key vw) body
                let convertible = vecNew<int> ()
                vecAdd convertible 0
                let rec count (x : Expr) : unit =
                    (match x with
                     // a TUPLED call: the view sits inside the literal tuple
                     // the backend spreads — element index = entry index
                     | EApp ((EVar (f, _) | EVarI (f, _, _)), [ ETuple xs ]) when
                           key f <> fnKey && (dictTryFind tupled (key f)).IsSome ->
                         (match dictTryFind elig (key f) with
                          | Some entries ->
                              xs
                              |> List.iteri (fun i a ->
                                  match a with
                                  | EVar (av, _) | EVarI (av, _, _) when
                                        key av = key vw
                                        && entries |> List.exists (fun (j, _) -> j = i) ->
                                      vecSet convertible 0 (vecGet convertible 0 + 1)
                                  | _ -> ())
                          | None -> ())
                     | EApp ((EVar (f, _) | EVarI (f, _, _)), args) when key f <> fnKey ->
                         (match dictTryFind elig (key f) with
                          | Some entries ->
                              args
                              |> List.iteri (fun i a ->
                                  match a with
                                  | EVar (av, _) | EVarI (av, _, _) when
                                        key av = key vw
                                        && entries |> List.exists (fun (j, _) -> j = i) ->
                                      vecSet convertible 0 (vecGet convertible 0 + 1)
                                  | _ -> ())
                          | None -> ())
                     | _ -> ())
                    mapChildren (fun c -> count c; c) x |> ignore
                count body
                // total = 0 is the PURE-REDUCTION case (every dispatch
                // reduced, an inlined callee) — the view must be dropped
                // then too, or its lambdas keep capturing the local and
                // cellScan puts it in a heap cell after all
                if vecGet convertible 0 = total then
                    let rec sub (x : Expr) : Expr =
                        match x with
                        | EApp (((EVar (f, _) | EVarI (f, _, _)) as fe), [ ETuple xs ]) when
                              key f <> fnKey && (dictTryFind tupled (key f)).IsSome
                              && (dictTryFind elig (key f)).IsSome ->
                            let entries = optGet (dictTryFind elig (key f))
                            EApp (fe,
                                  [ ETuple
                                        (xs
                                         |> List.mapi (fun i a ->
                                             match a with
                                             | EVar (av, avsch) when
                                                   key av = key vw
                                                   && entries |> List.exists (fun (j, _) -> j = i) ->
                                                 let pay = entries |> List.pick (fun (j, pp) -> if j = i then Some pp else None)
                                                 EApp (EUnknown ("$broff:" + pay), [ EVar (tv, avsch) ])
                                             | EVarI (av, avsch, ii) when
                                                   key av = key vw
                                                   && entries |> List.exists (fun (j, _) -> j = i) ->
                                                 let pay = entries |> List.pick (fun (j, pp) -> if j = i then Some pp else None)
                                                 EApp (EUnknown ("$broff:" + pay), [ EVarI (tv, avsch, ii) ])
                                             | other -> sub other)) ])
                        | EApp ((EVar (f, _) | EVarI (f, _, _)) as fe, args) when
                              key f <> fnKey && (dictTryFind elig (key f)).IsSome ->
                            let entries = optGet (dictTryFind elig (key f))
                            EApp (fe,
                                  args
                                  |> List.mapi (fun i a ->
                                      match a with
                                      | EVar (av, avsch) when
                                            key av = key vw
                                            && entries |> List.exists (fun (j, _) -> j = i) ->
                                          let pay = entries |> List.pick (fun (j, pp) -> if j = i then Some pp else None)
                                          EApp (EUnknown ("$broff:" + pay), [ EVar (tv, avsch) ])
                                      | EVarI (av, avsch, ii) when
                                            key av = key vw
                                            && entries |> List.exists (fun (j, _) -> j = i) ->
                                          let pay = entries |> List.pick (fun (j, pp) -> if j = i then Some pp else None)
                                          EApp (EUnknown ("$broff:" + pay), [ EVarI (tv, avsch, ii) ])
                                      | other -> sub other))
                        | other -> mapChildren sub other
                    // drop the view binding entirely; its lambdas never
                    // existed, so the local stays a register
                    rw locals (sub body)
                else ELet (r, vw, vsch, viewRec, rw locals body)
            | ELet (r, v, sc, rhs, b) ->
                let rhs2 = rw locals rhs
                dictSet locals (key v) true
                ELet (r, v, sc, rhs2, rw locals b)
            | other -> mapChildren (rw locals) other
        rw (dictNew<string, bool> ()) top
    let out =
        decls0
        |> List.map (fun d ->
            match d with
            | DLet (r, v, sch, ELam (ps, body)) ->
                let b2 = rewriteBody (key v) body
                if System.Environment.GetEnvironmentVariable "FPP_BROFF_DBG" = "1" && not (System.Object.ReferenceEquals (b2, body)) then
                    eprintfn "BROFF %s = %s" v.Name (printExpr b2)
                DLet (r, v, sch, ELam (ps, b2))
            | DLet (r, v, sch, body) ->
                let b2 = rewriteBody (key v) body
                if System.Environment.GetEnvironmentVariable "FPP_BROFF_DBG" = "1" && not (System.Object.ReferenceEquals (b2, body)) then
                    eprintfn "BROFF %s = %s" v.Name (printExpr b2)
                DLet (r, v, sch, b2)
            | other -> other)
    out, paramPay

let private emitLinearImpl (decls1 : Decl list) : byte[] * string list =
    // FIRST: emitted names are claimed as they are first asked for, and a name
    // claimed by the PREVIOUS emission would otherwise be handed to a different
    // key in this one.
    resetNameTables ()
    let decls0pre = inlinePrimWrappers decls1
    // byref-as-stack-offset: MUST run before cellScan (inside the St
    // construction below) — dropping a view before the scan is what keeps
    // its local out of a cell
    let decls0, brParamPay = brOffPrepass decls0pre
    boundsEmitted <- 0
    boundsElided <- 0
    for k, _ in dictPairs boundsSites do dictRemove boundsSites k
    globalArrLen <- if boundsOn then buildArrLen decls0 else Map.empty
    globalIntLit <-
        if not boundsOn then Map.empty
        else
            decls0
            |> List.choose (fun d ->
                match d with
                | DLet (_, v, _, rhs) -> (match intLit rhs with Some n -> Some (key v, n) | None -> None)
                | _ -> None)
            |> Map.ofList
    refMapClear safeIdx
    if boundsOn && System.Environment.GetEnvironmentVariable "FPP_NO_BOUNDS_ELIDE" <> "1" then
        inferPreconditions safeIdx decls0
    // emit the REACHABLE program: the user's declarations plus every
    // prelude function or global a chain of references reaches from them.
    // Unreachable prelude machinery (most of it) is dropped, so a program
    // pays only for what it uses — and one that reaches a still-unsupported
    // node gets a reported gap, never a bad module.
    let allDlets =
        decls0 |> List.choose (fun d -> match d with DLet (_, v, _, e) -> Some (v.Path + ":" + string v.Offset, e) | _ -> None)
    let bodyOf = dictNew<string, Expr> ()
    for k, e in allDlets do dictSet bodyOf k e
    let reachable = dictNew<string, bool> ()
    let rec refsOf (e : Expr) (acc : Vec<string>) : unit =
        match e with
        | EVar (v, _) | EVarI (v, _, _) -> vecAdd acc (v.Path + ":" + string v.Offset)
        | ELam (_, b) -> refsOf b acc
        | ELet (_, _, _, a, b) | EWhile (a, b) | EIndex (_, a, b) | EArrayCreate (_, a, b) -> refsOf a acc; refsOf b acc
        | EIf (a, b, c) | EIndexSet (_, a, b, c) -> refsOf a acc; refsOf b acc; refsOf c acc
        | ESeq xs | EPrim (_, xs) | ETuple xs | EListLit xs | ECtor (_, _, xs) | EArray (_, xs) -> for x in xs do refsOf x acc
        | EApp (g, xs) -> refsOf g acc; for x in xs do refsOf x acc
        | EMatch (s, cs) -> refsOf s acc; for _, g, b in cs do (match g with Some x -> refsOf x acc | None -> ()); refsOf b acc
        | ERecord (_, fs) -> for _, v in fs do refsOf v acc
        | ERecordExt (_, b, fs) -> refsOf b acc; for _, v in fs do refsOf v acc
        | EField (r, _, _) | EArrayLen (_, r) | ECast (_, r, _) | ETypeTest (_, r) | EArrayPin (_, r) | EArrayUnpin (_, r) | EArrayBytes (_, r) -> refsOf r acc
        | EFieldSet (r, _, _, v) -> refsOf r acc; refsOf v acc
        | EAssign (_, x) -> refsOf x acc
        | EIfaceCall (_, _, r, xs) -> refsOf r acc; for x in xs do refsOf x acc
        | ETry (b, cs) -> refsOf b acc; for _, g, x in cs do (match g with Some y -> refsOf y acc | None -> ()); refsOf x acc
        | _ -> ()
    let rec visit (k : string) : unit =
        if (dictTryFind reachable k).IsNone then
            dictSet reachable k true
            match dictTryFind bodyOf k with
            | Some e -> let a = vecNew<string> () in refsOf e a; for r in vecToList a do visit r
            | None -> ()
    for d in decls0 do
        match d with
        | DLet (_, v, _, e) when v.Path <> Fpp.Analysis.Classes.builtinPath ->
            dictSet reachable (v.Path + ":" + string v.Offset) true
            let a = vecNew<string> () in refsOf e a; for r in vecToList a do visit r
        | _ -> ()
    // a class' interface-method implementations are reached only through a
    // vtable at run time, never by a static reference — so seed them as roots,
    // or the reachability filter would drop the very functions dispatch calls.
    // Prelude impls included: leaving them out dropped the stamped
    // ResizeArray.GetEnumerator, its vtable row stayed 0, and every
    // `List.ofSeq (r :> seq)` dispatched through index 0 — an empty list at
    // best and a WILD indirect call at worst (the self-host's inference-time
    // heap scribble). A prelude method a gap still can't lower stubs loudly.
    for d in decls0 do
        match d with
        | DClass (_, _, own, impls) ->
            for _, ms in impls do
                for _, v in ms do
                    visit (v.Path + ":" + string v.Offset)
            // ... and the class' OWN members: an `override` of an abstract
            // base member dispatches through the same vtable but lives in
            // `own`, not `impls`. Leaving them out dropped every
            // HashEmpty/HashLeaf/HashInner override, their rows stayed 0, and
            // `HashMap.ofList` dispatched through index 0 — an indirect call
            // whose signature did not match (the whole Map/Set/HashMap
            // cluster). deadCodeEliminate already parked these on the
            // constructor, so only CONSTRUCTED classes reach here.
            for _, v in own do
                visit (v.Path + ":" + string v.Offset)
        // a RECORD's or UNION's identity members are reached the same way —
        // $cmpv/$hashv dispatch through the vtable row, never by name (a
        // union's `member x.Equals` is what makes Map content equality work)
        | DMembers (_, own) ->
            for mn, v in own do
                if mn = "Equals" || mn = "GetHashCode" || mn = "CompareTo" then
                    visit (v.Path + ":" + string v.Offset)
        | _ -> ()
    // keep decls0 order (prelude before user — inits sequence correctly),
    // filtered to what is reachable
    let decls =
        decls0 |> List.filter (fun d ->
            match d with
            | DLet (_, v, _, _) -> (dictTryFind reachable (v.Path + ":" + string v.Offset)).IsSome
            | _ -> false)
    let m = modNew ()
    // table index 0 is the missing-row trap (see $novt): a vtable row of 0
    // means NO implementation, and calling through it used to run whatever
    // function registered first. Claimed HERE, before any lambda.
    tblIdx m "$novt" |> ignore
    let st =
        { M = m; Errors = vecNew (); GapSink = None; Warnings = vecNew (); StmtInits = dictNew ()
          Funcs = dictNew (); FuncSig = dictNew (); FuncWitness = dictNew (); SlotWitness = dictNew (); SlotWitN = dictNew (); SlotWitIdx = dictNew (); Witnesses = dictNew (); TiReqData = vecNew (); TiReqNext = TypeInfo.TI_WORDS; TypeIds = dictNew (); TypeIdNext = 1; Globals = dictNew (); Externs = dictNew (); ExternSig = dictNew (); IfaceArities = dictNew ()
          Consts = dictNew (); ConstNext = CONST_BASE; ConstData = bytesNew ()
          LamName = refMapNew shallowLamHash; TailApp = refMapNew shallowLamHash; Lams = vecNew ()
          Captures = dictNew (); CaptureTys = dictNew (); BinderTys = dictNew (); LamCapTys = dictNew (); LamWits = dictNew ()
          RecFields = dictNew (); ClassNames = dictNew (); RecBase = dictNew (); RecFieldTypes = dictNew (); SubFieldKind = dictNew (); RecPod = dictNew (); RecFieldTys = dictNew (); Collapse = dictNew (); UnionTag = dictNew (); UnionArity = dictNew (); EnumConst = dictNew ()
          ClassId = dictNew (); CaseClass = dictNew (); WitnessedClasses = dictNew (); ObjWit = dictNew (); CasePod = dictNew (); UnionFlat = dictNew ()
          SlotOf = dictNew (); NSlots = 0; VtBase = 0; TestIds = dictNew (); UsesExn = false
          CellVars = cellScan decls0; CellKind = cellKindScan decls0 (cellScan decls0)
          FuncRetStruct = dictNew (); FuncParamPlan = dictNew (); FuncParamByRef = dictNew (); BrParamPay = brParamPay; TupleParam = dictNew (); Tids = dictNew (); TidRegs = vecNew (); TidRefoffs = dictNew (); TidNext = TID_FIRST
          FieldOwnerOf = dictNew ()
          GcConstData = vecNew (); GcCloData = vecNew (); CloSlot = dictNew (); GlobalSlot = dictNew (); RootNext = 1; TidCid = vecNew (); VtSlot = 0; CmpTblSlot = 0; CidEqSlot = 0; WitOffSlot = 0; WitOff = dictNew () }
    // record layouts, union case tags, and a class-id per declared type (the
    // descriptor word every object of that type carries at offset 0). Records
    // and unions are numbered from CID_FIRST_USER; a union's cases all share
    // its id and are told apart by their tag.
    let mutable nextCid = CID_FIRST_USER
    /// per-union next tag, so a re-declaration appends (see DUnion below)
    let unionNextTag = dictNew<string, int> ()
    // enum TYPE names: a slot declared at one holds a RAW int, never a pointer
    let enumTypeNames = dictNew<string, bool> ()
    enumTypeSet <- dictNew ()
    for d in decls0 do
        match d with
        | DRecord (n, _, fs, _) ->
            dictSet st.RecFields n (fs |> List.map fst)
            dictSet st.RecFieldTypes n fs
            for f, _ in fs do
                let prev = match dictTryFind st.FieldOwnerOf f with Some xs -> xs | None -> []
                if not (List.contains n prev) then dictSet st.FieldOwnerOf f (n :: prev)
            if (dictTryFind st.ClassId n).IsNone then (dictSet st.ClassId n nextCid; nextCid <- nextCid + 1)
        | DUnion (uname, _, cs) ->
            let cid = match dictTryFind st.ClassId uname with Some c -> c | None -> (let c = nextCid in dictSet st.ClassId uname c; nextCid <- nextCid + 1; c)
            // a SECOND declaration of a union name CONTINUES the tags rather
            // than restarting them: a user type merges with a prelude type of
            // the same name (CLAUDE.md), and restarting gave the merged-in
            // cases the tags the original cases already held — every pattern
            // for one then matched the other.
            let start = match dictTryFind unionNextTag uname with Some n -> n | None -> 0
            cs |> List.iteri (fun i (cn, ar) ->
                dictSet st.UnionTag cn (start + i)
                dictSet st.UnionArity cn ar
                dictSet st.CaseClass cn cid)
            dictSet unionNextTag uname (start + List.length cs)
        | DEnum (en, cs) ->
            // the enum's own NAME as well: a slot declared at an enum type
            // holds a RAW int, so it must never be laid out as a reference
            dictSet enumTypeNames en true
            dictSet enumTypeSet en true
            for c, v in cs do dictSet st.EnumConst c v
        | _ -> ()
    // single-field-collapse (repr(T)): a one-field record travels as its field
    // (no heap object), UNLESS it is mutated, type-tested/cast, or a CLASS (a
    // class has a vtable + its storage is a DRecord, so it also lands in
    // RecFields — but its instance-field reads and dispatch need the object).
    if System.Environment.GetEnvironmentVariable "FPP_CID_DUMP" = "1" then
        for k, v in dictPairs st.ClassId do eprintfn "CID %s = %d" k v
        for k, v in dictPairs st.UnionTag do
            let owner = match dictTryFind st.CaseClass k with Some c -> c | None -> -1
            eprintfn "TAG %s = %d (cid %d)" k v owner
    let noCollapse = scanNoCollapse decls0
    let classNames = st.ClassNames
    for d in decls0 do match d with DClass (n, _, _, _) -> dictSet classNames n true | _ -> ()
    // a stamped subclass resolves its fields through the base it was stamped
    // from (DClass carries `Some base`); record subclass -> base for EField.
    for d in decls0 do match d with DClass (n, Some b, _, _) when b <> n -> dictSet st.RecBase n b | _ -> ()
    // (witness population moved AFTER the field-expand — see below)
    for d in decls0 do
        match d with
        | DFieldSubst (n, fs) ->
            let kindOf (ty0 : string) : RefKind =
                // a `&`-prefixed field holds a CELL POINTER (a captured-mutable
                // heap cell), which is a REF whatever its content — the raw
                // scalar lives INSIDE the unscanned cell, never in this slot.
                if ty0.StartsWith "&" then RKRef
                elif rawScalarName ty0 then RKRaw
                elif ty0 <> "" && not (ty0.StartsWith "#") && not (ty0.StartsWith "'") && not (ty0.StartsWith "?") then RKRef
                else RKGen
            dictSet st.SubFieldKind n (fs |> List.map (fun (fn, ty) -> fn, kindOf ty))
        | _ -> ()
    // a class that INHERITS lays its base's fields out as a PREFIX: the base's
    // members read their slots at the same offsets through an upcast receiver.
    // Only classes with OWN fields expand — a stamped clone (own list empty)
    // keeps resolving through its base and must not claim the field names
    // (Cat(name, lives) previously registered ["lives"] alone, so the object
    // dropped `name` and Animal.Name read `lives` as a string).
    let origFields = dictNew<string, string list> ()
    for kv in dictPairs st.RecFields do dictSet origFields (fst kv) (snd kv)
    let rec chainFields (seen : string list) (n : string) : string list =
        let own = match dictTryFind origFields n with Some o -> o | None -> []
        match dictTryFind st.RecBase n with
        | Some b when b <> n && not (List.contains b seen) -> chainFields (n :: seen) b @ own
        | _ -> own
    for d in decls0 do
        match d with
        | DClass (n, Some b, _, _) when b <> n ->
            (match dictTryFind origFields n with
             | Some own when not (List.isEmpty own) ->
                 let full = chainFields [] n
                 if List.length full > List.length own then dictSet st.RecFields n full
             | _ -> ())
        | _ -> ()
    for kv in dictPairs st.RecFields do
        match snd kv with
        | [ f ] when (dictTryFind noCollapse (fst kv)).IsNone && (dictTryFind classNames (fst kv)).IsNone ->
            dictSet st.Collapse (fst kv) f
        | _ -> ()
    // REPRESENTATION, for tracing. A collapsed record IS its field, so one that
    // resolves to a scalar stores a raw word — in a global, a local, a cons
    // cell or any aggregate slot — and an ENUM slot holds its tag's int. Both
    // were classified by NAME as references, so a collection chased the integer
    // (`FPPRT_ROOTCHECK`: `val=0x00000002 hdr=0x00000000`).
    rawReprNames <- dictNew ()
    for n, _ in dictPairs st.Collapse do
        if rawScalarName (storKindRes st n) then dictSet rawReprNames n true
    for n, _ in dictPairs enumTypeSet do dictSet rawReprNames n true
    // WITNESSED CLASSES (RecFields is FULL here): every generic class — base
    // and derived alike — carries one trailing witness pointer per type
    // parameter, after ALL its fields. A member reads them off self at the
    // per-cid byte offset in WitOff, so a BASE member finds a DERIVED object's
    // witnesses at the derived (larger) offset. Ephemeron-backed runtime
    // classes are excluded (fixed layout); stamped clones (`Base$inst`) are
    // concrete and need none.
    (let recTyParams = dictNew<string, int> ()
     for d in decls0 do
         match d with
         | DRecord (n, ps, fs, isStruct) when not (List.isEmpty ps) && not isStruct ->
             dictSet recTyParams n (List.length ps)
             // an object expression's tyParams are `#id` markers naming the
             // ENCLOSING type vars it closes over (Lower). Record them so the
             // construction fills the witness slots from the enclosing scope
             // and the members read them back off self (selfWits below). obj@ is
             // a DRecord (no DClass row), so witness it here directly.
             if n.StartsWith "obj@" && ps |> List.forall (fun p -> p.StartsWith "#") then
                 dictSet st.ObjWit n (ps |> List.map (fun p -> int (p.Substring 1)))
                 (match dictTryFind st.ClassId n with
                  | Some cid ->
                      dictSet st.WitnessedClasses n (List.length ps)
                      dictSet st.WitOff cid (HDR + 4 * List.length fs)
                  | None -> ())
         | _ -> ()
     let witExcluded (n : string) =
         let bare = let i = n.IndexOf "$<" in if i > 0 then n.Substring (0, i) else n
         bare = "WeakReference" || bare = "ConditionalWeakTable"
     let isStampedClone (n : string) =
         match dictTryFind st.RecBase n with Some b -> n.StartsWith (b + "$") | None -> false
     if System.Environment.GetEnvironmentVariable "FPP_NOWITCLS" <> "1" then
      for d in decls0 do
         match d with
         // A STAMPED CLONE OF A WITNESSED CLASS IS ITSELF WITNESSED.
         // It was excluded here, so its construction stored NO trailing witness
         // slots and its cid got no WitOff entry. Its methods are stamped and
         // do not care — but a GENERIC method reached on it through the VTABLE
         // does: it recovers `'k`/`'v` off self at WitOff[cid], read 0, and so
         // took the object's own HEADER for a witness pointer. The "refMask"
         // that came back meant RAW, so `k = key` compared two strings by
         // IDENTITY and HashMap lost every lookup whose key was not the very
         // object inserted (148 of 201). The clone's arguments are concrete, so
         // its slots hold CONSTANT witnesses (stampWitness); the layout is the
         // base's, since a clone declares no fields of its own.
         | DClass (n, _, _, _) when isStampedClone n && not (witExcluded n) ->
             (match dictTryFind st.RecBase n with
              | Some b ->
                  (match dictTryFind recTyParams b, dictTryFind st.ClassId n with
                   | Some k, Some cid when k > 0 ->
                       dictSet st.WitnessedClasses n k
                       dictSet st.WitOff cid (HDR + 4 * List.length (chainFields [] n))
                   | _ -> ())
              | None -> ())
         | DClass (n, _, _, _) when not (isStampedClone n) && not (witExcluded n) ->
             (match dictTryFind recTyParams n, dictTryFind st.ClassId n with
              | Some k, Some cid when k > 0 ->
                  dictSet st.WitnessedClasses n k
                  // nf = the FULL inherited field count the object actually
                  // stores (chainFields), NOT own RecFields: a derived class with
                  // NO own fields (HashEmpty, which only inherits `count`) has an
                  // empty RecFields, so the old `RecFields.length` gave 0 and the
                  // witness slots were read one field too early — the SECOND type
                  // param's witness came out wrong and int values were scanned
                  // under evacuation. (RecFields still drives layout; only this
                  // offset needs the true count.)
                  let nf = List.length (chainFields [] n)
                  dictSet st.WitOff cid (HDR + 4 * nf)
              | _ -> ())
         | _ -> ())
    // record every STRUCT record's ordered declared fields FIRST: the layout
    // below resolves a nested struct field through this table, so it has to be
    // complete before the first layout is computed (a record may mention a
    // struct declared after it). Value types only — a reference record stays a
    // pointer word, which is what tells the two apart.
    for d in decls0 do
        match d with
        | DRecord (n, _, fs, true) -> dictSet st.RecFieldTys n fs
        | _ -> ()
    // a struct-CLASS that carries a vtable stays on the heap path: the inline
    // value form has no header for a dispatch slot, and treating one as a
    // value type left the adaptive suite with "no vtable entry". Interfaces
    // and a base class are both disqualifying; a plain `[<Struct>]` class
    // with neither is an ordinary value type.
    let vtableClasses = dictNew<string, bool> ()
    for d in decls0 do
        match d with
        | DClass (n, bse, _, impls) when not (List.isEmpty impls) || bse.IsSome ->
            dictSet vtableClasses n true
        | _ -> ()
    // inline value-type layout: a record with >=2 fields and >=1 scalar field,
    // not a class. Scalars pack raw from HDR (each its storage width); ref/word
    // fields follow (4 bytes each). The word index where refs begin is the
    // FK_TAGGED scan start — the GC scans only the ref suffix, never the raw
    // scalar bytes. Field OFFSETS follow this scalars-first order, transparently
    // (access is by name); the value list at construction stays declared order.
    for d in decls0 do
        match d with
        // a BARE type-variable field (`'a`, not `'a[]`/`list<'a>` which are
        // pointers) can hold a raw scalar at runtime, so it cannot ride the inline
        // POD form whose FK_TAGGED tracer scans the ref suffix uniformly — that
        // chased an even int. Such records fall to the heap path, where lowObjR
        // builds precise witness-driven refoffs. Concrete records are unaffected.
        // "not a class" EXCEPT a `[<Struct>]` one. `[<Struct>] type V3(x, y, z)`
        // is a value type written the other way F# offers, and its storage is
        // the constructor's parameters — the ctor body already builds an
        // ERecord of exactly those fields. Excluding it left the whole
        // by-value ABI unreachable for that spelling: every construction
        // allocated (64 bytes an iteration where the record spelling
        // allocates none), which was the whole of its ~10x (KNOWN-ISSUES #11).
        | DRecord (n, ps, fs, isStruct) when
                List.length fs >= 2
                && ((dictTryFind classNames n).IsNone
                    // a struct-CLASS joins on stricter terms than a record:
                    // no type parameters, no vtable, and every field a SCALAR.
                    // A ref-carrying one reaches the runtime as an interned
                    // shape rather than a class instance, and an interface
                    // dispatch on it then finds no vtable row ("no vtable
                    // entry (tid …)" in the adaptive suite). The spelling this
                    // exists for — `[<Struct>] type V3(x, y, z : float)` — is
                    // all scalars.
                    || (isStruct && (dictTryFind vtableClasses n).IsNone
                        && List.isEmpty ps
                        && fs |> List.forall (fun (_, ty) -> (storLTy ty).IsSome)))
                && not (fs |> List.exists (fun (_, ty) -> ty.StartsWith "'" && not (ty.Contains "[") && not (ty.Contains "<"))) ->
            // a nested struct counts as a VALUE field: `{ Lo : V2d; Hi : V2d }`
            // has no scalar of its own and must still lay out inline
            let scalars =
                fs |> List.filter (fun (_, ty) ->
                    (storLTy ty).IsSome || (layInlineFields (layResOf st) 0 ty).IsSome)
            if not (List.isEmpty scalars) then
                dictSet st.RecPod n (layoutDeclWith (layResOf st) fs)
        // a union whose EVERY case has a concrete payload gets the inline
        // treatment: the tag rides field 0 and each payload slot its own
        // width, so a float or int64 payload stops being a pointer to a box.
        // All-or-nothing per union, because the synthetic comparison the
        // cases share switches on the tag and must know every layout.
        | DUnionFields (uname, cs) ->
            // a slot may be laid out when its type is a KNOWN scalar, or when
            // it is definitely a POINTER. `?` (a tuple, array or function
            // type) is always a pointer; a named type is one unless it is an
            // enum (a raw int) or collapses to a scalar. A type VARIABLE never
            // is — its value may be a raw scalar or a pointer at runtime, and
            // only a uniform word can carry both.
            let slotOk (t : string) =
                if t.StartsWith "'" then false
                elif t = "?" then true
                else
                    let r = storKindRes st t
                    (storLTy r).IsSome
                    || ((dictTryFind enumTypeNames r).IsNone && not (rawScalarName r))
            let concrete (tys : string list) = tys |> List.forall slotOk
            let wide (tys : string list) =
                tys |> List.exists (fun t ->
                    match storLTy t with
                    | Some (sty, _) -> (match sty with F64 | I64 -> true | _ -> false)
                    | None -> false)
            // Worth laying out flat when a case has a WIDE slot (which would
            // otherwise be a pointer to a box) or MORE THAN ONE slot — a
            // multi-field case is declared as a tuple, so without this it
            // allocates a second object for the payload and every field read
            // pays a pointer hop. `Node of Tree * int * int * Tree * int` cost
            // two allocations per node before this.
            // …but NOT for a union DECLARED with type parameters. A GADT like
            // `E<'a> = I of int -> E<int> | …` is read GENERICALLY (`eval :
            // E<'a> -> 'a`), and a raw inline int handed back as `'a` is read
            // as a tagged word — 42 came out as a pointer. The payload type
            // STRINGS are erased by then, so the decl's own parameters are
            // what has to be consulted. The wide case keeps its long-standing
            // rule.
            let noGenerics =
                decls0 |> List.forall (fun d2 ->
                    match d2 with
                    | DUnion (u2, tps, _) when u2 = uname -> List.isEmpty tps
                    | _ -> true)
            let worth (tys : string list) = wide tys || (noGenerics && List.length tys >= 2)
            if (cs |> List.forall (fun (_, tys) -> concrete tys))
               && (cs |> List.exists (fun (_, tys) -> worth tys)) then
                let flat = vecNew<string * int> ()
                for cn, tys in cs do
                    let fs2 = ("$tag", "int") :: (tys |> List.mapi (fun i t -> "Item" + string (i + 1), t))
                    dictSet st.CasePod cn (layoutDeclWith (layResOf st) fs2)
                    vecAdd flat (cn, (match dictTryFind st.UnionTag cn with Some t -> t | None -> 0))
                dictSet st.UnionFlat uname (vecToList flat)
        | _ -> ()
    let nCid = nextCid
    // GC: eagerly intern the fpprt type-id for every type-testable shape and
    // record its tid<->cid pair. Uses the SAME shape key as allocation, so the
    // tid the header carries matches what `:?`/dispatch look up.
    if gc then
        for d in decls0 do
            match d with
            | DRecord (n, _, fs, _) ->
                match dictTryFind st.ClassId n with
                | Some cid ->
                    match dictTryFind st.RecPod n with
                    // inline value type: FK_TAGGED scanning only the ref suffix
                    // (start = first ref word); all-scalar => start = size/4 => scans nothing
                    | Some (layout, size, firstRefWord) -> vecAdd st.TidCid (podTid st ("inl:" + string cid) layout size firstRefWord, cid)
                    | None ->
                        let nf = List.length fs
                        vecAdd st.TidCid (gcTid st ("s:" + string cid + ":" + string nf + ":0") (HDR + 4 * nf) FK_TAGGED 1, cid)
                | None -> ()
            | DUnion (_, _, cs) ->
                for cn, ar in cs do
                    match dictTryFind st.CaseClass cn with
                    | Some cid ->
                        // an INLINE case interns the same tid its allocation
                        // does, or a `:?` on it would look up a shape nobody
                        // builds
                        (match casePodOf st cn with
                         | Some (layout, size, firstRefWord) ->
                             vecAdd st.TidCid (podTid st ("case:" + cn) layout size firstRefWord, cid)
                         | None -> ())
                        vecAdd st.TidCid (gcTid st ("s:" + string cid + ":" + string (1 + ar) + ":1") (HDR + 4 * (1 + ar)) FK_TAGGED 2, cid)
                    | None -> ()
            | _ -> ()
    // interface dispatch tables. A method slot is keyed by the BARE interface
    // name and the method (the impl clause, the dispatch site and the decl
    // spell the arity differently, but all mean one slot). slotImpl walks the
    // inheritance chain to the function implementing a slot for a class.
    let classDecls = decls0 |> List.choose (fun d -> match d with DClass (n, b, own, impls) -> Some (n, b, own, impls) | _ -> None)
    let interfaceDecls = decls0 |> List.choose (fun d -> match d with DInterface (n, ms) -> Some (n, ms) | _ -> None)
    let bareIface = bareIfaceOf
    // Indexed by NAME, keeping every declaration under it in order: the
    // walks below are `tryPick` over the whole list, and two declarations
    // can share a name (a stamped clone beside its origin), where the
    // first that answers wins. A dict of the first alone would drop the
    // second's answer.
    //
    // This is what `slotImpl` costs without it: a scan of every class
    // declaration per chain step, run once per (class, vtable slot) pair,
    // so O(classes^2 x slots) — 1.34 s of a 21 s fpp.base build, 19% of
    // the whole emission phase.
    let classByName = dictNew<string, (string * string option * (string * VarId) list * (string * (string * VarId) list) list) list> ()
    for (cn, b, own, impls) in classDecls do
        match dictTryFind classByName cn with
        | Some ds -> dictSet classByName cn (ds @ [ cn, b, own, impls ])
        | None -> dictSet classByName cn [ cn, b, own, impls ]
    let declsNamed (n : string) =
        match dictTryFind classByName n with
        | Some ds -> ds
        | None -> []
    let baseOf (n : string) = declsNamed n |> List.tryPick (fun (_, b, _, _) -> b)
    let chainMemo = dictNew<string, string list> ()
    let rec chainOf (n : string) : string list =
        match dictTryFind chainMemo n with
        | Some c -> c
        | None ->
            // seeded BEFORE the recursive step: a cyclic `inherit` would
            // otherwise not terminate, and the type table merges names by
            // bare name, which is exactly how a type became its own base
            dictSet chainMemo n [ n ]
            let c =
                match baseOf n with
                | Some b when b <> n -> n :: chainOf b
                | _ -> [ n ]
            dictSet chainMemo n c
            c
    // every class, filed under each of its ancestors, in declaration order
    let subMemo = dictNew<string, Vec<string>> ()
    for (cn, _, _, _) in classDecls do
        for a in chainOf cn do
            match dictTryFind subMemo a with
            | Some v -> vecAdd v cn
            | None ->
                let v = vecNew<string> ()
                vecAdd v cn
                dictSet subMemo a v
    let subclassesOf (n : string) =
        match dictTryFind subMemo n with
        | Some v -> vecToList v
        | None -> [ n ]
    let slotImpl (cn : string) (owner : string) (mn : string) : VarId option =
        let fromIface =
            chainOf cn
            |> List.tryPick (fun c ->
                declsNamed c
                |> List.tryPick (fun (_, _, _, impls) ->
                    impls |> List.tryPick (fun (i, ms) -> if bareIface i = owner then ms |> List.tryPick (fun (mm, v) -> if mm = mn then Some v else None) else None)))
        match fromIface with
        | Some v -> Some v
        | None ->
            // ABSTRACT dispatch through a base CLASS: the nearest own
            // member anywhere in the chain answers the slot (mirrors
            // BinDriver/CEmit — without this the slot lookup silently
            // dispatched through slot 0 and read a garbage table index)
            if List.contains owner (chainOf cn) then
                chainOf cn
                |> List.tryPick (fun c ->
                    declsNamed c
                    |> List.tryPick (fun (_, _, own, _) ->
                        own |> List.tryPick (fun (mm, v) -> if mm = mn then Some v else None)))
            else None
    let declaredMemberSlots =
        decls0
        |> List.collect (fun d ->
            match d with
            | DMembers (n, own) -> own |> List.map (fun (mn, _) -> bareIfaceOf n, mn)
            | _ -> [])
    // slots 0/1/2/3 of EVERY row are the identity members: a class' own
    // Equals, GetHashCode, CompareTo and ToString. $cmpv/$hashv dispatch through them, so a
    // type that defines content equality (Map/HashMap over an AVL/patricia
    // tree, whose SHAPE differs for equal contents) compares by its own rule
    // instead of the structural word fold. 0 = not declared.
    // ... and slot 3 is ToString, for the same reason: `x.ToString ()` on a
    // receiver whose static type declares none (an INTERFACE) has to reach the
    // object's own override, and the dynamic renderer is where that happens.
    let identitySlots = [ "$id", "Equals"; "$id", "GetHashCode"; "$id", "CompareTo"; "$id", "ToString" ]
    // A SLOT EXISTS ONLY WHERE A DISPATCH CAN LAND. The table used to hold a
    // column for every interface member and every DECLARED member of every
    // type — 1290 of them in fpp.dom's build, against a handful the program
    // can actually enter — and the surplus is what produced rows nothing could
    // fill: `ConditionalWeakTable.Add` takes two witnesses of its own, no
    // dispatch passes any, and the row became a "quietstub" trap. The slot set
    // is the (interface, member) pairs some `EIfaceCall` names, plus the
    // identity four, which `$cmpv`/`$hashv`/`$strv` enter by index.
    let dispatchedPairs = dictNew<string, bool> ()
    let rec scanIface (e : Expr) : unit =
        match e with
        | EIfaceCall (i, mn, r, xs) ->
            dictSet dispatchedPairs (bareIfaceOf i + "|" + bareMemberOf mn) true
            scanIface r; List.iter scanIface xs
        | ELam (_, b) -> scanIface b
        | EApp (f, args) -> scanIface f; List.iter scanIface args
        | ELet (_, _, _, r, b) -> scanIface r; scanIface b
        | EIf (a, b, c) -> scanIface a; scanIface b; scanIface c
        | EMatch (sc, cs) ->
            scanIface sc
            for _, g, b in cs do
                (match g with Some g -> scanIface g | None -> ())
                scanIface b
        | ETuple xs | EListLit xs | ESeq xs | EPrim (_, xs) -> List.iter scanIface xs
        | ECtor (_, _, xs) -> List.iter scanIface xs
        | ERecord (_, fs) -> for _, v in fs do scanIface v
        | ERecordExt (_, b, fs) -> scanIface b; (for _, v in fs do scanIface v)
        | EField (r, _, _) -> scanIface r
        | ECast (_, x, _) | ETypeTest (_, x) -> scanIface x
        | EFieldSet (r, _, _, v) -> scanIface r; scanIface v
        | EWhile (c, b) -> scanIface c; scanIface b
        | EAssign (_, x) -> scanIface x
        | ETry (b, cs) ->
            scanIface b
            for _, g, x in cs do
                (match g with Some g -> scanIface g | None -> ())
                scanIface x
        | EArray (_, xs) -> List.iter scanIface xs
        | EIndex (_, a, i) -> scanIface a; scanIface i
        | EIndexSet (_, a, i, v) -> scanIface a; scanIface i; scanIface v
        | EArrayLen (_, a) | EArrayPin (_, a) | EArrayUnpin (_, a) | EArrayBytes (_, a) -> scanIface a
        | EArrayCreate (_, n, v) -> scanIface n; scanIface v
        | _ -> ()
    for d in decls0 do
        match d with DLet (_, _, _, e) -> scanIface e | _ -> ()
    let vtableSlots =
        identitySlots
        @ (((interfaceDecls |> List.collect (fun (i, ms) -> ms |> List.map (fun (mn, _) -> bareIface i, mn)))
            @ (classDecls |> List.collect (fun (_, _, _, impls) -> impls |> List.collect (fun (i, ms) -> ms |> List.map (fun (mn, _) -> bareIface i, mn))))
            // abstract/override members dispatched through the CLASS: a slot
            // per declared member name, keyed by the declaring class
            // a CLASS-declared member gets a column only where a dispatch
            // names it: those are the rows nothing could fill (an impl with
            // witnesses of its own, no dispatch to pass any). An INTERFACE
            // member keeps its column whether or not this program's Core
            // names it — the enumerator route synthesizes its dispatches
            // during lowering, after this table is fixed.
            @ declaredMemberSlots)
           |> List.distinct |> List.sort)
    st.NSlots <- List.length vtableSlots
    vtableSlots |> List.iteri (fun i (ifn, mn) -> dictSet st.SlotOf (ifn + "|" + mn) i)
    // the class-id set a `:? T` accepts: a class matches itself and its
    // subclasses; an interface matches its implementors; anything else is exact
    let cidsOf (names : string list) = names |> List.choose (fun n -> dictTryFind st.ClassId n)
    for cn, _, _, _ in classDecls do dictSet st.TestIds cn (cidsOf (subclassesOf cn))
    // an ABSTRACT base has no DClass of its own (nothing constructs it),
    // but `:? Base` must still answer for every subclass — without this
    // the test id set was simply absent and the test was always false
    for _, b, _, _ in classDecls do
        match b with
        | Some bn when not ((dictTryFind st.TestIds bn).IsSome) ->
            dictSet st.TestIds bn (cidsOf (subclassesOf bn))
        | _ -> ()
    for ifn, _ in interfaceDecls do
        let impls = classDecls |> List.filter (fun (_, _, _, impls) -> impls |> List.exists (fun (i, _) -> bareIface i = bareIface ifn)) |> List.collect (fun (cn, _, _, _) -> subclassesOf cn) |> List.distinct
        // MERGE with what the class loop recorded: an abstract class is
        // both a DClass and a DInterface, and overwriting here replaced
        // its subclass set with the (empty) impl-clause set — `:? Shape`
        // answered false for every Shape subclass
        let merged (key : string) =
            let prior = match dictTryFind st.TestIds key with Some xs -> xs | None -> []
            (prior @ cidsOf impls) |> List.distinct
        dictSet st.TestIds ifn (merged ifn)
        dictSet st.TestIds (bareIface ifn) (merged (bareIface ifn))
    rtTypesLin m
    // classify top-level bindings. A lambda-valued binding that is REASSIGNED
    // is a mutable global holding a closure, not a fixed function. GC: each
    // non-function global takes a root slot (before constants).
    let assigned = collectAssigned decls
    if gc then gcGlobalSlots <- dictNew ()
    if gc then caseSingleton <- dictNew ()
    globalScalarTy <- dictNew ()
    globalStructTy <- dictNew ()
    // interface-method impls are reached ONLY through the vtable, which dispatches
    // at the uniform `$lfn<n>` type. So a vtable member must NEVER take a
    // funSigOf-specialized signature (a raw f64/i64 param/return) — its declared
    // type would then differ from the call_indirect type and trap. It keeps the
    // uniform sig; a scalar rides the boxed-at-rest representation coreToLowE
    // already produces. (Matches the wasm-GC backend's all-anyref vtable rule.)
    let vtImpls = dictNew<string, bool> ()
    // A vtable row is reached THROUGH A RECEIVER, so only an instance member can
    // fill one. `slotImpl` matches by name over a slot list that carries an entry
    // per declared member in the whole program, so a class' STATIC member —
    // `HashMap.Empty`, `.Create`, `.FromSeq` — resolved a slot it can never be
    // dispatched to. Marked vtImpls, it lost both the specialized signature and,
    // once witnesses existed, its hidden witness parameters: 190 of the port's
    // uniform fallbacks were static members with perfectly ground callers.
    //
    // The receiver is the FIRST PARAMETER's type (an abstract override carries
    // the abstract signature in its scheme, with no receiver in it). Anything
    // this cannot read stays dispatchable — the uniform shape is always callable,
    // so an over-approximation costs specialization while an under-approximation
    // would mismatch a call_indirect type.
    let firstParamTy = dictNew<string, Type> ()
    for d in decls do
        match d with
        | DLet (_, v, _, ELam ((_, ps0) :: _, _)) -> dictSet firstParamTy (key v) ps0.Body
        | _ -> ()
    // A class NOTHING can dispatch to: no base, no subclass, no interface. Its
    // rows can never be entered — an EIfaceCall needs an interface it does not
    // implement, and abstract-through-class dispatch needs a chain it does not
    // have — so they stay 0 and its members keep their specialized signature.
    // The vtable FILL and the slot-witness ABI must agree with the vtImpls
    // marking here: a row filled for a class the marking skipped would be
    // entered at an arity its impl never declared.
    let dispatchableClass (cn : string) : bool =
        List.length (chainOf cn) > 1 || List.length (subclassesOf cn) > 1
        || (declsNamed cn |> List.exists (fun (_, _, _, impls) -> not (List.isEmpty impls)))
    let takesSelf (cn : string) (v : VarId) : bool =
        match dictTryFind firstParamTy (key v) with
        | Some t ->
            (match prune t with
             | TCon (pn, _) -> pn = cn || List.contains pn (chainOf cn) || List.contains cn (chainOf pn)
             // a receiver is an instance of the class, so its type is that
             // TCon. A first parameter that is a type VARIABLE belongs to a
             // static generic member (`HashSet.Single (v : 'a)`) — nothing can
             // enter a row through it.
             | _ -> false)
        | None -> true
    // every function that is a MEMBER of something (a class, an interface
    // impl, a user instance): reachable by dispatch, so its parameter shape
    // is not ours to change
    let memberFns = dictNew<string, bool> ()
    for d in decls0 do
        match d with
        | DMembers (_, own) -> for _, mv in own do dictSet memberFns (key mv) true
        | DClass (_, _, own, impls) ->
            for _, mv in own do dictSet memberFns (key mv) true
            for _, ms in impls do (for _, mv in ms do dictSet memberFns (key mv) true)
        | _ -> ()
    // the identity trio is dispatched INDIRECTLY by $cmpv/$hashv, so it must
    // keep the uniform (self, other) signature: no specialized scalar ABI and
    // no hidden witness params, or the call_indirect type mismatches. Their rows
    // are filled by NAME (ownMemberNamed/fillIdentity), not through the slot
    // list, so the slot ABI cannot see the constraint and has to be told: one of
    // these filling some OTHER slot at k>0 would be called at arity 2 by $eqv.
    let trioFns = dictNew<string, bool> ()
    for d in decls0 do
        match d with
        | DMembers (_, own) ->
            for mn, v in own do
                if mn = "Equals" || mn = "GetHashCode" || mn = "CompareTo" then
                    dictSet vtImpls (key v) true
                    dictSet trioFns (key v) true
        | DClass (_, _, own, _) ->
            for mn, v in own do
                if mn = "Equals" || mn = "GetHashCode" || mn = "CompareTo" then
                    dictSet vtImpls (key v) true
                    dictSet trioFns (key v) true
        | _ -> ()
    for d in decls0 do
        match d with
        | DClass (cn, _, _, impls) ->
            for _, ms in impls do (for _, v in ms do dictSet vtImpls (key v) true)
            // any function a class-keyed SLOT can resolve to is vtable-
            // reachable too (abstract-through-class dispatch, the object-
            // expression overrides) — it must keep the uniform signature
            // or the call_indirect type mismatches.
            //
            // Only for a class that PARTICIPATES in dispatch, though: the
            // slot list carries a name per declared member in the program, so
            // marking every match made every member of every type uniform —
            // including the prelude's static ones, whose float results then
            // boxed on the way out for a dispatch that cannot happen.
            if (List.length (chainOf cn) > 1 || List.length (subclassesOf cn) > 1
                || not (List.isEmpty impls)) then
                for ifn, mn in vtableSlots do
                    (match slotImpl cn ifn mn with
                     | Some v when takesSelf cn v -> dictSet vtImpls (key v) true
                     | _ -> ())
        | _ -> ()
    for d in decls do
        match d with
        | DLet (_, v, s, ELam (ps, body)) when (dictTryFind assigned (key v)).IsNone ->
            dictSet st.Funcs (key v) (List.length ps)
            // a TUPLED member: one parameter, destructured straight away into
            // simple binders. Those binders ARE the parameters — the tuple
            // was only ever a calling convention.
            (if (dictTryFind vtImpls (key v)).IsNone then
                match ps, body with
                | [ (pv, _) ], EMatch (EVar (mv, _), [ (PTuple subs, None, _) ]) when
                        key mv = key pv
                        && List.length subs >= 2
                        && subs |> List.forall (fun sp -> match sp with PVar _ -> true | _ -> false) ->
                    let binds =
                        subs |> List.map (fun sp -> match sp with PVar (bv, bs) -> bv, bs | _ -> pv, mono (TCon ("?", [])))
                    // only when every element has a machine type worth naming
                    // (an unresolved `?` element would give the ABI no shape)
                    if binds |> List.forall (fun (_, bs) -> match prune bs.Body with TCon ("?", []) -> false | TVar _ -> false | _ -> true) then
                        dictSet st.TupleParam (key v) binds
                | _ -> ())
            match funSigOfWith st s (List.length ps) (ps |> List.map (fun (_, bs) -> structTyName st bs.Body)) with
            | Some sig_ when (dictTryFind vtImpls (key v)).IsNone ->
                let rec argTys t n = if n <= 0 then [] else (match prune t with TFun (a, r) -> a :: argTys r (n - 1) | _ -> [])
                // BOTH sources must agree that a parameter is a by-value
                // struct: the function's own scheme AND the binder's. A
                // stamped clone can carry an unsubstituted `'a` on the binder
                // while its scheme reads the struct, and expanding one end
                // only is a shape the other end never sees.
                let fromScheme = argTys s.Body (List.length ps) |> List.map (structTyName st)
                let fromBinders = ps |> List.map (fun (_, bs) -> structTyName st bs.Body)
                let plan =
                    List.map2 (fun a b -> match a, b with
                                          | Some x, Some y when x = y -> Some x
                                          | _ -> None) fromScheme fromBinders
                // Only a PLAIN function expands its struct parameters. A
                // member — of a class, an interface or a user INSTANCE — is
                // reachable through dispatch as well as directly, and a value
                // that crosses one of those edges must find the uniform shape
                // on the other side. (A generic function keeps it too: its
                // stamped and canonical copies are reached different ways.)
                // .NET's rule: a struct parameter is by value everywhere; only
                // an INDIRECT entry point needs the uniform shape, and that is
                // exactly vtImpls (this backend's vtable carries one all-word
                // signature per arity). Boxing then happens where .NET boxes:
                // at an upcast to obj/an interface, or a Canon generic slot.
                // A GENERIC function may use the struct ABI: its value-type
                // instantiations are stamped, so the shape is concrete on both
                // sides. A MEMBER may not yet — a class ctor stores its
                // parameter into the instance's field, and that path still
                // wants the whole value.
                let plainFn = true
                // which of those by-value parameters cross as a POINTER
                let byrefs =
                    if not byrefOn then plan |> List.map (fun _ -> false)
                    else
                        plan |> List.map (fun tn ->
                            match tn with
                            | Some n ->
                                (match structAbiOf st n with
                                 | Some fs -> List.length fs >= byrefMin
                                 | None -> false)
                            | None -> false)
                // ... and the signature that follows from it: one i32 in place
                // of that parameter's leaves
                let sig_ =
                    if byrefs |> List.exists (fun b -> b) then
                        let ats = argTys s.Body (List.length ps)
                        let ptys =
                            List.map2 (fun (t, tn) br ->
                                if br then [ W ]
                                else
                                    match tn with
                                    | Some n ->
                                        (match structAbiOf st n with
                                         | Some fs -> fs |> List.map (fun (_, _, vty, _) -> vty)
                                         | None -> [ abiTy t ])
                                    | None -> [ abiTy t ])
                                (List.zip ats plan) byrefs
                            |> List.concat
                        (ptys, snd sig_)
                    else sig_
                if System.Environment.GetEnvironmentVariable "FPP_BYREF_DBG" = "1"
                   && byrefs |> List.exists (fun b -> b) then
                    eprintfn "BYREF %s (%s) sig=%d plan=%d" (fn v) v.Name (List.length (fst sig_)) (List.length plan)
                if plainFn || plan |> List.forall (fun x -> x.IsNone) then
                    dictSet st.FuncSig (key v) sig_
                    dictSet st.FuncParamPlan (key v) plan
                    dictSet st.FuncParamByRef (key v) byrefs
                    // a struct RESULT comes back in registers too
                    (if plainFn then
                        let rec resultOf t n = if n <= 0 then t else (match prune t with TFun (_, r) -> resultOf r (n - 1) | _ -> t)
                        match structTyName st (resultOf s.Body (List.length ps)) with
                        | Some rn -> dictSet st.FuncRetStruct (key v) rn
                        | None -> ())
                else
                    // recompute the signature WITHOUT struct expansion
                    let noStruct =
                        argTys s.Body (List.length ps) |> List.map abiTy
                    let rec resultOf t n = if n <= 0 then t else (match prune t with TFun (_, r) -> resultOf r (n - 1) | _ -> t)
                    let ret = abiTy (resultOf s.Body (List.length ps))
                    if not (List.forall (fun t -> t = W) noStruct && ret = W) then
                        dictSet st.FuncSig (key v) (noStruct, ret)
                        dictRemove st.FuncParamByRef (key v)
                        dictSet st.FuncParamPlan (key v) (plan |> List.map (fun _ -> None))
            | _ -> ()
            // the tupled member's signature is its ELEMENTS, whatever
            // funSigOf made of the tuple parameter
            (match dictTryFind st.TupleParam (key v) with
             | Some binds ->
                 let rec resultOf t n = if n <= 0 then t else (match prune t with TFun (_, r) -> resultOf r (n - 1) | _ -> t)
                 let resT = resultOf s.Body (List.length ps)
                 let ret = abiTy resT
                 // A TUPLED STRUCT PARAMETER EXPANDS TOO. `abiTy` alone gives
                 // a struct element a POINTER, so `add (a, b)` boxed both
                 // arguments and its result while the curried twin passed
                 // registers: 20M calls allocated 1.6 GB and ran 574 ms
                 // against the curried 329. The design says structs are never
                 // boxed on the GC heap in monomorphic code
                 // (PLAN-STACK/REPRESENTATION); this is the tupled half of
                 // that promise. A DISPATCH-reachable member keeps the
                 // uniform shape, exactly as the curried path does.
                 if (dictTryFind vtImpls (key v)).IsNone then
                     let plan = binds |> List.map (fun (_, bs) -> structTyName st bs.Body)
                     let ptys =
                         List.map2 (fun (b : VarId * Scheme) tn ->
                             let (_, bs) = b
                             match tn with
                             | Some n ->
                                 (match structAbiOf st n with
                                  | Some fs -> fs |> List.map (fun (_, _, vty, _) -> vty)
                                  | None -> [ abiTy bs.Body ])
                             | None -> [ abiTy bs.Body ]) binds plan
                         |> List.concat
                     dictSet st.FuncSig (key v) (ptys, ret)
                     // this signature is FLATTENED; a byref decision taken by
                     // the plain path above would leave the callee reading a
                     // pointer where the type says leaves
                     dictRemove st.FuncParamByRef (key v)
                     dictSet st.FuncParamPlan (key v)
                         (List.map2 (fun (b : VarId * Scheme) tn ->
                             let (_, bs) = b
                             match tn with
                             | Some n when (structAbiOf st n).IsSome -> Some n
                             | _ -> None) binds plan)
                     (match structTyName st resT with
                      | Some rn -> dictSet st.FuncRetStruct (key v) rn
                      | None -> ())
                 else
                     dictSet st.FuncSig (key v) (binds |> List.map (fun (_, bs) -> abiTy bs.Body), ret)
             | None -> ())
            // a generic top-level fn takes a hidden witness pointer per quantified
            // type var (in Quantified order); a direct caller prepends them. The
            // witness ABI is a GC-scan concern only — under --linear (no collector)
            // nothing needs it, so FuncWitness stays empty and the whole hidden-
            // param path (decl, emit, call, generic cons) is a no-op there.
            if gc && not (List.isEmpty s.Quantified) && (dictTryFind vtImpls (key v)).IsNone then
                dictSet st.FuncWitness (key v) (s.Quantified |> List.map (fun qv -> qv.Id, prunedId qv))
            // THE DEFINITION'S OWN SCHEME, for a use that carries none. A call
            // whose `EVar` was built without one (`min` reached through the
            // by-name router) left the argument-derived witness path with no
            // parameter types to line the arguments up against, so it could not
            // even look at an argument whose static type names the variable.
            dictSet defSchemeOf (key v) s
        | DLet (_, v, s, _) ->
            dictSet st.Globals (key v) true
            (match scalarLTy s.Body with
             | Some ty -> dictSet globalScalarTy (gl v) ty
             | None -> ())
            // a BY-VALUE struct global: one typed global per field
            (match structTyName st s.Body with
             | Some tn -> dictSet globalStructTy (gl v) tn
             | None -> ())
            // a RAW-scalar top-level binding (int/bool/char) stays in its
            // unscanned wasm global — an even int in the SCANNED root table
            // reads as a bogus pointer. Only ref/generic globals take a root
            // slot (they hold heap pointers a moving collection must update).
            //
            // THROUGH THE COLLAPSE. A single-field record IS its field
            // (`[<Struct>] type Symbol = { Id : int }` stores the bare int), so
            // the question is what the collapse RESOLVES to, not what the
            // annotation says. Asking the name gave "not a scalar, not a
            // struct" and the raw int went into the scanned table: the first
            // collection read 2 as a pointer and trapped, with `FPPRT_ROOTCHECK`
            // reporting `val=0x00000002 hdr=0x00000000`.
            let rootBody =
                match prune s.Body with
                | TCon (n, _) ->
                    let bare = layStripGen n
                    let res = storKindRes st bare
                    if res <> bare then TCon (res, []) else prune s.Body
                | t -> t
            if gc && refKindOfTy rootBody <> RKRaw && (scalarLTy rootBody).IsNone
               && (structTyName st rootBody).IsNone then
                let slot = st.RootNext
                st.RootNext <- slot + 1
                dictSet st.GlobalSlot (key v) slot
                dictSet gcGlobalSlots (gl v) slot
        | DExtern (v, sch) ->
            dictSet st.Externs v.Name true
            // A REAL C FUNCTION, not a stub. Its arguments and result map to
            // wasm value types and the call becomes an IMPORT — so an extern
            // with no implementation is a link error at instantiation, instead
            // of the silent 0 it used to answer. "" is the unit type: no
            // parameter, or no result.
            let wty (t : Type) : string =
                match prune t with
                | TCon ("unit", _) -> ""
                | TCon (n, _) ->
                    (match TypeInfo.primitiveOf n with
                     | Some sd ->
                         if sd.Float then (if sd.Bytes = 8 then "f64" else "f32")
                         elif sd.Bytes = 8 then "i64"
                         else "i32"
                     | None -> "i32")
                | _ -> "i32"
            let ps = vecNew<string> ()
            let mutable cur = prune sch.Body
            let mutable isFn = false
            let mutable more = true
            while more do
                match cur with
                | TFun (a, r) ->
                    isFn <- true
                    let w = wty a
                    (if w <> "" then vecAdd ps w)
                    cur <- prune r
                | _ -> more <- false
            if isFn then dictSet st.ExternSig v.Name (vecToList ps, wty cur)
            if System.Environment.GetEnvironmentVariable "FPP_EXTDUMP" = "1" then
                eprintfn "EXTDUMP %s isFn=%b sig=(%s)->%s" v.Name isFn
                    (String.concat "," (vecToList ps)) (wty cur)
        | _ -> ()
    // ---- THE SLOT WITNESS ABI ----
    // A generic vtable member's OWN type parameters (`HashSet.Map`'s `'b`,
    // `HashNode.FoldWith`'s `'s`) reach it nowhere: the row's signature is
    // fixed, and `self` carries only the CLASS' arguments. They rode a witness
    // that says "uniform, compare structurally" and names no type — 138 of the
    // adaptive port's fallbacks.
    //
    // They ride k hidden leading witness params instead. k belongs to the SLOT,
    // not to the impl, because a row is entered without knowing which impl
    // answers: every impl of a slot declares the same k, uses it or not. An
    // impl's own method-level variables are its quantified set MINUS whatever
    // the receiver type mentions — the receiver's are recovered off `self`
    // (selfWits) and must not be counted twice — and they are the TAIL of both
    // orders, since a member scheme's free variables are met through
    // `TFun (self, body)`: the receiver first, the method's own after. That is
    // what lets the call site take the last k of the instantiation it carries.
    //
    // Where two impls of one slot disagree on that count, or one impl fills two
    // slots that want different k, the slot goes back to 0 for everyone. A
    // mismatch here would hand an impl a witness meant for another position —
    // silently, since every witness is one word — so the rule is agreement or
    // nothing.
    classNameOfCid <- dictNew ()
    for nm, c in dictPairs st.ClassId do
        if (dictTryFind classNameOfCid c).IsNone then dictSet classNameOfCid c nm
    if gc then
        let methodQuant = dictNew<string, Var list> ()
        let methodQuantIdx = dictNew<string, int list> ()
        for d in decls do
            match d with
            | DLet (_, v, s, ELam (ps, _)) when (dictTryFind st.Funcs (key v)).IsSome ->
                // Only the shape selfWits itself handles: a receiver
                // `TCon (cn, args)` whose arguments are DISTINCT type variables,
                // one per class parameter. Anything else and "which variables
                // does self already supply" has no positional answer, so the
                // rest cannot be identified as the method's own.
                // exactly what selfWits recovers off the receiver, and nothing
                // else — every quantified variable it does NOT cover is one the
                // slot must carry, class parameter or method parameter alike.
                // An UNWITNESSED receiver (a generic UNION, a class with no
                // witness area) recovers none, so all of them ride the slot.
                let selfIds =
                    match ps with
                    | (_, s0) :: _ ->
                        (match prune s0.Body with
                         | TCon (cn, _) when (dictTryFind st.ObjWit cn).IsSome ->
                             (match dictTryFind st.ObjWit cn with Some vars -> Some vars | None -> Some [])
                         | TCon (cn, args) when (dictTryFind st.WitnessedClasses cn).IsSome
                                                && not (List.isEmpty args) ->
                             let vs = args |> List.map (fun a2 -> match prune a2 with TVar vv -> vv.Id | _ -> 0 - 1)
                             if List.contains (0 - 1) vs || List.length (List.distinct vs) <> List.length vs then None
                             else Some vs
                         // A STAMPED CLONE recovers nothing off self and needs
                         // nothing: its class arguments are ground and baked
                         // into the name, so everything quantified is the
                         // method's own. (A generic class implementing an
                         // interface is monomorphized into exactly these.)
                         //
                         // Any OTHER receiver that selfWits cannot read is left
                         // alone. Handing its class parameters to the slot was
                         // tried and is worse: k grows, and the tail of the
                         // instantiation a call site carries then lines up with
                         // the method's parameters, not the class', so almost
                         // every call answers uniform. 173 -> 444.
                         | TCon (cn, _) when
                                (match dictTryFind st.RecBase cn with
                                 | Some b -> cn.StartsWith (b + "$")
                                 | None -> false) -> Some []
                         | _ -> None)
                    | [] -> None
                (match selfIds with
                 | Some ids ->
                     // and it must OCCUR in the member's own type. A variable the
                     // signature never mentions is phantom: no call site can name
                     // it, so a hidden parameter for it is one every caller has to
                     // answer "uniform" to. `Inner.set_Count` carried one, and it
                     // put a fallback at each of its 30-odd call sites.
                     let recvIds =
                         match ps with
                         | (_, s0) :: _ -> Fpp.Analysis.Types.freeVars (prune s0.Body) |> List.map (fun x -> x.Id)
                         | [] -> []
                     // an abstract OVERRIDE carries the abstract signature, with
                     // no receiver in it — the receiver's own variables count as
                     // mentioned too, or a class parameter reads as phantom
                     let sigIds = recvIds @ (Fpp.Analysis.Types.freeVars (prune s.Body) |> List.map (fun x -> x.Id))
                     let own =
                         s.Quantified
                         |> List.filter (fun q ->
                             not (List.contains q.Id ids) && not (List.contains (prunedId q) ids)
                             && (List.contains q.Id sigIds || List.contains (prunedId q) sigIds))
                     // and they must be the TAIL of the quantified order, which
                     // is what lets a call site take the last k of the
                     // instantiation it carries. A member scheme's variables are
                     // met through `TFun (self, body)`, so this holds — checked
                     // rather than assumed, because a mismatch would hand an
                     // impl a witness meant for another position, silently.
                     // their INDEX in the scheme's quantified order is what a
                     // DIRECT call uses to pick them out of `EVarI.inst`; a
                     // dispatch has only the tail, so they must also BE the tail
                     let idxOf (q : Var) =
                         match s.Quantified |> List.tryFindIndex (fun q2 -> q2.Id = q.Id) with
                         | Some i -> i
                         | None -> 0 - 1
                     let n = List.length own
                     let tail = s.Quantified |> List.skip (List.length s.Quantified - n)
                     if n > 0 && List.length tail = n
                        && List.forall2 (fun (a2 : Var) (b2 : Var) -> a2.Id = b2.Id) own tail then
                         dictSet methodQuant (key v) own
                         dictSet methodQuantIdx (key v) (own |> List.map idxOf)
                 | None -> ())
            | _ -> ()
        let mqOf (k2 : string) = match dictTryFind methodQuant k2 with Some q -> q | None -> []
        let implSlots = dictNew<string, int list> ()
        let slotImplKeys = dictNew<int, string list> ()
        let implVar = dictNew<string, VarId> ()
        // EVERY row filler, dispatchable or not — the fill loop below files them
        // all, and a slot's k must account for each one or a row is entered at an
        // arity its impl never declared
        for cn, _, _, _ in classDecls do
            if true then
                vtableSlots |> List.iteri (fun slot (ifn, mn) ->
                    match slotImpl cn ifn mn with
                    | Some v when takesSelf cn v && (dictTryFind st.Funcs (key v)).IsSome ->
                        let k2 = key v
                        dictSet implVar k2 v
                        (match dictTryFind implSlots k2 with
                         | Some ss -> if not (List.contains slot ss) then dictSet implSlots k2 (ss @ [ slot ])
                         | None -> dictSet implSlots k2 [ slot ])
                        (match dictTryFind slotImplKeys slot with
                         | Some ks -> if not (List.contains k2 ks) then dictSet slotImplKeys slot (ks @ [ k2 ])
                         | None -> dictSet slotImplKeys slot [ k2 ])
                    | _ -> ())
        // THE IDENTITY TRIO'S ROWS ARE FILLED BY NAME, not through the slot list
        // ($eqv/$cmpv/$hashv read slots 0/1/2 directly at arity 2). Record those
        // fillers against slots 0/1/2 — whose k is 0 — so the fixpoint below
        // drags every OTHER slot the same function fills down with them. Without
        // it a class' Equals could take a witness param for `IEquatable.Equals`
        // and be called at arity 2 through row 0: "indirect call type mismatch",
        // with the trap deep inside the structural walker.
        (let recordAt (slot : int) (v : VarId) =
            let k2 = key v
            dictSet implVar k2 v
            (match dictTryFind implSlots k2 with
             | Some ss -> if not (List.contains slot ss) then dictSet implSlots k2 (ss @ [ slot ])
             | None -> dictSet implSlots k2 [ slot ])
            (match dictTryFind slotImplKeys slot with
             | Some ks -> if not (List.contains k2 ks) then dictSet slotImplKeys slot (ks @ [ k2 ])
             | None -> dictSet slotImplKeys slot [ k2 ])
         let trioNames = [ 0, "Equals"; 1, "GetHashCode"; 2, "CompareTo"; 3, "ToString" ]
         for d in decls0 do
            match d with
            | DMembers (_, own) ->
                for slot, mn in trioNames do
                    for mm, v in own do
                        if mm = mn && (dictTryFind st.Funcs (key v)).IsSome then recordAt slot v
            | DClass (cn, _, _, _) ->
                for slot, mn in trioNames do
                    for c in chainOf cn do
                        for (_, _, own, _) in declsNamed c do
                            for mm, v in own do
                                if mm = mn && (dictTryFind st.Funcs (key v)).IsSome then recordAt slot v
            | _ -> ())
        for slot, keys in dictPairs slotImplKeys do
            // slots 0/1/2 are the identity trio: $cmpv/$hashv call through them
            // at a fixed (self, other), so their arity is not ours to grow
            // The MAX, over the impls that need any: an impl whose own type
            // arguments are already baked in (a stamped clone) needs none, and
            // declaring k it ignores costs it nothing. Two impls that need
            // DIFFERENT counts have no common ordering, so that slot goes back
            // to 0 for everyone.
            let k =
                if slot < 4 then 0
                else
                    // a filler that already takes FuncWitness params declares
                    // an arity of its own; the slot cannot also prescribe one
                    if keys |> List.exists (fun k2 ->
                            (dictTryFind st.FuncWitness k2).IsSome || (dictTryFind trioFns k2).IsSome) then 0
                    else
                        let nz = keys |> List.map (fun k2 -> List.length (mqOf k2)) |> List.filter (fun n -> n > 0) |> List.distinct
                        match nz with
                        | [ n ] -> n
                        | _ -> 0
            dictSet st.SlotWitN slot k
        let kOf (slot : int) = match dictTryFind st.SlotWitN slot with Some x -> x | None -> 0
        // monotone to zero, so it converges; the bound is a backstop
        let mutable changed = true
        let mutable rounds = 0
        while changed && rounds < 10 do
            changed <- false
            rounds <- rounds + 1
            for k2, slots in dictPairs implSlots do
                let ks = slots |> List.map kOf |> List.distinct
                // an impl may need FEWER than the slot supplies (it is stamped,
                // or plainly not generic) — only needing MORE is a conflict
                let bad =
                    match ks with
                    | [] -> false
                    | [ k ] -> k <> 0 && List.length (mqOf k2) > k
                    | _ -> true
                if bad then
                    for s2 in slots do
                        if kOf s2 <> 0 then
                            dictSet st.SlotWitN s2 0
                            changed <- true
        for k2, slots in dictPairs implSlots do
            let k = match slots with s2 :: _ -> kOf s2 | [] -> 0
            // never beside FuncWitness: the two would both claim the leading
            // params, and a vtable impl is exactly what the FuncWitness pass
            // excludes
            if k > 0 && (dictTryFind st.FuncWitness k2).IsNone then
                // an impl that needs fewer takes the slot's shape anyway: its
                // OWN variables are the last of the k (the tail rule again),
                // and the leading pad binds ids nothing can look up
                let own = mqOf k2 |> List.map (fun q -> q.Id, prunedId q)
                let pad = List.init (k - List.length own) (fun i -> (0 - 1 - i, 0 - 1 - i))
                dictSet st.SlotWitness k2 (pad @ own)
                let ownIdx = match dictTryFind methodQuantIdx k2 with Some xs -> xs | None -> []
                dictSet st.SlotWitIdx k2 (List.init (k - List.length ownIdx) (fun _ -> 0 - 1) @ ownIdx)
        if System.Environment.GetEnvironmentVariable "FPP_SLOTWIT" = "1" then
            for slot, k in dictPairs st.SlotWitN do
                if k > 0 then
                    let ifn, mn = List.item slot vtableSlots
                    eprintfn "SLOTWIT %s.%s k=%d impls=[%s]" ifn mn k
                        (match dictTryFind slotImplKeys slot with
                         | Some ks -> ks |> List.map (fun k2 -> (match dictTryFind implVar k2 with Some v -> v.Name | None -> k2) + "/mq" + string (List.length (mqOf k2))) |> String.concat ","
                         | None -> "")
    // JS interop detection: any Js.* primitive use (EUnknown "js<Upper>…") or
    // a [<JsImport>] extern turns on the "jslin" boundary imports. Runs before
    // rtDeclsLin — imports must precede every declared function.
    jsUsed <- false
    jsxSigs <- dictNew ()
    envSigs <- dictNew ()
    // markers/externs live in decls0 — the reachability filter above keeps
    // only DLets in `decls`
    let jsxMarked = dictNew<string, bool> ()
    for d in decls0 do
        match d with
        | DExport (v, "$jsimport") -> dictSet jsxMarked (key v) true
        | _ -> ()
    let rec jsScan (e : Expr) : unit =
        (match e with
         | EApp (EUnknown n, _) when strLen n > 2 && n.StartsWith "js" && System.Char.IsUpper (charAt n 2) ->
             jsUsed <- true
         | _ -> ())
        match e with
        | ELet (_, _, _, r, b) -> jsScan r; jsScan b
        | ELam (_, b) -> jsScan b
        | EApp (f, args) -> jsScan f; List.iter jsScan args
        | EIf (a, b, c) -> jsScan a; jsScan b; jsScan c
        | EMatch (s, cs) | ETry (s, cs) ->
            jsScan s
            for _, gd, bb in cs do (match gd with Some g -> jsScan g | None -> ()); jsScan bb
        | ETuple xs | EListLit xs | ESeq xs | EPrim (_, xs) | ECtor (_, _, xs) | EArray (_, xs) -> List.iter jsScan xs
        | ERecord (_, fs) -> for _, x in fs do jsScan x
        | ERecordExt (_, bb, fs) -> jsScan bb; (for _, x in fs do jsScan x)
        | EField (r, _, _) -> jsScan r
        | EFieldSet (r, _, _, x) -> jsScan r; jsScan x
        | EWhile (c, b) -> jsScan c; jsScan b
        | EAssign (_, x) -> jsScan x
        | EIndex (_, a, i) -> jsScan a; jsScan i
        | EIndexSet (_, a, i, x) -> jsScan a; jsScan i; jsScan x
        | EArrayLen (_, a) | EArrayPin (_, a) | EArrayUnpin (_, a) | EArrayBytes (_, a) | ECast (_, a, _) | ETypeTest (_, a) -> jsScan a
        | EArrayCreate (_, a, b) -> jsScan a; jsScan b
        | EIfaceCall (_, _, recv, args) -> jsScan recv; List.iter jsScan args
        | _ -> ()
    for d in decls do
        match d with DLet (_, _, _, e) -> jsScan e | _ -> ()
    let mutable jsxN = 0
    for d in decls0 do
        match d with
        | DExtern (v, sch) when (dictTryFind jsxMarked (key v)).IsSome ->
            // kind derivation mirrors BinDriver's jsx ABI exactly
            let jsKind (t : Type) : string =
                match prune t with
                | TCon ("JsObj", []) -> "e"
                | TCon (("float" | "float32"), []) -> "d"
                | TCon ("string", []) -> "s"
                | TCon ("bool", []) -> "b"
                | TCon ("unit", []) -> "u"
                | _ -> "i"
            let rec peel (t : Type) : string list * string =
                match prune t with
                | TFun (a, b) ->
                    let ps, r = peel b
                    jsKind a :: ps, r
                | r -> [], jsKind r
            let pks, rk = peel sch.Body
            let fnm = "$jsx" + string jsxN
            jsxN <- jsxN + 1
            let nm = v.Name + "#" + String.concat "" pks + ":" + rk
            dictSet jsxSigs (key v) (fnm, nm, pks, rk)
            jsUsed <- true
        | DExtern (v, sch) when
              v.Path <> Fpp.Analysis.Classes.builtinPath
              && not (List.contains v.Name [ "readTextRaw"; "existsRaw"; "listDirRaw"; "canonicalizeRaw"; "preludeSourceRaw" ]) ->
            // a USER extern is a real "env" import (prelude externs are
            // builtins with their own arms; the FILE externs ride WASI)
            let jsKind (t : Type) : string =
                match prune t with
                | TCon ("JsObj", []) -> "e"
                | TCon (("float" | "float32"), []) -> "d"
                | TCon ("string", []) -> "s"
                | TCon ("unit", []) -> "u"
                | _ -> "i"
            let rec peel (t : Type) : string list * string =
                match prune t with
                | TFun (a, b) ->
                    let ps, r = peel b
                    jsKind a :: ps, r
                | r -> [], jsKind r
            let pks, rk = peel sch.Body
            let fnm = "$jsx" + string jsxN
            jsxN <- jsxN + 1
            dictSet envSigs (key v) (fnm, v.Name, pks, rk)
        | _ -> ()
    // GC: reserve a fixed area of root slots for $cbreg (callback and
    // cleanup closures live there, below the shadow stack) — handed out at
    // runtime by $cbnext, recycled through the $cbfree freelist when a
    // cleanup has run
    if gc then
        cbBase <- st.RootNext
        st.RootNext <- st.RootNext + CB_SLOTS
    // the host FILE-I/O externs have no WasmLin implementation (DExterns are
    // stripped before the backend, so they arrive as unresolved refs). Answer
    // their calls with a null default so the pipeline RUNS: readTextRaw null ->
    // None, etc. A real fpprt-string host env is the self-host follow-up. The
    // handled host externs (print/box/mem*/js*/…) are NOT listed here.
    for n in [ "readTextRaw"; "existsRaw"; "listDirRaw"; "canonicalizeRaw"; "preludeSourceRaw" ] do
        dictSet st.Externs n true
    // eta-expand every function used as a VALUE into explicit lambdas, BEFORE
    // discover — so the synthesized closures get lifted and lowered like any
    // other and a bare/partial function reference no longer dangles
    etaCtr <- 0
    for k, _ in dictPairs etaValueMemo do dictRemove etaValueMemo k
    let decls = decls |> List.map (fun d -> match d with DLet (r, v, s, e) -> DLet (r, v, s, etaExpand st.Funcs st.UnionArity e) | _ -> d)
    // function type per arity used, and the function declarations
    // arity 2 is always present: $cmpv/$hashv dispatch the identity trio
    // (Equals/GetHashCode/CompareTo) through a (self, other) indirect call
    let arities = 2 :: (st.Funcs |> dictPairs |> List.map snd) |> List.distinct
    for a in arities do
        tyFunc m ("$lfn" + string a) (List.replicate a "i32") [ "i32" ]
    // GC: reserve the string and scratch-byte type-ids up front (eagerly
    // registered) so the hand-emitted string/print helpers can bake the string
    // tid as an immediate and $fpreg_all can allocate the scratch buffer.
    if gc then
        gcStrTid <- gcTid st "str" 2 FK_SCALAR_ARRAY 0
        gcByteTid <- gcTid st "byte" 1 FK_SCALAR_ARRAY 0
        gcIntTid <- gcTid st "int" 4 FK_SCALAR_ARRAY 0
        gcArrTid <- gcTid st "arr" 4 FK_REF_ARRAY 2
        // map the ref-array tid to CID_ARRAY so a dynamically seq-typed array
        // (e.g. `(x.ToArray() :> seq).GetEnumerator()`) is recognised by
        // $isBuiltinSeq at runtime and routed to the built-in array iterator
        // rather than an (absent) IEnumerable vtable row.
        vecAdd st.TidCid (gcArrTid, CID_ARRAY)
        gcFloatTid <- gcTid st "f64" (HDR + 8) FK_STRUCT 0
        gcInt64Tid <- gcTid st "i64" (HDR + 8) FK_STRUCT 0
        for k in 1 .. 9 do
            gcBoxwTids.[k] <- gcTid st ("w32k" + string k) (HDR + 4) FK_STRUCT 0
        // map the scalar-box tids so `:? float` / `:? int64` / `:? string`
        // read their class-ids through $t2c under the reactor — unmapped
        // tids read cid 0 and every scalar type test answered false
        vecAdd st.TidCid (gcStrTid, CID_STRING)
        vecAdd st.TidCid (gcFloatTid, CID_FLOAT)
        vecAdd st.TidCid (gcInt64Tid, CID_INT64)
        for k in 1 .. 9 do vecAdd st.TidCid (gcBoxwTids.[k], CID_BOX_BASE + k)
        gcListTid <- gcTid st "s:2:2:0" (HDR + 8) FK_TAGGED 1
        // map the uniform cons tid to CID_LIST so $isBuiltinSeq recognises it
        // (the FK_STRUCT per-refmap cons variants register their own mapping)
        vecAdd st.TidCid (gcListTid, CID_LIST)
        // the two witness-selected cons shapes ([head@HDR][tail@HDR+4])
        gcConsRawTid <- gcTidRef st "cons$raw" (HDR + 8) [ HDR + 4 ]
        vecAdd st.TidCid (gcConsRawTid, CID_LIST)
        gcConsRefTid <- gcTidRef st "cons$ref" (HDR + 8) [ HDR; HDR + 4 ]
        vecAdd st.TidCid (gcConsRefTid, CID_LIST)
        // the built-in list iterator: [remaining][current], both scanned as
        // tagged words (start=1) so a ref element is rooted and a tagged int skipped
        // both words are CONS-CELL pointers (remaining tail, current cons) —
        // never a raw scalar — so trace both and never scan a head value
        gcIterTid <- gcTidRef st "iter" (HDR + 8) [ HDR; HDR + 4 ]
        // the built-in ARRAY iterator: [array][index]. The array (HDR) is a real
        // pointer the collector must trace+update; the index (HDR+4) is a raw int
        // (NEVER scanned), so an FK_STRUCT with refoffs = [HDR] only. Distinct tid
        // from the list iterator so MoveNext/Current pick the index-based path.
        gcArrIterTid <- gcTidRef st "arriter" (HDR + 8) [ HDR ]
        // a root slot for the vtable array pointer (filled at startup)
        st.VtSlot <- st.RootNext
        st.RootNext <- st.RootNext + 1
        st.CmpTblSlot <- st.RootNext
        st.RootNext <- st.RootNext + 1
        gcCmpTblSlot <- st.CmpTblSlot
        st.CidEqSlot <- st.RootNext
        st.RootNext <- st.RootNext + 1
        gcCidEqSlot <- st.CidEqSlot
        st.WitOffSlot <- st.RootNext
        st.RootNext <- st.RootNext + 1
        gcWitOffSlot <- st.WitOffSlot
    rtDeclsLin m
    // An inline (POD) record whose layout holds a field the WORD walk cannot
    // describe gets its own Equals/GetHashCode/CompareTo. $cmpv/$eqv/$hashv
    // read an object as a vector of words plus a ref bitmask, which says
    // nothing about an inline f64, i64 or packed byte: a record's float field
    // was ordered by its raw BIT PATTERN, so `{ a = -1.0 }` compared BELOW
    // `{ a = -2.0 }`, NaN inside a record compared equal to a number, and two
    // sub-word fields sharing a word were weighed in the wrong order. The
    // walkers already dispatch to the identity trio, so the fix is to give
    // these records one.
    let trioNeeded (fs : (string * string) list) : bool =
        fs |> List.exists (fun (_, ty) ->
            match storLTy ty with
            | Some (F64, _) | Some (I64, _) | Some (I16, _) | Some (I8, _) -> true
            | Some _ -> ty = "float32" || ty = "single" || ty = "uint32" || ty = "unativeint"
            | None -> false)
    let podTrio =
        decls0
        |> List.choose (fun d ->
            match d with
            | DRecord (n, _, fs, _) when trioNeeded fs ->
                (match dictTryFind st.RecPod n, dictTryFind st.ClassId n with
                 | Some (layout, _, _), Some cid -> Some (cid, fs, layout, n)
                 | _ -> None)
            | _ -> None)
    // every INLINE-payload union, by the class id its cases share: the trio
    // below switches on the tag to reach each case's own layout
    let unionTrio =
        dictPairs st.UnionFlat
        |> List.choose (fun (uname, variants) ->
            match dictTryFind st.ClassId uname with
            | Some cid -> Some (cid, variants)
            | None -> None)
        |> List.sortWith (fun (a, _) (b, _) -> if a < b then 0 - 1 elif a > b then 1 else 0)
    if gc then
        tyFunc m "$lfn2" [ "i32"; "i32" ] [ "i32" ]
        for cid, _, _, _ in podTrio do
            declFn m ("$rcmp" + string cid) "$lfn2"
            declFn m ("$reqv" + string cid) "$lfn2"
            declFn m ("$rhash" + string cid) "$lfn2"
        for cid, _ in unionTrio do
            declFn m ("$rcmp" + string cid) "$lfn2"
            declFn m ("$reqv" + string cid) "$lfn2"
            declFn m ("$rhash" + string cid) "$lfn2"
    for d in decls do
        match d with
        | DLet (_, v, _, ELam (ps, _)) when (dictTryFind st.Funcs (key v)).IsSome ->
            let nw =
                match dictTryFind st.FuncWitness (key v) with
                | Some ws -> List.length ws
                | None -> (match dictTryFind st.SlotWitness (key v) with Some ws -> List.length ws | None -> 0)
            (match dictTryFind st.FuncSig (key v) with
             | Some (paramTys, retTy) ->
                 let tn = "$ft" + fn v
                 // a BY-VALUE struct result is written through a DESTINATION
                 // pointer the caller supplies (C's sret): every function stays
                 // single-valued, which the merge step requires, and the
                 // destination is a raw scratch stack the collector never sees
                 let extra = match dictTryFind st.FuncRetStruct (key v) with Some _ -> [ "i32" ] | None -> []
                 tyFunc m tn ((List.replicate nw "i32") @ (paramTys |> List.map wtyName) @ extra) [ wtyName retTy ]
                 declFn m (fn v) tn
             | None ->
                 let a = nw + List.length ps
                 tyFunc m ("$lfn" + string a) (List.replicate a "i32") [ "i32" ]
                 declFn m (fn v) ("$lfn" + string a))
        | _ -> ()
    // one init function per top-level global, plus _start
    let inits = vecNew<string> ()
    let mutable initN = 0
    for d in decls do
        match d with
        | DLet (_, v, _, _) when (dictTryFind st.Funcs (key v)).IsSome -> ()
        | DLet (_, v, _, _) ->
            (match dictTryFind globalStructTy (gl v), dictTryFind globalScalarTy (gl v) with
             | Some tn, _ ->
                 for fn2, _, vty, _ in optGet (structAbiOf st tn) do
                     globalTypedMut m (gl v + "$" + fn2) (wtyName vty)
             | None, Some ty -> globalTypedMut m (gl v) (wtyName ty)
             | None, None -> globalI32Mut m (gl v) 0)
            let nm = "$linit" + string initN
            if System.Environment.GetEnvironmentVariable "FPP_INIT_DUMP" = "1" then
                eprintfn "INIT %d = %s (%s:%d)" initN v.Name v.Path v.Offset
            initN <- initN + 1
            vecAdd inits nm
            declFn m nm "$lt_v2v"
        | _ -> ()
    declFn m "$_start" "$lt_v2v"
    // discover every NESTED lambda (the top-level ELams ARE the functions,
    // so walk their bodies, not the whole binding) and give each a lifted
    // function and a code-table slot
    // seed the binder types for THIS decl before lifting it: a capture's type
    // is read off the use, which a stamped clone leaves naming the
    // declaration's variable. Rebuilt per decl — clones share param VarIds.
    let seedBinderTys (e : Expr) =
        st.BinderTys <- dictNew ()
        let rec goB (x : Expr) : unit =
            (match x with
             | ELam (ps, _) -> for (bv, bsch) in ps do dictSet st.BinderTys (key bv) bsch.Body
             | ELet (_, bv, bsch, _, _) -> dictSet st.BinderTys (key bv) bsch.Body
             | _ -> ())
            List.iter goB (children x)
        goB e
    for d in decls do
        match d with
        | DLet (_, v, _, (ELam (_, body) as whole)) when (dictTryFind st.Funcs (key v)).IsSome ->
            seedBinderTys whole
            discover st body
        | DLet (_, _, _, e) -> seedBinderTys e; discover st e
        | _ -> ()
    // interface dispatches (found during discover) call a `$lfn<n>` type at
    // arity `1 + argc`; declare any not already covered by a top-level function
    // arity, else `callIndirect` names a type that does not exist (a 0-arg
    // member like an enumerator's `Current` needs `$lfn1` even when nothing else
    // in the program is a 1-arg function).
    for a, _ in dictPairs st.IfaceArities do
        if not (List.contains a arities) then
            tyFunc m ("$lfn" + string a) (List.replicate a "i32") [ "i32" ]
    for name, _, _, _ in vecToList st.Lams do
        declFn m name "$lclo"
        tblIdx m name |> ignore
    // GC: one startup routine that registers every fpprt type-id the program's
    // shapes need. Declared AFTER the lambdas so its body — emitted last, once
    // lazy tid discovery during body lowering is complete — reads a full
    // TidRegs. _start calls it before any allocation.
    if gc then declFn m "$fpreg_all" "$lt_v2v"
    // the vtable: a flat [class-id][slot] array of function TABLE indices, so
    // dispatch is `table[cid*NSlots + slot]`. Fill each class' row from
    // slotImpl (walking its inheritance chain); every impl function joins the
    // call table here. Rows for types with no impls stay 0.
    let vtRows = Array.zeroCreate (nCid * st.NSlots)
    // EVERY row starts as the trap OF ITS SLOT'S WIDTH. A row of 0 is table
    // index 0 — `$novt`, which takes two arguments — so a slot that passes
    // witnesses failed its call_indirect TYPE CHECK before reaching the trap,
    // and the engine reported "indirect call type mismatch" with nothing to
    // name. That is how fpp.dom's adaptive-attribute reader failed, and the
    // rows it went through are the ones nothing fills: a cid that is not a
    // class at all (an unmapped tid reads cid 0) never reached the filling
    // loop below (~/claude/fpp-base-snags.md #48).
    (if st.NSlots > 0 then
        let novtOf (slot : int) =
            match dictTryFind st.SlotWitN slot with
            | Some 1 -> tblIdx m "$novt3"
            | Some 2 -> tblIdx m "$novt4"
            | _ -> 0
        for cid in 0 .. nCid - 1 do
            for slot in 0 .. st.NSlots - 1 do
                vtRows.[cid * st.NSlots + slot] <- novtOf slot)
    let vtdbg = System.Environment.GetEnvironmentVariable "FPP_VTDBG" = "1"
    // the identity trio, by NAME, from anywhere in the class' own chain. An
    // arity check keeps a same-named member of a different shape out: Equals
    // and CompareTo take (self, other), GetHashCode takes (self) — a unit
    // parameter makes that 2, which the runtime call passes 0 for.
    let ownMemberNamed (cn : string) (mn : string) : VarId option =
        chainOf cn
        |> List.tryPick (fun c ->
            classDecls
            |> List.tryPick (fun (n2, _, own, _) ->
                if n2 <> c then None
                else own |> List.tryPick (fun (mm, v) -> if mm = mn then Some v else None)))
    // the identity trio for RECORDS and UNIONS too: `type Map<'k,'v> = ... member
    // x.Equals o` is a DMembers on the union name, and all its cases share the
    // union's class-id, so one row serves them all. Without this a Map compared
    // by its TREE and two equal maps built in different orders came out unequal.
    let fillIdentity (owner : string) (own : (string * VarId) list) =
        match dictTryFind st.ClassId owner with
        | Some cid when st.NSlots > 0 ->
            [ 0, "Equals"; 1, "GetHashCode"; 2, "CompareTo"; 3, "ToString" ]
            |> List.iter (fun (slot, mn) ->
                match own |> List.tryPick (fun (mm, v) -> if mm = mn then Some v else None) with
                | Some v when (dictTryFind st.Funcs (key v)) = Some 2 ->
                    vtRows.[cid * st.NSlots + slot] <- tblIdx m (fn v)
                | Some v ->
                    if System.Environment.GetEnvironmentVariable "FPP_VTDBG" = "1" then
                        eprintfn "IDENT %s.%s SKIP arity=%s" owner mn
                            (match dictTryFind st.Funcs (key v) with Some a -> string a | None -> "none")
                | _ ->
                    if System.Environment.GetEnvironmentVariable "FPP_VTDBG" = "1" then
                        eprintfn "IDENT %s.%s absent" owner mn)
        | _ -> ()
    // the synthetic trio first, so a record that DECLARES its own Equals or
    // CompareTo still wins the slot below
    // The synthetic trio stays installed as the FAST path — a direct call
    // beats interpreting a descriptor on every comparison. The descriptor is
    // the GENERAL one: it serves any inline shape that has no class row of its
    // own (a tuple shares CID_TUPLE with every other tuple), and the whole
    // battery passes with the trio switched off, which is what says the two
    // agree.
    if gc && st.NSlots > 0 then
        for cid, _, _, _ in podTrio do
            vtRows.[cid * st.NSlots + 0] <- tblIdx m ("$reqv" + string cid)
            vtRows.[cid * st.NSlots + 1] <- tblIdx m ("$rhash" + string cid)
            vtRows.[cid * st.NSlots + 2] <- tblIdx m ("$rcmp" + string cid)
        for cid, _ in unionTrio do
            vtRows.[cid * st.NSlots + 0] <- tblIdx m ("$reqv" + string cid)
            vtRows.[cid * st.NSlots + 1] <- tblIdx m ("$rhash" + string cid)
            vtRows.[cid * st.NSlots + 2] <- tblIdx m ("$rcmp" + string cid)
    for d in decls0 do
        match d with
        | DMembers (n, own) -> fillIdentity n own
        | _ -> ()
    for cn, _, _, _ in classDecls do
        match dictTryFind st.ClassId cn with
        | Some cid ->
            // the DEFAULTS first: reference equality and identity hash, the
            // semantics a class has unless it says otherwise
            if st.NSlots > 0 then
                vtRows.[cid * st.NSlots + 0] <- tblIdx m "$clseq"
                vtRows.[cid * st.NSlots + 1] <- tblIdx m "$clshash"
            [ 0, "Equals"; 1, "GetHashCode"; 2, "CompareTo"; 3, "ToString" ]
            |> List.iter (fun (slot, mn) ->
                match ownMemberNamed cn mn with
                | Some v when (dictTryFind st.Funcs (key v)) = Some 2 ->
                    vtRows.[cid * st.NSlots + slot] <- tblIdx m (fn v)
                | _ -> ())
            vtableSlots |> List.iteri (fun slot (ifn, mn) ->
                match (match slotImpl cn ifn mn with Some v when takesSelf cn v -> Some v | _ -> None) with
                // only a declared top-level function can go in the table; an
                // impl that never became one (not reachable / not a plain
                // function) leaves the slot 0. A STATIC member never fills one:
                // the row is entered through a receiver it does not take.
                | Some v when (dictTryFind st.Funcs (key v)).IsSome ->
                    (if vtdbg then eprintfn "VT %s cid=%d slot=%d %s.%s -> %s hidden=%d k=%d" cn cid slot ifn mn v.Name (hiddenWitCount st (key v)) (match dictTryFind st.SlotWitN slot with Some x -> x | None -> 0))
                    // THE ROW'S ARITY IS THE SLOT'S. A filler whose hidden
                    // witness params do not match k would be entered through a
                    // call_indirect of another type — a runtime "indirect call
                    // type mismatch" with nothing to point at, which is exactly
                    // how fpp.dom's adaptive-attribute reader failed
                    // (~/claude/fpp-base-snags.md #48). Say it HERE, where the
                    // class, the slot and the filler are all in hand, and leave
                    // the row a width-matched trap rather than a call that
                    // cannot type.
                    let kSlot = match dictTryFind st.SlotWitN slot with Some x -> x | None -> 0
                    if hiddenWitCount st (key v) <> kSlot then
                        // QUIET: the row may never be dispatched, and most
                        // are not — twelve of them exist in fpp.dom's build
                        // and none is the one that traps, so making this
                        // `--strict`-fatal would reject working programs. It
                        // rides the quiet channel; `FPP_VTDBG=1` prints the
                        // same numbers per row.
                        // ONLY IF SOMETHING CAN DISPATCH IT. The table has a
                        // column for every declared member, so most of these
                        // rows are unreachable by construction: no `EIfaceCall`
                        // in the program names the pair, and the mismatch is
                        // then a fact about a row nothing enters — not a stub.
                        // Restricting the TABLE instead was measured and
                        // rejected: it moves members off the slot-witness ABI
                        // onto the ordinary one, which doubled the witness
                        // arguments (6995 -> 13857) and the uniform fallbacks
                        // (54 -> 133) in fpp.dom's build for a 32% smaller
                        // module. The witnesses are worth more than the bytes.
                        if (dictTryFind dispatchedPairs (ifn + "|" + bareMemberOf mn)).IsSome then
                            vecAdd st.Warnings
                                ("quietstub vtable row " + cn + "." + ifn + "." + mn + " (takes "
                                 + string (hiddenWitCount st (key v)) + " witness parameter(s) where slot "
                                 + string slot + " passes " + string kSlot + ")")
                        (match kSlot with
                         | 1 -> vtRows.[cid * st.NSlots + slot] <- tblIdx m "$novt3"
                         | 2 -> vtRows.[cid * st.NSlots + slot] <- tblIdx m "$novt4"
                         | _ -> ())
                    else vtRows.[cid * st.NSlots + slot] <- tblIdx m (fn v)
                | Some v ->
                    // The impl exists as a DECLARATION but no function was
                    // emitted for it. That means dead-code elimination dropped
                    // it, and IT ONLY DROPS WHAT NOTHING CAN REACH: a class'
                    // vtable members are parked on its constructor and woken
                    // when the construction turns out to be reachable, so a
                    // missing function says this class is never built here and
                    // the row can never be entered.
                    //
                    // There was a FALLBACK here — borrow the base's function
                    // when the widths agree, 836 rows of it in fpp.dom's build.
                    // It is gone. A borrowed row is a guess: if the missing
                    // function is an OVERRIDE, the base's body answers where
                    // the derived one should have, which is a wrong answer
                    // rather than a trap. The row stays a width-matched trap,
                    // and `--strict`-clean gates across fpp.dom, fpp.adaptive,
                    // fpp.base and fpp.rendering say nothing dispatches to one.
                    (if vtdbg then eprintfn "VT %s cid=%d slot=%d %s.%s MISS-func %s" cn cid slot ifn mn v.Name)
                    (match dictTryFind st.SlotWitN slot with
                     | Some 1 -> vtRows.[cid * st.NSlots + slot] <- tblIdx m "$novt3"
                     | Some 2 -> vtRows.[cid * st.NSlots + slot] <- tblIdx m "$novt4"
                     | _ -> ())
                | None ->
                    // no implementation at all: the row stays a trap, but at
                    // THIS SLOT'S WIDTH for the reason above
                    (if vtdbg then eprintfn "VT %s cid=%d slot=%d %s.%s no-impl" cn cid slot ifn mn)
                    (match dictTryFind st.SlotWitN slot with
                     | Some 1 -> vtRows.[cid * st.NSlots + slot] <- tblIdx m "$novt3"
                     | Some 2 -> vtRows.[cid * st.NSlots + slot] <- tblIdx m "$novt4"
                     | _ -> ()))
        | None -> (if vtdbg then eprintfn "VT %s NO-CID" cn)
    // intern all string constants FIRST, so the heap starts after them
    for d in decls do
        match d with DLet (_, _, _, e) -> scanConsts st e | _ -> ()
    // the failed-downcast message, interned like any other literal
    (if gc then internStrGc st "\"invalid cast\"" |> ignore else internStr st "\"invalid cast\"" |> ignore)
    // bool prints spell True/False at runtime — intern both up front
    (if gc then internStrGc st "\"True\"" |> ignore else internStr st "\"True\"" |> ignore)
    (if gc then internStrGc st "\"False\"" |> ignore else internStr st "\"False\"" |> ignore)
    // bake the vtable right after the string constants; $hp starts after it
    st.VtBase <- st.ConstNext
    vtBaseConst <- st.VtBase
    vtRootSlot <- st.VtSlot
    vtNSlots <- st.NSlots
    for w in vtRows do
        emitByte st.ConstData (w &&& 0xFF); emitByte st.ConstData ((w >>> 8) &&& 0xFF)
        emitByte st.ConstData ((w >>> 16) &&& 0xFF); emitByte st.ConstData ((w >>> 24) &&& 0xFF)
    st.ConstNext <- st.ConstNext + 4 * (nCid * st.NSlots)
    globalI32Mut m "$hp" (st.ConstNext + 65536)
    // the STRUCT-RETURN stack: a raw region the collector never scans, bumped
    // down for the destination a by-value struct result is written into.
    // Strictly LIFO, so nesting and recursion share it safely.
    //
    // Under GC this address is REPLACED at startup by a region the runtime
    // owns ($ssptop/$sspbase). It cannot be a constant in the mutator's own
    // address space: the merged reactor's static arrays live there too, and
    // this one landed inside g_wasm_roots — so every struct return wrote its
    // fields over shadow-stack root slots and the collector traced a double's
    // bit pattern as a pointer. The initialiser here is the NON-GC layout,
    // where the 64 KB above the constant pool really is the mutator's own.
    globalI32Mut m "$ssp" (st.ConstNext + 65536)
    // low end of that region; a bump below it would corrupt whatever follows,
    // so the struct-return sites compare against it rather than run on
    globalI32Mut m "$ssplim" (st.ConstNext)
    // raised by a comparison walk that met an unordered (NaN) float pair; read
    // by the ordering operators, which are a PARTIAL order over structures
    globalI32Mut m "$unord" 0
    // GC: base of the shim's root table, and of the fpprt-allocated scratch
    // buffer (I/O iovec + UTF-8 staging + float formatting); filled at startup
    if gc then globalI32Mut m "$roots" 0
    if gc then globalI32Mut m "$sbuf" 0
    // GC shadow-stack pointer: a byte offset into $roots, above the fixed slots
    if gc then globalI32Mut m "$sp" 0
    // GC: the TYPE tables, both fixed static memory in the shim — tid -> type
    // descriptor, and the descriptor pool itself
    if gc then globalI32Mut m "$tiidx" 0
    if gc then globalI32Mut m "$ti" 0
    // where the collector's bump pointer and its limit live
    if gc then globalI32Mut m "$ahp" 0
    if gc then globalI32Mut m "$alim" 0
    // callbacks/cleanups (GC): the next free slot in the cbBase root area,
    // and the freelist of recycled one-shot cleanup slots (odd-tagged links
    // threaded through the free slots themselves — odd, so the root scanner
    // skips them)
    if gc then (globalI32Mut m "$cbnext" 0; globalI32Mut m "$cbfree" 0)
    // GC: scratch for stashing an init's result while addressing its root
    // slot. This must NOT be $hp — $lalloc still bump-allocates Memory.alloc
    // and lin_salloc from $hp under GC, and stashing a pointer here pointed
    // the bump heap INTO the live fpprt heap (Buffer data then overwrote
    // neighbouring objects: cap cells read 0 and Reserve span forever,
    // union headers read garbage and exhaustive matches fell through).
    if gc then globalI32Mut m "$gstash" 0
    exportFn m "_start" "$_start"
    if jsUsed then
        exportFn m "jscall" "$jscall"
        exportFn m "lin_salloc" "$lin_salloc"
    // [<Export>]: a declared top-level function exported under its own name
    // (markers live in decls0 — the reachability filter keeps only DLets)
    for d in decls0 do
        match d with
        | DExport (v, nm) when nm <> "$jsimport" && nm <> "$inline" && not (nm.StartsWith "$classstatic:") && (dictTryFind st.Funcs (key v)).IsSome ->
            exportFn m nm (fn v)
        | _ -> ()
    // runtime bodies
    if gc then (emitSpush m; emitSpop m)
    emitLalloc m; emitStrOfInt m; emitStrOfChar m; emitStrCat m; emitPrints m; emitEprints m; emitPrintRaw m; emitFtoa6 m; emitStreq m
    emitStrStarts m; emitStrEnds m; emitStrFind m; emitStrLastFind m; emitStrsub m; emitStrTrim m; emitStrReplace m; emitStrFindChar m; emitStrLastFindChar m; emitStrSplitChar m
    emitStrCase m false; emitStrCase m true; emitStrChars m; emitStrPad m; emitStrTrimChars m true; emitStrTrimChars m false; emitStrInsert m; emitStrRemove2 m
    emitStrCmp m; emitCmpv m; emitEqv m; emitHashv m; emitLappend m; emitListIter m; emitAtoi m; emitAtol m; emitReadFile m; emitFexists m
    emitMemsize m; emitMemcopy m; emitFtoaS m; emitLtoa m true; emitLtoa m false
    if jsUsed || gc then emitCbreg m
    if gc then (emitGcdrain m; emitRootswipe m)
    if jsUsed then (emitJscall m; emitLinSalloc m)
    // half-precision widen/narrow — pure i32/f32 arithmetic, shared verbatim
    // with the GC backend (a float16 IS its 16 raw bits in a word). LAST,
    // matching where rtDecls12/rtDeclsHalf declare them: the function and
    // code sections are positional and must agree.
    rtCore12 m
    rtCoreHalf m
    emitAtof m
    emitNoVt m
    emitNoVt3 m
    emitNoVt4 m
    emitClsEq m
    emitClsHash m
    emitShowv st m
    emitStrv st m
    // the per-record identity trio declared beside rtDeclsLin, in the SAME
    // order: the function and code sections are positional
    if gc then
        // the field emitters are shared by the RECORD trio below and the UNION
        // trio after it (which switches on the tag, then compares that case's
        // own inline slots)
        if true then
            // the load instruction and signedness a field's storage wants
            let loadOf (ty : string) : string =
                match storLTy ty with
                | Some (F64, _) -> "f64.load"
                | Some (I64, _) -> "i64.load"
                | Some (I16, _) -> if ty = "uint16" then "i32.load16_u" else "i32.load16_s"
                | Some (I8, _) -> if ty = "byte" then "i32.load8_u" else "i32.load8_s"
                | _ -> if ty = "float32" || ty = "single" then "f32.load" else "i32.load"
            let unsignedTy (ty : string) = ty = "uint32" || ty = "unativeint" || ty = "uint64" || ty = "uint16" || ty = "byte"
            let isFloatTy (ty : string) = ty = "float" || ty = "double" || ty = "float32" || ty = "single"
            let isWideTy (ty : string) = match storLTy ty with Some (I64, _) -> true | _ -> false
            let isRefTy (ty : string) = (storLTy ty).IsNone
            // both operands of one field into the typed locals it needs
            let loadPair (f : Fn) (off : int) (ty : string) =
                let ld = loadOf ty
                let put (side : string) (dst : string) =
                    lg f side; ic f off; ins f "i32.add"; mem f ld
                    if ty = "float32" || ty = "single" then ins f "f64.promote_f32"
                    ls f dst
                if isFloatTy ty then (put "$a" "$fa"; put "$b" "$fb")
                elif isWideTy ty then (put "$a" "$la"; put "$b" "$lb")
                else (put "$a" "$x"; put "$b" "$y")
            // -1/0/1 into $r, the TOTAL order (NaN equal to itself and below
            // every number) with $unord raised for an unordered pair
            let cmpField (f : Fn) (off : int) (ty : string) =
                if isRefTy ty then
                    (lg f "$a"; ic f off; ins f "i32.add"; mem f "i32.load"
                     lg f "$b"; ic f off; ins f "i32.add"; mem f "i32.load"
                     callf f "$cmpv"; ls f "$r")
                else
                    loadPair f off ty
                    if isFloatTy ty then
                        lg f "$fa"; lg f "$fb"; ins f "f64.gt"; lg f "$fa"; lg f "$fb"; ins f "f64.lt"; ins f "i32.sub"; ls f "$r"
                        lg f "$r"; ins f "i32.eqz"
                        lg f "$fa"; lg f "$fb"; ins f "f64.eq"; ins f "i32.eqz"
                        ins f "i32.and"
                        ifE f
                        ic f 1; gs f "$unord"
                        lg f "$fa"; lg f "$fa"; ins f "f64.ne"
                        ifE f
                        lg f "$fb"; lg f "$fb"; ins f "f64.ne"
                        ifE f; ic f 0; ls f "$r"; elseB f; ic f (0 - 1); ls f "$r"; endB f
                        elseB f
                        ic f 1; ls f "$r"
                        endB f
                        endB f
                    elif isWideTy ty then
                        let gt = if unsignedTy ty then "i64.gt_u" else "i64.gt_s"
                        let lt = if unsignedTy ty then "i64.lt_u" else "i64.lt_s"
                        lg f "$la"; lg f "$lb"; ins f gt; lg f "$la"; lg f "$lb"; ins f lt; ins f "i32.sub"; ls f "$r"
                    else
                        let gt = if unsignedTy ty then "i32.gt_u" else "i32.gt_s"
                        let lt = if unsignedTy ty then "i32.lt_u" else "i32.lt_s"
                        lg f "$x"; lg f "$y"; ins f gt; lg f "$x"; lg f "$y"; ins f lt; ins f "i32.sub"; ls f "$r"
            // 1/0 into $r — IEEE on floats, which is where equality and the
            // ordering above part ways
            let eqField (f : Fn) (off : int) (ty : string) =
                if isRefTy ty then
                    (lg f "$a"; ic f off; ins f "i32.add"; mem f "i32.load"
                     lg f "$b"; ic f off; ins f "i32.add"; mem f "i32.load"
                     callf f "$eqv"; ls f "$r")
                else
                    loadPair f off ty
                    if isFloatTy ty then (lg f "$fa"; lg f "$fb"; ins f "f64.eq"; ls f "$r")
                    elif isWideTy ty then (lg f "$la"; lg f "$lb"; ins f "i64.eq"; ls f "$r")
                    else (lg f "$x"; lg f "$y"; ins f "i32.eq"; ls f "$r")
            // one field's hash into $r. +0.0 and -0.0 are EQUAL, so a zero
            // hashes as 0 rather than by its sign bit.
            let hashField (f : Fn) (off : int) (ty : string) =
                if isRefTy ty then
                    (lg f "$a"; ic f off; ins f "i32.add"; mem f "i32.load"; callf f "$hashv"; ls f "$r")
                elif isFloatTy ty then
                    (lg f "$a"; ic f off; ins f "i32.add"; mem f (loadOf ty)
                     (if ty = "float32" || ty = "single" then ins f "f64.promote_f32")
                     ls f "$fa"
                     lg f "$fa"; ic f 0; ins f "f64.convert_i32_s"; ins f "f64.eq"
                     ifE f
                     ic f 0; ls f "$r"
                     elseB f
                     lg f "$fa"; ins f "i64.reinterpret_f64"; ls f "$la"
                     lg f "$la"; ins f "i32.wrap_i64"; lg f "$la"; lc f 32L; ins f "i64.shr_u"; ins f "i32.wrap_i64"; ins f "i32.xor"; ls f "$r"
                     endB f)
                elif isWideTy ty then
                    (lg f "$a"; ic f off; ins f "i32.add"; mem f "i64.load"; ls f "$la"
                     lg f "$la"; ins f "i32.wrap_i64"; lg f "$la"; lc f 32L; ins f "i64.shr_u"; ins f "i32.wrap_i64"; ins f "i32.xor"; ls f "$r")
                else
                    (lg f "$a"; ic f off; ins f "i32.add"; mem f (loadOf ty); ls f "$r")
            let locals (f : Fn) =
                local f "$r" "i32"; local f "$x" "i32"; local f "$y" "i32"; local f "$h" "i32"
                local f "$ta" "i32"; local f "$tb" "i32"
                local f "$fa" "f64"; local f "$fb" "f64"; local f "$la" "i64"; local f "$lb" "i64"
                localsDone f
            // ---- the RECORD trio -------------------------------------------
            for cid, fs, layout, rname in podTrio do
             // THE SINGLE SOURCE, not the declared fields. Walking `fs` asks
             // `eqField` to switch on a field's type NAME, and a [<Struct>]
             // field is neither a ref nor a scalar it knows — so it fell to the
             // i32 arm and compared the first FOUR BYTES of the struct. For a
             // double those are 0x00000000, so { Ff = 1.0; Pf = a } and
             // { Ff = 1.0; Pf = b } compared EQUAL and hashed alike, and
             // HashSet/HashMap collapsed distinct values. TypeInfo.Fields is
             // the flat leaf list — a nested struct's leaves spliced in at
             // their real offsets — so there is no shape left for a name test
             // to get wrong.
             let fields =
                (TypeInfo.derive (typeInfoEnvOf st) (typeInfoScalarOf st) rname).Fields
                |> List.map (fun (sl : TypeInfo.Slot) -> sl.Offset, sl.Ty)
             // CompareTo: the first field that differs decides, in DECLARATION
             // order (which is the layout order)
             let fc = beginFn m [ "$a"; "$b" ]
             locals fc
             for off, ty in fields do
                cmpField fc off ty
                lg fc "$r"; ifE fc; lg fc "$r"; ins fc "return"; endB fc
             ic fc 0
             endFn fc
             // Equals
             let fe = beginFn m [ "$a"; "$b" ]
             locals fe
             for off, ty in fields do
                eqField fe off ty
                lg fe "$r"; ins fe "i32.eqz"; ifE fe; ic fe 0; ins fe "return"; endB fe
             ic fe 1
             endFn fe
             // GetHashCode — rides the two-parameter indirect signature the
             // trio shares, and ignores the second word
             let fh = beginFn m [ "$a"; "$b" ]
             locals fh
             ic fh 0; ls fh "$h"
             for off, ty in fields do
                hashField fh off ty
                lg fh "$h"; ic fh 31; ins fh "i32.mul"; lg fh "$r"; ins fh "i32.add"; ls fh "$h"
             lg fh "$h"
             endFn fh
            // ---- the UNION trio: tag first, then that case's inline slots ---
            // A union's cases share one class id, so one function serves them
            // all and switches on the tag. Ordering is by tag (declaration
            // order), then field by field — F#'s rule, and the one the generic
            // word walk used to give when every payload was a boxed pointer.
            for cid, variants in unionTrio do
             let tagOff (cn : string) =
                match casePodOf st cn with
                | Some (layout, _, _) -> (match dictTryFind layout "$tag" with Some (o, _) -> o | None -> HDR)
                | None -> HDR
             let slotsOf (cn : string) =
                match casePodOf st cn with
                | Some (layout, _, _) ->
                    dictPairs layout
                    |> List.filter (fun (k, _) -> k <> "$tag")
                    |> List.sortWith (fun (_, (o1, _)) (_, (o2, _)) -> if o1 < o2 then 0 - 1 elif o1 > o2 then 1 else 0)
                    |> List.map (fun (_, v) -> v)
                | None -> []
             let readTags (f : Fn) =
                lg f "$a"; ic f HDR; ins f "i32.add"; mem f "i32.load"; ls f "$ta"
                lg f "$b"; ic f HDR; ins f "i32.add"; mem f "i32.load"; ls f "$tb"
             // CompareTo
             let fc = beginFn m [ "$a"; "$b" ]
             locals fc
             readTags fc
             lg fc "$ta"; lg fc "$tb"; ins fc "i32.ne"
             ifE fc
             lg fc "$ta"; lg fc "$tb"; ins fc "i32.gt_s"; lg fc "$ta"; lg fc "$tb"; ins fc "i32.lt_s"; ins fc "i32.sub"; ins fc "return"
             endB fc
             for cn, tg in variants do
                if not (List.isEmpty (slotsOf cn)) then
                    lg fc "$ta"; ic fc tg; ins fc "i32.eq"
                    ifE fc
                    for off, ty in slotsOf cn do
                        cmpField fc off ty
                        lg fc "$r"; ifE fc; lg fc "$r"; ins fc "return"; endB fc
                    endB fc
             ic fc 0
             endFn fc
             // Equals
             let fe = beginFn m [ "$a"; "$b" ]
             locals fe
             readTags fe
             lg fe "$ta"; lg fe "$tb"; ins fe "i32.ne"
             ifE fe; ic fe 0; ins fe "return"; endB fe
             for cn, tg in variants do
                if not (List.isEmpty (slotsOf cn)) then
                    lg fe "$ta"; ic fe tg; ins fe "i32.eq"
                    ifE fe
                    for off, ty in slotsOf cn do
                        eqField fe off ty
                        lg fe "$r"; ins fe "i32.eqz"; ifE fe; ic fe 0; ins fe "return"; endB fe
                    endB fe
             ic fe 1
             endFn fe
             // GetHashCode
             let fh = beginFn m [ "$a"; "$b" ]
             locals fh
             lg fh "$a"; ic fh HDR; ins fh "i32.add"; mem fh "i32.load"; ls fh "$ta"
             lg fh "$ta"; ls fh "$h"
             for cn, tg in variants do
                if not (List.isEmpty (slotsOf cn)) then
                    lg fh "$ta"; ic fh tg; ins fh "i32.eq"
                    ifE fh
                    for off, ty in slotsOf cn do
                        hashField fh off ty
                        lg fh "$h"; ic fh 31; ins fh "i32.mul"; lg fh "$r"; ins fh "i32.add"; ls fh "$h"
                    endB fh
             lg fh "$h"
             endFn fh
    // top-level function bodies — all through LowIR (Core/LowIR.fs); an
    // unsupported node reports a gap through coreToLowE, never a bad module
    for d in decls do
        match d with
        | DLet (_, v, sch, ELam (ps, body0)) when (dictTryFind st.Funcs (key v)).IsSome ->
            let body = coerceToResult sch (List.length ps) body0
            if not (isNull (System.Environment.GetEnvironmentVariable "FPP_FUNC_DUMP")) then eprintfn "FUNC %s = %s | %s" (fn v) (key v) v.Name
            // a method of a Canon generic class: (class-var id, self byte-offset)
            // for each class type param that survives as a TVar in the receiver
            // type. The witness lives in the instance's trailing slot after its
            // fields (see the ERecord append above).
            // The receiver is the FIRST PARAM's type (self), NOT sch.Body's first
            // arg: an ABSTRACT-override method (`HashInner.AddWith`) carries the
            // abstract signature `int -> 'k -> 'v -> …` with NO receiver, so
            // reading sch.Body gave `int` and every node it built fell to the
            // tagged fallback — its concrete int fields (count/hash) then chased
            // under evacuation. selfWits only applies to methods with NO
            // FuncWitness (the monomorphized vtable impls); a function that
            // RECEIVES witnesses as params uses those instead.
            // Link mints every stamp in its own offset zone (stampNext), and
            // mangles the instantiation onto the name; a stamped member spells
            // the CLASS' parameters first.
            let hidWits =
                match dictTryFind st.FuncWitness (key v) with
                | Some ws -> ws
                | None -> (match dictTryFind st.SlotWitness (key v) with Some ws -> ws | None -> [])
            curNoWitnessChannel <-
                gc && not (List.isEmpty sch.Quantified)
                && List.isEmpty hidWits
                && v.Offset < 800000000
            curChannelKind <- (if v.Offset >= 800000000 then "stamp"
                               elif not (List.isEmpty hidWits) then "has-params"
                               elif List.isEmpty sch.Quantified then "monomorphic"
                               else "vtable-impl")
            curStampArgs <-
                (if v.Offset >= 800000000 then
                    match v.Name.IndexOf '$' with
                    | i when i > 0 ->
                        (v.Name.Substring (i + 1)).Split '$' |> Array.toList
                        |> List.filter (fun x -> x <> "")
                    | _ -> []
                 else [])
            let selfWits =
                // witnesses are a GC-mode mechanism: they are recovered off the
                // receiver through the root table, which the STANDALONE module
                // has no global for. Recovering them there emitted a read of
                // `$roots` into every witnessed class' method and killed the
                // whole `--lowir`/`--linear` build at the prelude.
                if not gc || (dictTryFind st.FuncWitness (key v)).IsSome then []
                else
                    match ps with
                    | (_, s0) :: _ ->
                        (match prune s0.Body with
                         | TCon (cn, _) when (dictTryFind st.ObjWit cn).IsSome ->
                             (match dictTryFind st.ObjWit cn with Some vars -> vars |> List.mapi (fun j vid -> (vid, j)) | None -> [])
                         | TCon (cn, args) when (dictTryFind st.WitnessedClasses cn).IsSome ->
                             args |> List.mapi (fun j a -> match prune a with TVar vv -> Some (vv.Id, j) | _ -> None) |> List.choose id
                         | _ -> [])
                    | _ -> []
            // a stamped generic-class member: constant witnesses for its class
            // type params (Link forwards the enclosingSubst it already computes).
            let constWits =
                match (if gc then dictTryFind stampedClassWits (v.Path, v.Offset) else None) with
                | Some pairs ->
                    pairs |> List.map (fun (vid, nm) ->
                        let bare = layStripGen nm
                        vid, witnessPtrRMKT st 4 4 (if rawReprName bare then 0 else 1) (cmpKindOfName bare) nm)
                | None -> []
            // a tupled member's PARAMETERS are the destructured binders, and
            // its body is the match's arm — the tuple never exists
            curFnQuantIds <-
                (sch.Quantified |> List.map (fun q -> q.Id))
                @ (sch.Quantified |> List.map prunedId)
            // this function's OWN binder types, for the `$box` decision. A
            // parameter used DIRECTLY (`Identity = box value`) hits the same
            // gap a capture does: the binder is specialized in a stamped clone
            // while the use still names the declaration's variable. Seeded per
            // decl — stamped clones share param VarIds, so it cannot accumulate.
            st.BinderTys <- dictNew ()
            (let rec goB (x : Expr) : unit =
                (match x with
                 | ELam (bps, _) -> for (bv, bsch) in bps do dictSet st.BinderTys (key bv) bsch.Body
                 | ELet (_, bv, bsch, _, _) -> dictSet st.BinderTys (key bv) bsch.Body
                 | _ -> ())
                List.iter goB (children x)
             for (bv, bsch) in ps do dictSet st.BinderTys (key bv) bsch.Body
             goB body)
            tailFnKey <- key v
            let ps2, body2 =
                match dictTryFind st.TupleParam (key v), body with
                | Some binds, EMatch (_, [ (_, None, inner) ]) -> binds, inner
                | _ -> ps, body
            emitFuncLow st m (fn v) (match dictTryFind st.BrParamPay (key v) with Some d -> d | None -> dictNew ()) false (dictTryFind st.FuncSig (key v)) (match dictTryFind st.FuncParamPlan (key v) with Some pl -> pl | None -> []) (match dictTryFind st.FuncParamByRef (key v) with Some bl -> bl | None -> []) (dictTryFind st.FuncRetStruct (key v)) hidWits selfWits constWits (ps2 |> List.map fst) (ps2 |> List.map (fun (_, s) -> s.Body)) body2 (fun _ -> ())
        | _ -> ()
    // init bodies — DECLARED before _start and the lambdas, so emitted here
    // too (the function and code sections are positional and must agree)
    for d in decls do
        match d with
        | DLet (_, v, _, _) when (dictTryFind st.Funcs (key v)).IsSome -> ()
        | DLet (_, v, vsch, rhs0) ->
            // A GENERIC VALUE has no witness channel either: it is initialised
            // ONCE, so it takes no parameters and there is no caller to forward
            // from — and being emitted once it serves every instantiation, so
            // nothing stamped its slots and they hold uniform words.
            curNoWitnessChannel <- gc && not (List.isEmpty vsch.Quantified)
            curChannelKind <- "generic-value"
            curFnQuantIds <-
                (vsch.Quantified |> List.map (fun q -> q.Id))
                @ (vsch.Quantified |> List.map prunedId)
            curStampArgs <- []
            // an ANNOTATED binding widens: `let x : obj = 1` keeps the rhs's
            // own int type, so the value has to be boxed on the way into the
            // slot the annotation declared
            let rhs = structCopyMark st vsch (coerceToResult vsch 0 rhs0)
            let structG = dictTryFind globalStructTy (gl v)
            let initSig =
                match dictTryFind globalScalarTy (gl v) with
                | Some ty -> Some ([], ty)
                | None -> None
            if v.Name = "_it" then dictSet st.StmtInits (gl v) true
            emitFuncLow st m (gl v) (dictNew ()) true initSig [] [] structG [] [] [] [] [] rhs (fun f ->
                // GC: the init's result is on the stack — stash it via the
                // dedicated $gstash global, then store into the root slot
                match structG, (if gc then dictTryFind st.GlobalSlot (key v) else None) with
                // the field VALUES are on the stack, last one on top
                | Some tn, _ ->
                    for fn2, _, _, _ in List.rev (optGet (structAbiOf st tn)) do
                        gs f (gl v + "$" + fn2)
                | None, Some slot -> gs f "$gstash"; gg f "$roots"; ic f (4 * slot); ins f "i32.add"; gg f "$gstash"; mem f "i32.store"
                | None, None -> gs f (gl v))
        | _ -> ()
    // _start: in GC mode bring fpprt up first (reactor ctors, then the heap),
    // then run every init in order
    let f = beginFn m []
    localsDone f
    if gc then
        callf f "$fpinit"                 // fpprt reactor _initialize
        ic f 0; callf f "$fpheap"         // fpprt_init(NULL) -> default heap
        callf f "$fphp"; gs f "$ahp"      // where the bump pointer lives
        callf f "$fplim"; gs f "$alim"
        callf f "$fpreg_all"              // register every shape's fpprt type
    for nm in vecToList inits do callf f nm
    endFn f
    // lifted lambda bodies: (environment, argument) -> result — declared LAST.
    // st.Captures maps each captured (path:offset) to its env slot; the LowIR
    // lowering reads them from the env register.
    for name, (pv, psch), body, caps in vecToList st.Lams do
        st.Captures <- dictNew ()
        st.CaptureTys <- dictNew ()
        caps |> List.iteri (fun i (p, o, ty) ->
              dictSet st.Captures (p + ":" + string o) i
              dictSet st.CaptureTys (p + ":" + string o) ty)
        st.BinderTys <- (match dictTryFind st.LamCapTys name with Some d -> d | None -> dictNew ())
        emitLambdaLow st m name pv psch body
    // GC: emit $fpreg_all LAST — every shape's tid is known now. Each shape is
    // registered as (tid, size, kind, start, refoffs=0, name=0); `start` is the
    // TAGGED tracer's first-payload word (0 for a no-ref STRUCT box).
    if gc then
        let rf = beginFn m []
        local rf "$t" "i32"
        local rf "$ro" "i32"
        localsDone rf
        // the root table lives in fpprt's static memory: register the whole
        // range (scratch slot 0 + one per constant) up front — the slots read 0
        // (skipped by the scanner) until filled below
        callf rf "$rootsbase"; gs rf "$roots"
        // the struct-return stack moves into runtime-owned memory — see the
        // note at its global: the compile-time address overlaps the reactor's
        // static arrays once the two modules share one linear memory
        callf rf "$ssptop"; gs rf "$ssp"
        callf rf "$sspbase"; gs rf "$ssplim"
        // register the fixed slots (scratch/globals/constants) AND the shadow
        // stack that follows; the shadow pointer starts just past the fixed slots.
        // Must equal FPPRT_WASM_NROOTS in fpprt-wasm-shim.c — the shadow stack has
        // no bounds check, so this range has to cover the deepest recursion the
        // compiler reaches self-hosting (the full-prelude compile needs >>64K).
        // INTERN THE TYPE NAMES FIRST. `$sp` is baked from RootNext here, so a
        // constant interned after this line lands in the shadow stack and is
        // overwritten by the first push — `typeName<'a>` through a witness read
        // whatever the stack had left there. (The table itself is written
        // below; only the slot allocation has to happen before `$sp`.)
        // THE TYPE TABLE (PLAN-TYPEINFO stage 3) is built FIRST, before the name
        // table is read off `TypeIds`: a descriptor carries its type's NAME ID
        // at the offset a value witness carries it, and interning that id is
        // what makes the descriptor readable by the witness ABI. Built after
        // `tyNameSlots`, a newly interned id would have no entry in the name
        // table and `typeName` would answer with whatever the read landed on.
        // Both also have to precede the `$sp` bake below, since interning a
        // name claims a root slot and a slot handed out after it lands inside
        // the shadow stack, where the first push overwrites it.
        let tiPairs, tiData, tiOfName =
            buildTypeInfo st (fun nm -> internStrRawGc st nm) (fun nm -> typeIdOf st nm)
                (fun cid ->
                    if cid >= 0 && cid < nCid then
                        [ 0 .. st.NSlots - 1 ] |> List.map (fun sl -> vtRows.[cid * st.NSlots + sl])
                    else List.replicate st.NSlots 0)
        // intern every type NAME, still before the `$sp` bake below: the
        // descriptors reference these strings by root slot.
        internStrRawGc st "obj" |> ignore
        for nm, _ in dictPairs st.TypeIds do internStrRawGc st nm |> ignore
        ic rf 2097152; callf rf "$rootsreg"
        ic rf (st.RootNext * 4); gs rf "$sp"
        // the tid -> type map is a fixed static array; the descriptor pool is
        // allocated to the size this program needs (see the shim)
        callf rf "$tiidxbase"; gs rf "$tiidx"
        // THE WITNESS POOL IS GONE. A witness was always describing a type —
        // the one actually in that slot — so each is now a DESCRIPTOR, filled
        // with the site's representation in its first four words and the
        // type's own facts in the rest. One pool, one record shape, one way to
        // ask what something is.
        // register every shape's fpprt type. A FK_STRUCT shape with a ref-map
        // writes its byte-offsets into the static g_refoffs pool (a compile-time
        // cursor packs them contiguously) and passes (nrefs, &pool[cursor]);
        // everything else passes (start, refoffs=0) — a NULL map with nrefs=0
        // scans nothing, which is exactly an all-scalar tuple/union.
        callf rf "$refoffsbase"; ls rf "$ro"
        if System.Environment.GetEnvironmentVariable "FPP_TID_DUMP" = "1" then
            for k, t in dictPairs st.Tids do eprintfn "TID %d = %s" t k
        let mutable roCur = 0
        for tid, size, kind, start in vecToList st.TidRegs do
            match dictTryFind st.TidRefoffs tid with
            | Some offs when not (List.isEmpty offs) ->
                offs |> List.iteri (fun j off ->
                    lg rf "$ro"; ic rf (roCur + 4 * j); ins rf "i32.add"; ic rf off; mem rf "i32.store")
                ic rf tid; ic rf size; ic rf kind; ic rf start
                lg rf "$ro"; ic rf roCur; ins rf "i32.add"
                ic rf 0
                callf rf "$fpreg"
                roCur <- roCur + 4 * List.length offs
            | _ ->
                ic rf tid; ic rf size; ic rf kind; ic rf start; ic rf 0; ic rf 0
                callf rf "$fpreg"
        // THE VTABLE MATRIX IS GONE under GC. Each class' row now hangs off its
        // TYPE's descriptor, shared by content, and the rows are written with
        // the rest of the type pool below.
        // THE TYPE-NAME TABLE IS GONE. It mapped a type id to the root slot of
        // its name string, and `typeName` was its only reader; a witness now
        // points at the type's DESCRIPTOR, which holds that slot itself. One
        // fewer table keyed by one more identity — which is the whole point.
        // THE TYPE TABLE (PLAN-TYPEINFO stage 3): the descriptor pool, and the
        // tid -> descriptor map that resolves an object's header to its TYPE
        // rather than to its shape pattern. Neither is collected memory — a
        // descriptor is identified by its ADDRESS, so it must never move, and
        // it is metadata the collector has no business tracing. The pool is
        // ALLOCATED to the size this program needs: the method rows are dense,
        // so no fixed size is the right one (the self-host wants 44k words and
        // the adaptive port 1.1M). Both start zeroed, so only nonzero words
        // are written.
        //
        // A word tagged as a POINTER holds a descriptor's word index here and
        // becomes `$ti + 4*index` at startup; index 0 stays the null address 0.
        ic rf (List.length tiData); callf rf "$tialloc"; gs rf "$ti"
        tiData |> List.iteri (fun i (isPtr, w) ->
            if w <> 0 then
                gg rf "$ti"; ic rf (4 * i); ins rf "i32.add"
                (if isPtr then (gg rf "$ti"; ic rf (4 * w); ins rf "i32.add") else ic rf w)
                mem rf "i32.store")
        for tid, ix in tiPairs do
            if tid >= FPPRT_WASM_NTIDS then
                err st ("too many shapes for the tid->type table: tid " + string tid
                        + " >= FPPRT_WASM_NTIDS (" + string FPPRT_WASM_NTIDS
                        + ") — raise it in runtime/fpprt-wasm-shim.c and rebuild the reactors")
            if ix <> 0 then
                gg rf "$tiidx"; ic rf (4 * tid); ins rf "i32.add"
                gg rf "$ti"; ic rf (4 * ix); ins rf "i32.add"
                mem rf "i32.store"
        if System.Environment.GetEnvironmentVariable "FPP_TIDUMP" = "1" then
            eprintfn "TIDUMP %d tids mapped, %d descriptor words" (List.length tiPairs) (List.length tiData)
            // HOW MUCH IS STILL SCANNED BY TAG? FK_STRUCT carries an explicit
            // ref map; FK_TAGGED means "walk the payload and follow the even
            // words", which is what a shape gets when a slot's ref-ness could
            // not be resolved.
            (let mutable nStruct = 0
             let mutable nTagged = 0
             let mutable nArr = 0
             let mutable taggedWords = 0
             for _t, size, kind, _start in vecToList st.TidRegs do
                 if kind = FK_STRUCT then nStruct <- nStruct + 1
                 elif kind = FK_TAGGED then (nTagged <- nTagged + 1; taggedWords <- taggedWords + size / 4)
                 else nArr <- nArr + 1
             eprintfn "TIDUMP shapes: %d precise (FK_STRUCT), %d scan-by-tag (FK_TAGGED, %d payload words), %d arrays"
                 nStruct nTagged taggedWords nArr
             // ...and WHY each tagged shape is tagged. A key with a ref-PATTERN
             // tail names a shape whose every slot was resolved; a bare
             // `s:cid:n:raw` is the fallback, where a slot's ref-ness was not.
             let tidKind = dictNew<int, int> ()
             for t, _size, kind, _start in vecToList st.TidRegs do dictSet tidKind t kind
             let mutable suffixish = 0
             let mutable unresolved = 0
             for k, t in dictPairs st.Tids do
                 if (match dictTryFind tidKind t with Some kk -> kk = FK_TAGGED | None -> false) then
                     let fields = k.Split ':' |> Array.toList
                     if k.StartsWith "s:" && List.length fields = 4 then unresolved <- unresolved + 1
                     else suffixish <- suffixish + 1
             eprintfn "TIDUMP   of the tagged: %d are a resolved shape (no refs, or a ref SUFFIX), %d are UNRESOLVED slots"
                 suffixish unresolved
             eprintfn "TIDUMP   scan SITES by cause: %d unresolved-generic, %d not-concrete, %d >6 generic slots, %d runtime-unknown guard"
                 tagWhyUnresolvedGen tagWhyNotConcrete tagWhyTooManyGen tagWhyGenGuard
             eprintfn "TIDUMP   monomorphisation: %d stamped, %d canonical-at-a-TYPE-VARIABLE (where a scalar must be tagged), %d canonical-at-a-reference (never carries one)"
                 Fpp.Core.Link.classifyStamp Fpp.Core.Link.classifyCanonVar Fpp.Core.Link.classifyCanonRef)
            eprintfn "TIDUMP vtable matrix = %d cids x %d slots = %d words" nCid st.NSlots (nCid * st.NSlots)
            (let seen = dictNew<string, int> ()
             for c in 0 .. nCid - 1 do
                 let key =
                     [ 0 .. st.NSlots - 1 ]
                     |> List.map (fun sl -> string vtRows.[c * st.NSlots + sl])
                     |> String.concat ","
                 dictSet seen key ((match dictTryFind seen key with Some n -> n | None -> 0) + 1)
             let nz = vtRows |> Array.fold (fun a w -> if w <> 0 then a + 1 else a) 0
             // how far into a row does the LAST filled slot sit? A row is
             // NSlots wide because the slot space is global, but a class fills
             // the slots of the interfaces IT implements.
             let mutable extentSum = 0
             for c in 0 .. nCid - 1 do
                 let mutable last = 0
                 for sl in 0 .. st.NSlots - 1 do
                     if vtRows.[c * st.NSlots + sl] <> 0 then last <- sl + 1
                 extentSum <- extentSum + last
             eprintfn "TIDUMP %d DISTINCT vtable rows; %d nonzero entries; extents sum %d of %d"
                 (dictPairs seen |> List.length) nz extentSum (nCid * st.NSlots))
            for tid, ix in tiPairs do
                if ix <> 0 then
                    let wordAt k = let (_, v) = List.item (ix + k) tiData in v
                    eprintfn "TIDUMP tid %d -> ti %d (cid %d, size %d, kind %d, nfields %d, nargs %d)"
                        tid ix (wordAt TypeInfo.TIW_CID) (wordAt TypeInfo.TIW_SIZE)
                        (wordAt TypeInfo.TIW_KIND) (wordAt TypeInfo.TIW_NFIELDS)
                        (wordAt TypeInfo.TIW_NARGS)
        // FPP_TICHECK=1: derive every type through the SINGLE source
        // (Backend/TypeInfo) and compare it against the tables that answer the
        // same questions today. Stage 1 of PLAN-TYPEINFO.md: nothing consumes
        // the descriptor yet, so this is the evidence that it AGREES before
        // anything starts trusting it. A disagreement here is a bug in the
        // derivation OR in the table — both are worth knowing before the
        // tables are deleted.
        if System.Environment.GetEnvironmentVariable "FPP_TICHECK" = "1" then
            let env = typeInfoEnvOf st
            let scalarOf = typeInfoScalarOf st
            let mutable checked_ = 0
            let mutable disagreed = 0
            // how many types actually had a descriptor to compare against: a
            // check that compares NOTHING reports agreement too, which is how
            // the first version passed while looking the key up by name.
            let mutable compared = 0
            for name, _ in dictPairs st.RecFieldTypes do
                let ti = TypeInfo.derive env scalarOf name
                checked_ <- checked_ + 1
                // against the pod descriptor the walkers actually use, looked
                // up the way it is KEYED — `inl:<cid>`, not the type name. The
                // first version looked it up by name, found nothing, and
                // reported agreement it had never tested.
                (match dictTryFind st.RecPod name with
                 | Some (_, size, _) when ti.Size <> size ->
                     disagreed <- disagreed + 1
                     eprintfn "TICHECK %s size derived=%d pod=%d" name ti.Size size
                 | _ -> ())
                (match dictTryFind st.ClassId name with
                 | Some c when c <> ti.Cid ->
                     disagreed <- disagreed + 1
                     eprintfn "TICHECK %s cid derived=%d table=%d" name ti.Cid c
                 | _ -> ())
            eprintfn "TICHECK %d types checked, %d with a descriptor compared, %d disagreements" checked_ compared disagreed
            // CAN A WITNESS SIMPLY BE A DESCRIPTOR? (PLAN-TYPEINFO stage 2.)
            // The descriptor's first five words are laid out as today's value
            // witness, so the ABI could pass a descriptor pointer unchanged —
            // but only if the values AGREE. They are derived independently:
            // the witness from `layoutOf` at the call site, the descriptor from
            // the declared layout. Every disagreement here is a site stage 2
            // would silently change, and a refMask disagreement in particular
            // is a slot the collector would start (or stop) tracing.
            let nameOfTyId = dictNew<int, string> ()
            for nm, i in dictPairs st.TypeIds do
                if (dictTryFind nameOfTyId i).IsNone then dictSet nameOfTyId i nm
            let mutable wcmp = 0
            let mutable wbad = 0
            for _off, size, align, refMask, cmpKind, tyId in vecToList st.TiReqData do
                match dictTryFind nameOfTyId tyId with
                | Some nm ->
                    let ti = TypeInfo.derive env scalarOf nm
                    let dRef = TypeInfo.refMaskOfKind ti.Kind
                    wcmp <- wcmp + 1
                    if ti.ValSize <> size || ti.ValAlign <> align || dRef <> refMask || ti.CmpKind <> cmpKind then
                        wbad <- wbad + 1
                        eprintfn "TICHECK witness %s wit=(%d,%d,%d,%d) desc=(%d,%d,%d,%d)"
                            nm size align refMask cmpKind ti.ValSize ti.ValAlign dRef ti.CmpKind
                | None -> ()
            eprintfn "TICHECK %d named witnesses compared, %d disagree with their descriptor" wcmp wbad
            // WHAT SHAPES DO WITNESSES ACTUALLY TAKE? If every interned witness
            // is the VALUE FORM of some type, then a witness can simply BE that
            // type's descriptor and the pool disappears. Each distinct tuple is
            // printed with a count and whether it names a type.
            let shapes = dictNew<string, int> ()
            for _off, size, align, refMask, cmpKind, tyId in vecToList st.TiReqData do
                let named = (match dictTryFind nameOfTyId tyId with Some _ -> "named" | None -> "anon")
                let k = string size + "/" + string align + "/ref" + string refMask + "/cmp" + string cmpKind + " " + named
                dictSet shapes k (match dictTryFind shapes k with Some n -> n + 1 | None -> 1)
            for k, n in dictPairs shapes do
                eprintfn "TISHAPE %s x%d" k n
        // cid -> CANONICAL cid for structural equality/ordering: a stamped
        // subclass (`Base$inst`) compares as its base, so canonical-built and
        // stamped instances of one logical type are equal when their contents
        // are. 0 = no override; the walkers treat 0 as identity.
        (let cidMax = (dictPairs st.ClassId |> List.fold (fun m (_, c) -> max m c) 0) + 1
         let canonOf (n : string) : string =
             let mutable cur = n
             let mutable go = true
             while go do
                 match dictTryFind st.RecBase cur with
                 | Some b when b <> cur && cur.StartsWith (b + "$") -> cur <- b
                 | _ -> go <- false
             cur
         let pairs =
             dictPairs st.RecBase
             |> List.choose (fun (sub, b) ->
                 if sub.StartsWith (b + "$") then
                     match dictTryFind st.ClassId sub, dictTryFind st.ClassId (canonOf sub) with
                     | Some sc, Some cc when sc <> cc -> Some (sc, cc)
                     | _ -> None
                 else None)
         ic rf gcIntTid; ic rf cidMax; callf rf "$fpallocn"; ls rf "$t"
         gg rf "$roots"; ic rf (4 * st.CidEqSlot); ins rf "i32.add"; lg rf "$t"; mem rf "i32.store"
         for sc, cc in pairs do
             lg rf "$t"; ic rf (8 + 4 * sc); ins rf "i32.add"; ic rf cc; mem rf "i32.store"
         ic rf gcIntTid; ic rf cidMax; callf rf "$fpallocn"; ls rf "$t"
         gg rf "$roots"; ic rf (4 * st.WitOffSlot); ins rf "i32.add"; lg rf "$t"; mem rf "i32.store"
         for cid, off in dictPairs st.WitOff do
             lg rf "$t"; ic rf (8 + 4 * cid); ins rf "i32.add"; ic rf off; mem rf "i32.store")
        // tid -> shape info (kind<<20 | start<<10 | nwords) for the generic $cmpv
        if st.TidNext > 0 then
            ic rf gcIntTid; ic rf st.TidNext; callf rf "$fpallocn"; ls rf "$t"
            gg rf "$roots"; ic rf (4 * st.CmpTblSlot); ins rf "i32.add"; lg rf "$t"; mem rf "i32.store"
            // tid -> its shape key, for naming a SCALAR ARRAY's element kind
            let keyOfTid = dictNew<int, string> ()
            for k2, t2 in dictPairs st.Tids do dictSet keyOfTid t2 k2
            // witnessed classes carry k TRAILING witness slots that are NOT part
            // of the value: the structural walkers ($eqv/$cmpv/$hashv) must stop
            // before them, so their nwords is the FIELD count, not the alloc size.
            let witKByCid = dictNew<int, int> ()
            for nm, k in dictPairs st.WitnessedClasses do
                match dictTryFind st.ClassId nm with Some cid -> dictSet witKByCid cid k | None -> ()
            let cidByTid = dictNew<int, int> ()
            for t2, c2 in vecToList st.TidCid do dictSet cidByTid t2 c2
            for tid, size, kind, start in vecToList st.TidRegs do
                let witK = match dictTryFind cidByTid tid |> Option.bind (fun c -> dictTryFind witKByCid c) with Some k -> k | None -> 0
                let nwords = size / 4 - witK
                // ref bitmask (bit w set = word w is a pointer), packed above the
                // 10-bit word count. FK_STRUCT knows its exact ref OFFSETS, so a raw
                // scalar anywhere (a tuple's trailing int) is marked raw; every other
                // kind keeps the old contiguous [start, nwords) ref suffix (a union
                // tag prefix stays raw). Words past 21 don't fit the mask -> raw.
                //
                // A PACKED SCALAR ARRAY cannot ride that encoding at all: its
                // "size" is the ELEMENT width and its length is per-object.
                // Sentinel: nwords = 0x3FF (no real object has 1022 fields) with
                // the element-compare CODE above it — $cmpv's scalar-array
                // branch reads len from the object and compares elements at the
                // right width/signedness (a float array's f64 payload words
                // walked as refs faulted at the double's bit pattern).
                let scalarCode =
                    if kind <> FK_SCALAR_ARRAY then 0
                    else
                        match dictTryFind keyOfTid tid with
                        | Some k2 ->
                            let en = if k2.StartsWith "sa:" then k2.Substring 3 elif k2.StartsWith "pa:" then k2.Substring 3 else k2
                            (match en with
                             | "float" | "double" -> 1
                             | "int64" -> 2
                             | "uint64" -> 3
                             | "int" | "int32" | "nativeint" | "bool" -> 4
                             | "uint32" | "unativeint" -> 5
                             | "int16" -> 6
                             | "uint16" | "str" | "char" -> 7
                             | "byte" -> 8
                             | "sbyte" -> 9
                             | "float32" | "single" -> 10
                             | _ -> 0)
                        | None -> 0
                let info =
                    if scalarCode <> 0 then (scalarCode <<< 10) ||| 0x3FF
                    else
                        let mask =
                            if kind = FK_STRUCT then
                                match dictTryFind st.TidRefoffs tid with
                                | Some offs -> offs |> List.fold (fun m b -> let w = b / 4 in if w < 22 then m ||| (1 <<< w) else m) 0
                                | None -> 0
                            else
                                let mutable m = 0
                                for w in (max 1 start) .. (min (nwords - 1) 21) do m <- m ||| (1 <<< w)
                                m
                        (mask <<< 10) ||| (nwords &&& 0x3FF)
                lg rf "$t"; ic rf (8 + 4 * tid); ins rf "i32.add"; ic rf info; mem rf "i32.store"
        // scratch buffer (iovec + PRINTBUF + FMTBUF) -> root slot 0; $sbuf points
        // past its [tag][len] header so the fixed offsets apply unchanged. Kept
        // in the root table so a moving collection updates it.
        ic rf gcByteTid; ic rf (PRINTBUF + PRINTCAP + FMTCAP + 64); callf rf "$fpallocn"; ls rf "$t"
        gg rf "$roots"; lg rf "$t"; mem rf "i32.store"
        lg rf "$t"; ic rf 8; ins rf "i32.add"; gs rf "$sbuf"
        // each string constant -> a fresh fpprt string in its root slot, units
        // written one at a time (no data segment is ours under GC)
        for slot, ub in vecToList st.GcConstData do
            let nunits = ub.Length / 2
            ic rf gcStrTid; ic rf nunits; callf rf "$fpallocn"; ls rf "$t"
            for j in 0 .. nunits - 1 do
                lg rf "$t"; ic rf (8 + 2 * j); ins rf "i32.add"
                ic rf ((int ub.[2 * j]) ||| ((int ub.[2 * j + 1]) <<< 8)); mem rf "i32.store16"
            gg rf "$roots"; ic rf (4 * slot); ins rf "i32.add"; lg rf "$t"; mem rf "i32.store"
        // capture-free closure singletons: one closure object per top-level
        // function used as a value, [CLO_KIND, code-idx], into its root slot
        for slot, tid, codeIdx in vecToList st.GcCloData do
            ic rf tid; callf rf "$fpalloc"; ls rf "$t"
            lg rf "$t"; ic rf HDR; ins rf "i32.add"; ic rf CLO_KIND; mem rf "i32.store"
            lg rf "$t"; ic rf (HDR + 4); ins rf "i32.add"; ic rf codeIdx; mem rf "i32.store"
            gg rf "$roots"; ic rf (4 * slot); ins rf "i32.add"; lg rf "$t"; mem rf "i32.store"
        endFn rf
    // bake the constant data at CONST_BASE (standalone only; GC has no data
    // segment of its own — constants are fpprt objects built at startup)
    if not gc then activeData m CONST_BASE (bytesToArray st.ConstData)
    let pages = (st.ConstNext / 65536) + 64
    let bytes = assembleWith m pages st.UsesExn ""
    if not (isNull (System.Environment.GetEnvironmentVariable "FPP_LINWARN")) then
        for w in vecToList st.Warnings do eprintfn "LINWARN %s" w
        // FPP_FNMAP=<hash,hash,...> resolves the `$fN` names the witness and
        // stub diagnostics print back to their definition keys
        let fnmapWanted =
            match System.Environment.GetEnvironmentVariable "FPP_FNMAP" with
            | null -> [ "2034791193"; "658953085"; "2143567545"; "1381067340"; "1380175341" ]
            | e -> e.Split ',' |> Array.toList
        for (k, _) in dictPairs st.Funcs do
            for h in fnmapWanted do
                if string (abs (strHash k)) = h then eprintfn "FNMAP f%s = %s name=%s" h k (match dictTryFind nameOf k with Some n -> n | None -> "?")
    (if System.Environment.GetEnvironmentVariable "FPP_WITSCAN" = "1" then
        let byCat = dictNew<string, int> ()
        for k, v in dictPairs witScan do
            let cat = k.Substring(0, k.IndexOf "|")
            dictSet byCat cat ((match dictTryFind byCat cat with Some n -> n | None -> 0) + v)
        for cat, v in dictPairs byCat do eprintfn "WITSCAN total %s = %d sites" cat v
        eprintfn "WITSCAN distinct fns: %d" (dictPairs witScan |> List.length)
        for k, v in (dictPairs witScan |> List.sortBy (fun (_, v) -> 0 - v)) do eprintfn "WITSCANFN %d %s" v k)
    (if System.Environment.GetEnvironmentVariable "FPP_WITSCAN" = "1" then
        eprintfn "WITUNKNOWN emitted = 0 (uniform fallbacks = %d of %d witness arguments)" witUniformCount witArgCount
        eprintfn "WITRAWMASK %d witnesses call a RAW representation a pointer" witRawMaskDisagree
        let ws = vecToList st.TiReqData
        let known = ws |> List.filter (fun (_, _, _, _, _, t) -> t <> 0) |> List.length
        eprintfn "WITTYPES %d witnesses, %d carry a type id, %d do not" (List.length ws) known (List.length ws - known))
    linWarnings <- vecToList st.Warnings
    bytes, vecToList st.Errors

// the wasm-linear backend: Core straight to a linear-memory module through the
// shared LowIR. `--lowir` is a retained alias for the same path.
/// the warnings of the LAST emission — gaps ("stubbed …"/"quietstub …"),
/// field-site traps, untagged union cases. Quiet by default (FPP_LINWARN=1
/// prints them); `fpp check --strict` and the tests read them from here.
let lastWarnings () : string list = linWarnings
let private withStats (r : byte[] * string list) : byte[] * string list =
    if System.Environment.GetEnvironmentVariable "FPP_BOUNDS_STATS" = "1" then
        eprintfn "BOUNDS: %d emitted, %d elided (%d%% elided)"
            boundsEmitted boundsElided
            (if boundsEmitted + boundsElided = 0 then 0
             else 100 * boundsElided / (boundsEmitted + boundsElided))
        eprintfn "BOUNDSITES: %d" (List.length (dictPairs boundsSites))
    r
let emitLinear (decls0 : Decl list) : byte[] * string list = withStats (emitLinearImpl decls0)
let emitLinearLow (decls0 : Decl list) : byte[] * string list = withStats (emitLinearImpl decls0)
