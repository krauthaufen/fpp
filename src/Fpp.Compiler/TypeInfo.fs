namespace Fpp

/// ONE runtime answer to "what type is this?".
///
/// The compiler used to hold three independent identities for a type — a
/// `tid` interned by structural PATTERN (so unrelated types share one), a
/// `cid` for dispatch, and a witness record threaded into generic code — plus
/// a dozen side tables and seven hand-written predicates over type NAMES. A
/// per-pattern shape cannot carry a per-type fact, so everything that needed
/// one grew its own table, and they drifted: structural `=` ignored a
/// [<Struct>] field beside a float, 33 witness arguments went out uniform,
/// `box true` came back a raw word.
///
/// This is the single source. The POINTER to it is the type's runtime
/// identity; `tid`, `cid` and the witness become views of it. Adding a fact
/// later is adding a field here — no new plumbing at any use site. See
/// PLAN-TYPEINFO.md for the staging.
module TypeInfo =

    /// what the value IS, for the passes that must branch on it. Derived from
    /// the layout, never from a list of type names.
    type TyKind =
        | KScalar        // rides a raw machine word (int, bool, char, byte …)
        | KWide          // a scalar wider than a word (float, int64 …)
        | KRef           // a pointer to a heap object
        | KRecord
        | KStruct        // laid out inline in its holder
        | KUnion
        | KArray
        | KClosure
        | KOpaque        // a type variable, or something not yet derivable

    /// A field, an array element or a generic argument: an OFFSET (bytes from
    /// the object's payload) and the type that lives there, by name. Names
    /// rather than pointers so the structure stays acyclic while it is built;
    /// emission resolves them to real pointers.
    type Slot = { Offset : int; Ty : string }

    type T =
        { Name : string
          /// the OBJECT form: what a heap instance of this type occupies.
          Size : int
          Align : int
          /// the VALUE form: what a SLOT holding this type holds. For a
          /// reference that is one word, however large the object is; for an
          /// unboxed scalar or an inline struct it is the value's own bytes.
          ///
          /// Keeping both is what lets a value witness simply BE a descriptor.
          /// They were conflated, and the conflation is exactly why witness and
          /// descriptor looked incompatible: 30 of 51 named witnesses in the
          /// self-hosting compiler "disagreed" with their descriptor's size,
          /// every one a reference passed as one word against an object of
          /// 12, 20, 44 bytes. Two facts, not a contradiction.
          ValSize : int
          ValAlign : int
          Kind : TyKind
          /// the box class id contribution — 0 when this is not a boxable scalar
          ScalarKind : int
          /// the ordering class: what `compare` must do with it
          CmpKind : int
          /// how a SLOT of this type is loaded — width and signedness. 0 means
          /// "one uniform word", which a walker recurses into.
          LoadKind : int
          /// is this type laid out INLINE (its fields at fixed byte offsets,
          /// scalars raw)? The walkers may only read `Fields` when it is: a
          /// uniform object's fields are one TAGGED WORD each, so reading a
          /// float field at its type's width would read a pointer as a double.
          /// Not the same question as `Kind = KStruct` (by value) — 87 types in
          /// the adaptive port answer these two differently.
          Inline : bool
          /// dispatch identity; 0 when the type declares none
          Cid : int
          /// ONE layout: structs and primitives are ALWAYS INLINE. A float
          /// field is eight bytes in the object, a [<Struct>] field is its
          /// leaves spliced in at their own offsets — never a pointer to a box
          /// or to a second object. `{ Ff : float; Pf : V3 }` is 36 bytes:
          /// `[4:float 12:float 20:float 28:float]`.
          ///
          /// This is what tracing, equality, hash and compare all walk, so they
          /// cannot disagree about what the type contains. A word is a POINTER
          /// only when the field's own type is a reference.
          Fields : Slot list
          /// the generic arguments, so a body holding this descriptor can
          /// answer for its type parameters with nothing threaded to it
          Args : string list
          /// a union's cases share one cid, so the per-case field tables hang
          /// off the descriptor rather than off the object
          Cases : (string * Slot list) list }

    /// `Kind` as it is written into the emitted record. The runtime branches on
    /// this number, so the mapping lives HERE with the type it encodes — not as
    /// a second table in the emitter that could drift from the cases above.
    let kindCode (k : TyKind) : int =
        match k with
        | KScalar -> 0
        | KWide -> 1
        | KRef -> 2
        | KRecord -> 3
        | KStruct -> 4
        | KUnion -> 5
        | KArray -> 6
        | KClosure -> 7
        | KOpaque -> 8

    // ---------------------------------------------------------------------
    // The EMITTED record. One descriptor per type, laid out as a run of words
    // in a single flat pool of STATIC runtime memory, and identified BY ITS
    // ADDRESS — it is threaded into generic code and stored inside other
    // descriptors, which only works if it never moves. (While the table is
    // being BUILT there are no addresses yet, so the builder uses word
    // indices and emission turns index i into base + 4*i; index 0 is reserved
    // as the all-zero "no type" record.)
    //
    // Offsets are WORD indices into the record. They are declared here, beside
    // the type they encode, so the emitter and every reader agree by
    // construction; adding a fact later is appending a word and bumping
    // `TI_WORDS`, with no change at any use site.
    //
    // THE FIRST FOUR WORDS ARE A VALUE WITNESS — size, align, refMask,
    // cmpKind, at the offsets the generic ABI already reads. That is not a
    // coincidence to be preserved by hand: a witness answers "what is in this
    // slot", which is one of the things a type knows, so a witness IS a
    // descriptor of the representation in that slot.
    //
    // It looked otherwise at first, because word 0 held the OBJECT size: 30 of
    // 51 named witnesses in the self-hosting compiler "disagreed", every one a
    // reference passed as one word against an object of 12, 20, 44 bytes. Two
    // facts wearing one name. Measured across the whole compiler there are
    // five distinct witness shapes and ALL of them are one machine word — a
    // reference, a raw scalar, or the unknown fallback — so nothing a witness
    // says is beyond a descriptor's reach. `float` behind an unstamped
    // parameter is not float-the-type in that slot; it is a BOX, which is a
    // type of its own with its own class id.
    // ---------------------------------------------------------------------
    /// the VALUE form — what a SLOT of this type holds. Word 0 and 1 because
    /// that is where a value witness carries them, and a witness IS this.
    let TIW_SIZE = 0
    let TIW_ALIGN = 1
    let TIW_REFMASK = 2
    let TIW_CMPKIND = 3
    /// the interned id of the type's NAME — the same id today's value witness
    /// carries at +16, so `typeName` reads a descriptor the way it reads a
    /// witness
    let TIW_TYID = 4
    let TIW_KIND = 5
    let TIW_SCALARKIND = 6
    let TIW_CID = 7
    /// root slot of the interned name string (0 = unnamed)
    let TIW_NAME = 8
    let TIW_NFIELDS = 9
    /// word index of a `[off0; ti0; off1; ti1; …]` run (0 = no fields)
    let TIW_FIELDS = 10
    let TIW_NARGS = 11
    /// word index of a `[ti0; ti1; …]` run (0 = no generic arguments)
    let TIW_ARGS = 12
    /// the OBJECT form — the heap footprint. Distinct from word 0: a class is
    /// one word in a slot and 44 bytes on the heap.
    let TIW_OBJSIZE = 13
    let TIW_OBJALIGN = 14
    /// how a slot of this type is LOADED (width and signedness); 0 = one word
    let TIW_LOADKIND = 15
    /// 1 when `Fields` describes an INLINE layout a walker may read directly
    let TIW_INLINE = 16
    /// the class' METHOD ROW — `NSlots` words, one per dispatch slot. The
    /// vtable hangs off the type, which is what "a class carries a pointer to
    /// its TypeInfo and the TypeInfo carries the vtable" means; it replaces a
    /// `cid * NSlots + slot` matrix indexed by a class id. Rows are shared by
    /// content — 442 classes of the self-hosting compiler have 90 distinct
    /// rows — and a type with no row points at a zero one, so a dispatch on it
    /// reads 0 exactly as an empty matrix row did.
    let TIW_VTABLE = 17
    // A TIW_BOXTID WORD WAS ADDED HERE AND REMOVED. It carried the tid of a
    // scalar's box, so that code boxing a generic value at a uniform boundary
    // could pick the shape at RUNTIME off the witness. The boxing it existed
    // for is reverted (see the note at `EIfaceCall` in WasmLin): boxing fixes
    // the GC defect and breaks 34 container tests, because the container
    // compares the values it STORED — raw — against the ones boxed at the
    // boundary. Re-add it when the whole uniform boundary is converted, not
    // before; an unused word costs a slot in every descriptor.
    let TI_WORDS = 18

    /// the witness ABI's ref-mask, derived from the kind rather than listed:
    /// a scalar rides a raw word, anything heap-shaped is a pointer, and a
    /// type we could not derive is UNKNOWN (2) — the sentinel the allocator
    /// already reads as "be conservative".
    let refMaskOfKind (k : TyKind) : int =
        match k with
        | KScalar -> 0
        | KWide -> 0
        | KOpaque -> 2
        | _ -> 1

    let opaque (n : string) : T =
        { Name = n; Size = 0; Align = 4; ValSize = 4; ValAlign = 4
          Kind = KOpaque; ScalarKind = 0; CmpKind = 5; LoadKind = 0; Inline = false
          Cid = 0; Fields = []; Args = []; Cases = [] }

    /// The layout facts the derivation needs, supplied by whoever owns them.
    /// Passed in rather than reached for, so this module depends on LAYOUT and
    /// not on a backend.
    type LayoutEnv =
        { /// field name -> (byte offset, type name), plus size, for a type laid
          /// out inline; None when the type has no inline layout
          /// (field name, byte offset, type name) in any order, plus the size.
          /// A LIST, not a dictionary: this file is compiled by the compiler it
          /// describes, and the self-host subset has no IDictionary.
          Layout : string -> ((string * int * string) list * int) option
          /// declared fields in order, when the type is a record/class
          FieldTypes : string -> (string * string) list option
          /// union cases, each with its own fields
          UnionCases : string -> (string * (string * string) list) list option
          /// the dispatch id, when the type has one
          Cid : string -> int
          /// the machine width of a scalar type name, when it is one:
          /// (bytes, isWide)
          ScalarWidth : string -> (int * bool) option
          /// generic arguments parsed out of an instantiated name
          Args : string -> string list
          /// (size, align) when a value of this type is passed BY VALUE —
          /// None when it is a reference. NOT the same question as "does it
          /// have a flat field layout": a plain record's fields are laid out
          /// flat inside its object and the value is still a pointer. Getting
          /// those two confused is what made a 44-byte class look like a
          /// 44-byte value.
          ByValue : string -> (int * int) option
          /// bytes before an object's first field (the header), subtracted when
          /// a nested struct's leaves are spliced into its holder
          Header : int }

    /// The scalar facts a primitive type has BY BEING that type. This is the
    /// one place a name decides anything; everything else below is computed.
    /// `BoxKind` is the identity a boxed value carries — in the target design
    /// it is simply the descriptor's own `Cid` and this field disappears.
    type ScalarDesc =
        { Bytes : int; Signed : bool; Float : bool; BoxKind : int
          /// an enum rides an int but does NOT order as one — it compares
          /// structurally, the way the name table always said
          Enum : bool
          /// does it have an INLINE STORAGE form? `char` is a 4-byte signed
          /// scalar VALUE and still has none: a char field of a record is a
          /// uniform word. The two questions look like one and are not — a
          /// walker that loaded it as a raw i32 would compare a tagged word
          /// as a number.
          Stored : bool
          /// is it ARITHMETIC? `bool` and `char` ride an int and are not
          /// numbers — `%d` takes neither, and F# agrees.
          Numeric : bool }

    /// THE PRIMITIVE TYPES, by the names the language spells them with.
    ///
    /// One table, read by everything that needs to know what a primitive is —
    /// the printf checker in inference as much as the backend's storage,
    /// ordering and boxing decisions. It replaces a handful of hand-written
    /// name lists that had drifted apart: `%d` rejected `int32` and
    /// `unativeint` and `%f` rejected `double`, all three of which F# accepts,
    /// because the list in the format checker had never been told the
    /// spellings the rest of the compiler knows.
    ///
    /// ALIASES ARE THE SAME TYPE, not near-misses: int/int32, float/double,
    /// float32/single, and the native-width pair.
    /// THE TARGET'S POINTER WIDTH. `nativeint` is pointer-sized BY DEFINITION,
    /// so it is the one entry in the table below that is not a property of the
    /// language alone. Four unless a backend says otherwise, which is what
    /// wasm32 wants and what every reader assumed when it was a constant.
    let mutable targetWord = 4

    let primitiveOf (n : string) : ScalarDesc option =
        let mk bytes signed isFloat numeric stored boxKind =
            Some { Bytes = bytes; Signed = signed; Float = isFloat; BoxKind = boxKind
                   Enum = false; Stored = stored; Numeric = numeric }
        match n with
        | "int" | "int32" -> mk 4 true false true true 1
        | "uint32" -> mk 4 false false true true 8
        | "nativeint" -> mk targetWord true false true true 9
        | "unativeint" -> mk targetWord false false true true 9
        | "int16" -> mk 2 true false true true 6
        | "uint16" -> mk 2 false false true true 7
        | "sbyte" -> mk 1 true false true true 5
        | "byte" -> mk 1 false false true true 4
        | "int64" -> mk 8 true false true true 0
        | "uint64" -> mk 8 false false true true 0
        | "float" | "double" -> mk 8 true true true true 0
        | "float32" | "single" -> mk 4 true true true true 0
        // half floats have no inline storage form
        | "float16" -> mk 2 true true true false 0
        | "bool" -> mk 4 true false false true 2
        // a signed 4-byte VALUE with no inline storage form: a char field of a
        // record is a uniform word, not a raw i32
        | "char" -> mk 4 true false false false 3
        | _ -> None

    /// THE ordering class — what `compare` must do with a value of this type.
    /// COMPUTED from what the scalar is rather than listed per name, and the
    /// only source: `cmpKindOfName` now reads this instead of carrying its own
    /// table of names. Two derivations of one fact is how the others drifted.
    ///
    /// It reproduces that table exactly, INCLUDING the two cases that look
    /// like oversights and are not being changed here: a 4-byte float compares
    /// structurally rather than as a float (5, not 2), and an enum compares
    /// structurally rather than as its underlying int. Both are behaviour, and
    /// changing behaviour is not what unifying a source is for.
    /// HOW A SLOT IS LOADED — the width and signedness a walker must use to
    /// read a value of this type out of an inline layout. 0 means "not a
    /// scalar": one uniform word, which the walkers recurse into.
    ///
    /// Same rule as `cmpOf`: computed from what the scalar is, and the only
    /// source — `descKindOf` reads this rather than carrying its own table of
    /// names. The numbers are the runtime's existing encoding.
    let loadKindOf (s : ScalarDesc option) : int =
        match s with
        | None -> 0
        | Some s when not s.Stored -> 0
        | Some s ->
            if s.Float then (if s.Bytes = 8 then 3 else 6)
            elif s.Bytes = 8 then (if s.Signed then 4 else 5)
            elif s.Bytes = 2 then (if s.Signed then 7 else 8)
            elif s.Bytes = 1 then (if s.Signed then 9 else 10)
            else (if s.Signed then 1 else 2)

    let cmpOf (s : ScalarDesc) : int =
        if s.Enum then 5
        elif s.Float then (if s.Bytes = 8 then 2 else 5)
        elif s.Bytes = 8 then (if s.Signed then 3 else 4)
        elif s.Signed then 0
        else 1

    /// Derive the descriptor for a type. The ONLY place that answers "what
    /// does this type contain"; every pass reads the result instead of
    /// re-deciding. `fuel` bounds the splice of nested inline structs, which
    /// a self-referential layout would otherwise chase forever.
    let rec deriveWith (env : LayoutEnv) (scalar : string -> ScalarDesc option) (fuel : int) (name : string) : T =
        let base0 = opaque name
        match scalar name with
        | Some s ->
            { base0 with
                Size = s.Bytes; Align = s.Bytes
                ValSize = s.Bytes; ValAlign = s.Bytes
                Kind = (if s.Bytes > 4 then KWide else KScalar)
                ScalarKind = s.BoxKind; CmpKind = cmpOf s; LoadKind = loadKindOf (Some s)
                Cid = env.Cid name; Args = env.Args name }
        | None ->

        // a field contributes its own LEAVES when it is laid out inline, so a
        // walker never has to know that a struct field is several words. This
        // is the splice that the old field-index walk got wrong.
        // A field contributes its LEAVES only when it is held BY VALUE. Asking
        // "does this field's type have a flat layout" instead spliced a
        // POINTER field as though the pointee were inline — a holder grew the
        // pointee's offsets at its own, so the comparer read fields that are
        // not in the object and the ref map named slots that do not exist.
        // Caught by the FPP_TICHECK ref-map comparison; repro in the
        // structfieldeq suite.
        let rec slotsOf (fuel : int) (off : int) (ty : string) : Slot list =
            if fuel <= 0 then [ { Offset = off; Ty = ty } ]
            elif (env.ByValue ty).IsNone then [ { Offset = off; Ty = ty } ]
            else
                match env.Layout ty with
                | Some (m, _) when not (List.isEmpty m) ->
                    // the inner offsets are measured from the inner OBJECT, so
                    // they already include its header — splicing without
                    // subtracting it shifts every nested leaf by one header per
                    // level (V3's leaves landed at 16/24/32 where the real
                    // layout has 12/20/28)
                    m
                    |> List.map (fun (_, o, t) -> (o, t))
                    |> List.sortBy fst
                    |> List.collect (fun (o, t) -> slotsOf (fuel - 1) (off + o - env.Header) t)
                | _ -> [ { Offset = off; Ty = ty } ]

        let fieldsFrom (fs : (string * string) list) (lay : ((string * int * string) list * int) option) =
            match lay with
            | Some (m, _) ->
                m
                |> List.map (fun (_, o, t) -> (o, t))
                |> List.sortBy fst
                |> List.collect (fun (o, t) -> slotsOf fuel o t)
            // No inline layout: the uniform form, one WORD per field, each a
            // reference or a TAGGED scalar. The slot type is therefore "" — a
            // word — and NOT the field's declared type: an `int` field here is
            // a tagged word, not a raw i32, and a `float` field is a pointer to
            // a box. Naming the declared type would tell a walker to read eight
            // bytes of double out of a pointer.
            //
            // Offsets are OBJECT-relative like the inline ones. They were
            // payload-relative, which no reader had noticed only because
            // nothing read this branch yet.
            | None -> fs |> List.mapi (fun i _ -> { Offset = env.Header + 4 * i; Ty = "" })

        match env.UnionCases name with
        | Some cases ->
            { base0 with
                Kind = KUnion; ValSize = 4; ValAlign = 4
                Cid = env.Cid name; Args = env.Args name
                Cases = cases |> List.map (fun (cn, cfs) -> cn, fieldsFrom cfs (env.Layout cn)) }
        | None ->
            let lay = env.Layout name
            match env.FieldTypes name with
            | Some fs ->
                let size = (match lay with Some (_, sz) -> sz | None -> 4 * List.length fs)
                // BY VALUE or BY REFERENCE is the compiler's own answer, not a
                // guess from "does it have a flat layout" — that reading made
                // every pod-laid-out record look like a value type, and its
                // witness say 44 bytes where the ABI passes one word.
                let (kind, vs, va) =
                    match env.ByValue name with
                    | Some (bs, ba) -> (KStruct, bs, ba)
                    | None -> (KRecord, 4, 4)
                { base0 with
                    Size = size; Kind = kind; ValSize = vs; ValAlign = va
                    Inline = (match lay with Some _ -> true | None -> false)
                    Cid = env.Cid name; Args = env.Args name
                    Fields = fieldsFrom fs lay }
            | None ->
                // Nothing declared it and it is not a scalar. That is either a
                // type VARIABLE — genuinely unknown, and the conservative
                // ref-mask is the right answer — or a built-in REFERENCE type
                // (string, obj, an array, a closure): one traceable word, which
                // the value witness beside it has always known. Leaving those
                // opaque made the descriptor the LESS informed of the two.
                //
                // Deciding this from the name is not a representation choice
                // sneaking back in: it asks whether the name names a variable,
                // which is a syntactic property of the name itself.
                let isVar =
                    name = "" || name = "?" || name.StartsWith "#" || name.StartsWith "'"
                    || name.StartsWith "?"
                if isVar then { base0 with Cid = env.Cid name; Args = env.Args name }
                else
                    { base0 with
                        Size = 4; Align = 4; ValSize = 4; ValAlign = 4
                        Kind = KRef; CmpKind = 5
                        Cid = env.Cid name; Args = env.Args name }

    let derive (env : LayoutEnv) (scalar : string -> ScalarDesc option) (name : string) : T =
        deriveWith env scalar 8 name

    /// The leaf list for an AD-HOC layout — a union case's payload, a
    /// synthesized tuple — that has no type name to look up. Same splice as
    /// `derive` uses, exposed so no caller writes a second one: the descriptor
    /// the runtime walks and the field list the comparers walk have to be the
    /// SAME derivation or they drift, which is the whole disease.
    let fieldsOfLayout (env : LayoutEnv) (layout : (string * int * string) list) : Slot list =
        // A field contributes its LEAVES only when it is held BY VALUE. Asking
        // "does this field's type have a flat layout" instead spliced a
        // POINTER field as though the pointee were inline — a holder grew the
        // pointee's offsets at its own, so the comparer read fields that are
        // not in the object and the ref map named slots that do not exist.
        // Caught by the FPP_TICHECK ref-map comparison; repro in the
        // structfieldeq suite.
        let rec slotsOf (fuel : int) (off : int) (ty : string) : Slot list =
            if fuel <= 0 then [ { Offset = off; Ty = ty } ]
            elif (env.ByValue ty).IsNone then [ { Offset = off; Ty = ty } ]
            else
                match env.Layout ty with
                | Some (m, _) when not (List.isEmpty m) ->
                    m
                    |> List.map (fun (_, o, t) -> (o, t))
                    |> List.sortBy fst
                    |> List.collect (fun (o, t) -> slotsOf (fuel - 1) (off + o - env.Header) t)
                | _ -> [ { Offset = off; Ty = ty } ]
        layout
        |> List.map (fun (_, o, t) -> (o, t))
        |> List.sortBy fst
        |> List.collect (fun (o, t) -> slotsOf 8 o t)
