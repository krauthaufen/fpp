namespace Fpp.Backend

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
          Size : int
          Align : int
          Kind : TyKind
          /// the box class id contribution — 0 when this is not a boxable scalar
          ScalarKind : int
          /// the ordering class: what `compare` must do with it
          CmpKind : int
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
    // The first five words deliberately mirror today's 20-byte value witness
    // (size, align, refMask, cmpKind, tyId). A witness pointer can then BECOME
    // a descriptor pointer without moving the runtime's existing reads — that
    // is stage 2 of the plan, and this layout is what makes it a rename rather
    // than a migration. Nothing reads the refMask word through a descriptor
    // yet.
    // ---------------------------------------------------------------------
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
    let TI_WORDS = 13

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
        { Name = n; Size = 0; Align = 4; Kind = KOpaque; ScalarKind = 0; CmpKind = 5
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
          Enum : bool }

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
                Kind = (if s.Bytes > 4 then KWide else KScalar)
                ScalarKind = s.BoxKind; CmpKind = cmpOf s
                Cid = env.Cid name; Args = env.Args name }
        | None ->

        // a field contributes its own LEAVES when it is laid out inline, so a
        // walker never has to know that a struct field is several words. This
        // is the splice that the old field-index walk got wrong.
        let rec slotsOf (fuel : int) (off : int) (ty : string) : Slot list =
            if fuel <= 0 then [ { Offset = off; Ty = ty } ]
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
            // no inline layout: the uniform form, one WORD per field, each a
            // reference or a tagged scalar
            | None -> fs |> List.mapi (fun i (_, t) -> { Offset = 4 * i; Ty = t })

        match env.UnionCases name with
        | Some cases ->
            { base0 with
                Kind = KUnion; Cid = env.Cid name; Args = env.Args name
                Cases = cases |> List.map (fun (cn, cfs) -> cn, fieldsFrom cfs (env.Layout cn)) }
        | None ->
            let lay = env.Layout name
            match env.FieldTypes name with
            | Some fs ->
                { base0 with
                    Size = (match lay with Some (_, sz) -> sz | None -> 4 * List.length fs)
                    Kind = (match lay with Some _ -> KStruct | None -> KRecord)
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
                        Size = 4; Align = 4; Kind = KRef; CmpKind = 5
                        Cid = env.Cid name; Args = env.Args name }

    let derive (env : LayoutEnv) (scalar : string -> ScalarDesc option) (name : string) : T =
        deriveWith env scalar 8 name

    /// The leaf list for an AD-HOC layout — a union case's payload, a
    /// synthesized tuple — that has no type name to look up. Same splice as
    /// `derive` uses, exposed so no caller writes a second one: the descriptor
    /// the runtime walks and the field list the comparers walk have to be the
    /// SAME derivation or they drift, which is the whole disease.
    let fieldsOfLayout (env : LayoutEnv) (layout : (string * int * string) list) : Slot list =
        let rec slotsOf (fuel : int) (off : int) (ty : string) : Slot list =
            if fuel <= 0 then [ { Offset = off; Ty = ty } ]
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
