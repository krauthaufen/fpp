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
          /// the HEAP form: what an allocated object of this type actually
          /// contains, in offset order. This is what tracing, equality, hash
          /// and compare walk, because it is what they are handed a pointer
          /// to. For an ordinary record that is ONE WORD PER FIELD — a float
          /// field is a pointer to a box, a [<Struct>] field a pointer to its
          /// object — which is NOT the same as the inline form below.
          Fields : Slot list
          /// the INLINE form: the same type laid out flat, a nested struct's
          /// leaves spliced in, used when it is embedded by value (a field of
          /// another struct, a POD array element, a by-value parameter).
          /// Empty when the type has no inline layout.
          ///
          /// THE TWO ARE DIFFERENT AND BOTH ARE REAL. `{ Ff : float; Pf : V3 }`
          /// is 2 words on the heap and 36 bytes inline. Conflating them is how
          /// stage 1 first derived it: the inline leaves were handed to walkers
          /// that were looking at a heap object.
          InlineFields : Slot list
          /// the generic arguments, so a body holding this descriptor can
          /// answer for its type parameters with nothing threaded to it
          Args : string list
          /// a union's cases share one cid, so the per-case field tables hang
          /// off the descriptor rather than off the object
          Cases : (string * Slot list) list }

    let opaque (n : string) : T =
        { Name = n; Size = 0; Align = 4; Kind = KOpaque; ScalarKind = 0; CmpKind = 5
          Cid = 0; Fields = []; InlineFields = []; Args = []; Cases = [] }

    /// The layout facts the derivation needs, supplied by whoever owns them.
    /// Passed in rather than reached for, so this module depends on LAYOUT and
    /// not on a backend.
    type Env =
        { /// field name -> (byte offset, type name), plus size, for a type laid
          /// out inline; None when the type has no inline layout
          Layout : string -> (System.Collections.Generic.IDictionary<string, int * string> * int) option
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
          Args : string -> string list }

    /// The scalar facts a primitive type has BY BEING that type. This is the
    /// one place a name decides anything; everything else below is computed.
    /// `BoxKind` is the identity a boxed value carries — in the target design
    /// it is simply the descriptor's own `Cid` and this field disappears.
    type ScalarDesc = { Bytes : int; Signed : bool; Float : bool; BoxKind : int }

    /// the ordering class, COMPUTED from what the scalar is rather than listed
    /// per name: signed words, unsigned words, floats, and the two 64-bit
    /// widths order differently, everything else compares structurally.
    let private cmpOf (s : ScalarDesc) : int =
        if s.Float then 2
        elif s.Bytes = 8 then (if s.Signed then 3 else 4)
        elif s.Signed then 0
        else 1

    /// Derive the descriptor for a type. The ONLY place that answers "what
    /// does this type contain"; every pass reads the result instead of
    /// re-deciding. `fuel` bounds the splice of nested inline structs, which
    /// a self-referential layout would otherwise chase forever.
    let rec deriveWith (env : Env) (scalar : string -> ScalarDesc option) (fuel : int) (name : string) : T =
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
                | Some (m, _) when m.Count > 0 ->
                    m
                    |> Seq.map (fun kv -> let (o, t) = kv.Value in (o, t))
                    |> Seq.sortBy fst
                    |> Seq.collect (fun (o, t) -> slotsOf (fuel - 1) (off + o) t)
                    |> List.ofSeq
                | _ -> [ { Offset = off; Ty = ty } ]

        let fieldsFrom (fs : (string * string) list) (lay : (System.Collections.Generic.IDictionary<string, int * string> * int) option) =
            match lay with
            | Some (m, _) ->
                m
                |> Seq.map (fun kv -> let (o, t) = kv.Value in (o, t))
                |> Seq.sortBy fst
                |> Seq.collect (fun (o, t) -> slotsOf fuel o t)
                |> List.ofSeq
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
                    // the HEAP object is one word per declared field
                    Size = 4 * List.length fs
                    Kind = KRecord
                    Cid = env.Cid name; Args = env.Args name
                    Fields = fs |> List.mapi (fun i (_, t) -> { Offset = 4 * i; Ty = t })
                    InlineFields = (match lay with Some _ -> fieldsFrom fs lay | None -> []) }
            | None -> { base0 with Cid = env.Cid name; Args = env.Args name }

    let derive (env : Env) (scalar : string -> ScalarDesc option) (name : string) : T =
        deriveWith env scalar 8 name
