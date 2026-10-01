module StaticClass
// A CONSTRAINED GENERIC STATIC whose body reaches a DERIVED instance
// (`Pack<'a[]>` from `when Pack<'a>`). Its stamped clone is right; the
// CANONICAL copy names `$class:Pack:pack:$ref`, an instance nothing can
// supply, and it was kept alive only because its class — `Api`, with no
// constructor — rooted every member unconditionally. `--strict` then
// rejected the program for a stub nothing calls. Static members are no
// longer rooted by their class (the `$staticmember` note).
class Pack<'a>
    static pack : 'a[] -> int list
instance Pack<int>
    static pack a = [a.Length]
instance Pack<'a[]> when Pack<'a>
    static pack a =
        if a.Length = 0 then [0]
        else a.Length :: Pack.pack a.[0]
type Api =
    static member Value (x : 'a[][]) : int list when Pack<'a> = Pack.pack x
let x = Api.Value [| [| 1; 2 |]; [| 3; 4 |] |]
let y = Api.Value [| [| [| 5 |] |] |]

// the same through a static EXTENSION on another module's type
type Data = I of int | Items of Data list | Fields of (string * Data) list
class Element<'a>
    static encode : 'a -> Data
instance Element<int>
    static encode v = I v
instance Element<'a[]> when Element<'a>
    static encode v = Items (Array.toList (Array.map (fun (e : 'a) -> Element.encode e) v))
type Payload<'a> = { data : 'a; count : int }
instance Element<Payload<'a>> when Element<'a>
    static encode v = Fields [ "data", Element.encode v.data; "count", I v.count ]
type Sink =
    static member Put (name : string, v : int) = name
type Sink with
    static member Put (name : string, v : Payload<'a>) : string when Element<'a> =
        match Element.encode v with
        | Fields [ (_, Items [ I n ]); (_, I c) ] -> name + ":" + string n + "/" + string c
        | _ -> "bad"
let z = Sink.Put ("p", { data = [| 7 |]; count = 1 })
// the class' CONTEXT and TYPE VARIABLES reach its constructor `let`s: typed
// in a fresh scope, `'d` below was a new variable and the dispatch "open"
type N2 = | N2Tag
type N3 = | N3Tag
class Dimension<'d>
    static count : 'd -> int
instance Dimension<N2>
    static count _ = 2
instance Dimension<N3>
    static count _ = 3
type Fixed<'d, 'a when Dimension<'d>>(value : 'a) =
    let size = Dimension.count (Unchecked.defaultof<'d>)
    member x.Length = size
    member x.Value = value
    new() = Fixed(Unchecked.defaultof<'a>)
let two = Fixed<N2, uint32>(4294967295u)
let twoDefault = Fixed<N2, uint32>()
// an explicit type argument on a constrained STATIC: `V3<int>.ZeroV`
// stamped `$obj$int` (Zero at obj, a stub) — the member's own variable in
// `unit -> V3<'b>` is the type's parameter
[<Struct>]
type Vz<'a> =
    { X : 'a; Y : 'a }
    static member ZeroV when Num<'a> = { X = Zero; Y = Zero }
let vz = Vz<int>.ZeroV
let three = Fixed<N3, uint32>(17u)
printfn "%d %d | %d %d %d | %s | %d %d %d | %d | %d %d" x.[0] x.[1] y.[0] y.[1] y.[2] z two.Length three.Length two.Value twoDefault.Length vz.X vz.Y
