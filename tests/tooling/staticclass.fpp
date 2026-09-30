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
printfn "%d %d | %d %d %d | %s" x.[0] x.[1] y.[0] y.[1] y.[2] z
