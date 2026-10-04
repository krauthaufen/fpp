// AN ARRAY SEEN AS A SEQ hands out its elements through the built-in array
// iterator, whose `Current` read one uniform word at `4 * index`. That is
// right for an array of references and nothing else: a float, float32, int64
// or byte array, and a `[<Struct>]` record array, are PACKED — so a float's
// bits came back as a pointer (a trap at 0x3f800004 for 1.0f), an int64 as 0,
// a byte as four neighbours glued together, and a struct's first field as an
// object. A direct `for x in arr` was always right (it knows the element
// type); only the seq view went wrong, which is every Seq function, every
// generic `seq<'a>` parameter, and an explicit GetEnumerator.
//
// `Current$<T>` names the element type at the call, and the packed array that
// yields a T is read exactly as `arr.[i]` is. The answers below are fsi's.
module Core_seqpackedarrays

let mutable ntests = 0
let mutable failures = 0
let eq (name : string) (got : string) (want : string) : unit =
    ntests <- ntests + 1
    if got <> want then
        failures <- failures + 1
        printfn "NO: %s got %s want %s" name got want

[<Struct>]
type V3 = { X : float32; Y : float32; Z : float32 }
[<Struct>]
type Tagged = { Name : string; Key : int }
[<Struct>]
type Pt = { A : float; B : float }
[<Struct>]
type Box2 = { Min : Pt; Max : Pt }

let floats = [| 1.5; 2.5; 3.5 |]
let singles = [| 1.5f; 2.5f; 3.5f |]
let longs = [| 10L; 20L; 3000000000L |]
let bytes = [| 1uy; 2uy; 255uy |]
let ints = [| 4; -5; 6 |]
let v3s = [| { X = 1.0f; Y = 2.0f; Z = 3.0f }; { X = 4.0f; Y = 5.0f; Z = 6.0f } |]
let tagged = [| { Name = "a"; Key = 1 }; { Name = "bb"; Key = 2 } |]
let boxes = [| { Min = { A = 1.0; B = 2.0 }; Max = { A = 3.0; B = 4.0 } }
               { Min = { A = 5.0; B = 6.0 }; Max = { A = 7.0; B = 8.0 } } |]

let copy (source : seq<'a>) : 'a[] = Seq.toArray source
let listOf (source : seq<'a>) : 'a list = [ for x in source -> x ]

// every element kind through Seq.toArray, a generic parameter and a for-in
eq "float toArray" (sprintf "%A" (Seq.toArray floats)) "[|1.5; 2.5; 3.5|]"
eq "float sum" (string (Seq.sum floats)) "7.5"
eq "float32 copy" (string (copy singles).[2]) "3.5"
eq "int64 list" (sprintf "%A" (listOf longs)) "[10L; 20L; 3000000000L]"
eq "int64 max" (string (Seq.max longs)) "3000000000"
eq "byte list" (sprintf "%A" (List.ofSeq bytes)) "[1uy; 2uy; 255uy]"
eq "int fold" (string (Seq.fold (+) 0 ints)) "5"
eq "struct copy" (string (copy v3s).[1].Z) "6"
eq "struct map" (sprintf "%A" (v3s |> Seq.map (fun v -> v.X + v.Y + v.Z) |> List.ofSeq)) "[6.0f; 15.0f]"
eq "struct refs" (tagged |> Seq.map (fun t -> t.Name + string t.Key) |> String.concat ",") "a1,bb2"
eq "nested struct" (sprintf "%A" (boxes |> Seq.map (fun b -> b.Max.B - b.Min.A) |> List.ofSeq)) "[3.0; 3.0]"
eq "struct head" (string (Seq.head tagged).Name) "a"
eq "zip" (sprintf "%A" (Seq.zip floats longs |> List.ofSeq)) "[(1.5, 10L); (2.5, 20L); (3.5, 3000000000L)]"

// the explicit protocol, and a for-in over a seq-typed binding
let mutable acc = 0.0
let e = (floats :> seq<float>).GetEnumerator ()
while e.MoveNext () do acc <- acc + e.Current
eq "enumerator" (string acc) "7.5"
let s : seq<V3> = v3s
let mutable zs = 0.0f
for v in s do zs <- zs + v.Z
eq "for over seq" (string zs) "9"

// allocation between reads: the element objects must survive collections
let mutable keep : Tagged list = []
for round in 1 .. 30000 do
    for t in (tagged :> seq<Tagged>) do
        keep <- { Name = t.Name + string round; Key = t.Key } :: keep
    if List.length keep > 100 then keep <- []
eq "under churn" (sprintf "%d" (Seq.sumBy (fun t -> t.Key) tagged)) "3"

printfn "DONE tests=%d failures=%d" ntests failures
