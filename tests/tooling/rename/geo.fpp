module Geo

type Point = { X : float; Y : float }

type Shape =
    | Circle of Point * float
    | Rect of Point * Point

type IArea =
    abstract Area : unit -> float

type Named(name : string) =
    member this.Name = name
    abstract Describe : unit -> string
    default this.Describe () = "named " + this.Name

type Disk(center : Point, radius : float) =
    inherit Named("disk")
    member this.Radius = radius
    override this.Describe () = "disk r=" + string this.Radius
    interface IArea with
        member this.Area () = 3.0 * radius * radius

let origin = { X = 0.0; Y = 0.0 }

let shift (p : Point) (dx : float) : Point = { p with X = p.X + dx }

let area (s : Shape) : float =
    match s with
    | Circle (_, r) -> 3.0 * r * r
    | Rect (a, b) -> (b.X - a.X) * (b.Y - a.Y)

module Helpers =
    let twice (x : float) = x * 2.0
    let describe (n : Named) = n.Describe ()
