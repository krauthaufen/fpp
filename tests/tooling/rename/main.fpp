module Main
open Geo

let p1 = shift origin 2.0
let shapes = [ Circle (p1, 1.0); Rect (origin, { X = 2.0; Y = 3.0 }) ]
let total = shapes |> List.sumBy area
let d = Disk(p1, 2.0)
let a = (d :> IArea).Area ()
let label = Helpers.describe d
let doubled = Helpers.twice total
let rec countdown (n : int) : int = if n = 0 then 0 else countdown (n - 1)
printfn "%g %g %s %g %d %g" total a label doubled (countdown 3) p1.X
printfn "%s %g" d.Name d.Radius
