module Fpp.Tests.LowerTests

open Expecto
open Fpp
open Fpp.Analysis.Types
open Fpp.Core.Ir

let private lowerSrc (src : string) : LowerResult * Workspace =
    let ws = Workspace()
    ws.SetFileText "t.fpp" src
    ws.LowerFile "t.fpp", ws

let private lintSrc (src : string) : LowerResult * string list =
    let r, _ = lowerSrc src
    r, Fpp.Core.Lint.lint r.Decls

[<Tests>]
let lowerTests =
    testList "core lowering" [
        test "record constructors emit selected function bodies" {
            let src = "module Probe\n[<Struct>]\ntype V =\n    { X : int; Y : int }\n    new(x : int, y : int) = { X=x; Y=y }\n    new(x : int) = V(x, x)\nlet first = V(1, 2)\nlet second = V(3)\n"
            let r, errs = lintSrc src
            Expect.isEmpty r.Notes "both overloads lower"
            Expect.isEmpty errs ("constructors are bound: " + String.concat "; " errs)
            let constructors = r.Decls |> List.choose (function DLet(_,v,_,_) when v.Name="V" || v.Name="new" -> Some v | _ -> None)
            Expect.isGreaterThanOrEqual constructors.Length 2 "record constructor functions were emitted"
        }
        test "factorial lowers completely and lint-clean" {
            let src = "let rec fact n =\n    if n <= 1 then 1\n    else n * fact (n - 1)\nlet answer = fact 5\n"
            let r, errs = lintSrc src
            Expect.isEmpty r.Notes "everything lowerable"
            Expect.isEmpty errs "lint clean"
            let printed = r.Decls |> List.map printDecl |> String.concat "\n"
            Expect.stringContains printed "let rec fact" "rec binding survives"
            Expect.stringContains printed "(* n (fact (- n 1)))" "arithmetic structure"
        }
        test "match, cons and DUs lower with constructor schemes" {
            let src = "type Shape =\n    | Dot\n    | Box of int\nlet rec count xs =\n    match xs with\n    | Dot :: t -> 1 + count t\n    | Box n :: t -> n + count t\n    | [] -> 0\n"
            let r, errs = lintSrc src
            Expect.isEmpty r.Notes "everything lowerable"
            Expect.isEmpty errs "lint clean"
            let hasUnion = r.Decls |> List.exists (fun d -> match d with DUnion ("Shape", _, [ ("Dot", 0); ("Box", 1) ]) -> true | _ -> false)
            Expect.isTrue hasUnion "union declaration lowered"
        }
        test "options, lambdas, pipelines" {
            let src = "let map f o =\n    match o with\n    | Some v -> Some (f v)\n    | None -> None\nlet r = Some 3 |> map (fun x -> x + 1)\n"
            let r, errs = lintSrc src
            Expect.isEmpty r.Notes "everything lowerable"
            Expect.isEmpty errs "lint clean"
        }
        test "records lower with fields" {
            let src = "type P =\n    { X : int\n      Y : int }\nlet p = { X = 1; Y = 2 }\nlet s = p.X + p.Y\n"
            let r, errs = lintSrc src
            Expect.isEmpty r.Notes "everything lowerable"
            Expect.isEmpty errs "lint clean"
            let hasRecord = r.Decls |> List.exists (fun d -> match d with DRecord ("P", _, [ ("X", _); ("Y", _) ], _) -> true | _ -> false)
            Expect.isTrue hasRecord "record declaration lowered"
        }
        test "a qualified record label names the field, not the qualifier" {
            let src = "type P =\n    { MPath : string\n      MName : string }\nlet p = { P.MPath = \"a\"; MName = \"b\" }\n"
            let r, errs = lintSrc src
            Expect.isEmpty r.Notes "everything lowerable"
            Expect.isEmpty errs "lint clean"
            let printed = r.Decls |> List.map printDecl |> String.concat "\n"
            Expect.stringContains printed "{P| MPath = " "label is MPath and the owner resolved"
        }
        test "blocks become nested lets" {
            let src = "let f x =\n    let y = x + 1\n    let z = y * 2\n    z - x\n"
            let r, errs = lintSrc src
            Expect.isEmpty r.Notes "everything lowerable"
            Expect.isEmpty errs "lint clean"
            let printed = r.Decls |> List.map printDecl |> String.concat "\n"
            Expect.stringContains printed "(let y =" "let-in chain"
        }
        test "out-of-subset constructs produce notes, not failures" {
            // a `base` access outside a member is out of subset: lowering NOTES
            // it (soft) rather than throwing. (A `for` loop USED to sit here but
            // now lowers into the subset — see "for loops lower into the subset".)
            let src = "let f () =\n    base.ToString ()\n"
            let r, _ = lowerSrc src
            Expect.isNonEmpty r.Notes "out-of-subset construct noted, not a failure"
        }
        test "for loops lower into the subset" {
            let src = "let f xs =\n    for x in xs do\n        ignore x\n    0\n"
            let r, _ = lowerSrc src
            Expect.isEmpty r.Notes "for loop lowers with no note"
        }
        test "lint catches deliberately broken core" {
            let bad =
                [ DLet (false,
                        { Path = "t"; Offset = 0; Name = "bad" },
                        mono (TCon ("int", [])),
                        EPrim ("+", [ ELit (LInt "1"); ELit (LString "\"two\"") ])) ]
            Expect.isNonEmpty (Fpp.Core.Lint.lint bad) "int + string rejected"
        }
        test "lint catches wrong declared scheme" {
            let bad =
                [ DLet (false,
                        { Path = "t"; Offset = 0; Name = "bad" },
                        mono (TCon ("string", [])),
                        ELit (LInt "1")) ]
            Expect.isNonEmpty (Fpp.Core.Lint.lint bad) "declared string, body int"
        }
    ]

[<Tests>]
let lowerSelfTests =
    testList "lowering self-application" [
        test "lowers the whole compiler without crashing, reports coverage" {
            let root = System.IO.Path.GetFullPath (__SOURCE_DIRECTORY__ + "/../..")
            let orderedFiles (projDir : string) =
                let proj = System.IO.Directory.GetFiles(root + "/" + projDir, "*.fsproj") |> Array.head
                System.IO.File.ReadAllLines proj
                |> Array.choose (fun line ->
                    let m = System.Text.RegularExpressions.Regex.Match(line, "Compile Include=\"(.+?)\"")
                    if m.Success then Some (root + "/" + projDir + "/" + m.Groups.[1].Value.Replace('\\', '/')) else None)
                |> Array.toList
            let files = orderedFiles "src/Fpp.Compiler"
            let ws = Workspace()
            for f in files do ws.SetFileText f (System.IO.File.ReadAllText f)
            let mutable decls = 0
            let mutable notes = 0
            let mutable lintErrs = 0
            for f in files do
                let r = ws.LowerFile f
                decls <- decls + r.Decls.Length
                notes <- notes + r.Notes.Length
                lintErrs <- lintErrs + (Fpp.Core.Lint.lint r.Decls |> List.length)
            Expect.isGreaterThan decls 80 "substantial core output"
            // the compiler uses classes/CEs/loops — notes expected, crashes not
            Expect.equal lintErrs 0 "lint-clean on everything that lowered"
        }
    ]
