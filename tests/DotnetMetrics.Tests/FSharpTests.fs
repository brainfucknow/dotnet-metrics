module DotnetMetrics.Tests.FSharpTests

open Expecto
open DotnetMetrics
open DotnetMetrics.Tests.Support

let sample = """module Shop.Pricing

open System

let private unusedHelper x = x + 1

/// The rate for an order.
let price (qty: int) (vip: bool) =
    let discount rate = rate * 2.0
    if qty > 10 && vip then discount 0.1
    elif qty > 5 then 0.05
    else
        match qty with
        | 0 -> 0.0
        | 1 -> 0.01
        | _ -> 0.02

type Cart() =
    member this.Total(items: int list) = items |> List.sumBy (fun i -> if i > 0 then i else 0)
"""

[<Tests>]
let tests =
    testList "fsharp" [
        test "decisions and cognitive complexity" {
            let f = fsharp sample |> unitNamed "price"
            Expect.equal f.Cyclomatic 6 "if, &&, elif, match of three clauses"
            Expect.equal f.Cognitive 5 "if+&&, elif, match nested in else"
            Expect.equal f.Nesting 2 ""
            Expect.equal f.Params 2 ""
            Expect.equal f.Name "Shop.Pricing.price" ""
        }
        test "local functions are helpers of their own" {
            let local = fsharp sample |> unitNamed "discount"
            Expect.equal local.Kind "local-function" ""
            Expect.equal local.Container "Shop.Pricing.price" ""
        }
        test "members and lambdas" {
            let total = fsharp sample |> unitNamed "Total"
            Expect.equal total.Kind "method" ""
            Expect.equal total.Cyclomatic 2 ""
            Expect.equal total.Cognitive 2 "an if inside a lambda is nested"
            Expect.equal total.Container "Shop.Pricing.Cart" ""
        }
        test "file facts" {
            let file = fsharp sample
            Expect.contains file.Namespaces "Shop.Pricing" ""
            Expect.equal file.Imports [ "System" ] ""
            Expect.containsAll file.Declares [ "Pricing"; "Cart" ] ""
            Expect.equal file.Loc.Cloc 1 ""
            Expect.isTrue (unitNamed "unusedHelper" file).Private ""
        }
        test "lint findings" {
            let file = fsharp "module M\nlet f xs = if List.length xs = 0 then xs @ [ 1 ] else xs\nlet g acc = acc @ [ 1 ]\nlet h () = try () with _ -> ()\n"
            Expect.equal (file.Lints |> List.map _.Rule |> List.sort) [ "empty-catch"; "length-for-empty"; "list-append-single"; "list-append-single" ] ""
        }
        test "a program file needs no module declaration" {
            let file = Core.analyzeSource "Program.fs" "open System\n\n[<EntryPoint>]\nlet main argv =\n    if argv.Length > 0 then 1 else 0\n"
            Expect.equal (unitNamed "main" file).Cyclomatic 2 ""
        }
        test "a parse error is reported" {
            Expect.throws (fun () -> fsharp "module M\nlet x = (" |> ignore) ""
        }
        test "ignore markers in F# comments" {
            let file = fsharp "module M\n\n// dotnet-metrics:ignore\nlet f x =\n    x + 1\n"
            Expect.equal (file.Ignores |> List.map (fun m -> m.From, m.To, m.Rules)) [ 4, 5, None ] ""
        }
    ]
