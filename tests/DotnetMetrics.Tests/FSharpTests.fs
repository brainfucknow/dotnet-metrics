module DotnetMetrics.Tests.FSharpTests

open Fuchu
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
            Check.equal f.Cyclomatic 6 "if, &&, elif, match of three clauses"
            Check.equal f.Cognitive 5 "if+&&, elif, match nested in else"
            Check.equal f.Nesting 2 ""
            Check.equal f.Params 2 ""
            Check.equal f.Name "Shop.Pricing.price" ""
        }
        test "local functions are helpers of their own" {
            let local = fsharp sample |> unitNamed "discount"
            Check.equal local.Kind "local-function" ""
            Check.equal local.Container "Shop.Pricing.price" ""
        }
        test "members and lambdas" {
            let total = fsharp sample |> unitNamed "Total"
            Check.equal total.Kind "method" ""
            Check.equal total.Cyclomatic 2 ""
            Check.equal total.Cognitive 2 "an if inside a lambda is nested"
            Check.equal total.Container "Shop.Pricing.Cart" ""
        }
        test "file facts" {
            let file = fsharp sample
            Check.contains file.Namespaces "Shop.Pricing" ""
            Check.equal file.Imports [ "System" ] ""
            Check.containsAll file.Declares [ "Pricing"; "Cart" ] ""
            Check.equal file.Loc.Cloc 1 ""
            Check.isTrue (unitNamed "unusedHelper" file).Private ""
        }
        test "lint findings" {
            let file = fsharp "module M\nlet f xs = if List.length xs = 0 then xs @ [ 1 ] else xs\nlet g acc = acc @ [ 1 ]\nlet h () = try () with _ -> ()\n"
            Check.equal (file.Lints |> List.map _.Rule |> List.sort) [ "empty-catch"; "length-for-empty"; "list-append-single"; "list-append-single" ] ""
        }
        test "a program file needs no module declaration" {
            let file = Core.analyzeSource "Program.fs" "open System\n\n[<EntryPoint>]\nlet main argv =\n    if argv.Length > 0 then 1 else 0\n"
            Check.equal (unitNamed "main" file).Cyclomatic 2 ""
        }
        test "a parse error is reported" {
            Check.throws (fun () -> fsharp "module M\nlet x = (" |> ignore) ""
        }
        test "ignore markers in F# comments" {
            let file = fsharp "module M\n\n// dotnet-metrics:ignore\nlet f x =\n    x + 1\n"
            Check.equal (file.Ignores |> List.map (fun m -> m.From, m.To, m.Rules)) [ 4, 5, None ] ""
        }
    ]
