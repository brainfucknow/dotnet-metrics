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
        test "local functions inside values are helpers of their own" {
            let file = fsharp "module M\nlet value =\n    let helper a = if a > 0 then 1 elif a < 0 then 2 else 3\n    helper 3\n"
            let helper = unitNamed "helper" file
            Check.equal helper.Kind "local-function" ""
            Check.equal helper.Container "M.value" ""
            Check.equal helper.Cyclomatic 3 ""
            Check.equal file.Cyclomatic 3 "the helper's if and elif"
        }
        test "local functions in do blocks, class lets and member vals are helpers" {
            let file =
                fsharp "module M\ndo\n    let a x = if x then 1 else 2\n    a true |> ignore\ntype C() =\n    let v =\n        let b x = if x then 1 else 2\n        b true\n    member val P =\n        let c x = if x then 1 else 2\n        c true\n"
            for name in [ "a"; "b"; "c" ] do
                Check.equal (unitNamed name file).Cyclomatic 2 name
        }
        test "a property with a getter and a setter is one unit" {
            let file = fsharp "module M\ntype C() =\n    let mutable v = 0\n    member _.X\n        with get () = if v > 0 then v else 0\n        and set (n: int) = if n > 0 then v <- n\n"
            let xs = file.Functions |> List.filter (fun f -> f.SimpleName = "X")
            Check.equal xs.Length 1 ""
            Check.equal xs.Head.Kind "property" ""
            Check.equal xs.Head.Cyclomatic 3 "both accessors' ifs"
            Check.equal xs.Head.Line 4 ""
        }
        test "a function bound to a function or lambda is not nested" {
            let file = fsharp "module M\nlet f = function\n    | 1 -> \"a\"\n    | _ -> \"b\"\nlet g x =\n    match x with\n    | 1 -> \"a\"\n    | _ -> \"b\"\nlet h = fun x -> if x then 1 else 2\nlet k xs = xs |> List.map (fun x -> if x then 1 else 2)\n"
            for name in [ "f"; "g"; "h" ] do
                Check.equal (unitNamed name file).Cognitive 1 name
                Check.equal (unitNamed name file).Nesting 1 name
            Check.equal (unitNamed "k" file).Cognitive 2 "an if inside a lambda argument is still nested"
        }
        test "a lambda returned by a function or getter is still nested" {
            let file = fsharp "module M\nlet f a = fun x -> if x then a else 2\ntype C () =\n    member _.P with get () = fun x -> if x then 1 else 0\n"
            Check.equal (unitNamed "f" file).Cognitive 2 "a closure returned from a function"
            Check.equal (unitNamed "P" file).Cognitive 2 "a closure returned from a getter"
        }
        test "when guards on exception handlers are decisions" {
            let file = fsharp "module M\nlet f g =\n    try g ()\n    with\n    | :? System.ArgumentException when g () > 0 -> 1\n    | _ -> 0\n"
            Check.equal (unitNamed "f" file).Cyclomatic 4 "two handlers and a guard"
        }
        test "ignore markers in F# comments" {
            let file = fsharp "module M\n\n// dotnet-metrics:ignore\nlet f x =\n    x + 1\n"
            Check.equal (file.Ignores |> List.map (fun m -> m.From, m.To, m.Rules)) [ 4, 5, None ] ""
        }
    ]
