module DotnetMetrics.Tests.ProjectTests

open Expecto
open DotnetMetrics
open DotnetMetrics.Tests.Support

let private files =
    [ "src/Billing/Invoice.cs",
      """namespace Shop.Billing;
public class Invoice
{
    public decimal Total(decimal net) => Tax.Apply(net);
    private void Orphan() { }
}
"""
      "src/Billing/Tax.cs",
      """namespace Shop.Billing;
public static class Tax
{
    public static decimal Apply(decimal net) => net * 1.25m;
}
"""
      "src/Orders/Order.cs",
      """namespace Shop.Orders;
using Shop.Billing;
public class Order
{
    public decimal Charge(Invoice invoice) => invoice.Total(10m);
}
"""
      "tests/Shop.Tests/OrderTests.cs",
      """namespace Shop.Tests;
public class OrderTests
{
    [Fact] public void Charges() { new Order().Charge(new Invoice()); }
}
""" ]

let private analyze opts = Core.analyzeFiles files { Core.defaultOptions with Root = "." } |> fun r -> if opts then r else r

[<Tests>]
let tests =
    testList "project" [
        test "coupling follows the types a file names" {
            let r = analyze true
            Expect.containsAll r.Edges [ "src/Billing/Invoice.cs", "src/Billing/Tax.cs"; "src/Orders/Order.cs", "src/Billing/Invoice.cs" ] ""
            let order = r.Files |> List.find (fun f -> f.Path = "src/Orders/Order.cs")
            Expect.equal (order.EfferentCoupling, order.InstabilityBand) (1, "unstable") ""
        }
        test "the call graph resolves by name and container" {
            let r = analyze true
            let apply = r.Files |> List.find (fun f -> f.Path = "src/Billing/Tax.cs") |> unitNamed "Apply"
            Expect.equal (apply.FanIn, apply.Reach) (Some 1, Some 2) "Total calls it, and Charge calls Total"
        }
        test "tests are measured but never queued or unused" {
            let r = analyze true
            let tests = r.Files |> List.find (fun f -> f.Path.StartsWith "tests/")
            Expect.isTrue tests.Test ""
            Expect.equal (r.Cleanup.UnusedPrivate |> List.map _.Name) [ "Invoice.Orphan" ] ""
            Expect.isEmpty r.Cleanup.UnusedPublic "Charge is called from the tests"
        }
        test "the queue and its ignore markers" {
            let source = "class A\n{\n    // dotnet-metrics:ignore params\n    void M(int a, int b, int c, int d, int e) { }\n    void N(int a, int b, int c, int d, int e) { }\n}\n"
            let r = Core.analyzeFiles [ "A.cs", source ] Core.defaultOptions
            Expect.equal (r.Queue |> List.map _.Name) [ "A.N" ] "M's params violation is ignored"
            let r = Core.analyzeFiles [ "A.cs", source.Replace ("ignore params", "ignore lines") ] Core.defaultOptions
            Expect.contains (r.Lints |> List.map _.Rule) "redundant-ignore" "a marker that covers nothing"
        }
        test "thresholds come from the options" {
            let r = Core.analyzeFiles files { Core.defaultOptions with Thresholds = Map [ "params", Map [ "warning", 0.0 ] ] }
            Expect.isNonEmpty r.Queue ""
            Expect.equal (Thresholds.get r.Thresholds "params" "warning") 0.0 ""
        }
        test "an unreadable file is listed, not fatal" {
            let r = Core.analyzeFiles [ "Bad.fs", "module M\nlet x = ("; "Good.cs", "class G { }" ] Core.defaultOptions
            Expect.equal (r.Errors |> List.map _.Path) [ "Bad.fs" ] ""
            Expect.equal r.Summary.Files 1 ""
        }
    ]
