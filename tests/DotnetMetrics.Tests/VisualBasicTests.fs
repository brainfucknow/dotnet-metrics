module DotnetMetrics.Tests.VisualBasicTests

open Expecto
open DotnetMetrics
open DotnetMetrics.Tests.Support

let vb (source: string) = Core.analyzeSource "Sample.vb" source

let sample = """Imports Shop.Billing

Namespace Shop.Orders
    Public Class OrderService
        ' a comment line
        Public Function Classify(x As Integer, flag As Boolean) As Integer
            If x > 10 AndAlso flag Then
                Return 1
            ElseIf x > 5 Then
                For i = 0 To x
                    If i = 3 Then Return 2
                Next
            End If
            Select Case x
                Case 0
                    Return 0
                Case 1
                    Return 1
                Case Else
                    Return 3
            End Select
        End Function

        Private Function Unused() As Integer
            Return 42
        End Function

        Private _name As String

        Public Property Name As String
            Get
                Return If(_name, "none")
            End Get
            Set(value As String)
                _name = value
            End Set
        End Property
    End Class
End Namespace
"""

let lintSample = """Imports System
Class C
    Async Sub Fire()
    End Sub
    Sub Run(items As Integer())
        Try
            Run(items)
        Catch ex As Exception
        End Try
        Try
            Run(items)
        Catch ex As Exception
            Throw ex
        End Try
        If items.Count() > 0 Then GC.Collect()
        Dim s = ""
        For Each i In items
            s &= "x"
        Next
    End Sub
End Class
"""

[<Tests>]
let tests =
    testList "visual basic" [
        test "decisions and cognitive complexity" {
            let f = vb sample |> unitNamed "Classify"
            Expect.equal f.Cyclomatic 8 "If, AndAlso, ElseIf, For, If, two cases other than Case Else"
            Expect.equal f.Cognitive 9 "If+AndAlso, ElseIf, For nested 1, If nested 2, Select Case"
            Expect.equal f.Nesting 3 ""
            Expect.equal f.Params 2 ""
            Expect.equal f.Name "OrderService.Classify" ""
            Expect.equal (f.Line, f.EndLine) (6, 22) ""
        }
        test "properties are units" {
            let p = vb sample |> unitNamed "Name"
            Expect.equal p.Kind "property" ""
            Expect.equal p.Cyclomatic 2 "If(a, b) is a decision"
        }
        test "file facts" {
            let file = vb sample
            Expect.equal file.Language "vb" ""
            Expect.equal file.Namespaces [ "Shop.Orders" ] ""
            Expect.equal file.Imports [ "Shop.Billing" ] ""
            Expect.equal file.Declares [ "OrderService" ] ""
            Expect.equal file.Loc.Cloc 1 ""
            Expect.isTrue (unitNamed "Unused" file).Private ""
            Expect.isFalse (unitNamed "Classify" file).Private "members are Public by default"
        }
        test "lint findings" {
            let rules = (vb lintSample).Lints |> List.map _.Rule |> List.sort
            Expect.equal rules [ "async-void"; "count-for-any"; "empty-catch"; "gc-collect"; "rethrow-caught"; "string-concat-in-loop" ] ""
        }
        test "tests and event handlers" {
            let file = vb "Class T\n    <Fact> Public Sub Works()\n    End Sub\n    Private Sub OnClick(sender As Object, e As EventArgs) Handles Button1.Click\n    End Sub\nEnd Class\n"
            Expect.equal (unitNamed "Works" file).Kind "test" ""
            Expect.isTrue (unitNamed "OnClick" file).Pinned "a handler is called by its event"
        }
        test "ignore markers in VB comments" {
            let file = vb "Class A\n    ' dotnet-metrics:ignore cyclomatic\n    Sub M()\n    End Sub\nEnd Class\n"
            Expect.equal (file.Ignores |> List.map (fun m -> m.From, m.To, m.Rules)) [ 3, 4, Some (set [ "cyclomatic" ]) ] ""
        }
        test "same shape as other names compresses alike" {
            let a = vb "Class A\n    Function F(x As Integer) As Integer\n        Dim y = x + 1\n        Return y * 2\n    End Function\nEnd Class\n" |> unitNamed "F"
            let b = vb "Class B\n    Function G(q As Integer) As Integer\n        Dim w = q + 1\n        Return w * 2\n    End Function\nEnd Class\n" |> unitNamed "G"
            Expect.equal a.Tokens b.Tokens ""
        }
        test "VB names match whatever their case" {
            let source = "Class A\n    Private Function Helper() As Integer\n        Return 1\n    End Function\n    Private Function Stale() As Integer\n        Return 2\n    End Function\n    Public Function Run() As Integer\n        Return HELPER()\n    End Function\nEnd Class\n"
            let r = Core.analyzeFiles [ "A.vb", source ] Core.defaultOptions
            Expect.equal (r.Cleanup.UnusedPrivate |> List.map _.Name) [ "A.Stale" ] "HELPER() calls Helper"
            let helper = r.Files.Head |> unitNamed "Helper"
            Expect.equal helper.FanIn (Some 1) ""
        }
        test "C# names still match only as written" {
            let source = "class A\n{\n    private int Helper() => 1;\n    public int Run() => helper();\n}\n"
            let r = Core.analyzeFiles [ "A.cs", source ] Core.defaultOptions
            Expect.equal (r.Cleanup.UnusedPrivate |> List.map _.Name) [ "A.Helper" ] "helper() is another name in C#"
        }
        test "VB code calls into C# whatever the case" {
            let r =
                Core.analyzeFiles
                    [ "Tax.cs", "namespace Shop;\npublic static class Tax { public static decimal Apply(decimal n) => n; }"
                      "Invoice.vb", "Imports shop\nNamespace Billing\n    Public Class Invoice\n        Public Function Total(n As Decimal) As Decimal\n            Return TAX.apply(n)\n        End Function\n    End Class\nEnd Namespace\n" ]
                    Core.defaultOptions
            Expect.equal r.Edges [ "Invoice.vb", "Tax.cs" ] "Imports shop reaches namespace Shop"
            let apply = r.Files |> List.find (fun f -> f.Path = "Tax.cs") |> unitNamed "Apply"
            Expect.equal apply.FanIn (Some 1) ""
            Expect.equal (r.Cleanup.UnusedPublic |> List.map _.Name) [ "Invoice.Total" ] "apply counts as a use of Apply; nothing calls Total"
        }
        test "a project mixing VB and C# couples across languages" {
            let r =
                Core.analyzeFiles
                    [ "Tax.cs", "namespace Shop;\npublic static class Tax { public static decimal Apply(decimal n) => n; }"
                      "Invoice.vb", "Namespace Shop\n    Public Class Invoice\n        Public Function Total(n As Decimal) As Decimal\n            Return Tax.Apply(n)\n        End Function\n    End Class\nEnd Namespace\n" ]
                    Core.defaultOptions
            Expect.equal r.Edges [ "Invoice.vb", "Tax.cs" ] ""
            let apply = r.Files |> List.find (fun f -> f.Path = "Tax.cs") |> unitNamed "Apply"
            Expect.equal apply.FanIn (Some 1) ""
        }
    ]
