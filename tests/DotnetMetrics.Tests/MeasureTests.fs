module DotnetMetrics.Tests.MeasureTests

open Fuchu
open DotnetMetrics
open DotnetMetrics.Tests.Support

let private close a b = abs (a - b) < 1e-9

[<Tests>]
let tests =
    testList "measures" [
        testList "cyclomatic" [
            test "one plus the decisions" { Check.equal (Cyclomatic.complexity [ "if"; "&&" ]) 3 "" }
            test "a file sums its functions and its own branches" { Check.equal (Cyclomatic.fileComplexity [ "if" ] [ 2; 3 ]) 6 "" }
        ]
        testList "cognitive" [
            test "an if adds one plus its depth" { Check.equal (Cognitive.complexity (If (Leaf, If (Leaf, Leaf, Leaf), Leaf))) 3 "" }
            test "else-if is a flat one" { Check.equal (Cognitive.complexity (If (Leaf, Leaf, Else (If (Leaf, Leaf, Leaf))))) 2 "" }
            test "a closure nests what it holds" { Check.equal (Cognitive.complexity (Deep (Nest Leaf))) 2 "" }
            test "a logical run is flat" { Check.equal (Cognitive.complexity (Nest (Flat Leaf))) 2 "" }
            test "nesting counts levels" { Check.equal (Cognitive.maxNesting (Nest (If (Leaf, Nest Leaf, Leaf)))) 3 "" }
            testProperty "sequence keeps the sum" <| fun (n: byte) ->
                let flows = List.replicate (int n % 20) (Nest Leaf)
                Cognitive.complexity (Cognitive.sequence flows) = List.length flows
        ]
        testList "halstead" [
            test "counts distinct and total" {
                let h = Halstead.calculate [ "="; "+"; "=" ] [ "a"; "b"; "a" ]
                Check.equal (h.N1Distinct, h.N2Distinct, h.N1, h.N2) (2, 2, 3, 3) ""
                Check.isTrue (close h.Volume (6.0 * 2.0)) "volume is N log2 n"
                Check.isTrue (close h.Difficulty 1.5) "difficulty is n1/2 * N2/n2"
            }
            test "nothing to measure is zero" { Check.equal (Halstead.calculate [] []).Volume 0.0 "" }
            test "average skips empty scopes" {
                let full = Halstead.calculate [ "+" ] [ "a"; "b" ]
                Check.equal (Halstead.average [ full; Halstead.empty ]).Volume full.Volume ""
            }
        ]
        testList "maintainability" [
            test "undefined without volume or lines" {
                Check.isNone (Maintainability.index 0.0 1.0 10.0 0.0) ""
                Check.isNone (Maintainability.index 10.0 1.0 0.0 0.0) ""
            }
            testProperty "is the formula, clamped at zero" <| fun (v: FsCheck.PositiveInt) (g: FsCheck.PositiveInt) (l: FsCheck.PositiveInt) ->
                let V, G, L = float v.Get, float g.Get, float l.Get
                let expected = max ((171.0 - 5.2 * log V - 0.23 * G - 16.2 * log L) * 100.0 / 171.0) 0.0
                close (Maintainability.index V G L 0.0).Value.WithoutComments expected
            test "comment weight" { Check.isTrue (close (Maintainability.commentWeight 10 5) (50.0 * sin (sqrt 1.2))) "" }
        ]
        testList "hotspot" [
            test "the top corner is full risk" { Check.equal (Hotspot.risk 10 50 10 50) 1.0 "" }
            test "the bottom corner is none" { Check.equal (Hotspot.risk 10 50 0 0) 0.0 "" }
            test "churn alone is not full risk" { Check.equal (Hotspot.risk 10 50 10 0) 0.0 "" }
            testProperty "lies in the unit interval" <| fun (a: FsCheck.NonNegativeInt) (b: FsCheck.NonNegativeInt) (c: FsCheck.NonNegativeInt) (d: FsCheck.NonNegativeInt) ->
                let r = Hotspot.risk a.Get b.Get c.Get d.Get
                0.0 <= r && r <= 1.0
        ]
        testList "coupling" [
            test "instability" {
                Check.equal (Coupling.instability 3 1) 0.75 ""
                Check.equal (Coupling.instability 0 0) 0.0 ""
                Check.equal (Coupling.band 0.2, Coupling.band 0.5, Coupling.band 0.9) ("stable", "neutral", "unstable") ""
            }
            test "efferent and afferent invert each other" {
                let edges = [ "a", "b"; "a", "c"; "b", "c" ]
                Check.equal (Coupling.efferent edges |> Map.find "a") (set [ "b"; "c" ]) ""
                Check.equal (Coupling.afferent edges |> Map.find "c") (set [ "a"; "b" ]) ""
            }
        ]
        testList "calls" [
            test "fan-in and fan-out leave recursion out" {
                let edges = [ "a", "b"; "a", "a"; "c", "b"; "a", "b" ]
                Check.equal (Calls.fanIn edges |> Map.find "b") 2 ""
                Check.equal (Calls.fanOut edges |> Map.tryFind "a") (Some 1) ""
            }
            test "reach is everything above" {
                let r = Calls.reach [ "a", "b"; "b", "c"; "d", "c"; "c", "a" ]
                Check.equal (Map.find "c" r) 3 "a, b and d reach c, through a cycle"
            }
            test "the reach factor runs from 1 to 2" {
                Check.equal (Calls.reachFactor 0) 1.0 ""
                Check.equal (Calls.reachFactor 100) 2.0 ""
                Check.equal (Calls.reachFactor 1000) 2.0 ""
            }
        ]
        testList "rules" [
            test "bands" {
                Check.equal (Rules.band 10.0 20.0 10.0) Fine "at the limit is fine"
                Check.equal (Rules.band 10.0 20.0 11.0) Warning ""
                Check.equal (Rules.band 10.0 20.0 21.0) Critical ""
                Check.equal (Rules.lowBand 38.0 10.0 38.0) Warning "lower is worse"
                Check.equal (Rules.fromBand 0.5 0.8 0.8) Critical "reaching is enough"
            }
        ]
        testList "paths" [
            test "globs" {
                Check.isTrue (Paths.globMatch "vendor/**" "vendor/a/b.cs") ""
                Check.isTrue (Paths.globMatch "vendor" "vendor/a/b.cs") "a bare directory covers its contents"
                Check.isFalse (Paths.globMatch "*.cs" "a/b.cs") "* stays in a directory"
                Check.isTrue (Paths.globMatch "**/*.cs" "a/b.cs") ""
            }
            test "test files" {
                Check.isTrue (Paths.testFile Core.defaultTestPaths "test/A.cs") ""
                Check.isTrue (Paths.testFile Core.defaultTestPaths "src/My.Lib.Tests/A.cs") ""
                Check.isFalse (Paths.testFile Core.defaultTestPaths "src/My.Lib/Tests.cs") ""
            }
            test "relative and prefixed" {
                Check.equal (Paths.relative "./src/" "src/a.cs") "a.cs" ""
                Check.equal (Paths.prefixed "." "a.cs") "a.cs" ""
            }
        ]
        testList "thresholds" [
            test "a project names only what it changes" {
                let t = Thresholds.withDefaults (Map [ "cyclomatic", Map [ "warning", 8.0 ] ])
                Check.equal (Thresholds.get t "cyclomatic" "warning", Thresholds.get t "cyclomatic" "critical") (8.0, 20.0) ""
            }
            test "problems" {
                Check.equal (Thresholds.problems (Map [ "cyclomatc", Map [] ])) [ "unknown threshold cyclomatc" ] ""
                Check.equal (Thresholds.problems (Map [ "cyclomatic", Map [ "warning", 30.0 ] ])) [ "cyclomatic.warning should be at most its critical" ] ""
                Check.equal (Thresholds.problems (Map [ "hotspot", Map [ "warning", 1.5 ] ])) [ "hotspot.warning should be between 0 and 1" ] ""
            }
        ]
    ]
