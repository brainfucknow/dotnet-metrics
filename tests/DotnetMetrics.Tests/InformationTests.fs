module DotnetMetrics.Tests.InformationTests

open Expecto
open DotnetMetrics

let private commit delta = { Sha = "s"; Date = "d"; Subject = ""; Delta = delta; Files = []; Z = None }

[<Tests>]
let tests =
    testList "information" [
        testList "entropy" [
            test "words split at case changes" {
                Expect.equal (Entropy.words "createUser HTTPServer x_y2z") [ "create"; "user"; "http"; "server"; "x"; "y"; "z" ] ""
            }
            test "two equally likely words are one bit" { Expect.equal (Entropy.entropy [ "a"; "b" ]) 1.0 "" }
            test "nothing is zero" { Expect.equal (Entropy.entropy []) 0.0 "" }
            test "too little history gets no score" {
                Expect.allEqual (Entropy.zScores [ 1.0; 2.0; 3.0 ]) None ""
            }
            test "a spike stands out" {
                let commits = [ for i in 1 .. 20 -> commit (if i % 2 = 0 then 0.1 else -0.1) ] @ [ commit 50.0 ]
                let unusual = Entropy.unusualChanges commits 3.0
                Expect.equal (unusual |> List.map _.Delta) [ 50.0 ] ""
            }
            test "surprisal needs words" {
                Expect.equal (Entropy.surprisals [ Map [ "a", 3 ]; Map [ "b", 3 ] ]) [ None; None ] ""
            }
        ]
        testList "compression" [
            test "identical code is distance zero or near it" {
                let tokens = [ for i in 1 .. 60 -> $"t{i % 7}" ]
                let s = Compression.sizeOf tokens
                Expect.isLessThan (Compression.distance (Compression.tokenText tokens) s (Compression.tokenText tokens) s) 0.2 ""
            }
            test "repetition is redundant" {
                Expect.isGreaterThan (Compression.redundancy (List.replicate 100 "same")).Value 0.8 ""
                Expect.isNone (Compression.redundancy []) ""
            }
            test "ncd" {
                Expect.equal (Compression.ncd 10 10 10) 0.0 ""
                Expect.equal (Compression.ncd 0 0 0) 0.0 ""
            }
            test "near-duplicates pair copies, not containment" {
                let body = [ for i in 1 .. 80 -> $"tok{i % 13}" ]
                let unit path line endLine tokens = { Compression.Place = { Path = path; Name = $"f{line}"; Line = line; EndLine = endLine }; Compression.Tokens = tokens }
                let found = Compression.nearDuplicates [ unit "a.cs" 1 9 body; unit "b.cs" 1 9 (body @ [ "x" ]); unit "a.cs" 2 4 body ] 0.35 40
                Expect.isNonEmpty found ""
                Expect.isFalse (found |> List.exists (fun d -> d.A.Path = "a.cs" && d.B.Path = "a.cs")) "one inside the other is no pair"
            }
        ]
        testList "minhash" [
            test "equal sets agree in every bucket" {
                let tokens = [ for i in 1 .. 50 -> string i ]
                Expect.equal (MinHash.sharedEstimate (MinHash.signature tokens) (MinHash.signature tokens)) 1.0 ""
                Expect.equal (MinHash.shared (MinHash.trigrams tokens) (MinHash.trigrams tokens)) 1.0 ""
            }
            test "signatures are stable across runs" {
                Expect.equal (MinHash.signature [ "a"; "b"; "c" ]) (MinHash.signature [ "a"; "b"; "c" ]) ""
            }
        ]
        testList "baseline" [
            let entry name score =
                { Kind = "method"; Name = name; Path = "a.cs"; Line = 1; EndLine = 2; Metrics = [ "cyclomatic", score ]; Changes = None
                  Violations = []; Severity = Warning; Actions = []; Score = score }
            test "fixed, improved, worse, new, unchanged" {
                let before = [ entry "gone" 1.0; entry "better" 5.0; entry "worse" 2.0; entry "same" 3.0 ]
                let after = [ entry "better" 4.0; entry "worse" 6.0; entry "same" 3.0; entry "fresh" 1.0 ]
                let s = Baseline.compareQueues before after None
                Expect.equal (s.Fixed |> List.map _.Name) [ "gone" ] ""
                Expect.equal (s.Improved |> List.map _.Entry.Name) [ "better" ] ""
                Expect.equal (s.Worse |> List.map _.Entry.Name) [ "worse" ] ""
                Expect.equal (s.New |> List.map _.Name) [ "fresh" ] ""
                Expect.equal s.Unchanged 1 ""
                Expect.equal s.Improved.Head.Changed [ "cyclomatic", (5.0, 4.0) ] ""
            }
            test "an entry from a file not read is not fixed" {
                let s = Baseline.compareQueues [ entry "gone" 1.0 ] [] (Some Set.empty)
                Expect.isEmpty s.Fixed ""
                Expect.equal s.NotAnalyzed.Length 1 ""
            }
        ]
    ]
