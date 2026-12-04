module DotnetMetrics.Tests.CliTests

open System.Diagnostics
open System.IO
open System.Text.Json
open Fuchu
open DotnetMetrics
open DotnetMetrics.Tests.Support

let private project =
    [ "src/A.cs", "namespace P;\npublic class A\n{\n    public int F(int x) { if (x > 1) { return 1; } return 0; }\n}\n"
      "src/B.fs", "module P.B\n\nlet g x = if x > 1 then 1 else 0\n" ]

let private run args = Program.run args

let private git dir (args: string) =
    let info = ProcessStartInfo ("git", $"-C {dir} {args}", RedirectStandardOutput = true, RedirectStandardError = true)
    info.Environment["GIT_AUTHOR_NAME"] <- "t"
    info.Environment["GIT_AUTHOR_EMAIL"] <- "t@example.org"
    info.Environment["GIT_COMMITTER_NAME"] <- "t"
    info.Environment["GIT_COMMITTER_EMAIL"] <- "t@example.org"
    use p = Process.Start info
    p.WaitForExit ()

[<Tests>]
let tests =
    testList "cli" [
        test "markdown by default" {
            use tree = new TempTree (project)
            let o = run [ tree.Root; "--no-git" ]
            Check.equal o.Exit 0 ""
            Check.stringStarts o.Out.Value "# Code Metrics Report" ""
        }
        test "the output file's extension picks the format" {
            use tree = new TempTree (project)
            let out = Path.Combine (tree.Root, "report.html")
            Check.equal (run [ tree.Root; out; "--no-git" ]).Exit 0 ""
            Check.stringStarts (File.ReadAllText out) "<!doctype html>" ""
            Check.equal (Program.outputFormat None (Some "x.SARIF")) Program.SarifFormat ""
            Check.equal (Program.outputFormat None (Some "x.txt")) Program.Markdown ""
        }
        test "json is well formed" {
            use tree = new TempTree (project)
            let o = run [ tree.Root; "--no-git"; "--format"; "json" ]
            use doc = JsonDocument.Parse o.Out.Value
            Check.equal (doc.RootElement.GetProperty("summary").GetProperty("files").GetInt32 ()) 2 ""
        }
        test "sarif is well formed" {
            use tree = new TempTree (project)
            use doc = JsonDocument.Parse (run [ tree.Root; "--no-git"; "--format"; "sarif" ]).Out.Value
            Check.equal (doc.RootElement.GetProperty("version").GetString ()) "2.1.0" ""
        }
        test "bad usage exits 2" {
            Check.equal (run [ "--top"; "x" ]).Exit 2 ""
            Check.equal (run [ "--frobnicate" ]).Exit 2 ""
            Check.equal (run [ "/no/such/dir" ]).Exit 2 ""
            Check.equal (run [ "a"; "b"; "c" ]).Exit 2 ""
            Check.equal (run [ "--help" ]).Exit 0 ""
        }
        test "every config problem is reported at once" {
            let config = """{ "exclude": "src", "thresholds": { "cyclomatic": { "warning": "x" } }, "linters": { "nope": "warning" }, "colour": 1 }"""
            use tree = new TempTree ((".dotnet-metrics.json", config) :: project)
            let o = run [ tree.Root; "--no-git" ]
            Check.equal o.Exit 2 ""
            for part in [ "unknown keys: colour"; "exclude takes a list of strings"; "thresholds.cyclomatic.warning should be a number"; "unknown linter nope" ] do
                Check.stringContains o.Err.Value part ""
        }
        test "the config's thresholds and excludes apply" {
            let config = """{ "exclude": ["src/B.fs"], "thresholds": { "cyclomatic": { "warning": 1 } } }"""
            use tree = new TempTree ((".dotnet-metrics.json", config) :: project)
            use doc = JsonDocument.Parse (run [ tree.Root; "--no-git"; "--format"; "json" ]).Out.Value
            Check.equal (doc.RootElement.GetProperty("summary").GetProperty("files").GetInt32 ()) 1 ""
            Check.equal (doc.RootElement.GetProperty("findings").GetArrayLength ()) 1 ""
        }
        test "a baseline says what changed" {
            let config = """{ "thresholds": { "cyclomatic": { "warning": 1 } } }"""
            use tree = new TempTree ((".dotnet-metrics.json", config) :: project)
            let before = Path.Combine (tree.Root, "before.json")
            Check.equal (run [ tree.Root; before; "--no-git" ]).Exit 0 ""
            File.WriteAllText (Path.Combine (tree.Root, "src/A.cs"), "namespace P;\npublic class A\n{\n    public int F(int x) => x;\n}\n")
            let o = run [ tree.Root; "--no-git"; "--baseline"; before ]
            Check.stringContains o.Out.Value "## Since the baseline" ""
            Check.stringContains o.Out.Value "1 fixed, 0 improved, 0 worse, 0 new, 1 unchanged." ""
            Check.equal (run [ tree.Root; "--baseline"; Path.Combine (tree.Root, "src/A.cs") ]).Exit 2 "not a report"
        }
        test "git history gives churn and leaves ignored files out" {
            use tree = new TempTree (("ignored/Gen.cs", "class Gen { }") :: (".gitignore", "ignored/\n") :: project)
            git tree.Root "init -q"
            for i in 1 .. 3 do
                File.AppendAllText (Path.Combine (tree.Root, "src/A.cs"), $"// change {i}\n")
                git tree.Root "add -A"
                git tree.Root $"commit -q -m change{i}"
            use doc = JsonDocument.Parse (run [ tree.Root; "--format"; "json" ]).Out.Value
            let files = doc.RootElement.GetProperty("files").EnumerateArray () |> Seq.map (fun f -> f.GetProperty("path").GetString (), f.GetProperty("changes")) |> List.ofSeq
            Check.equal (files |> List.map fst |> List.map Path.GetFileName) [ "A.cs"; "B.fs" ] "Gen.cs is ignored"
            Check.equal ((snd files.Head).GetInt32 ()) 3 ""
        }
    ]
