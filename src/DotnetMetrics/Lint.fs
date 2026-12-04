/// The lint rules the language adapters check, their default levels, and the
/// levels a project's config sets.
module DotnetMetrics.Lint

open FSharpPlus

type Rule = { Id: string; Level: string; Message: string }

let rules =
    [ { Id = "empty-catch"; Level = "warning"; Message = "Empty catch block swallows the exception" }
      { Id = "rethrow-caught"; Level = "warning"; Message = "throw ex; resets the stack trace: use throw;" }
      { Id = "async-void"; Level = "warning"; Message = "async void outside an event handler: return Task" }
      { Id = "gc-collect"; Level = "warning"; Message = "GC.Collect is almost never needed" }
      { Id = "blocking-wait"; Level = "info"; Message = "Blocking on a task: await it instead" }
      { Id = "bool-literal-comparison"; Level = "off"; Message = "Comparing to a bool literal: use the value or its negation" }
      { Id = "count-for-any"; Level = "info"; Message = "Count() compared to 0 walks the whole sequence: use Any()" }
      { Id = "string-concat-in-loop"; Level = "info"; Message = "String grown in a loop copies it every step: use a StringBuilder or String.Join" }
      { Id = "list-append-single"; Level = "info"; Message = "xs @ [x] copies the whole list: build it in reverse, or use a ResizeArray" }
      { Id = "length-for-empty"; Level = "info"; Message = "Comparing a length to 0 walks the collection: use isEmpty" }
      { Id = "missing-docstring"; Level = "off"; Message = "Public member without an XML doc comment" }
      { Id = "redundant-ignore"; Level = "info"; Message = "Redundant ignore" } ]

let private byId = rules |> List.map (fun r -> r.Id, r) |> Map.ofList

let levels = [ "off"; "info"; "warning"; "error" ]

let private levelList = intercalate ", " levels

let finding path line column ruleId =
    let r = byId[ruleId]
    { Path = path; Line = line; Column = column; Rule = ruleId; Message = r.Message; Level = r.Level }

/// What is wrong with a project's linters map, rule to level.
let configProblems (linters: Map<string, string>) =
    [ for KeyValue (rule, level) in linters do
          if not (byId.ContainsKey rule) then yield $"unknown linter {rule}"
          elif not (List.contains level levels) then yield $"linter {rule} level should be one of {levelList}" ]

/// Findings at the levels linters gives them, those turned off left out.
let withLevels (linters: Map<string, string>) (findings: LintFinding seq) =
    findings
    |> Seq.map (fun f -> { f with Level = Map.tryFind f.Rule linters |> Option.defaultValue f.Level })
    |> Seq.filter (fun f -> f.Level <> "off")
    |> List.ofSeq
