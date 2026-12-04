/// The JSON report, for tools and LLMs: what to act on, in a shape that stays
/// put. Keys are snake_case and always present; schema_version changes when the
/// shape does. It is also what --baseline reads back.
module DotnetMetrics.Json

open System
open System.Text.Json
open System.Text.Json.Nodes

let schemaVersion = 1

let private num (x: float) : JsonNode =
    if Double.IsNaN x || Double.IsInfinity x then null else JsonValue.Create (Math.Round (x, 3))

let private optNum = Option.map num >> Option.defaultValue null
let private int' (x: int) : JsonNode = JsonValue.Create x
let private optInt = Option.map int' >> Option.defaultValue null
let private str (s: string) : JsonNode = JsonValue.Create s
let private snake (s: string) = s.Replace ('-', '_')

let private obj (pairs: (string * JsonNode) list) : JsonNode =
    let o = JsonObject ()
    for k, v in pairs do o[k] <- v
    o

let private arr (xs: JsonNode seq) : JsonNode = JsonArray (Array.ofSeq xs)

let private summary (r: AnalysisResult) =
    let s = r.Summary
    let severity b = r.Queue |> List.filter (fun e -> e.Severity = b) |> List.length
    obj [ "critical", int' (severity Critical)
          "warnings", int' (severity Warning)
          "files", int' s.Files
          "files_not_analyzed", int' s.Unreadable
          "loc", int' s.Loc
          "sloc", int' s.Sloc
          "cloc", int' s.Cloc
          "functions", int' s.Functions
          "cyclomatic_total", int' s.Cyclomatic
          "cyclomatic_avg", optNum s.AvgCyclomatic
          "cognitive_total", int' s.Cognitive
          "maintainability_avg", optNum s.AvgMaintainability
          "instability_avg", optNum s.AvgInstability
          "entropy_avg", optNum s.AvgEntropy
          "redundancy_avg", optNum s.AvgRedundancy
          "duplicates", int' s.Duplicates
          "lints", int' s.Lints ]

let private metricKeys = [ "cyclomatic"; "cognitive"; "nesting"; "lines"; "params"; "maintainability"; "fan-in"; "fan-out"; "reach" ]

let private finding i (e: QueueEntry) =
    let metrics =
        if e.Kind = "file" then null
        else obj (metricKeys |> List.map (fun k -> snake k, optNum (Queue.metric k e)))
    obj [ "rank", int' (i + 1)
          "severity", str (Rules.bandName e.Severity)
          "kind", str e.Kind
          "name", str e.Name
          "path", str e.Path
          "line", int' e.Line
          "end_line", int' e.EndLine
          "changes", optInt e.Changes
          "score", num e.Score
          "metrics", metrics
          "violations",
          arr (e.Violations |> List.map (fun v -> obj [ "rule", str v.Rule; "value", num v.Value; "limit", num v.Limit; "band", str (Rules.bandName v.Band) ]))
          "actions", arr (e.Actions |> List.map str) ]

let private namedPlace (path: string) (name: string) (line: int) = obj [ "path", str path; "name", str name; "line", int' line ]

let private span (p: Place) = obj [ "path", str p.Path; "name", str p.Name; "line", int' p.Line; "end_line", int' p.EndLine ]

let private fileRow (f: FileMetrics) =
    obj [ "path", str f.Path
          "language", str f.Language
          "namespaces", arr (f.Namespaces |> List.map str)
          "loc", int' f.Loc.Loc
          "sloc", int' f.Loc.Sloc
          "cloc", int' f.Loc.Cloc
          "cyclomatic", int' f.Cyclomatic
          "cognitive", int' f.Cognitive
          "maintainability", optNum (f.Maintainability |> Option.map _.WithoutComments)
          "efferent", int' f.EfferentCoupling
          "afferent", int' f.AfferentCoupling
          "instability", optNum f.Instability
          "instability_band", str f.InstabilityBand
          "changes", optInt f.Changes
          "entropy", num f.Entropy
          "surprisal", optNum f.Surprisal
          "compressed_size", int' f.CompressedSize
          "redundancy", optNum f.Redundancy ]

let private baselineEntry (e: QueueEntry) =
    obj [ "kind", str e.Kind; "name", str e.Name; "path", str e.Path; "line", int' e.Line; "score", num e.Score ]

let private baselineMove (c: Change) =
    let o = baselineEntry c.Entry
    o["before_score"] <- num c.BeforeScore
    o["changed"] <- obj (c.Changed |> List.map (fun (k, (a, b)) -> snake k, obj [ "before", num a; "after", num b ]))
    o

let report (r: AnalysisResult) =
    obj [ "tool", str "dotnet-metrics"
          "schema_version", int' schemaVersion
          "summary", summary r
          "thresholds", obj [ for KeyValue (k, limits) in r.Thresholds -> snake k, obj [ for KeyValue (sub, v) in limits -> snake sub, num v ] ]
          "errors", arr (r.Errors |> List.map (fun e -> obj [ "path", str e.Path; "error", str e.Error ]))
          "files", arr (r.Files |> List.sortBy _.Path |> List.map fileRow)
          "dependencies", arr (r.Edges |> List.sort |> List.map (fun (a, b) -> obj [ "from", str a; "to", str b ]))
          "findings", arr (r.Queue |> List.mapi finding)
          "hotspots",
          (match r.Changes with
           | None -> null
           | Some _ -> arr (r.Hotspots |> List.map (fun h -> obj [ "path", str h.Path; "changes", int' h.Changes; "complexity", int' h.Complexity; "risk", num h.Risk ])))
          "unusual_changes",
          (match r.UnusualChanges with
           | None -> null
           | Some (n, cs) ->
               obj [ "commits", int' n
                     "changes",
                     arr (cs |> List.map (fun c ->
                         obj [ "commit", str c.Sha; "date", str c.Date; "subject", str c.Subject; "delta", num c.Delta; "z", optNum c.Z; "files", arr (c.Files |> List.map str) ])) ])
          "unusual_files", arr (r.UnusualFiles |> List.map (fun f -> obj [ "path", str f.Path; "surprisal", num f.Surprisal; "z", num f.Z; "words", int' f.Words ]))
          "duplicates", arr (r.Duplicates |> List.map (fun d -> obj [ "distance", num d.Distance; "a", span d.A; "b", span d.B ]))
          "cleanup",
          obj [ "unused_private", arr (r.Cleanup.UnusedPrivate |> List.map (fun c -> namedPlace c.Path c.Name c.Line))
                "unreferenced_public", arr (r.Cleanup.UnusedPublic |> List.map (fun c -> namedPlace c.Path c.Name c.Line)) ]
          "lints",
          arr (r.Lints |> List.map (fun l ->
              obj [ "path", str l.Path; "line", int' l.Line; "column", int' l.Column; "rule", str l.Rule; "level", str l.Level; "message", str l.Message ]))
          "since_baseline",
          (match r.SinceBaseline with
           | None -> null
           | Some s ->
               obj [ "fixed", arr (s.Fixed |> List.map baselineEntry)
                     "improved", arr (s.Improved |> List.map baselineMove)
                     "worse", arr (s.Worse |> List.map baselineMove)
                     "new", arr (s.New |> List.map baselineEntry)
                     "unchanged", int' s.Unchanged
                     "not_analyzed", arr (s.NotAnalyzed |> List.map baselineEntry) ]) ]

let private options = JsonSerializerOptions (WriteIndented = true, Encoder = System.Text.Encodings.Web.JavaScriptEncoder.UnsafeRelaxedJsonEscaping)

let render (r: AnalysisResult) = (report r).ToJsonString options

// --- reading a baseline back ---------------------------------------------

let private bandOf =
    function
    | "critical" -> Critical
    | "warning" -> Warning
    | _ -> Fine

/// The queue of a JSON report, or why it can't be read as one.
let readQueue (text: string) : Result<QueueEntry list, string> =
    try
        use doc = JsonDocument.Parse text
        let root = doc.RootElement
        match root.TryGetProperty "findings" with
        | true, findings when findings.ValueKind = JsonValueKind.Array ->
            findings.EnumerateArray ()
            |> Seq.map (fun f ->
                let s (k: string) = f.GetProperty(k).GetString ()
                let i (k: string) = f.GetProperty(k).GetInt32 ()
                let metrics =
                    match f.TryGetProperty "metrics" with
                    | true, m when m.ValueKind = JsonValueKind.Object ->
                        m.EnumerateObject ()
                        |> Seq.filter (fun p -> p.Value.ValueKind = JsonValueKind.Number)
                        |> Seq.map (fun p -> p.Name.Replace ('_', '-'), p.Value.GetDouble ())
                        |> List.ofSeq
                    | _ -> []
                { Kind = s "kind"
                  Name = s "name"
                  Path = s "path"
                  Line = i "line"
                  EndLine = i "end_line"
                  Metrics = metrics
                  Changes = None
                  Violations = []
                  Severity = bandOf (s "severity")
                  Actions = []
                  Score = f.GetProperty("score").GetDouble () })
            |> List.ofSeq
            |> Ok
        | _ -> Error "no findings in it"
    with e -> Error e.Message
