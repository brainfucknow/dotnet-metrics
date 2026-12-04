/// The Markdown report: first what to fix, then the numbers behind it.
module DotnetMetrics.Report

open System
open System.Globalization
open System.Text.RegularExpressions

let defaultTop = 25

/// A number for display: whole when exact, one decimal otherwise.
let fmt (x: float) =
    if x = Math.Round x && abs x < 1e15 then string (int64 x)
    else x.ToString ("0.0", CultureInfo.InvariantCulture)

let fmtOpt = Option.map fmt >> Option.defaultValue "-"

let fixed2 (x: float) = x.ToString ("0.00", CultureInfo.InvariantCulture)

/// Inline code fenced by one more backtick than its longest run of them.
let code (s: string) =
    let longest = Regex.Matches (s, "`+") |> Seq.map _.Length |> Seq.fold max 0
    let fence = String ('`', longest + 1)
    let pad = if s.StartsWith "`" || s.EndsWith "`" then " " else ""
    fence + pad + s + pad + fence

let cell (s: string) = s.Replace ("|", "\\|")

let plural n (noun: string) = $"{n} {noun}" + (if n = 1 then "" else "s")

let private lines (xs: string seq) = String.concat "" xs

// --- the queue ------------------------------------------------------------

let private metricLabels: (string * (string -> string)) list =
    [ "cyclomatic", sprintf "CC %s"
      "cognitive", sprintf "cognitive %s"
      "nesting", sprintf "nesting %s"
      "lines", (fun v -> v + (if v = "1" then " line" else " lines"))
      "params", (fun v -> v + (if v = "1" then " param" else " params"))
      "maintainability", sprintf "MI %s" ]

let reachFigure (e: QueueEntry) =
    match Queue.metric "reach" e with
    | Some r when r > 0.0 -> $", reach {fmt r}"
    | _ -> ""

let private functionFigures (e: QueueEntry) =
    let broken = e.Violations |> List.map _.Rule |> Set.ofList
    let parts =
        metricLabels
        |> List.map (fun (k, label) ->
            let text = label (Queue.metric k e |> fmtOpt)
            if broken.Contains k then $"**{text}**" else text)
    String.concat ", " parts + reachFigure e

let fileFigure (v: Violation) =
    match v.Rule with
    | "hotspot" -> $"**risk {fmt v.Value}**"
    | "file-lines" -> $"**{fmt v.Value} source lines**"
    | _ -> $"**{fmt v.Value} dependencies**"

let private location (e: QueueEntry) = if e.Kind = "file" then "" else $" ({e.Path}:{e.Line}-{e.EndLine})"

let private changesNote (e: QueueEntry) =
    match e.Changes with
    | Some c when c > 0 -> ", " + plural c "change"
    | _ -> ""

let private queueLine i (e: QueueEntry) =
    let figures = if e.Kind = "file" then e.Violations |> List.map fileFigure |> String.concat ", " else functionFigures e
    let actions = String.concat " " e.Actions
    $"{i + 1}. **{Rules.bandName e.Severity}** {code e.Name}{location e}: {figures}{changesNote e}. {actions}\n"

let renderQueue (entries: QueueEntry list) top =
    "## Refactoring queue\n\n"
    + if entries.IsEmpty then "_nothing over the thresholds_\n"
      else
          (entries |> List.truncate top |> List.mapi queueLine |> lines)
          + if entries.Length > top then $"\nand {entries.Length - top} more; use `--format json` for all.\n" else ""

// --- since the baseline -------------------------------------------------

let private scoreMove (c: Change) =
    let changed =
        if c.Changed.IsEmpty then ""
        else " (" + (c.Changed |> List.sortBy fst |> List.map (fun (k, (a, b)) -> $"{k} {fmt a} → {fmt b}") |> String.concat ", ") + ")"
    $"- {code c.Entry.Name}{location c.Entry}: score {fmt c.BeforeScore} → {fmt c.Entry.Score}{changed}\n"

let private namedEntry (e: QueueEntry) = $"- {code e.Name}{location e}\n"

let private baselineGroup title (ls: string list) top =
    if ls.IsEmpty then ""
    else
        $"\n### {title}\n\n" + lines (List.truncate top ls)
        + if ls.Length > top then $"- and {ls.Length - top} more\n" else ""

let renderSinceBaseline (since: SinceBaseline option) top =
    match since with
    | None -> ""
    | Some s ->
        let notAnalyzed =
            if s.NotAnalyzed.IsEmpty then "" else $" {s.NotAnalyzed.Length} in files not analyzed this time, so not judged."
        "## Since the baseline\n\n"
        + $"{s.Fixed.Length} fixed, {s.Improved.Length} improved, {s.Worse.Length} worse, {s.New.Length} new, {s.Unchanged} unchanged.{notAnalyzed}\n"
        + baselineGroup "Fixed" (s.Fixed |> List.map namedEntry) top
        + baselineGroup "Worse" (s.Worse |> List.map scoreMove) top
        + baselineGroup "Improved" (s.Improved |> List.map scoreMove) top
        + baselineGroup "New" (s.New |> List.map namedEntry) top
        + baselineGroup "In files not analyzed" (s.NotAnalyzed |> List.map namedEntry) top
        + "\n"

// --- hotspots and information -------------------------------------------

let hotspotsIntro (limits: Limits) days =
    let minChanges = fmt (Thresholds.get limits "hotspot" "min-changes")
    $"Complex files that changed at least {minChanges} times in the last {days} days."

let renderHotspots (r: AnalysisResult) =
    match r.Changes with
    | None -> ""
    | Some _ ->
        "## Hotspots\n\n" + hotspotsIntro r.Thresholds (defaultArg r.Days 0) + "\n\n"
        + (if r.Hotspots.IsEmpty then "_none_\n"
           else
               "| File | Changes | Cyclomatic | Risk |\n|---|---|---|---|\n"
               + (r.Hotspots |> List.map (fun h -> $"| {cell h.Path} | {h.Changes} | {h.Complexity} | {fmt h.Risk} |\n") |> lines))
        + "\n"

let signed x = (if x > 0.0 then "+" else "") + fmt x

let unusualIntro (limits: Limits) =
    "Commits whose change to the code's information content, the entropy of its words in bits, was more than "
    + fmt (Thresholds.get limits "unusual" "z")
    + " standard deviations from the commits before them. Usually a feature landing, a removal or imported code: worth a closer review."

let renderUnusual (r: AnalysisResult) =
    match r.UnusualChanges with
    | None -> ""
    | Some (commits, changes) ->
        "## Unusual changes\n\n" + unusualIntro r.Thresholds + " Of the last " + plural commits "commit" + $" that changed analyzed code, tests aside.\n\n"
        + (if changes.IsEmpty then "_none_\n"
           else
               "| Commit | Date | Entropy change | z | Files | Subject |\n|---|---|---|---|---|---|\n"
               + (changes
                  |> List.map (fun c -> $"| {c.Sha.Substring (0, min 8 c.Sha.Length)} | {c.Date} | {signed c.Delta} | {fmtOpt c.Z} | {c.Files.Length} | {cell c.Subject} |\n")
                  |> lines))
        + "\n"

let unusualFilesIntro (limits: Limits) =
    "Files whose words are unusually surprising for this project: the bits each word takes, on average, given the words of the other files, more than "
    + fmt (Thresholds.get limits "unusual" "z")
    + $" standard deviations above the files' mean. Often vendored, generated or example code, or a concern that belongs elsewhere. Tests aside, and files under {Entropy.minWords} words."

let renderUnusualFiles (r: AnalysisResult) =
    "## Unusual files\n\n" + unusualFilesIntro r.Thresholds + "\n\n"
    + (if r.UnusualFiles.IsEmpty then "_none_\n"
       else
           "| File | Surprisal (bits a word) | z | Words |\n|---|---|---|---|\n"
           + (r.UnusualFiles |> List.map (fun f -> $"| {cell f.Path} | {fmt f.Surprisal} | {fmt f.Z} | {f.Words} |\n") |> lines))
    + "\n"

let duplicatesIntro (limits: Limits) =
    let d = Thresholds.get limits "duplicates"
    let maxD, minT = d "max-distance", d "min-tokens"
    let maxDText = maxD.ToString CultureInfo.InvariantCulture
    "Pairs of definitions that are near-copies: once locals are renamed and strings blanked, compressing the two together takes little more than compressing either alone. "
    + $"The distance is their normalized compression distance, 0 for the same code; pairs at or under {maxDText} are listed, closest first. "
    + $"Extract what they share, or keep one. Tests aside, and definitions under {fmt minT} tokens."

let place (p: Place) = $"{code p.Name} ({p.Path}:{p.Line}-{p.EndLine})"

let renderDuplicates (r: AnalysisResult) top =
    "## Near-duplicates\n\n" + duplicatesIntro r.Thresholds + "\n\n"
    + (if r.Duplicates.IsEmpty then "_none_\n"
       else
           "| Distance | Definition | Near-copy |\n|---|---|---|\n"
           + (r.Duplicates |> List.truncate top |> List.map (fun d -> $"| {fixed2 d.Distance} | {cell (place d.A)} | {cell (place d.B)} |\n") |> lines)
           + if r.Duplicates.Length > top then $"\n{r.Duplicates.Length - top} more in the JSON output.\n" else "")
    + "\n"

// --- cleanup and lint ----------------------------------------------------

let private capped (ls: string list) =
    lines (List.truncate defaultTop ls)
    + if ls.Length > defaultTop then $"\nand {ls.Length - defaultTop} more; use `--format json` for all.\n" else ""

let private functionLine (c: CleanupEntry) = $"- {code c.Name} ({c.Path}:{c.Line})\n"

let private cleanupPart title (ls: string list) = if ls.IsEmpty then "" else $"### {title}\n\n{capped ls}\n"

let renderCleanup (c: CleanupCandidates) =
    "## Cleanup candidates\n\n"
    + if c.UnusedPrivate.IsEmpty && c.UnusedPublic.IsEmpty then "_none_\n\n"
      else
          "No mention of these was found in the analyzed files. Reflection, serializers and outside callers can't be seen, so check public methods before removing them.\n\n"
          + cleanupPart "Unused private methods" (c.UnusedPrivate |> List.map functionLine)
          + cleanupPart "Unreferenced public methods" (c.UnusedPublic |> List.map functionLine)

let lintsIntro =
    "Idioms that have a simpler form, likely bugs and needless work. Set a rule's level, or turn it off, with \"linters\" in .dotnet-metrics.json; "
    + "put a `// dotnet-metrics:ignore` comment before a definition or statement to leave it out."

let private lintLine (l: LintFinding) =
    let at = code $"{l.Path}:{l.Line}"
    $"- {at} {l.Level} {code l.Rule}: {l.Message}\n"

let renderLints (ls: LintFinding list) =
    "## Lint findings\n\n" + if ls.IsEmpty then "_none_\n\n" else lintsIntro + "\n\n" + capped (ls |> List.map lintLine) + "\n"

// --- the numbers --------------------------------------------------------

let renderErrors (errors: FileError list) =
    if errors.IsEmpty then ""
    else "## Files not analyzed\n\n" + (errors |> List.sortBy _.Path |> List.map (fun e -> $"- {code e.Path}: {e.Error}\n") |> lines) + "\n"

let summaryRows (s: Summary) (queue: QueueEntry list) =
    let severity b = queue |> List.filter (fun e -> e.Severity = b) |> List.length |> string
    [ "Critical findings", severity Critical
      "Warnings", severity Warning
      "Files", string s.Files
      "Files not analyzed", string s.Unreadable
      "Lines of code", string s.Loc
      "Source lines", string s.Sloc
      "Comment lines", string s.Cloc
      "Functions", string s.Functions
      "Total cyclomatic complexity", string s.Cyclomatic
      "Average cyclomatic complexity per function", fmtOpt s.AvgCyclomatic
      "Total cognitive complexity", string s.Cognitive
      "Average maintainability index (comment-free)", fmtOpt s.AvgMaintainability
      "Average instability", fmtOpt s.AvgInstability
      "Average entropy per file", fmtOpt s.AvgEntropy
      "Average redundancy per file", fmtOpt s.AvgRedundancy
      "Near-duplicate pairs", string s.Duplicates
      "Lint findings", string s.Lints ]

let renderSummary s queue =
    "## Summary\n\n| Metric | Value |\n|---|---|\n" + (summaryRows s queue |> List.map (fun (l, v) -> $"| {l} | {v} |\n") |> lines)

let renderFiles (files: FileMetrics list) =
    "## Files\n\n| File | LOC | SLOC | Cyclomatic | Cognitive | Halstead V | Maintainability | Instability |\n|---|---|---|---|---|---|---|---|\n"
    + (files
       |> List.sortBy _.Path
       |> List.map (fun f ->
           $"| {cell f.Path} | {f.Loc.Loc} | {f.Loc.Sloc} | {f.Cyclomatic} | {f.Cognitive} | {fmt f.Halstead.Volume} | {fmtOpt (f.Maintainability |> Option.map _.WithoutComments)} | {fmtOpt f.Instability} |\n")
       |> lines)

let renderArchitecture (files: FileMetrics list) (edges: (string * string) list) =
    "## Architecture\n\n### Coupling\n\n| File | Efferent (Ce) | Afferent (Ca) | Instability | Band |\n|---|---|---|---|---|\n"
    + (files
       |> List.sortBy _.Path
       |> List.map (fun f -> $"| {cell f.Path} | {f.EfferentCoupling} | {f.AfferentCoupling} | {fmtOpt f.Instability} | {f.InstabilityBand} |\n")
       |> lines)
    + "\n### Dependencies\n\n"
    + if edges.IsEmpty then "_no internal dependencies_\n"
      else edges |> List.sort |> List.map (fun (a, b) -> $"- {code a} -> {code b}\n") |> lines

let thresholdRows (limits: Limits) =
    let get = Thresholds.get limits
    let over label k = label, "> " + fmt (get k "warning"), "> " + fmt (get k "critical")
    [ over "Cyclomatic complexity" "cyclomatic"
      over "Cognitive complexity" "cognitive"
      over "Nesting depth" "nesting"
      over "Function source lines" "lines"
      over "Function parameters" "params"
      "Maintainability index (comment-free)", "<= " + fmt (get "maintainability" "warning"), "< " + fmt (get "maintainability" "critical")
      over "File source lines" "file-lines"
      over "File dependencies" "efferent"
      "Hotspot risk (at least " + fmt (get "hotspot" "min-changes") + " changes)", ">= " + fmt (get "hotspot" "warning"), ">= " + fmt (get "hotspot" "critical") ]

let renderThresholds (r: AnalysisResult) =
    "## Thresholds\n\n| Rule | Warning | Critical |\n|---|---|---|\n"
    + (thresholdRows r.Thresholds |> List.map (fun (l, w, c) -> $"| {l} | {w} | {c} |\n") |> lines)

let render (r: AnalysisResult) top =
    "# Code Metrics Report\n\n"
    + renderSummary r.Summary r.Queue
    + "\n"
    + renderErrors r.Errors
    + renderSinceBaseline r.SinceBaseline top
    + renderQueue r.Queue top
    + "\n"
    + renderHotspots r
    + renderUnusual r
    + renderUnusualFiles r
    + renderDuplicates r top
    + renderCleanup r.Cleanup
    + renderLints r.Lints
    + renderFiles r.Files
    + "\n"
    + renderArchitecture r.Files r.Edges
    + "\n"
    + renderThresholds r
