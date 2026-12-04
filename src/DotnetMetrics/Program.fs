/// Command-line entry point.
///
///   dotnet-metrics <dir> [out] [options]
///
/// Exits 2 on bad usage or when <dir> does not exist, and 1 when out cannot be
/// written. A file that cannot be read does not fail the run: the report lists it under Files not analyzed.
module DotnetMetrics.Program

open System
open System.IO
open FSharpPlus

let usage =
    """Usage: dotnet-metrics <dir> [out] [options]

Prints the report, or writes it to out.

  --format FORMAT   md for reading, json for tools (and --baseline), html to
                    share, sarif for code scanning (default md, or from out's
                    extension)
  --top N           Queue entries to show in Markdown and HTML (default 25)
  --days N          How much git history counts as recent churn (default 90)
  --commits N       How many recent commits to check for unusual changes
                    (default 500)
  --no-git          Skip git history: no churn, hotspots or unusual changes
  --no-gitignore    Analyze files git ignores too (they're left out by default)
  --exclude GLOB    Leave out matching files, relative to <dir>; can be repeated
  --config FILE     The config file (default <dir>/.dotnet-metrics.json)
  --baseline FILE   An earlier --format json report: say what the queue gained
                    and lost since
  -h, --help        Show this"""

type Format =
    | Markdown
    | JsonFormat
    | HtmlFormat
    | SarifFormat

type Options =
    { Format: Format option
      Top: int
      Days: int
      Commits: int
      Git: bool
      Gitignore: bool
      Exclude: string list
      ConfigFile: string option
      Baseline: string option
      Paths: string list
      Help: bool }

let private defaults =
    { Format = None
      Top = Report.defaultTop
      Days = 90
      Commits = 500
      Git = true
      Gitignore = true
      Exclude = []
      ConfigFile = None
      Baseline = None
      Paths = []
      Help = false }

let private formatOf =
    function
    | "md" -> Some Markdown
    | "json" -> Some JsonFormat
    | "html" | "htm" -> Some HtmlFormat
    | "sarif" -> Some SarifFormat
    | _ -> None

let private count (text: string) =
    if not (isNull text) && text <> "" && text |> String.forall Char.IsDigit then tryParse text else None

/// The options args ask for, or what makes no sense in them.
let rec parseArgs (opts: Options) (args: string list) : Result<Options, string> =
    let value (parse: string -> 'a option) error (set: 'a -> Options) (rest: string list) =
        match rest with
        | v :: more when not (v.StartsWith "--") -> parse v |> Option.toResultWith error >>= fun x -> parseArgs (set x) more
        | _ -> Error error
    match args with
    | [] -> Ok { opts with Paths = List.rev opts.Paths }
    | ("-h" | "--help") :: _ -> Ok { opts with Help = true }
    | "--no-git" :: rest -> parseArgs { opts with Git = false } rest
    | "--no-gitignore" :: rest -> parseArgs { opts with Gitignore = false } rest
    | "--no-abstractions" :: rest -> parseArgs opts rest
    | "--format" :: rest ->
        value (fun v -> if v = "htm" then None else formatOf v) "--format takes md, json, html or sarif" (fun f -> { opts with Format = Some f }) rest
    | "--top" :: rest -> value count "--top takes a number" (fun n -> { opts with Top = n }) rest
    | "--days" :: rest -> value count "--days takes a number" (fun n -> { opts with Days = n }) rest
    | "--commits" :: rest -> value count "--commits takes a number" (fun n -> { opts with Commits = n }) rest
    | "--exclude" :: rest -> value Some "--exclude takes a glob" (fun g -> { opts with Exclude = opts.Exclude @ [ g ] }) rest
    | "--config" :: rest -> value Some "--config takes a file" (fun f -> { opts with ConfigFile = Some f }) rest
    | "--baseline" :: rest -> value Some "--baseline takes a file" (fun f -> { opts with Baseline = Some f }) rest
    | a :: _ when a.StartsWith "-" -> Error ("unknown option: " + a)
    | a :: rest -> parseArgs { opts with Paths = a :: opts.Paths } rest

type Outcome = { Exit: int; Out: string option; Err: string option }

let private badUsage message = { Exit = 2; Out = None; Err = Some (message + "\n\n" + usage) }

/// The format asked for, else the one out's extension names, else Markdown.
let outputFormat (format: Format option) (out: string option) =
    format
    |> Option.orElse (out |> Option.bind (fun o -> formatOf (Path.GetExtension(o).TrimStart('.').ToLowerInvariant ())))
    |> Option.defaultValue Markdown

let private render result opts out =
    match outputFormat opts.Format out with
    | Markdown -> Report.render result opts.Top
    | JsonFormat -> Json.render result
    | HtmlFormat -> Html.render result opts.Top
    | SarifFormat -> Sarif.render result

let private analyze (dir: string) (config: Config.Config) opts =
    let ignored = if opts.Gitignore then Git.ignored dir |> Option.defaultValue [] else []
    let core =
        { Core.defaultOptions with
            Root = dir
            Exclude = config.Exclude @ opts.Exclude
            Ignored = ignored
            TestPaths = config.TestPaths
            ApiNamespaces = config.ApiNamespaces
            ApiPaths = config.ApiPaths
            Thresholds = config.Thresholds
            Linters = config.Linters
            Days = opts.Days }
    let core =
        if opts.Git then
            { core with
                Changes = Git.changes dir opts.Days
                History = Git.history dir opts.Commits (Core.codePath core) }
        else core
    Core.analyzeDir dir core

let private readBaseline path =
    try File.ReadAllText path |> Json.readQueue with e -> Error e.Message
    |> Result.mapError (fun why -> $"--baseline needs a report written with --format json: {path} ({why})")

let run (args: string list) : Outcome =
    match parseArgs defaults args with
    | Error e -> badUsage e
    | Ok opts when opts.Help -> { Exit = 0; Out = Some usage; Err = None }
    | Ok opts when opts.Paths.Length > 2 -> badUsage "at most a directory and an output file"
    | Ok opts ->
        let dir = opts.Paths |> List.tryHead |> Option.defaultValue "."
        let out = opts.Paths |> List.tryItem 1
        let before = opts.Baseline |> Option.map readBaseline
        match before with
        | Some (Error e) -> badUsage e
        | _ when not (Directory.Exists dir) -> { Exit = 2; Out = None; Err = Some ("not a directory: " + dir) }
        | _ ->
            match Config.load dir opts.ConfigFile with
            | Error e -> { Exit = 2; Out = None; Err = Some e }
            | Ok config ->
                let result = Baseline.withBaseline (analyze dir config opts) (before |> Option.bind Option.ofResult)
                let text = render result opts out
                match out with
                | Some file ->
                    try
                        File.WriteAllText (file, text)
                        { Exit = 0; Out = Some ("wrote " + file); Err = None }
                    with :? IOException | :? UnauthorizedAccessException as e ->
                        { Exit = 1; Out = None; Err = Some $"cannot write {file}: {e.Message}" }
                | None -> { Exit = 0; Out = Some text; Err = None }

[<EntryPoint>]
let main argv =
    let outcome = run (List.ofArray argv)
    outcome.Out |> Option.iter (printfn "%s")
    outcome.Err |> Option.iter (eprintfn "%s")
    outcome.Exit
