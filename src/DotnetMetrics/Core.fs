/// The entry point: turn a project's C# and F# source into a metrics report.
/// analyzeSource computes every metric for one file; analyzeFiles resolves
/// coupling and the call graph across files and rolls the project up.
module DotnetMetrics.Core

open System.IO

let private average (xs: float list) = if xs.IsEmpty then None else Some (List.average xs)

/// The lines a definition's named helpers span, which are theirs; its first
/// line stays its own.
let private helperLines (u: ParsedUnit) =
    u.Helpers |> List.collect (fun (s, e) -> [ max s (u.Line + 1) .. e ]) |> Set.ofList

let private unitLocs (u: ParsedUnit) (classes: LineClass array) =
    let theirs = helperLines u
    Loc.tally [ for n in max 1 u.Line .. min u.EndLine classes.Length do
                    if not (theirs.Contains n) then yield classes[n - 1] ]

let private scopeIndex volume g lines (locs: Locs) =
    Maintainability.index volume g lines (Maintainability.commentWeight locs.Loc locs.Cloc)

let private functionMetrics (classes: LineClass array) (u: ParsedUnit) : FunctionMetrics =
    let h = Halstead.calculate u.Operators u.Operands
    let cc = Cyclomatic.complexity u.Decisions
    let locs = unitLocs u classes
    { Name = (if u.Container = "" then u.Name else u.Container + "." + u.Name)
      SimpleName = u.Name
      Kind = u.Kind
      Container = u.Container
      Line = u.Line
      EndLine = u.EndLine
      Params = u.Params
      Private = u.Private
      Pinned = u.Pinned
      Lloc = u.Lloc
      Cyclomatic = cc
      Cognitive = Cognitive.complexity u.Flow
      Nesting = Cognitive.maxNesting u.Flow
      Halstead = h
      Locs = locs
      CompressedSize = Compression.sizeOf u.Tokens
      Maintainability = scopeIndex h.Volume (float cc) (float locs.Sloc) locs
      FanIn = None
      FanOut = None
      Reach = None
      Tokens = u.Tokens
      References = u.References }

/// A file's index is the original formula over the average volume, complexity
/// and size of its definitions, plus its own comment ratio; summing them would
/// make it a measure of how long the file is.
let private fileIndex (fns: FunctionMetrics list) volume locs =
    match fns |> List.filter (fun f -> f.Halstead.Length > 0) with
    | [] -> None
    | measured ->
        scopeIndex volume (measured |> List.averageBy (_.Cyclomatic >> float)) (measured |> List.averageBy (_.Locs.Sloc >> float)) locs

let analyzeSource (path: string) (source: string) : FileMetrics =
    let lang =
        match Language.ofPath path with
        | Some l -> l
        | None -> failwith $"not a language we analyze: {path}"
    let parsed = lang.Parse path source
    let locs = Loc.tally parsed.Classes
    let fns = parsed.Units |> List.map (functionMetrics parsed.Classes)
    let fileH = Halstead.average (fns |> List.map _.Halstead)
    let words = Entropy.words source
    { Path = path
      Language = lang.Id
      Namespaces = parsed.Namespaces
      Imports = parsed.Imports
      Declares = parsed.Declares
      Mentions = parsed.Mentions
      Loc = locs
      Functions = fns
      Halstead = fileH
      Lloc = fns |> List.sumBy _.Lloc
      Cyclomatic = Cyclomatic.fileComplexity parsed.TopDecisions (fns |> List.map _.Cyclomatic)
      Cognitive = Cognitive.complexity parsed.TopFlow + (fns |> List.sumBy _.Cognitive)
      Maintainability = fileIndex fns fileH.Volume locs
      Entropy = Entropy.entropy words
      WordCounts = words |> List.countBy id |> Map.ofList
      CompressedSize = Compression.sizeOf parsed.Tokens
      Redundancy = Compression.redundancy parsed.Tokens
      EfferentCoupling = 0
      AfferentCoupling = 0
      Instability = None
      InstabilityBand = "isolated"
      Changes = None
      Test = false
      Words = List.length words
      Surprisal = None
      Ignores = parsed.Ignores
      Lints = parsed.Lints }

let summarize (files: FileMetrics list) unreadable duplicates lints : Summary =
    let fns = files |> List.collect _.Functions
    let code = files |> List.filter (fun f -> not f.Test)
    { Files = files.Length
      Unreadable = unreadable
      Loc = files |> List.sumBy _.Loc.Loc
      Sloc = files |> List.sumBy _.Loc.Sloc
      Cloc = files |> List.sumBy _.Loc.Cloc
      Functions = fns.Length
      Cyclomatic = files |> List.sumBy _.Cyclomatic
      Cognitive = files |> List.sumBy _.Cognitive
      AvgCyclomatic = fns |> List.map (_.Cyclomatic >> float) |> average
      AvgMaintainability = files |> List.choose (_.Maintainability >> Option.map _.WithoutComments) |> average
      AvgInstability = files |> List.choose _.Instability |> average
      AvgEntropy = code |> List.map _.Entropy |> average
      AvgRedundancy = code |> List.choose _.Redundancy |> average
      Duplicates = duplicates
      Lints = lints }

/// A function giving a file's hotspot risk, or None with too few changes. Test
/// files aren't hotspots and don't set the scale.
let private riskFn (limits: Limits) (files: FileMetrics list) =
    let code = files |> List.filter (fun f -> not f.Test)
    let limit = Thresholds.get limits "hotspot"
    let maxChanges = code |> List.choose _.Changes |> List.fold max (int (limit "changes-floor"))
    let maxComplexity = code |> List.map _.Cyclomatic |> List.fold max (int (limit "complexity-floor"))
    fun (f: FileMetrics) ->
        match f.Changes with
        | Some c when not f.Test && float c >= limit "min-changes" -> Some (Hotspot.risk maxChanges maxComplexity c f.Cyclomatic)
        | _ -> None

let defaultTestPaths = [ "test"; "tests"; "Test"; "Tests"; "**/*.Tests"; "**/*.Test"; "**/*.UnitTests"; "**/*.IntegrationTests" ]

type Options =
    { Root: string
      Exclude: string list
      Ignored: string list
      TestPaths: string list option
      ApiNamespaces: string list
      ApiPaths: string list
      Thresholds: Limits
      Linters: Map<string, string>
      Changes: Map<string, int> option
      Days: int
      History: Commit list option
      /// Identifier counts from files read only for what they refer to.
      Outside: Map<string, int> }

let defaultOptions =
    { Root = "."
      Exclude = []
      Ignored = []
      TestPaths = None
      ApiNamespaces = []
      ApiPaths = []
      Thresholds = Map.empty
      Linters = Map.empty
      Changes = None
      Days = 90
      History = None
      Outside = Map.empty }

let private testPaths opts = defaultArg opts.TestPaths defaultTestPaths

/// Is path code analyzeDir would measure under root, and not a test?
let codePath opts path =
    let rel = Paths.relative opts.Root path
    (Language.ofPath path).IsSome
    && not (Paths.excluded opts.Exclude rel)
    && not (Paths.ignored opts.Ignored rel)
    && not (Paths.buildOutput rel)
    && not (Paths.testFile (testPaths opts) rel)

let private markTest opts (f: FileMetrics) =
    if Paths.testFile (testPaths opts) (Paths.relative opts.Root f.Path) then
        { f with Test = true; Functions = f.Functions |> List.map (fun fn -> { fn with Kind = "test" }) }
    else f

/// [from, to] for each file mentioning a type or module another declares, where
/// that file's namespace is visible: shared, imported, enclosing, or global.
let dependencyEdges (files: FileMetrics list) =
    let declaredBy =
        files
        |> List.collect (fun f -> f.Declares |> List.map (fun d -> d, f))
        |> List.groupBy fst
        |> Map.ofList
        |> Map.map (fun _ xs -> List.map snd xs)
    // VB finds a type whatever case it is written in; C# and F# only as declared
    let declaredByLower =
        declaredBy |> Map.toList |> List.groupBy (fst >> Syntax.nameKey "vb") |> List.map (fun (k, xs) -> k, xs |> List.collect snd) |> Map.ofList
    let visible (a: FileMetrics) (b: FileMetrics) =
        let enclosing = a.Namespaces |> List.collect (fun ns -> let parts = ns.Split '.' in [ for i in 1 .. parts.Length -> String.concat "." parts[.. i - 1] ])
        let scope = (enclosing @ a.Imports) |> List.map (Syntax.nameKey a.Language) |> Set.ofList
        b.Namespaces.IsEmpty || b.Namespaces |> List.exists (Syntax.nameKey a.Language >> scope.Contains)
    let declaring (a: FileMetrics) name =
        if Syntax.caseInsensitive a.Language then Map.tryFind (Syntax.nameKey a.Language name) declaredByLower else Map.tryFind name declaredBy
        |> Option.defaultValue []
    [ for a in files do
          for KeyValue (name, _) in a.Mentions do
              for b in declaring a name do
                  if b.Path <> a.Path && visible a b then yield a.Path, b.Path ]
    |> List.distinct

let private withCoupling edges (files: FileMetrics list) =
    let eff = Coupling.efferent edges
    let aff = Coupling.afferent edges
    let count m p = Map.tryFind p m |> Option.map Set.count |> Option.defaultValue 0
    files
    |> List.map (fun f ->
        let ce, ca = count eff f.Path, count aff f.Path
        let i = if ce + ca > 0 then Some (Coupling.instability ce ca) else None
        { f with
            EfferentCoupling = ce
            AfferentCoupling = ca
            Instability = i
            InstabilityBand = i |> Option.map Coupling.band |> Option.defaultValue "isolated" })

let private withSurprisal (files: FileMetrics list) =
    let code = files |> List.filter (fun f -> not f.Test)
    let scores = List.zip (code |> List.map _.Path) (Entropy.surprisals (code |> List.map _.WordCounts)) |> Map.ofList
    files |> List.map (fun f -> { f with Surprisal = Map.tryFind f.Path scores |> Option.flatten })

let private nearDuplicates limits (files: FileMetrics list) =
    let limit = Thresholds.get limits "duplicates"
    Compression.nearDuplicates
        [ for f in files do
              if not f.Test then
                  for fn in f.Functions do
                      if fn.Kind <> "test" then
                          yield { Compression.Place = { Path = f.Path; Name = fn.Name; Line = fn.Line; EndLine = fn.EndLine }; Compression.Tokens = fn.Tokens } ]
        (limit "max-distance")
        (int (limit "min-tokens"))

/// Does source say a tool wrote it? Generated code isn't the project's to refactor.
let generated (path: string) (source: string) =
    path.EndsWith ".g.cs" || path.EndsWith ".g.i.cs" || path.EndsWith ".Designer.cs" || path.EndsWith ".g.vb" || path.EndsWith ".Designer.vb"
    || source.Substring(0, min 2000 source.Length).Contains "<auto-generated"

let private load (loaders: (string * (unit -> string)) list) =
    let outcomes =
        loaders
        |> List.choose (fun (path, read) ->
            try
                let source = read ()
                if generated path source then None else Some (Ok (analyzeSource path source))
            with e -> Some (Error { Path = path; Error = e.Message }))
    outcomes |> List.choose (function Ok f -> Some f | _ -> None), outcomes |> List.choose (function Error e -> Some e | _ -> None)

let analyzeLoaded loaders (opts: Options) : AnalysisResult =
    let files, errors = load loaders
    let edges = dependencyEdges files
    let files =
        files
        |> List.map (markTest opts)
        |> withCoupling edges
        |> List.map (fun f -> { f with Changes = opts.Changes |> Option.map (fun c -> Map.tryFind f.Path c |> Option.defaultValue 0) })
        |> CallGraph.annotate
        |> withSurprisal
    let limits = Thresholds.withDefaults opts.Thresholds
    let riskOf = riskFn limits files
    let z = Thresholds.get limits "unusual" "z"
    let cleanup =
        { UnusedPrivate = Cleanup.unusedPrivate files
          UnusedPublic = Cleanup.unusedPublic files opts.Outside opts.Root opts.ApiNamespaces opts.ApiPaths }
    let queue, cleanup, lints = Ignore.reviewed (Queue.build limits files riskOf) cleanup files opts.Linters
    let duplicates = nearDuplicates limits files
    { Files = files
      Errors = errors
      Edges = edges
      Summary = summarize files errors.Length duplicates.Length lints.Length
      Queue = queue
      Hotspots = Queue.hotspots limits files riskOf
      UnusualChanges = opts.History |> Option.map (fun h -> h.Length, Entropy.unusualChanges h z)
      UnusualFiles =
        Entropy.unusualFiles (files |> List.filter (fun f -> not f.Test) |> List.map (fun f -> f.Path, f.Surprisal, f.Words)) z
      Duplicates = duplicates
      Cleanup = cleanup
      Lints = lints
      Changes = opts.Changes
      Days = opts.Changes |> Option.map (fun _ -> opts.Days)
      Thresholds = limits
      SinceBaseline = None }

let analyzeFiles (sources: (string * string) list) opts =
    analyzeLoaded (sources |> List.map (fun (p, s) -> p, (fun () -> s))) opts

/// Every C# and F# file under dir, as the analyzer writes paths, leaving out
/// hidden directories, bin and obj. Directory links aren't followed, so a link
/// loop can't list a file twice.
let sourceFiles (dir: string) =
    let rec walk (d: string) =
        seq {
            for f in Directory.EnumerateFiles d do
                yield f
            for sub in Directory.EnumerateDirectories d do
                let name = Path.GetFileName sub
                let link = File.GetAttributes(sub).HasFlag FileAttributes.ReparsePoint
                if not link && not (name.StartsWith ".") && name <> "bin" && name <> "obj" && name <> "node_modules" then
                    yield! walk sub
        }
    walk dir
    |> Seq.map (fun f -> Paths.prefixed dir (Path.GetRelativePath(dir, f).Replace ('\\', '/')))
    |> Seq.filter (Language.ofPath >> Option.isSome)
    |> List.ofSeq
    |> List.sort

/// Analyze every source file under a directory. Excluded files are still read
/// for what they refer to, so code only they call isn't reported unused; what
/// git ignores isn't read at all.
let analyzeDir dir (opts: Options) =
    let opts = { opts with Root = dir }
    let all = sourceFiles dir |> List.filter (fun p -> not (Paths.ignored opts.Ignored (Paths.relative dir p)))
    let excluded, included = all |> List.partition (fun p -> Paths.excluded opts.Exclude (Paths.relative dir p))
    let outside =
        excluded
        |> List.choose (fun p ->
            try
                let text = File.ReadAllText p
                Some (System.Text.RegularExpressions.Regex.Matches (text, "[A-Za-z_][A-Za-z0-9_]*") |> Seq.countBy _.Value |> Map.ofSeq)
            with _ -> None)
        |> List.fold (fun acc m -> m |> Map.fold (fun a k v -> Map.add k (v + (Map.tryFind k a |> Option.defaultValue 0)) a) acc) Map.empty
    analyzeLoaded (included |> List.map (fun p -> p, (fun () -> File.ReadAllText p))) { opts with Outside = outside }
