/// The queue against one from an earlier run, to check what a refactor did.
/// Entries match by kind, path and name; two definitions of one name pair up in order.
module DotnetMetrics.Baseline

let private keyed (entries: QueueEntry list) =
    entries
    |> List.mapFold
        (fun seen (e: QueueEntry) ->
            let k = e.Kind, e.Path, e.Name
            let i = Map.tryFind k seen |> Option.defaultValue 0
            ((k, i), e), Map.add k (i + 1) seen)
        Map.empty
    |> fst

let private changedMetrics (before: QueueEntry) (after: QueueEntry) =
    let old = Map.ofList before.Metrics
    after.Metrics
    |> List.choose (fun (k, v) ->
        match Map.tryFind k old with
        | Some o when o <> v -> Some (k, (o, v))
        | _ -> None)

/// Scores as a JSON report carries them, so a baseline read back compares equal.
let private score (e: QueueEntry) = System.Math.Round (e.Score, 3)

let compareQueues (before: QueueEntry list) (after: QueueEntry list) (analyzed: Set<string> option) =
    let old = keyed before
    let now = keyed after
    let oldBy = Map.ofList old
    let nowBy = Map.ofList now
    let both = now |> List.choose (fun (k, e) -> Map.tryFind k oldBy |> Option.map (fun b -> b, e))
    let gone = old |> List.filter (fun (k, _) -> not (nowBy.ContainsKey k)) |> List.map snd
    let read (e: QueueEntry) = analyzed |> Option.forall (fun a -> a.Contains e.Path)
    let moved pred =
        both
        |> List.filter (fun (b, e) -> pred (score e) (score b))
        |> List.sortBy (fun (b, e) -> -(abs (e.Score - b.Score)))
        |> List.map (fun (b, e) -> { Entry = e; BeforeScore = b.Score; Changed = changedMetrics b e })
    { Fixed = gone |> List.filter read
      Improved = moved (<)
      Worse = moved (>)
      New = now |> List.filter (fun (k, _) -> not (oldBy.ContainsKey k)) |> List.map snd
      Unchanged = both |> List.filter (fun (b, e) -> score b = score e) |> List.length
      NotAnalyzed = gone |> List.filter (read >> not) }

let withBaseline (result: AnalysisResult) before =
    match before with
    | None -> result
    | Some b ->
        let analyzed = result.Files |> List.map _.Path |> Set.ofList
        { result with SinceBaseline = Some (compareQueues b result.Queue (Some analyzed)) }
