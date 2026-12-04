/// The call graph between a project's functions, by name.
///
/// There is no semantic model here, only syntax, so a reference resolves to a
/// function of that name: one in the same type or module first, then one in
/// the same file, then the only one in the project. A name several functions
/// elsewhere share stays unresolved rather than guessed at. Test code is left
/// out of the graph, so a function only tests call has no callers.
module DotnetMetrics.CallGraph

type private Node = { File: int; Index: int }

/// The files with :FanIn, :FanOut and :Reach set on every function that isn't a test.
let annotate (files: FileMetrics list) =
    let fs = Array.ofList files
    let nodes =
        [ for i, f in Array.indexed fs do
              if not f.Test then
                  for j, fn in List.indexed f.Functions do
                      if fn.Kind <> "test" then yield { File = i; Index = j }, fn ]
    // VB resolves a name whatever its case; C# and F# only as written
    let byName = nodes |> List.groupBy (fun (_, fn) -> fn.SimpleName) |> Map.ofList
    let byLowerName = nodes |> List.groupBy (fun (_, fn) -> Syntax.nameKey "vb" fn.SimpleName) |> Map.ofList
    let containers = nodes |> List.map (fun (_, fn) -> fn.Container) |> List.distinct
    let instance (q: string) = q = "this" || q = "base" || q = "x" || q.StartsWith "_" || System.Char.IsLower q[0]
    let resolve (caller: Node) (callerFn: FunctionMetrics) (reference: string) =
        let language = fs[caller.File].Language
        let name = Syntax.referenceName reference
        let qualifier = if name = reference then None else Some (reference.Substring (0, reference.Length - name.Length - 1))
        let named = if Syntax.caseInsensitive language then Map.tryFind (Syntax.nameKey language name) byLowerName else Map.tryFind name byName
        let inContainer q (fn: FunctionMetrics) = Syntax.endsWithName language fn.Container q
        match named, qualifier with
        | None, _ -> []
        | Some candidates, Some q when containers |> List.exists (fun c -> Syntax.endsWithName language c q) ->
            candidates |> List.filter (fun (n, fn) -> n <> caller && inContainer q fn) |> List.map fst
        | Some _, Some q when not (instance q) -> []
        | Some candidates, _ ->
            let candidates = candidates |> List.filter (fun (n, _) -> n <> caller)
            let sameContainer = candidates |> List.filter (fun (n, fn) -> n.File = caller.File && fn.Container = callerFn.Container)
            let sameFile = candidates |> List.filter (fun (n, _) -> n.File = caller.File)
            match sameContainer, sameFile, candidates with
            | (_ :: _ as xs), _, _ -> xs
            | [], (_ :: _ as xs), _ -> xs
            | [], [], [ x ] -> [ x ]
            | _ -> []
            |> List.map fst
    let edges =
        [ for node, fn in nodes do
              for name in List.distinct fn.References do
                  for target in resolve node fn name do
                      yield node, target ]
    let fanIn = Calls.fanIn edges
    let fanOut = Calls.fanOut edges
    let reach = Calls.reach edges
    let inGraph = nodes |> List.map fst |> Set.ofList
    fs
    |> Array.mapi (fun i f ->
        { f with
            Functions =
                f.Functions
                |> List.mapi (fun j fn ->
                    let n = { File = i; Index = j }
                    if inGraph.Contains n then
                        let count m = Map.tryFind n m |> Option.defaultValue 0 |> Some
                        { fn with FanIn = count fanIn; FanOut = count fanOut; Reach = count reach }
                    else fn) })
    |> List.ofArray
