/// Cleanup candidates: methods and functions nothing seems to use.
///
/// Counting goes by name and is deliberately conservative: any identifier of
/// that name outside the definition counts as a use, and overrides, interface
/// members, attributed members and entry points are never candidates. It can't
/// see reflection or callers outside the analyzed files, so a public method
/// listed here may still be API; a project names its API namespaces to keep
/// them off the list.
module DotnetMetrics.Cleanup

let private candidateKinds = set [ "method"; "function" ]

let private selfRefs (f: FunctionMetrics) =
    f.References |> List.filter (fun r -> Syntax.referenceName r = f.SimpleName) |> List.length

let private mentionsOf (counts: Map<string, int>) name = Map.tryFind name counts |> Option.defaultValue 0

let private candidates (file: FileMetrics) isPrivate =
    if file.Test then []
    else file.Functions |> List.filter (fun f -> candidateKinds.Contains f.Kind && f.Private = isPrivate && not f.Pinned)

let private entry (file: FileMetrics) (f: FunctionMetrics) = { Path = file.Path; Name = f.Name; Line = f.Line }

let unusedPrivate (files: FileMetrics list) =
    [ for file in files do
          for f in candidates file true do
              if mentionsOf file.Mentions f.SimpleName - selfRefs f <= 0 then yield entry file f ]

let private namespacePattern (pattern: string) =
    System.Text.RegularExpressions.Regex ("^" + System.Text.RegularExpressions.Regex.Escape(pattern).Replace ("\\*", ".*") + "$")

/// Public methods and functions nothing in the project mentions, outside
/// mentions included, API namespaces and paths left out.
let unusedPublic (files: FileMetrics list) (outside: Map<string, int>) root (apiNamespaces: string list) (apiPaths: string list) =
    let total =
        files |> List.map _.Mentions |> List.append [ outside ]
        |> List.fold (fun acc m -> m |> Map.fold (fun a k v -> Map.add k (v + mentionsOf a k) a) acc) Map.empty
    let patterns = apiNamespaces |> List.map namespacePattern
    let api (file: FileMetrics) =
        file.Namespaces |> List.exists (fun ns -> patterns |> List.exists (fun p -> p.IsMatch ns))
        || Paths.excluded apiPaths (Paths.relative root file.Path)
    [ for file in files do
          if not (api file) then
              for f in candidates file false do
                  if mentionsOf total f.SimpleName - selfRefs f <= 0 then yield entry file f ]
