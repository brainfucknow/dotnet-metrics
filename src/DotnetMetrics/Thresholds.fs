/// The limits the report judges code by, and a project's own from its config.
/// A project names only what it changes; the rest keep their defaults.
module DotnetMetrics.Thresholds

let defaults: Limits =
    Map [ "cyclomatic", Map [ "warning", 10.0; "critical", 20.0 ]
          "cognitive", Map [ "warning", 15.0; "critical", 25.0 ]
          "nesting", Map [ "warning", 3.0; "critical", 5.0 ]
          "lines", Map [ "warning", 20.0; "critical", 50.0 ]
          "params", Map [ "warning", 4.0; "critical", 7.0 ]
          "maintainability", Map [ "warning", 38.0; "critical", 10.0 ]
          "file-lines", Map [ "warning", 500.0; "critical", 1000.0 ]
          "efferent", Map [ "warning", 19.0; "critical", 39.0 ]
          "hotspot",
          Map [ "warning", 0.5; "critical", 0.8; "min-changes", 3.0; "changes-floor", 20.0; "complexity-floor", 100.0 ]
          "unusual", Map [ "z", Entropy.zLimit ]
          "duplicates", Map [ "max-distance", Compression.maxDistance; "min-tokens", float Compression.minTokens ] ]

/// The rules over counts, where higher is worse and limits are whole numbers.
let countRules = [ "cyclomatic"; "cognitive"; "nesting"; "lines"; "params"; "file-lines"; "efferent" ]

let get (t: Limits) rule key = t |> Map.find rule |> Map.find key

let private whole x = x >= 0.0 && x = floor x
let private share x = 0.0 <= x && x <= 1.0
let private positive x = x > 0.0
let private anyNumber (_: float) = true

let private checks: Map<string, Map<string, (float -> bool) * string>> =
    let counts = Map [ "warning", (whole, "a whole number"); "critical", (whole, "a whole number") ]
    [ for r in countRules -> r, counts ]
    @ [ "maintainability", Map [ "warning", (anyNumber, "a number"); "critical", (anyNumber, "a number") ]
        "hotspot",
        Map [ "warning", (share, "between 0 and 1")
              "critical", (share, "between 0 and 1")
              "min-changes", (whole, "a whole number")
              "changes-floor", (whole, "a whole number")
              "complexity-floor", (whole, "a whole number") ]
        "unusual", Map [ "z", (positive, "a positive number") ]
        "duplicates", Map [ "max-distance", (share, "between 0 and 1"); "min-tokens", (whole, "a whole number") ] ]
    |> Map.ofList

let withDefaults (own: Limits) : Limits =
    own |> Map.fold (fun acc k v -> Map.change k (Option.map (fun d -> Map.fold (fun m sk sv -> Map.add sk sv m) d v)) acc) defaults

let private keyProblems rule (limits: Map<string, float>) =
    match Map.tryFind rule checks with
    | None -> [ $"unknown threshold {rule}" ]
    | Some allowed ->
        [ for KeyValue (key, x) in limits do
              match Map.tryFind key allowed with
              | None -> yield $"unknown threshold {rule}.{key}"
              | Some (ok, what) when not (ok x) -> yield $"{rule}.{key} should be {what}"
              | Some _ -> () ]

let private orderProblems merged =
    [ for k in countRules @ [ "hotspot" ] do
          if get merged k "warning" > get merged k "critical" then
              yield $"{k}.warning should be at most its critical"
      if get merged "maintainability" "warning" < get merged "maintainability" "critical" then
          yield "maintainability.warning should be at least its critical, since lower is worse" ]

/// Everything wrong with a project's thresholds.
let problems (own: Limits) =
    match own |> Seq.collect (fun (KeyValue (k, v)) -> keyProblems k v) |> List.ofSeq with
    | [] -> orderProblems (withDefaults own)
    | ps -> ps
