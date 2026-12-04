/// How a function sits in the call graph. An edge (caller, callee) says caller
/// refers to callee. Fan-in is how many distinct functions refer to one,
/// fan-out how many it refers to; recursion counts for neither. Reach, the
/// functions that refer to it at any distance, is what a change to it can break.
module DotnetMetrics.Calls

/// The reach past which a function counts as depended on by everything.
let reachCap = 100

let private others edges =
    edges |> Seq.filter (fun (a, b) -> a <> b) |> Seq.distinct

let fanIn edges = others edges |> Seq.countBy snd |> Map.ofSeq
let fanOut edges = others edges |> Seq.countBy fst |> Map.ofSeq

/// 1 with nothing depending on it, rising on a log scale to 2 at reachCap.
let reachFactor reach =
    1.0 + log (1.0 + float (min reach reachCap)) / log (1.0 + float reachCap)

/// For each node, how many others reach it through the edges.
let reach (edges: ('a * 'a) seq) : Map<'a, int> =
    let callers =
        others edges |> Seq.groupBy snd |> Seq.map (fun (k, es) -> k, Seq.map fst es |> List.ofSeq) |> Map.ofSeq
    let reachOf node =
        let rec walk seen =
            function
            | [] -> seen
            | x :: rest ->
                let next = Map.tryFind x callers |> Option.defaultValue [] |> List.filter (fun c -> not (Set.contains c seen))
                walk (Set.union seen (Set.ofList next)) (next @ rest)
        walk Set.empty [ node ] |> Set.remove node |> Set.count
    callers |> Map.map (fun node _ -> reachOf node)
