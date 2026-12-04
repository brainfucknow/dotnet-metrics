/// What the language adapters share: token kinds, the normalized token stream
/// compression measures, Halstead counting and ignore markers.
module DotnetMetrics.Syntax

open System.Text.RegularExpressions

type TokenKind =
    | Identifier
    | Literal
    | StringLiteral
    | Keyword
    | Operator
    | Closing

type Token = { Kind: TokenKind; Text: string; Line: int; Column: int }

/// Code without its spelling: locals numbered $0, $1... by first appearance,
/// every string one placeholder, a run of string pieces one string.
let normalize (locals: Set<string>) (tokens: Token seq) =
    let ids = System.Collections.Generic.Dictionary<string, int> ()
    let local name =
        match ids.TryGetValue name with
        | true, i -> $"${i}"
        | _ ->
            ids[name] <- ids.Count
            $"${ids.Count - 1}"
    tokens
    |> Seq.fold
        (fun (acc, inString) t ->
            match t.Kind with
            | StringLiteral when inString -> acc, true
            | StringLiteral -> "\"\"" :: acc, true
            | Identifier when locals.Contains t.Text -> local t.Text :: acc, false
            | _ -> t.Text :: acc, false)
        ([], false)
    |> fst
    |> List.rev

let private marker = Regex ("^(?://+|/\\*+|\\(\\*+|'+|[Rr][Ee][Mm]\\b)[ \\t]*dotnet-metrics:ignore\\b(?:[ \\t]+([a-z0-9\\-, \\t]+))?")

/// The ignore markers among comments (line, column, text). A marker covers the
/// widest of the extents (first line, last line) that start first after it,
/// with nothing but blank and comment lines between.
let ignoreMarkers (classes: LineClass array) (extents: (int * int) list) (comments: (int * int * string) seq) =
    let onlyGapsBetween a b =
        seq { a + 1 .. b - 1 } |> Seq.forall (fun l -> l < 1 || l > classes.Length || classes[l - 1] <> Code)
    comments
    |> Seq.choose (fun (line, column, text) ->
        let m = marker.Match text
        if not m.Success then None
        else
            let rules =
                if m.Groups[1].Success then
                    match m.Groups[1].Value.Split ([| ','; ' '; '\t' |], System.StringSplitOptions.RemoveEmptyEntries) with
                    | [||] -> None
                    | names -> Some (Set.ofArray names)
                else None
            let following = extents |> List.filter (fun (s, _) -> s > line && onlyGapsBetween line s)
            match following with
            | [] -> Some { Line = line; Column = column; From = line + 1; To = line + 1; Rules = rules }
            | _ ->
                let start = following |> List.map fst |> List.min
                let stop = following |> List.filter (fst >> (=) start) |> List.map snd |> List.max
                Some { Line = line; Column = column; From = start; To = stop; Rules = rules })
    |> List.ofSeq

/// The class of each line from what each holds: code anywhere makes it code.
let lineClasses lineCount (code: int seq) (comment: int seq) =
    let classes = Array.create lineCount Blank
    for l in comment do
        if l >= 1 && l <= lineCount then classes[l - 1] <- Comment
    for l in code do
        if l >= 1 && l <= lineCount then classes[l - 1] <- Code
    classes

let lineCount (source: string) =
    if source.Length = 0 then 0
    else
        let n = source |> Seq.filter ((=) '\n') |> Seq.length
        if source.EndsWith "\n" then n else n + 1

/// The names code refers to: a name, or Qualifier.name when it follows a dot
/// after another name. Locals are left out, since they can't be functions
/// elsewhere.
let references (locals: Set<string>) (tokens: Token list) =
    let rec go acc =
        function
        | { Kind = Identifier; Text = q } :: { Kind = Operator; Text = "." } :: ({ Kind = Identifier; Text = n } :: _ as rest) ->
            go ((q + "." + n) :: (if locals.Contains q then [] else [ q ]) @ acc) (List.tail rest)
        | { Kind = Identifier; Text = n } :: rest -> go (if locals.Contains n then acc else n :: acc) rest
        | _ :: rest -> go acc rest
        | [] -> List.rev acc
    go [] tokens

/// The last segment of a reference.
let referenceName (reference: string) =
    match reference.LastIndexOf '.' with
    | -1 -> reference
    | i -> reference.Substring (i + 1)

/// Does code in a language name things regardless of case, as VB does?
let caseInsensitive (language: string) = language = "vb"

let private comparison language =
    if caseInsensitive language then System.StringComparison.OrdinalIgnoreCase else System.StringComparison.Ordinal

/// Do two names mean the same thing to code in language?
let sameName language (a: string) (b: string) = System.String.Equals (a, b, comparison language)

/// Does name end with .suffix, or equal it, to code in language?
let endsWithName language (name: string) (suffix: string) =
    sameName language name suffix || name.EndsWith ("." + suffix, comparison language)

/// A name as a key that code in language would look it up by.
let nameKey language (name: string) = if caseInsensitive language then name.ToLowerInvariant () else name

let mentions (tokens: Token seq) =
    tokens |> Seq.filter (fun t -> t.Kind = Identifier) |> Seq.countBy _.Text |> Map.ofSeq

let testAttributes =
    set [ "Fact"; "Theory"; "Test"; "TestCase"; "TestCaseSource"; "TestMethod"; "DataTestMethod"; "Property"; "Tests" ]

/// An attribute's name as written, without namespace or Attribute suffix, to code in language.
let attributeNameIn language (name: string) =
    let last = name.Split('.') |> Array.last
    if last.EndsWith ("Attribute", comparison language) && last.Length > 9 then last.Substring (0, last.Length - 9) else last

/// An attribute's name as written, without namespace or Attribute suffix.
let attributeName (name: string) = attributeNameIn "" name

/// Does an attribute name mark a test, to code in language?
let isTestAttribute language (name: string) = testAttributes |> Set.exists (sameName language name)
