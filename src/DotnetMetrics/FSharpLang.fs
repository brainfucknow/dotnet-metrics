/// The F# adapter: the untyped syntax tree of FSharp.Compiler.Service and its
/// tokenizer read into the model the metrics share.
///
/// The decision table (cyclomatic complexity):
///   if and elif -> 1 each
///   match, match!, function -> 1 per clause after the first, 1 per when guard
///   try/with -> 1 per handler, 1 per when guard
///   while, while!, for -> 1 each
///   && and || -> 1 each
///
/// Cognitive complexity: if adds 1 plus nesting depth, elif a flat 1; match,
/// try/with handlers and loops add 1 plus nesting depth; a run of like logical
/// operators adds a flat 1; lambdas and object expressions add nothing but nest
/// what they hold. A function defined inside another (a local let with
/// arguments) is a named helper, measured as a unit of its own.
module DotnetMetrics.FSharpLang

open System
open System.Collections.Concurrent
open Microsoft.FSharp.Reflection
open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.Syntax
open FSharp.Compiler.Text
open FSharp.Compiler.Tokenization
open DotnetMetrics.Syntax

// --- reading --------------------------------------------------------------

let private checker = lazy (FSharpChecker.Create ())

let private parseTree path source =
    // as an application's last file, so one with no module declaration parses
    let options = { FSharpParsingOptions.Default with SourceFiles = [| path |]; IsExe = true }
    let results = checker.Value.ParseFile (path, SourceText.ofString source, options) |> Async.RunSynchronously
    if results.ParseHadErrors then
        let first =
            results.Diagnostics
            |> Array.tryFind (fun d -> d.Severity = FSharp.Compiler.Diagnostics.FSharpDiagnosticSeverity.Error)
            |> Option.map (fun d -> $"line {d.StartLine}: {d.Message}")
        failwith (defaultArg first "parse error")
    results.ParseTree

// --- generic traversal ----------------------------------------------------
//
// The syntax tree has hundreds of cases; the walkers name the ones that matter
// to a metric and reach every other expression by reflection, so a construct
// they don't know still has its decisions counted.

let private syntaxNamespace = "FSharp.Compiler.Syntax"

let private readers = ConcurrentDictionary<Type, obj -> obj array> ()

let private skipped =
    [ typeof<range>; typeof<Ident>; typeof<SynType>; typeof<SynConst>; typeof<FSharp.Compiler.Xml.PreXmlDoc>; typeof<SynLongIdent>; typeof<SynAttributeList> ]

let private readerFor (t: Type) : obj -> obj array =
    readers.GetOrAdd (t, Func<Type, obj -> obj array> (fun t ->
        if FSharpType.IsUnion (t, true) then
            let tag = FSharpValue.PreComputeUnionTagReader (t, true)
            let cases = FSharpType.GetUnionCases (t, true) |> Array.map (fun c -> FSharpValue.PreComputeUnionReader (c, true))
            fun o -> cases[tag o] o
        elif FSharpType.IsRecord (t, true) then FSharpValue.PreComputeRecordReader (t, true)
        elif FSharpType.IsTuple t then FSharpValue.PreComputeTupleReader t
        else fun _ -> [||]))

let private generic (t: Type) =
    t.IsGenericType && (let d = t.GetGenericTypeDefinition () in d = typedefof<list<_>> || d = typedefof<option<_>>)

let private worthReading (o: obj) =
    not (isNull o)
    && (let t = o.GetType ()
        not (skipped |> List.exists (fun s -> s.IsAssignableFrom t))
        && (generic t || FSharpType.IsTuple t || (t.Namespace = syntaxNamespace)))

/// Every value under o, depth first, descending only where go says so.
let rec private everything (go: obj -> bool) (o: obj) : obj seq =
    seq {
        for field in readerFor (o.GetType ()) o do
            if worthReading field then
                match field with
                | :? System.Collections.IEnumerable as xs when generic (field.GetType ()) ->
                    for x in xs do
                        if worthReading x then
                            yield x
                            if go x then yield! everything go x
                | _ ->
                    yield field
                    if go field then yield! everything go field
    }

/// The expressions directly under o, through anything that isn't an expression.
let private childExprs (o: obj) =
    everything (fun x -> not (x :? SynExpr)) o |> Seq.choose (function :? SynExpr as e -> Some e | _ -> None) |> List.ofSeq

// --- bindings -------------------------------------------------------------

let private headName =
    function
    | SynPat.LongIdent (longDotId = SynLongIdent (id = ids)) when not ids.IsEmpty -> Some (List.last ids).idText
    | SynPat.Named (ident = SynIdent (ident, _)) -> Some ident.idText
    | _ -> None

let rec private stripTyped =
    function
    | SynExpr.Typed (e, _, _) -> stripTyped e
    | SynExpr.Paren (e, _, _, _) -> stripTyped e
    | e -> e

let private bindingExpr (SynBinding (expr = e)) = e

let private hasArgs (SynBinding (headPat = head; expr = e)) =
    match head with
    | SynPat.LongIdent (argPats = SynArgPats.Pats (_ :: _)) -> true
    | _ ->
        match stripTyped e with
        | SynExpr.Lambda _
        | SynExpr.MatchLambda _ -> true
        | _ -> false

let rec private patArity =
    function
    | SynPat.Paren (SynPat.Const (SynConst.Unit, _), _) -> 0
    | SynPat.Const (SynConst.Unit, _) -> 0
    | SynPat.Paren (p, _) -> patArity p
    | SynPat.Typed (p, _, _) -> patArity p
    | SynPat.Tuple (elementPats = ps) -> List.length ps
    | _ -> 1

let private paramCount (SynBinding (headPat = head; expr = e)) =
    match head with
    | SynPat.LongIdent (argPats = SynArgPats.Pats (_ :: _ as ps)) -> ps |> List.sumBy patArity
    | _ ->
        match stripTyped e with
        | SynExpr.Lambda (parsedData = Some (pats, _)) -> pats |> List.sumBy patArity
        | SynExpr.MatchLambda _ -> 1
        | _ -> 0

let private attributeNames (SynBinding (attributes = attrs)) =
    attrs |> List.collect _.Attributes |> List.map (fun a -> attributeName (a.TypeName.LongIdent |> List.map _.idText |> String.concat "."))

let private isPrivateBinding (SynBinding (accessibility = access; headPat = head)) =
    let patternAccess =
        match head with
        | SynPat.LongIdent (accessibility = a)
        | SynPat.Named (accessibility = a) -> a
        | _ -> None
    match Option.orElse patternAccess access with
    | Some (SynAccess.Private _) -> true
    | _ -> false

let private overrides (SynBinding (valData = SynValData (memberFlags = flags))) =
    match flags with
    | Some f -> f.IsOverrideOrExplicitImpl
    | None -> false

let private isProperty (SynBinding (valData = SynValData (memberFlags = flags))) =
    match flags with
    | Some f -> f.MemberKind <> SynMemberKind.Member && f.MemberKind <> SynMemberKind.Constructor && f.MemberKind <> SynMemberKind.ClassConstructor
    | None -> false

// --- expressions ----------------------------------------------------------

let private opName =
    function
    | SynExpr.LongIdent (longDotId = SynLongIdent (id = [ op ])) -> Some op.idText
    | SynExpr.Ident op -> Some op.idText
    | _ -> None

/// An infix application: its operator's compiled name and its operands.
let private (|Infix|_|) =
    function
    | SynExpr.App (_, false, SynExpr.App (_, true, op, left, _), right, _) -> opName op |> Option.map (fun o -> o, left, right)
    | _ -> None

let private logicalOps = set [ "op_BooleanAnd"; "op_BooleanOr" ]

/// Local function bindings directly in an expression: the named helpers.
let private isHelperBinding b = hasArgs b

/// The expressions under e, its helpers' bodies left out.
let private children (e: SynExpr) =
    match e with
    | SynExpr.LetOrUse (bindings = bs; body = body) ->
        (bs |> List.filter (isHelperBinding >> not) |> List.map bindingExpr) @ [ body ]
    | SynExpr.Lambda (parsedData = Some (_, body)) -> [ body ]
    | _ -> childExprs e

let private clauseParts (SynMatchClause (whenExpr = guard; resultExpr = result)) = Option.toList guard @ [ result ]
let private clauseGuarded (SynMatchClause (whenExpr = guard)) = Option.isSome guard

let private matchDecisions clauses =
    List.replicate (max 0 (List.length clauses - 1)) "match" @ (clauses |> List.filter clauseGuarded |> List.map (fun _ -> "when"))

let rec private decisions (e: SynExpr) : string list =
    let own =
        match e with
        | SynExpr.IfThenElse _ -> [ "if" ]
        | SynExpr.Match (clauses = cs)
        | SynExpr.MatchBang (clauses = cs)
        | SynExpr.MatchLambda (matchClauses = cs) -> matchDecisions cs
        | SynExpr.TryWith (withCases = cs) -> (cs |> List.map (fun _ -> "catch")) @ (cs |> List.filter clauseGuarded |> List.map (fun _ -> "when"))
        | SynExpr.While _
        | SynExpr.WhileBang _ -> [ "while" ]
        | SynExpr.For _
        | SynExpr.ForEach _ -> [ "for" ]
        | Infix ("op_BooleanAnd", _, _) -> [ "&&" ]
        | Infix ("op_BooleanOr", _, _) -> [ "||" ]
        | _ -> []
    own @ (children e |> List.collect decisions)

let rec private flowOf (parentOp: string option) (e: SynExpr) : Flow =
    let all (xs: SynExpr seq) = xs |> Seq.map (flowOf None) |> Cognitive.sequence
    let clauses cs = cs |> Seq.collect clauseParts |> all
    match e with
    | SynExpr.IfThenElse (ifExpr = c; thenExpr = t; elseExpr = el) ->
        If (flowOf None c, flowOf None t, (match el with Some x -> Else (flowOf None x) | None -> Leaf))
    | SynExpr.Match (expr = x; clauses = cs)
    | SynExpr.MatchBang (expr = x; clauses = cs) -> Seq (flowOf None x, Nest (clauses cs))
    | SynExpr.MatchLambda (matchClauses = cs) -> Deep (Nest (clauses cs))
    | SynExpr.TryWith (tryExpr = t; withCases = cs) -> Seq (flowOf None t, Nest (clauses cs))
    | SynExpr.While _
    | SynExpr.WhileBang _
    | SynExpr.For _
    | SynExpr.ForEach _ -> Nest (all (children e))
    | Infix (op, l, r) when logicalOps.Contains op ->
        let body = Cognitive.sequence [ flowOf (Some op) l; flowOf (Some op) r ]
        if parentOp = Some op then body else Flat body
    | SynExpr.Lambda _
    | SynExpr.ObjExpr _ -> Deep (all (children e))
    | _ -> all (children e)

/// A binding's body as its own: a function bound to a lambda or `function`
/// doesn't nest what it holds. One with parameters returns that lambda, so it does.
let private bodyFlow (SynBinding (headPat = head; expr = e)) =
    match head, stripTyped e with
    | SynPat.LongIdent (argPats = SynArgPats.Pats (_ :: _)), _ -> flowOf None e
    | _, (SynExpr.Lambda _ | SynExpr.MatchLambda _ as lambda) ->
        match flowOf None lambda with
        | Deep f -> f
        | f -> f
    | _ -> flowOf None e

let rec private lloc (e: SynExpr) : int =
    let own =
        match e with
        | SynExpr.Sequential _ -> 1
        | SynExpr.LetOrUse (bindings = bs) -> bs |> List.filter (isHelperBinding >> not) |> List.length
        | SynExpr.Match (clauses = cs)
        | SynExpr.MatchBang (clauses = cs)
        | SynExpr.MatchLambda (matchClauses = cs)
        | SynExpr.TryWith (withCases = cs) -> List.length cs
        | SynExpr.IfThenElse _
        | SynExpr.While _
        | SynExpr.For _
        | SynExpr.ForEach _ -> 1
        | _ -> 0
    own + (children e |> List.sumBy lloc)

/// The helper bindings under e, not those inside them.
let rec private helpersIn (e: SynExpr) : SynBinding list =
    let own =
        match e with
        | SynExpr.LetOrUse (bindings = bs) -> bs |> List.filter isHelperBinding
        | _ -> []
    own @ (children e |> List.collect helpersIn)

/// Every name a pattern under o binds, as locals.
let private boundNames (o: obj) =
    everything (fun _ -> true) o
    |> Seq.choose (function
        | :? SynPat as p ->
            match p with
            | SynPat.Named (ident = SynIdent (ident, _)) -> Some ident.idText
            | SynPat.LongIdent (longDotId = SynLongIdent (id = [ ident ]); argPats = SynArgPats.Pats []) when Char.IsLower ident.idText[0] -> Some ident.idText
            | _ -> None
        | :? SynSimplePat as p ->
            match p with
            | SynSimplePat.Id (ident = ident) -> Some ident.idText
            | _ -> None
        | :? SynExpr as e ->
            match e with
            | SynExpr.For (ident = ident) -> Some ident.idText
            | _ -> None
        | _ -> None)
    |> Set.ofSeq

// --- tokens ---------------------------------------------------------------

let private closingTokens = set [ ")"; "]"; "}"; "|]"; "|}"; ">]"; ","; ";" ]

type private Lexeme = { Token: Token; Class: FSharpTokenCharKind; EndColumn: int }

let private lex path (lines: string array) =
    let tokenizer = FSharpSourceTokenizer ([], Some path, None, None)
    let mutable state = FSharpTokenizerLexState.Initial
    [ for i in 0 .. lines.Length - 1 do
          let line = lines[i]
          let lt = tokenizer.CreateLineTokenizer line
          let mutable go = true
          while go do
              match lt.ScanToken state with
              | Some info, next ->
                  state <- next
                  let right = min info.RightColumn (line.Length - 1)
                  let text = if info.LeftColumn <= right then line.Substring (info.LeftColumn, right - info.LeftColumn + 1) else ""
                  let kind =
                      match info.CharClass with
                      | FSharpTokenCharKind.Identifier -> Some Identifier
                      | FSharpTokenCharKind.String -> Some StringLiteral
                      | FSharpTokenCharKind.Literal -> Some Literal
                      | FSharpTokenCharKind.Keyword when text = "true" || text = "false" || text = "null" -> Some Literal
                      | FSharpTokenCharKind.Keyword -> Some Keyword
                      | FSharpTokenCharKind.Operator
                      | FSharpTokenCharKind.Delimiter
                      | FSharpTokenCharKind.Default
                      | FSharpTokenCharKind.Text -> Some (if closingTokens.Contains text then Closing else Operator)
                      | _ -> None
                  let token =
                      { Kind = defaultArg kind Operator
                        Text = text
                        Line = i + 1
                        Column = info.LeftColumn + 1 }
                  if text <> "" then yield { Token = token; Class = info.CharClass; EndColumn = right + 1 }
              | None, next ->
                  state <- next
                  go <- false ]

let private isComment (l: Lexeme) =
    l.Class = FSharpTokenCharKind.LineComment || l.Class = FSharpTokenCharKind.Comment

let private isCode (l: Lexeme) = not (isComment l) && l.Class <> FSharpTokenCharKind.WhiteSpace

let private inRange (r: range) (t: Token) =
    (t.Line > r.StartLine || t.Line = r.StartLine && t.Column - 1 >= r.StartColumn)
    && (t.Line < r.EndLine || t.Line = r.EndLine && t.Column - 1 < r.EndColumn)

// --- units ----------------------------------------------------------------

type private Context = { Path: string; Code: Token list }

let rec private unitsOf (ctx: Context) container kind isPrivate pinned (b: SynBinding) : ParsedUnit list =
    let (SynBinding (headPat = head; expr = body)) = b
    let r = b.RangeOfBindingWithRhs
    let name = headName head |> Option.defaultValue "<binding>"
    let helpers = helpersIn body
    let helperRanges = helpers |> List.map _.RangeOfBindingWithRhs
    let ts = ctx.Code |> List.filter (fun t -> inRange r t && helperRanges |> List.forall (fun h -> not (inRange h t)))
    let ofKind kinds = ts |> List.filter (fun t -> List.contains t.Kind kinds) |> List.map _.Text
    let attrs = attributeNames b
    let display = if container = "" then name else container + "." + name
    let locals = boundNames b |> Set.remove name
    let self =
        { Name = name
          Kind = (if attrs |> List.exists testAttributes.Contains then "test" else kind)
          Container = container
          Line = r.StartLine
          Column = r.StartColumn + 1
          EndLine = r.EndLine
          Helpers = helperRanges |> List.map (fun h -> h.StartLine, h.EndLine)
          Params = paramCount b
          Private = isPrivate
          Pinned = pinned || not attrs.IsEmpty || overrides b || name.StartsWith "op_" || name.StartsWith "|"
          Operators = ofKind [ Keyword; Operator ]
          Operands = ofKind [ Identifier; Literal; StringLiteral ]
          Decisions = decisions body
          Flow = bodyFlow b
          Lloc = 1 + lloc body
          Tokens = normalize locals (match ts |> List.skipWhile (fun t -> t.Text <> name) with _ :: rest -> rest | [] -> ts)
          References = references locals ts }
    self :: (helpers |> List.collect (unitsOf ctx display "local-function" true false))

let private longName (ids: Ident list) = ids |> List.map _.idText |> String.concat "."

type private Collected =
    { Units: ParsedUnit list
      Top: SynExpr list
      Namespaces: string list
      Imports: string list
      Declares: string list }

let private empty = { Units = []; Top = []; Namespaces = []; Imports = []; Declares = [] }

let private (++) a b =
    { Units = a.Units @ b.Units
      Top = a.Top @ b.Top
      Namespaces = a.Namespaces @ b.Namespaces
      Imports = a.Imports @ b.Imports
      Declares = a.Declares @ b.Declares }

/// Code outside any function, its helpers measured as units of their own,
/// contained in the value they belong to when it has a name.
let private topLevel ctx container (owned: (string option * SynExpr) list) =
    let inside name =
        match name with
        | Some n when container = "" -> n
        | Some n -> container + "." + n
        | None -> container
    { empty with
        Units = owned |> List.collect (fun (name, e) -> helpersIn e |> List.collect (unitsOf ctx (inside name) "local-function" true false))
        Top = owned |> List.map snd }

let private letBindings ctx container classLet (bs: SynBinding list) =
    let functions, values = bs |> List.partition hasArgs
    { empty with Units = functions |> List.collect (fun b -> unitsOf ctx container "function" (classLet || isPrivateBinding b) false b) }
    ++ topLevel ctx container (values |> List.map (fun (SynBinding (headPat = head; expr = e)) -> headName head, e))

let private memberUnits ctx container pinned (b: SynBinding) =
    unitsOf ctx container (if isProperty b then "property" else "method") (isPrivateBinding b) pinned b

let rec private members ctx container (ms: SynMemberDefn list) =
    ms
    |> List.map (function
        | SynMemberDefn.Member (b, _) -> { empty with Units = memberUnits ctx container false b }
        | SynMemberDefn.GetSetMember (get, set, r, _) ->
            let accessors = (Option.toList get @ Option.toList set) |> List.map (memberUnits ctx container false)
            let property =
                match accessors |> List.map List.head with
                | [ g; s ] ->
                    [ { g with
                          Helpers = g.Helpers @ s.Helpers
                          Params = min g.Params s.Params
                          Private = g.Private && s.Private
                          Pinned = g.Pinned || s.Pinned
                          Operators = g.Operators @ s.Operators
                          Operands = g.Operands @ s.Operands
                          Decisions = g.Decisions @ s.Decisions
                          Flow = Cognitive.sequence [ g.Flow; s.Flow ]
                          Lloc = g.Lloc + s.Lloc - 1
                          Tokens = g.Tokens @ s.Tokens
                          References = g.References @ s.References } ]
                | units -> units
                |> List.map (fun u -> { u with Line = r.StartLine; Column = r.StartColumn + 1; EndLine = r.EndLine })
            { empty with Units = property @ (accessors |> List.collect List.tail) }
        | SynMemberDefn.LetBindings (bindings = bs) -> letBindings ctx container true bs
        | SynMemberDefn.Interface (members = Some ms) ->
            let inner = members ctx container ms
            { inner with Units = inner.Units |> List.map (fun u -> { u with Pinned = true }) }
        | SynMemberDefn.AutoProperty (ident = ident; synExpr = e) -> topLevel ctx container [ Some ident.idText, e ]
        | _ -> empty)
    |> List.fold (++) empty

let private typeDefn ctx container (SynTypeDefn (typeInfo = SynComponentInfo (longId = ids); typeRepr = repr; members = ms)) =
    let name = longName ids
    let inner = if container = "" then name else container + "." + name
    let reprMembers =
        match repr with
        | SynTypeDefnRepr.ObjectModel (members = rms) -> rms
        | _ -> []
    { members ctx inner (reprMembers @ ms) with Declares = [ name ] }

let rec private decls ctx container (ds: SynModuleDecl list) =
    ds
    |> List.map (function
        | SynModuleDecl.Let (_, bs, _) -> letBindings ctx container false bs
        | SynModuleDecl.Types (defns, _) -> defns |> List.map (typeDefn ctx container) |> List.fold (++) empty
        | SynModuleDecl.NestedModule (moduleInfo = SynComponentInfo (longId = ids); decls = inner) ->
            let name = longName ids
            let full = if container = "" then name else container + "." + name
            decls ctx full inner ++ { empty with Declares = [ name ]; Namespaces = [ full ] }
        | SynModuleDecl.Expr (e, _) -> topLevel ctx container [ None, e ]
        | SynModuleDecl.Open (SynOpenDeclTarget.ModuleOrNamespace (SynLongIdent (id = ids), _), _) -> { empty with Imports = [ longName ids ] }
        | SynModuleDecl.NamespaceFragment m -> moduleOrNamespace ctx m
        | _ -> empty)
    |> List.fold (++) empty

and private moduleOrNamespace ctx (SynModuleOrNamespace (longId = ids; kind = kind; decls = ds)) =
    let full = longName ids
    let inner = decls ctx (if kind.IsModule then full else "") ds
    let declared =
        if kind.IsModule then
            { empty with Declares = [ (List.last ids).idText ]; Namespaces = [ full; longName (List.truncate (ids.Length - 1) ids) ] }
        else { empty with Namespaces = [ full ] }
    inner ++ declared

// --- lint -----------------------------------------------------------------

let private lints path (nodes: obj seq) =
    let at rule (r: range) = Lint.finding path r.StartLine (r.StartColumn + 1) rule
    let isBool =
        function
        | SynExpr.Const (SynConst.Bool _, _) -> true
        | _ -> false
    let isZero =
        function
        | SynExpr.Const (SynConst.Int32 0, _) -> true
        | _ -> false
    let isLength =
        function
        | SynExpr.App (funcExpr = SynExpr.LongIdent (longDotId = SynLongIdent (id = [ m; f ]))) ->
            f.idText = "length" && List.contains m.idText [ "List"; "Seq"; "Array" ]
        | _ -> false
    let single =
        function
        | SynExpr.ArrayOrListComputed (false, SynExpr.Sequential _, _) -> false
        | SynExpr.ArrayOrListComputed (false, _, _) -> true
        | SynExpr.ArrayOrList (false, [ _ ], _) -> true
        | _ -> false
    let swallows (SynMatchClause (pat = p; whenExpr = guard; resultExpr = result)) =
        guard.IsNone
        && (match p with SynPat.Wild _ -> true | _ -> false)
        && (match result with SynExpr.Const (SynConst.Unit, _) -> true | _ -> false)
    [ for o in nodes do
              match o with
              | :? SynExpr as x ->
                  match x with
                  | Infix (("op_Equality" | "op_Inequality"), l, r) when isBool l || isBool r -> yield at "bool-literal-comparison" x.Range
                  | Infix (("op_Equality" | "op_Inequality" | "op_GreaterThan"), l, r) when (isLength l && isZero r) || (isZero l && isLength r) ->
                      yield at "length-for-empty" x.Range
                  | Infix ("op_Append", SynExpr.Ident _, r) when single r -> yield at "list-append-single" x.Range
                  | SynExpr.TryWith (withCases = cs) when cs |> List.exists swallows -> yield at "empty-catch" x.Range
                  | _ -> ()
              | _ -> () ]
    |> List.distinct

// --- the file -------------------------------------------------------------

let parse (path: string) (source: string) : ParsedFile =
    let tree = parseTree path source
    let lines = source.Replace("\r\n", "\n").Split '\n'
    let lines = if lines.Length > 0 && lines[lines.Length - 1] = "" then lines[.. lines.Length - 2] else lines
    let lexemes = lex path lines
    let code = lexemes |> List.filter isCode |> List.map _.Token
    let ctx = { Path = path; Code = code }
    let collected =
        match tree with
        | ParsedInput.ImplFile file -> file.Contents |> List.map (moduleOrNamespace ctx) |> List.fold (++) empty
        | ParsedInput.SigFile _ -> empty
    let classes =
        lineClasses lines.Length (lexemes |> List.filter isCode |> List.map _.Token.Line) (lexemes |> List.filter isComment |> List.map _.Token.Line)
    let comments =
        lexemes
        |> List.filter isComment
        |> List.groupBy _.Token.Line
        |> List.map (fun (line, ls) ->
            let first = ls |> List.minBy _.Token.Column
            line, first.Token.Column, lines[line - 1].Substring (first.Token.Column - 1))
    let extents =
        let fromUnits = collected.Units |> List.map (fun u -> u.Line, u.EndLine)
        let fromTop = collected.Top |> List.map (fun e -> e.Range.StartLine, e.Range.EndLine)
        fromUnits @ fromTop
    { Namespaces = collected.Namespaces |> List.filter ((<>) "") |> List.distinct
      Imports = collected.Imports |> List.distinct
      Declares = collected.Declares |> List.distinct
      Mentions = mentions code
      TopDecisions = collected.Top |> List.collect decisions
      TopFlow = collected.Top |> List.map (flowOf None) |> Cognitive.sequence
      Units = collected.Units
      Tokens = normalize (boundNames tree) code
      Classes = classes
      Ignores = ignoreMarkers classes extents comments
      Lints = lints path (everything (fun _ -> true) tree) }
