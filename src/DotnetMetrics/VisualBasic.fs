/// The Visual Basic adapter: Roslyn's VB syntax tree read into the model the
/// metrics share.
///
/// The decision table (cyclomatic complexity), one each:
///   If and ElseIf (block or single-line), If(c, a, b), If(a, b), While,
///   Do...Loop, For, For Each, Catch, a Case other than Case Else, AndAlso,
///   OrElse, ?.
///
/// Cognitive complexity: If, ternary If, Select Case, loops and Catch add 1
/// plus nesting depth; ElseIf adds a flat 1; a run of like logical operators
/// adds a flat 1; GoTo adds a flat 1; lambdas add nothing but nest what they
/// hold. VB has no local functions, so a unit has no helpers.
module DotnetMetrics.VisualBasic

open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.VisualBasic
open Microsoft.CodeAnalysis.VisualBasic.Syntax
open DotnetMetrics.Syntax

let private parseOptions = VisualBasicParseOptions (LanguageVersion.Latest, DocumentationMode.Parse)

let private lineSpan (n: SyntaxNode) = n.SyntaxTree.GetLineSpan n.Span
let private startLine (n: SyntaxNode) = (lineSpan n).StartLinePosition.Line + 1
let private endLine (n: SyntaxNode) = (lineSpan n).EndLinePosition.Line + 1
let private startColumn (n: SyntaxNode) = (lineSpan n).StartLinePosition.Character + 1

/// The nodes under n, not descending into (nor yielding) those stop picks.
let rec private within (stop: SyntaxNode -> bool) (n: SyntaxNode) : SyntaxNode seq =
    seq {
        for c in n.ChildNodes () do
            if not (stop c) then
                yield c
                yield! within stop c
    }

// --- tokens ---------------------------------------------------------------

let private literalKinds =
    set [ SyntaxKind.IntegerLiteralToken
          SyntaxKind.DecimalLiteralToken
          SyntaxKind.FloatingLiteralToken
          SyntaxKind.DateLiteralToken
          SyntaxKind.CharacterLiteralToken
          SyntaxKind.TrueKeyword
          SyntaxKind.FalseKeyword
          SyntaxKind.NothingKeyword ]

let private stringKinds =
    set [ SyntaxKind.StringLiteralToken
          SyntaxKind.InterpolatedStringTextToken
          SyntaxKind.DollarSignDoubleQuoteToken
          SyntaxKind.DoubleQuoteToken ]

let private closing = set [ SyntaxKind.CloseParenToken; SyntaxKind.CloseBraceToken; SyntaxKind.CommaToken ]

let private tokenKind (t: SyntaxToken) =
    let k = t.Kind ()
    if k = SyntaxKind.IdentifierToken then Identifier
    elif literalKinds.Contains k then Literal
    elif stringKinds.Contains k then StringLiteral
    elif SyntaxFacts.IsKeywordKind k then Keyword
    elif closing.Contains k then Closing
    else Operator

let private token (t: SyntaxToken) =
    let span = t.SyntaxTree.GetLineSpan t.Span
    { Kind = tokenKind t
      Text = t.ValueText |> fun v -> if tokenKind t = Identifier then v else t.Text
      Line = span.StartLinePosition.Line + 1
      Column = span.StartLinePosition.Character + 1 }

let private ignoredTokens =
    set [ SyntaxKind.EndOfFileToken; SyntaxKind.StatementTerminatorToken; SyntaxKind.EmptyToken ]

let private tokensOf (n: SyntaxNode) =
    n.DescendantTokens ()
    |> Seq.filter (fun t -> not (ignoredTokens.Contains (t.Kind ())) && not t.IsMissing && t.Span.Length > 0)
    |> Seq.map token
    |> List.ofSeq

let private declaredNames (n: SyntaxNode) : string seq =
    match n with
    | :? ParameterSyntax as p -> [ p.Identifier.Identifier.ValueText ]
    | :? VariableDeclaratorSyntax as v -> v.Names |> Seq.map _.Identifier.ValueText
    | :? ForStatementSyntax as f -> [ f.ControlVariable.ToString () ]
    | :? ForEachStatementSyntax as f -> [ f.ControlVariable.ToString () ]
    | :? CatchStatementSyntax as c when not (isNull c.IdentifierName) -> [ c.IdentifierName.Identifier.ValueText ]
    | :? CollectionRangeVariableSyntax as r -> [ r.Identifier.Identifier.ValueText ]
    | :? ExpressionRangeVariableSyntax as r when not (isNull r.NameEquals) -> [ r.NameEquals.Identifier.Identifier.ValueText ]
    | _ -> []

let private locals (n: SyntaxNode) =
    n.DescendantNodesAndSelf ()
    |> Seq.collect declaredNames
    |> Seq.filter (fun s -> s <> "" && s |> Seq.forall (fun c -> System.Char.IsLetterOrDigit c || c = '_'))
    |> Set.ofSeq

// --- decisions and flow ---------------------------------------------------

let private decision (n: SyntaxNode) =
    match n.Kind () with
    | SyntaxKind.MultiLineIfBlock
    | SyntaxKind.SingleLineIfStatement -> Some "if"
    | SyntaxKind.ElseIfBlock -> Some "elseif"
    | SyntaxKind.TernaryConditionalExpression -> Some "?:"
    | SyntaxKind.BinaryConditionalExpression -> Some "??"
    | SyntaxKind.WhileBlock -> Some "while"
    | SyntaxKind.SimpleDoLoopBlock
    | SyntaxKind.DoWhileLoopBlock
    | SyntaxKind.DoUntilLoopBlock
    | SyntaxKind.DoLoopWhileBlock
    | SyntaxKind.DoLoopUntilBlock -> Some "do"
    | SyntaxKind.ForBlock -> Some "for"
    | SyntaxKind.ForEachBlock -> Some "foreach"
    | SyntaxKind.CatchBlock -> Some "catch"
    | SyntaxKind.CaseBlock -> Some "case"
    | SyntaxKind.AndAlsoExpression -> Some "andalso"
    | SyntaxKind.OrElseExpression -> Some "orelse"
    | SyntaxKind.ConditionalAccessExpression -> Some "?."
    | _ -> None

let private decisions stop (n: SyntaxNode) = within stop n |> Seq.choose decision |> List.ofSeq

let private logical (n: SyntaxNode) =
    n.IsKind SyntaxKind.AndAlsoExpression || n.IsKind SyntaxKind.OrElseExpression || n.IsKind SyntaxKind.BinaryConditionalExpression

let private loop (n: SyntaxNode) =
    n :? WhileBlockSyntax || n :? DoLoopBlockSyntax || n :? ForOrForEachBlockSyntax

let rec private flow (stop: SyntaxNode -> bool) (n: SyntaxNode) : Flow =
    let children (x: SyntaxNode) = x.ChildNodes () |> Seq.filter (stop >> not) |> Seq.map (flow stop) |> Cognitive.sequence
    let all (xs: SyntaxNode seq) = xs |> Seq.filter (fun x -> not (isNull x || stop x)) |> Seq.map (flow stop) |> Cognitive.sequence
    let ofNode (x: SyntaxNode) = if isNull x || stop x then Leaf else flow stop x
    match n with
    | :? MultiLineIfBlockSyntax as b ->
        let elseFlow = if isNull b.ElseBlock then Leaf else Else (all (b.ElseBlock.Statements |> Seq.cast))
        let chain =
            Seq.foldBack
                (fun (ei: ElseIfBlockSyntax) rest -> Else (If (ofNode ei.ElseIfStatement.Condition, all (ei.Statements |> Seq.cast), rest)))
                b.ElseIfBlocks
                elseFlow
        If (ofNode b.IfStatement.Condition, all (b.Statements |> Seq.cast), chain)
    | :? SingleLineIfStatementSyntax as s ->
        let elseFlow = if isNull s.ElseClause then Leaf else Else (all (s.ElseClause.Statements |> Seq.cast))
        If (ofNode s.Condition, all (s.Statements |> Seq.cast), elseFlow)
    | :? TernaryConditionalExpressionSyntax as c -> If (ofNode c.Condition, ofNode c.WhenTrue, Else (ofNode c.WhenFalse))
    | :? SelectBlockSyntax as s -> Seq (ofNode s.SelectStatement, Nest (all (s.CaseBlocks |> Seq.cast)))
    | _ when loop n -> Nest (children n)
    | :? CatchBlockSyntax -> Nest (children n)
    | _ when logical n -> if not (isNull n.Parent) && n.Parent.Kind () = n.Kind () then children n else Flat (children n)
    | :? LambdaExpressionSyntax -> Deep (children n)
    | :? GoToStatementSyntax -> Flat Leaf
    | _ -> children n

// --- units ----------------------------------------------------------------

let private isUnitNode (n: SyntaxNode) =
    match n with
    | :? AccessorBlockSyntax -> false
    | :? MethodBlockBaseSyntax -> true
    | :? PropertyBlockSyntax -> true
    | :? EventBlockSyntax -> true
    | _ -> false

let private noHelpers (_: SyntaxNode) = false

let private containerOf (n: SyntaxNode) =
    n.Ancestors ()
    |> Seq.choose (function
        | :? TypeBlockSyntax as t -> Some t.BlockStatement.Identifier.ValueText
        | _ -> None)
    |> Seq.rev
    |> String.concat "."

/// The statement that declares a unit: its name, modifiers and attributes.
let private header (n: SyntaxNode) : DeclarationStatementSyntax =
    match n with
    | :? MethodBlockBaseSyntax as m -> m.BlockStatement :> DeclarationStatementSyntax
    | :? PropertyBlockSyntax as p -> p.PropertyStatement
    | :? EventBlockSyntax as e -> e.EventStatement
    | _ -> null

let private attributes (n: SyntaxNode) =
    match header n with
    | :? MethodBaseSyntax as m -> m.AttributeLists |> Seq.collect _.Attributes |> Seq.map (fun a -> attributeNameIn "vb" (a.Name.ToString ())) |> List.ofSeq
    | _ -> []

let private modifiers (n: SyntaxNode) =
    match header n with
    | :? MethodBaseSyntax as m -> m.Modifiers |> Seq.map (fun t -> t.ValueText.ToLowerInvariant ()) |> Set.ofSeq
    | _ -> Set.empty

let private inInterface (n: SyntaxNode) = n.Parent :? InterfaceBlockSyntax

/// Members are Public unless they say otherwise.
let private isPrivate (n: SyntaxNode) = (modifiers n).Contains "private"

let private nameAndKind (n: SyntaxNode) =
    match header n with
    | :? MethodStatementSyntax as m -> m.Identifier.ValueText, "method"
    | :? SubNewStatementSyntax -> "New", "constructor"
    | :? OperatorStatementSyntax as o -> "Operator " + o.OperatorToken.ValueText, "operator"
    | :? PropertyStatementSyntax as p -> p.Identifier.ValueText, "property"
    | :? EventStatementSyntax as e -> e.Identifier.ValueText, "event"
    | _ -> n.Kind().ToString (), "member"

let private paramCount (n: SyntaxNode) =
    match header n with
    | :? MethodBaseSyntax as m when not (isNull m.ParameterList) -> m.ParameterList.Parameters.Count
    | _ -> 0

let private pinnedNames = set [ "Main"; "Dispose"; "ToString"; "Equals"; "GetHashCode"; "CompareTo"; "Finalize" ]

let private pinned (n: SyntaxNode) name =
    let ms = modifiers n
    let handlesOrImplements =
        match header n with
        | :? MethodStatementSyntax as m -> not (isNull m.HandlesClause) || not (isNull m.ImplementsClause)
        | :? PropertyStatementSyntax as p -> not (isNull p.ImplementsClause)
        | _ -> false
    let typeHasBase =
        match n.Parent with
        | :? TypeBlockSyntax as t -> t.Inherits.Count > 0 || t.Implements.Count > 0
        | _ -> false
    not (List.isEmpty (attributes n))
    || [ "overrides"; "mustoverride"; "partial" ] |> List.exists ms.Contains
    || handlesOrImplements
    || inInterface n
    || pinnedNames |> Set.exists (sameName "vb" name)
    || (typeHasBase && not (isPrivate n))

let private lloc (n: SyntaxNode) =
    within noHelpers n
    |> Seq.filter (fun x -> x :? ExecutableStatementSyntax && not (x :? EndBlockStatementSyntax))
    |> Seq.length

let private unitOf (n: SyntaxNode) : ParsedUnit =
    let ts = tokensOf n
    let name, kind = nameAndKind n
    let kind = if kind = "method" && attributes n |> List.exists (isTestAttribute "vb") then "test" else kind
    let code =
        match n with
        | :? MethodBlockBaseSyntax as m ->
            let ps = if isNull m.BlockStatement.ParameterList then [] else tokensOf m.BlockStatement.ParameterList
            ps @ (m.Statements |> Seq.collect tokensOf |> List.ofSeq)
        | :? PropertyBlockSyntax as p -> p.Accessors |> Seq.collect (fun a -> a.Statements |> Seq.collect tokensOf) |> List.ofSeq
        | _ -> ts
    let tokensOfKind kinds = ts |> List.filter (fun t -> List.contains t.Kind kinds) |> List.map _.Text
    { Name = name
      Kind = kind
      Container = containerOf n
      Line = startLine n
      Column = startColumn n
      EndLine = endLine n
      Helpers = []
      Params = paramCount n
      Private = isPrivate n
      Pinned = pinned n name
      Operators = tokensOfKind [ Keyword; Operator ]
      Operands = tokensOfKind [ Identifier; Literal; StringLiteral ]
      Decisions = decisions noHelpers n
      Flow = flow noHelpers n
      Lloc = lloc n
      Tokens = normalize (locals n) code
      References = references (locals n) ts }

// --- lint -----------------------------------------------------------------

let private isBoolLiteral (e: ExpressionSyntax) =
    e.IsKind SyntaxKind.TrueLiteralExpression || e.IsKind SyntaxKind.FalseLiteralExpression

let private isZero (e: ExpressionSyntax) = e.IsKind SyntaxKind.NumericLiteralExpression && e.ToString () = "0"

let private isCountCall (e: ExpressionSyntax) =
    match e with
    | :? InvocationExpressionSyntax as i ->
        (isNull i.ArgumentList || i.ArgumentList.Arguments.Count = 0)
        && (match i.Expression with
            | :? MemberAccessExpressionSyntax as m -> sameName "vb" m.Name.Identifier.ValueText "Count"
            | _ -> false)
    | _ -> false

let private inLoopBody (n: SyntaxNode) =
    n.Ancestors ()
    |> Seq.takeWhile (fun a -> not (a :? LambdaExpressionSyntax || isUnitNode a))
    |> Seq.exists loop

/// Is e a string literal, a & concatenation, or a + that adds a string?
/// Without types, conservatively nothing else is taken for a string.
let rec private isStringValue (e: ExpressionSyntax) =
    match e with
    | :? ParenthesizedExpressionSyntax as p -> isStringValue p.Expression
    | :? BinaryExpressionSyntax as b when b.IsKind SyntaxKind.AddExpression -> isStringValue b.Left || isStringValue b.Right
    | _ -> e.IsKind SyntaxKind.ConcatenateExpression || e.IsKind SyntaxKind.StringLiteralExpression || e :? InterpolatedStringExpressionSyntax

let private isOne (e: ExpressionSyntax) = e.IsKind SyntaxKind.NumericLiteralExpression && e.ToString () = "1"

/// Does b compare a Count() call with none, as Any() would?
let private comparesCountWithNone (b: BinaryExpressionSyntax) =
    let count, other, flipped = if isCountCall b.Left then b.Left, b.Right, false else b.Right, b.Left, true
    isCountCall count
    && match b.Kind (), flipped with
       | (SyntaxKind.EqualsExpression | SyntaxKind.NotEqualsExpression), _
       | SyntaxKind.GreaterThanExpression, false
       | SyntaxKind.LessThanExpression, true -> isZero other
       | SyntaxKind.GreaterThanOrEqualExpression, false
       | SyntaxKind.LessThanOrEqualExpression, true -> isOne other
       | _ -> false

let private lints path (root: SyntaxNode) =
    let at ruleId (n: SyntaxNode) = Lint.finding path (startLine n) (startColumn n) ruleId
    [ for n in root.DescendantNodes () do
          match n with
          | :? CatchBlockSyntax as c when c.Statements.Count = 0 ->
              let commented = c.DescendantTrivia () |> Seq.exists (fun t -> t.IsKind SyntaxKind.CommentTrivia)
              if not commented then yield at "empty-catch" n
          | :? ThrowStatementSyntax as t when (t.Expression :? IdentifierNameSyntax) ->
              let name = (t.Expression :?> IdentifierNameSyntax).Identifier.ValueText
              let caught =
                  n.Ancestors ()
                  |> Seq.tryPick (function :? CatchBlockSyntax as c -> Some c | _ -> None)
                  |> Option.bind (fun c -> Option.ofObj c.CatchStatement.IdentifierName)
                  |> Option.map _.Identifier.ValueText
              if caught |> Option.exists (fun c -> System.String.Equals (c, name, System.StringComparison.OrdinalIgnoreCase)) then
                  yield at "rethrow-caught" n
          | :? MethodBlockSyntax as m ->
              let s = m.SubOrFunctionStatement
              let isAsync = s.Modifiers |> Seq.exists (fun t -> t.IsKind SyntaxKind.AsyncKeyword)
              let ps = if isNull s.ParameterList then 0 else s.ParameterList.Parameters.Count
              let handler = not (isNull s.HandlesClause) || ps = 2
              if m.IsKind SyntaxKind.SubBlock && isAsync && not handler then yield at "async-void" n
              let isPublic = s.Modifiers |> Seq.exists (fun t -> t.IsKind SyntaxKind.PublicKeyword)
              let documented = s.GetLeadingTrivia () |> Seq.exists (fun t -> t.IsKind SyntaxKind.DocumentationCommentTrivia)
              if isPublic && not documented then yield at "missing-docstring" n
          | :? InvocationExpressionSyntax as i when not (isNull i.Expression) ->
              let callee = i.Expression.ToString ()
              if sameName "vb" callee "GC.Collect" || sameName "vb" callee "System.GC.Collect" then yield at "gc-collect" n
              match i.Expression with
              | :? MemberAccessExpressionSyntax as m when isNull i.ArgumentList || i.ArgumentList.Arguments.Count = 0 ->
                  let name = m.Name.Identifier.ValueText
                  let blocking =
                      sameName "vb" name "Wait"
                      || sameName "vb" name "GetResult"
                         && not (isNull m.Expression)
                         && m.Expression.ToString().EndsWith ("GetAwaiter()", System.StringComparison.OrdinalIgnoreCase)
                  if blocking then yield at "blocking-wait" n
              | _ -> ()
          | :? BinaryExpressionSyntax as b when b.IsKind SyntaxKind.EqualsExpression || b.IsKind SyntaxKind.NotEqualsExpression ->
              if isBoolLiteral b.Left || isBoolLiteral b.Right then yield at "bool-literal-comparison" n
              if comparesCountWithNone b then yield at "count-for-any" n
          | :? BinaryExpressionSyntax as b when comparesCountWithNone b -> yield at "count-for-any" n
          | :? AssignmentStatementSyntax as a when (a.IsKind SyntaxKind.ConcatenateAssignmentStatement || a.IsKind SyntaxKind.AddAssignmentStatement && isStringValue a.Right) && inLoopBody n ->
              yield at "string-concat-in-loop" n
          | _ -> () ]

// --- the file -------------------------------------------------------------

let private commentKinds =
    set [ SyntaxKind.CommentTrivia; SyntaxKind.DocumentationCommentTrivia; SyntaxKind.DisabledTextTrivia ]

let private spanLines (tree: SyntaxTree) (span: Text.TextSpan) =
    let s = tree.GetLineSpan span
    [ s.StartLinePosition.Line + 1 .. s.EndLinePosition.Line + 1 ]

let parse (path: string) (source: string) : ParsedFile =
    let tree = VisualBasicSyntaxTree.ParseText (source, parseOptions, path)
    let root = tree.GetRoot ()
    let trivia = root.DescendantTrivia (fun _ -> true) |> Seq.filter (fun t -> commentKinds.Contains (t.Kind ())) |> List.ofSeq
    let codeLines =
        root.DescendantTokens ()
        |> Seq.filter (fun t -> not (ignoredTokens.Contains (t.Kind ())) && t.Span.Length > 0)
        |> Seq.collect (fun t -> spanLines tree t.Span)
    let commentLines = trivia |> Seq.collect (fun t -> spanLines tree t.Span)
    let classes = lineClasses (lineCount source) codeLines commentLines
    let extents =
        root.DescendantNodes ()
        |> Seq.filter (fun n -> isUnitNode n || n :? TypeBlockSyntax || n :? ExecutableStatementSyntax)
        |> Seq.map (fun n -> startLine n, endLine n)
        |> List.ofSeq
    let comments =
        trivia
        |> Seq.filter (fun t -> t.IsKind SyntaxKind.CommentTrivia)
        |> Seq.map (fun t ->
            let p = tree.GetLineSpan t.Span
            p.StartLinePosition.Line + 1, p.StartLinePosition.Character + 1, t.ToString ())
    let nodes = root.DescendantNodes () |> List.ofSeq
    let fileTokens = tokensOf root
    { Namespaces = nodes |> List.choose (function :? NamespaceBlockSyntax as ns -> Some (ns.NamespaceStatement.Name.ToString ()) | _ -> None) |> List.distinct
      Imports = nodes |> List.choose (function :? SimpleImportsClauseSyntax as i -> Some (i.Name.ToString ()) | _ -> None) |> List.distinct
      Declares =
        nodes
        |> List.choose (function
            | :? TypeBlockSyntax as t -> Some t.BlockStatement.Identifier.ValueText
            | :? EnumBlockSyntax as e -> Some e.EnumStatement.Identifier.ValueText
            | :? DelegateStatementSyntax as d -> Some d.Identifier.ValueText
            | _ -> None)
        |> List.distinct
      Mentions = mentions fileTokens
      TopDecisions = decisions isUnitNode root
      TopFlow = flow isUnitNode root
      Units = nodes |> List.filter isUnitNode |> List.map unitOf
      Tokens = normalize (locals root) fileTokens
      Classes = classes
      Ignores = ignoreMarkers classes extents comments
      Lints = lints path root }
