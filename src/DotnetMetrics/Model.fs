namespace DotnetMetrics

/// A function body reduced to a tree with fixed branching, so cognitive
/// complexity and nesting recurse structurally. See Cognitive.
type Flow =
    | Leaf
    | Seq of head: Flow * tail: Flow
    | If of test: Flow * thenBranch: Flow * elseBranch: Flow
    | Else of Flow
    | Nest of Flow
    | Flat of Flow
    | Deep of Flow

type LineClass =
    | Blank
    | Comment
    | Code

type Band =
    | Fine
    | Warning
    | Critical

type Locs = { Loc: int; Sloc: int; Cloc: int; Blank: int }

type HalsteadMeasures =
    { N1Distinct: int
      N2Distinct: int
      N1: int
      N2: int
      Vocabulary: int
      Length: int
      EstimatedLength: float
      Volume: float
      Difficulty: float
      Effort: float
      Time: float
      Bugs: float }

type MaintainabilityIndex =
    { Index: float
      WithoutComments: float
      CommentWeight: float }

/// A marker covering lines From..To, for every rule (Rules = None) or the named ones.
type IgnoreMarker =
    { Line: int
      Column: int
      From: int
      To: int
      Rules: Set<string> option }

type LintFinding =
    { Path: string
      Line: int
      Column: int
      Rule: string
      Message: string
      Level: string }

/// One definition as a language adapter reads it.
type ParsedUnit =
    { Name: string
      Kind: string
      Container: string
      Line: int
      Column: int
      EndLine: int
      /// Line ranges of named helpers inside it, measured as units of their own.
      Helpers: (int * int) list
      Params: int
      Private: bool
      /// Never a cleanup candidate: overrides, interface members, attributed or entry points.
      Pinned: bool
      Operators: string list
      Operands: string list
      Decisions: string list
      Flow: Flow
      Lloc: int
      Tokens: string list
      References: string list }

/// One file as a language adapter reads it.
type ParsedFile =
    { Namespaces: string list
      Imports: string list
      Declares: string list
      Mentions: Map<string, int>
      TopDecisions: string list
      TopFlow: Flow
      Units: ParsedUnit list
      Tokens: string list
      Classes: LineClass array
      Ignores: IgnoreMarker list
      Lints: LintFinding list }

type FunctionMetrics =
    { Name: string
      /// The name as code refers to it, without its container.
      SimpleName: string
      Kind: string
      Container: string
      Line: int
      EndLine: int
      Params: int
      Private: bool
      Pinned: bool
      Lloc: int
      Cyclomatic: int
      Cognitive: int
      Nesting: int
      Halstead: HalsteadMeasures
      Locs: Locs
      CompressedSize: int
      Maintainability: MaintainabilityIndex option
      FanIn: int option
      FanOut: int option
      Reach: int option
      Tokens: string list
      References: string list }

type FileMetrics =
    { Path: string
      Language: string
      Namespaces: string list
      Imports: string list
      Declares: string list
      Mentions: Map<string, int>
      Loc: Locs
      Functions: FunctionMetrics list
      Halstead: HalsteadMeasures
      Lloc: int
      Cyclomatic: int
      Cognitive: int
      Maintainability: MaintainabilityIndex option
      Entropy: float
      WordCounts: Map<string, int>
      CompressedSize: int
      Redundancy: float option
      EfferentCoupling: int
      AfferentCoupling: int
      Instability: float option
      InstabilityBand: string
      Changes: int option
      Test: bool
      Words: int
      Surprisal: float option
      Ignores: IgnoreMarker list
      Lints: LintFinding list }

type Violation =
    { Rule: string
      Value: float
      Limit: float
      Band: Band }

type QueueEntry =
    { Kind: string
      Name: string
      Path: string
      Line: int
      EndLine: int
      /// Metric name and value, in display order; absent metrics are left out.
      Metrics: (string * float) list
      Changes: int option
      Violations: Violation list
      Severity: Band
      Actions: string list
      Score: float }

type HotspotEntry =
    { Path: string
      Changes: int
      Complexity: int
      Risk: float }

type Commit =
    { Sha: string
      Date: string
      Subject: string
      Delta: float
      Files: string list
      Z: float option }

type UnusualFile =
    { Path: string
      Surprisal: float
      Words: int
      Z: float }

type Place =
    { Path: string
      Name: string
      Line: int
      EndLine: int }

type Duplicate = { Distance: float; A: Place; B: Place }

type CleanupEntry = { Path: string; Name: string; Line: int }

type CleanupCandidates =
    { UnusedPrivate: CleanupEntry list
      UnusedPublic: CleanupEntry list }

type Change =
    { Entry: QueueEntry
      BeforeScore: float
      Changed: (string * (float * float)) list }

type SinceBaseline =
    { Fixed: QueueEntry list
      Improved: Change list
      Worse: Change list
      New: QueueEntry list
      Unchanged: int
      NotAnalyzed: QueueEntry list }

type FileError = { Path: string; Error: string }

type Summary =
    { Files: int
      Unreadable: int
      Loc: int
      Sloc: int
      Cloc: int
      Functions: int
      Cyclomatic: int
      Cognitive: int
      AvgCyclomatic: float option
      AvgMaintainability: float option
      AvgInstability: float option
      AvgEntropy: float option
      AvgRedundancy: float option
      Duplicates: int
      Lints: int }

type Limits = Map<string, Map<string, float>>

type AnalysisResult =
    { Files: FileMetrics list
      Errors: FileError list
      Edges: (string * string) list
      Summary: Summary
      Queue: QueueEntry list
      Hotspots: HotspotEntry list
      UnusualChanges: (int * Commit list) option
      UnusualFiles: UnusualFile list
      Duplicates: Duplicate list
      Cleanup: CleanupCandidates
      Lints: LintFinding list
      Changes: Map<string, int> option
      Days: int option
      Thresholds: Limits
      SinceBaseline: SinceBaseline option }
