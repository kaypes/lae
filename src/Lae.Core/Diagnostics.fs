namespace Lae.Core

open System

module Diagnostics =

    /// 1-based inclusive source span.
    type SourceSpan =
        { StartLine: int
          StartCol: int
          EndLine: int
          EndCol: int }

    [<RequireQualifiedAccess>]
    module SourceSpan =
        let zero: SourceSpan =
            { StartLine = 1
              StartCol = 1
              EndLine = 1
              EndCol = 1 }

        let single (line: int) (col: int) : SourceSpan =
            let l = max 1 line
            let c = max 1 col
            { StartLine = l
              StartCol = c
              EndLine = l
              EndCol = c }

        let combine (a: SourceSpan) (b: SourceSpan) : SourceSpan =
            { StartLine = a.StartLine
              StartCol = a.StartCol
              EndLine = b.EndLine
              EndCol = b.EndCol }

    type DiagnosticCategory =
        | Lexical
        | Syntax
        | Runtime

    type Diagnostic =
        { Code: string
          Category: DiagnosticCategory
          Message: string
          Span: SourceSpan
          Hint: string option }

    /// Internal thread-safe exception raised by FsYacc's module-local parse_error_rich
    /// and caught in Parser.fs to produce a clean PT-BR Diagnostic.
    exception internal LaeSyntaxException of currentToken: obj option * shiftTokens: int list * span: SourceSpan

    /// Internal exception raised by grammar semantic actions to propagate a dedicated PT-BR Diagnostic verbatim.
    exception internal LaeParseDiagnosticException of Diagnostic

    [<RequireQualifiedAccess>]
    module DiagnosticCodes =
        // Lexical errors (LAE1xxx)
        let [<Literal>] TabIndentation = "LAE1001"
        let [<Literal>] UnclosedBlockComment = "LAE1002"
        let [<Literal>] UnknownEscapeSequence = "LAE1003"
        let [<Literal>] UnclosedString = "LAE1004"
        let [<Literal>] InconsistentDedent = "LAE1005"
        let [<Literal>] UnexpectedCharacter = "LAE1006"

        // Syntax errors (LAE2xxx)
        let [<Literal>] UnexpectedToken = "LAE2001"
        let [<Literal>] MissingColon = "LAE2002"
        let [<Literal>] UnclosedDelimiter = "LAE2003"

        // Runtime errors (LAE3xxx)
        let [<Literal>] DivisionByZero = "LAE3001"
        let [<Literal>] TypeError = "LAE3002"
        let [<Literal>] UndefinedVariable = "LAE3003"
        let [<Literal>] ConstReassignment = "LAE3004"
        let [<Literal>] InvalidCellAccess = "LAE3005"
        let [<Literal>] IntegerRequired = "LAE3006"
        let [<Literal>] ZeroStep = "LAE3007"
        let [<Literal>] MaxStepsExceeded = "LAE3008"
        let [<Literal>] MaxCallDepthExceeded = "LAE3009"
        let [<Literal>] InvalidControlFlow = "LAE3010"
        let [<Literal>] NullDereference = "LAE3011"
        let [<Literal>] IndexOutOfBounds = "LAE3012"
        let [<Literal>] UndefinedField = "LAE3013"
        let [<Literal>] AssertionFailed = "LAE3014"
        let [<Literal>] InvalidConversion = "LAE3015"
        let [<Literal>] MemoryLimitExceeded = "LAE3016"
        let [<Literal>] TraceLimitExceeded = "LAE3017"
        let [<Literal>] UnsupportedOperation = "LAE3099"

    [<RequireQualifiedAccess>]
    module Diagnostic =
        let lexical (code: string) (message: string) (span: SourceSpan) (hint: string option) : Diagnostic =
            { Code = code
              Category = Lexical
              Message = message
              Span = span
              Hint = hint }

        let syntax (code: string) (message: string) (span: SourceSpan) (hint: string option) : Diagnostic =
            { Code = code
              Category = Syntax
              Message = message
              Span = span
              Hint = hint }

        let runtime (code: string) (message: string) (span: SourceSpan) (hint: string option) : Diagnostic =
            { Code = code
              Category = Runtime
              Message = message
              Span = span
              Hint = hint }

    let private splitLines (source: string) : string array =
        if String.IsNullOrEmpty(source) then
            [| "" |]
        else
            source.Replace("\r\n", "\n").Split('\n')

    /// Formats a Diagnostic in didactic PT-BR with numbered source line, exact ^/^^^ underline,
    /// and optional Dica: line (per D-14). Clamps edge spans safely without throwing.
    let formatDiagnostic (source: string) (diag: Diagnostic) : string =
        let lines = splitLines source
        let startLine = max 1 diag.Span.StartLine
        let startCol = max 1 diag.Span.StartCol

        let header =
            sprintf "Erro [%s] (linha %d, coluna %d): %s" diag.Code startLine startCol diag.Message

        let lineIndex = min (lines.Length - 1) (startLine - 1)
        let lineText = lines[lineIndex]
        let displayLineNum = startLine
        let lineNumStr = string displayLineNum
        let sourceLine = sprintf "%s | %s" lineNumStr lineText

        let caretOffset = startCol - 1

        let rawWidth =
            if diag.Span.EndLine > startLine then
                max 1 (lineText.Length - caretOffset)
            else
                max 1 (diag.Span.EndCol - startCol + 1)

        let gutterSpaces = String(' ', lineNumStr.Length)
        let leadingSpaces = String(' ', caretOffset)
        let carets = String('^', max 1 rawWidth)
        let underlineLine = sprintf "%s | %s%s" gutterSpaces leadingSpaces carets

        match diag.Hint with
        | Some hint when not (String.IsNullOrWhiteSpace(hint)) ->
            String.concat "\n" [ header; sourceLine; underlineLine; sprintf "Dica: %s" hint ]
        | _ ->
            String.concat "\n" [ header; sourceLine; underlineLine ]
