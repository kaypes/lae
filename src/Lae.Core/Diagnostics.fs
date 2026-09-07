namespace Lae.Core

open System

module Diagnostics =
    type SourceSpan =
        {
            StartLine: int
            StartCol: int
            EndLine: int
            EndCol: int
        }

    module SourceSpan =
        let single line column =
            {
                StartLine = max 1 line
                StartCol = max 1 column
                EndLine = max 1 line
                EndCol = max 1 column
            }

        let zero = single 1 1

        let combine first last =
            { first with
                EndLine = last.EndLine
                EndCol = last.EndCol
            }

    type DiagnosticCategory =
        | Lexical
        | Syntax
        | Runtime

    type Diagnostic =
        {
            Code: string
            Category: DiagnosticCategory
            Message: string
            Span: SourceSpan
            Hint: string option
        }

    module DiagnosticCodes =
        [<Literal>]
        let TabIndentation = "LAE1001"

        [<Literal>]
        let UnclosedBlockComment = "LAE1002"

        [<Literal>]
        let UnknownEscapeSequence = "LAE1003"

        [<Literal>]
        let UnclosedString = "LAE1004"

        [<Literal>]
        let InconsistentDedent = "LAE1005"

        [<Literal>]
        let UnexpectedCharacter = "LAE1006"

        [<Literal>]
        let UnexpectedToken = "LAE2001"

        [<Literal>]
        let MissingColon = "LAE2002"

        [<Literal>]
        let UnclosedDelimiter = "LAE2003"

        [<Literal>]
        let DivisionByZero = "LAE3001"

        [<Literal>]
        let TypeError = "LAE3002"

        [<Literal>]
        let UndefinedVariable = "LAE3003"

        [<Literal>]
        let ConstReassignment = "LAE3004"

        [<Literal>]
        let InvalidCellAccess = "LAE3005"

        [<Literal>]
        let IntegerRequired = "LAE3006"

        [<Literal>]
        let ZeroStep = "LAE3007"

        [<Literal>]
        let MaxStepsExceeded = "LAE3008"

        [<Literal>]
        let MaxCallDepthExceeded = "LAE3009"

        [<Literal>]
        let InvalidControlFlow = "LAE3010"

        [<Literal>]
        let NullDereference = "LAE3011"

        [<Literal>]
        let IndexOutOfBounds = "LAE3012"

        [<Literal>]
        let UndefinedField = "LAE3013"

        [<Literal>]
        let AssertionFailed = "LAE3014"

        [<Literal>]
        let InvalidConversion = "LAE3015"

        [<Literal>]
        let MemoryLimitExceeded = "LAE3016"

        [<Literal>]
        let TraceLimitExceeded = "LAE3017"

        [<Literal>]
        let UnsupportedOperation = "LAE3099"

    module Diagnostic =
        let private create category code message span hint =
            {
                Category = category
                Code = code
                Message = message
                Span = span
                Hint = hint
            }

        let lexical = create Lexical
        let syntax = create Syntax
        let runtime = create Runtime

    let formatDiagnostic (source: string) diagnostic =
        let lines =
            (Option.ofObj source |> Option.defaultValue "").ReplaceLineEndings("\n").Split('\n')

        let s = diagnostic.Span
        let row, column = max 1 s.StartLine, max 1 s.StartCol
        let number = string row
        let line = lines[min row lines.Length - 1]

        let underlineWidth =
            if s.EndLine > row then
                line.Length - column + 1
            else
                s.EndCol - column + 1

        let header =
            $"Erro [{diagnostic.Code}] (linha {row}, coluna {column}): {diagnostic.Message}"

        let gutter = String(' ', number.Length)
        let offset = String(' ', column - 1)
        let caret = String('^', max 1 underlineWidth)

        [
            yield header
            yield $"{number} | {line}"
            yield $"{gutter} | {offset}{caret}"
            match diagnostic.Hint with
            | Some tip when not (String.IsNullOrWhiteSpace tip) -> yield $"Dica: {tip}"
            | _ -> ()
        ]
        |> String.concat "\n"
