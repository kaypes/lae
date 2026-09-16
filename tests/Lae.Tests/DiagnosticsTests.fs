module Lae.Tests.DiagnosticsTests

open Expecto
open Lae.Core
open Lae.Core.Diagnostics

[<Tests>]
let diagnosticsTests =
    testList
        "Diagnostics"
        [
            testCase "1-character span renders header, numbered line, single ^ at exact column, and Dica" (fun () ->
                let source = "x = \t1"

                let diag =
                    Diagnostic.lexical
                        DiagnosticCodes.TabIndentation
                        "Tabulação não permitida."
                        {
                            StartLine = 1
                            StartCol = 5
                            EndLine = 1
                            EndCol = 5
                        }
                        (Some "Use espaços para indentar.")

                let formatted = formatDiagnostic source diag
                let lines = formatted.Split('\n')

                Expect.equal lines.Length 4 "Deve renderizar 4 linhas (cabeçalho, código, sublinhado, dica)"

                Expect.equal
                    lines[0]
                    "Erro [LAE1001] (linha 1, coluna 5): Tabulação não permitida."
                    "Cabeçalho PT-BR exato"

                Expect.equal lines[1] "1 | x = \t1" "Linha numerada com código-fonte"
                Expect.equal lines[2] "  |     ^" "Caret '^' alinhado exatamente na coluna 5"
                Expect.equal lines[3] "Dica: Use espaços para indentar." "Linha Dica presente")

            testCase "Multi-character span (cols 5..9) renders 5 carets aligned under columns 5..9" (fun () ->
                let source = "x = valor + 1"

                let diag =
                    Diagnostic.runtime
                        DiagnosticCodes.UndefinedVariable
                        "Variável 'valor' não foi definida."
                        {
                            StartLine = 1
                            StartCol = 5
                            EndLine = 1
                            EndCol = 9
                        }
                        (Some "Declare 'valor' antes de usar.")

                let formatted = formatDiagnostic source diag
                let lines = formatted.Split('\n')

                Expect.equal
                    lines[0]
                    "Erro [LAE3003] (linha 1, coluna 5): Variável 'valor' não foi definida."
                    "Cabeçalho LAE3003"

                Expect.equal lines[1] "1 | x = valor + 1" "Linha de código"
                Expect.equal lines[2] "  |     ^^^^^" "5 carets alinhados sob 'valor' (colunas 5..9)"
                Expect.equal lines[3] "Dica: Declare 'valor' antes de usar." "Dica presente")

            testCase "Omits Dica line when Hint is None" (fun () ->
                let source = "a = 1\nb = 2"

                let diag =
                    Diagnostic.syntax
                        DiagnosticCodes.UnexpectedToken
                        "Token inesperado."
                        {
                            StartLine = 2
                            StartCol = 3
                            EndLine = 2
                            EndCol = 3
                        }
                        None

                let formatted = formatDiagnostic source diag
                let lines = formatted.Split('\n')

                Expect.equal lines.Length 3 "Sem Hint, deve renderizar apenas 3 linhas"
                Expect.equal lines[1] "2 | b = 2" "Deve exibir a linha 2"
                Expect.equal lines[2] "  |   ^" "Caret alinhado na coluna 3"
                Expect.isFalse (formatted.Contains("Dica:")) "Não deve conter 'Dica:' quando Hint = None")

            testCase
                "Handles EOF, empty source, CRLF, multi-line span, and out-of-range spans safely without throwing"
                (fun () ->
                    let emptyDiag =
                        Diagnostic.syntax
                            DiagnosticCodes.UnexpectedToken
                            "Fim inesperado do arquivo."
                            {
                                StartLine = 0
                                StartCol = 0
                                EndLine = 0
                                EndCol = 0
                            }
                            None

                    let emptyOut = formatDiagnostic "" emptyDiag
                    Expect.isTrue (emptyOut.Contains("^")) "Fonte vazia deve conter pelo menos um '^'"

                    let oobDiag =
                        Diagnostic.syntax
                            DiagnosticCodes.UnexpectedToken
                            "Além do fim do arquivo."
                            {
                                StartLine = 99
                                StartCol = 20
                                EndLine = 99
                                EndCol = 15
                            }
                            None

                    let oobOut = formatDiagnostic "x = 1\r\ny = 2" oobDiag

                    Expect.isTrue
                        (oobOut.Contains("linha 99, coluna 20"))
                        "Deve preservar linha/coluna sem lançar exceção"

                    Expect.isTrue (oobOut.Contains("^")) "Deve conter pelo menos um '^'"

                    let multiLineDiag =
                        Diagnostic.lexical
                            DiagnosticCodes.UnclosedBlockComment
                            "Comentário não fechado."
                            {
                                StartLine = 1
                                StartCol = 1
                                EndLine = 3
                                EndCol = 2
                            }
                            None

                    let multiOut = formatDiagnostic "#[[ comentario\nlinha 2\nlinha 3" multiLineDiag
                    let multiLines = multiOut.Split('\n')
                    Expect.equal multiLines[1] "1 | #[[ comentario" "Deve exibir a linha inicial do span"
                    Expect.isTrue (multiLines[2].Contains("^^^")) "Span multi-linha deve sublinhar a linha inicial")

            testCase "Stable LAE1xxx, LAE2xxx, and LAE3xxx code registry matches D-13 contract" (fun () ->
                // Lexical LAE1xxx
                Expect.equal DiagnosticCodes.TabIndentation "LAE1001" "TabIndentation"
                Expect.equal DiagnosticCodes.UnclosedBlockComment "LAE1002" "UnclosedBlockComment"
                Expect.equal DiagnosticCodes.UnknownEscapeSequence "LAE1003" "UnknownEscapeSequence"
                Expect.equal DiagnosticCodes.UnclosedString "LAE1004" "UnclosedString"
                Expect.equal DiagnosticCodes.InconsistentDedent "LAE1005" "InconsistentDedent"
                Expect.equal DiagnosticCodes.UnexpectedCharacter "LAE1006" "UnexpectedCharacter"

                // Syntax LAE2xxx
                Expect.equal DiagnosticCodes.UnexpectedToken "LAE2001" "UnexpectedToken"
                Expect.equal DiagnosticCodes.MissingColon "LAE2002" "MissingColon"
                Expect.equal DiagnosticCodes.UnclosedDelimiter "LAE2003" "UnclosedDelimiter"

                // Runtime LAE3xxx
                Expect.equal DiagnosticCodes.DivisionByZero "LAE3001" "DivisionByZero"
                Expect.equal DiagnosticCodes.TypeError "LAE3002" "TypeError"
                Expect.equal DiagnosticCodes.UndefinedVariable "LAE3003" "UndefinedVariable"
                Expect.equal DiagnosticCodes.ConstReassignment "LAE3004" "ConstReassignment"
                Expect.equal DiagnosticCodes.InvalidCellAccess "LAE3005" "InvalidCellAccess"
                Expect.equal DiagnosticCodes.IntegerRequired "LAE3006" "IntegerRequired")

            testCase "Frontend is fail-fast: multiple lexical errors return only the first Diagnostic (D-15)" (fun () ->
                match Parser.parse "x = @ + $" with
                | Ok _ -> failtest "Esperava falha léxica"
                | Error diag ->
                    Expect.equal diag.Category Lexical "Deve retornar erro léxico"
                    Expect.equal diag.Code DiagnosticCodes.UnexpectedCharacter "Código LAE1006"
                    Expect.equal diag.Span.StartLine 1 "Linha 1"
                    Expect.equal diag.Span.StartCol 5 "Deve apontar para o primeiro erro ('@' na coluna 5), não '$'"
                    Expect.isTrue (diag.Message.Contains("@")) "Mensagem deve mencionar '@'")
        ]
