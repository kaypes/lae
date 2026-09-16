module Lae.Tests.LexerTests

open Expecto
open Lae.Core.Diagnostics
open Lae.Core.Tokens
open Lae.Core

let private kindsOf (source: string) =
    match Lexer.tokenize source with
    | Ok tokens -> tokens |> List.map (fun t -> t.Kind)
    | Error diag -> failtestf "Lexer falhou inesperadamente: %s" (Diagnostics.formatDiagnostic source diag)

let private expectLexError (expectedCode: string) (source: string) =
    match Lexer.tokenize source with
    | Ok tokens -> failtestf "Esperava erro %s mas obteve tokens: %A" expectedCode tokens
    | Error diag ->
        Expect.equal diag.Code expectedCode (sprintf "Código esperado %s para: %s" expectedCode source)
        Expect.equal diag.Category DiagnosticCategory.Lexical "Categoria deve ser Lexical"

[<Tests>]
let lexerTests =
    testList
        "Lexer"
        [
            testCase "indented blocks emit INDENT/NEWLINE/DEDENT and close all open blocks at EOF"
            <| fun () ->
                let src =
                    "se x:\n"
                    + "    # comentario em bloco\n"
                    + "\n"
                    + "    se y:\n"
                    + "        a = 1\n"
                    + "    #[[ comentario\n"
                    + "        de bloco ]] \n"
                    + "    b = 2"

                let kinds = kindsOf src

                Expect.equal
                    kinds
                    [
                        TokenKind.KwSe
                        TokenKind.Ident "x"
                        TokenKind.Colon
                        TokenKind.Newline
                        TokenKind.Indent
                        TokenKind.KwSe
                        TokenKind.Ident "y"
                        TokenKind.Colon
                        TokenKind.Newline
                        TokenKind.Indent
                        TokenKind.Ident "a"
                        TokenKind.Eq
                        TokenKind.Num 1.0
                        TokenKind.Newline
                        TokenKind.Dedent
                        TokenKind.Ident "b"
                        TokenKind.Eq
                        TokenKind.Num 2.0
                        TokenKind.Newline
                        TokenKind.Dedent
                        TokenKind.Eof
                    ]
                    "Sequência de INDENT/DEDENT/NEWLINE deve ignorar linhas em branco e comentários"

            testCase "leading tab is rejected with LAE1001"
            <| fun () -> expectLexError DiagnosticCodes.TabIndentation "se x:\n\ty = 1\n"

            testCase "mismatched dedent level is rejected with LAE1005"
            <| fun () ->
                let src = "se x:\n    a = 1\n  b = 2\n"
                expectLexError DiagnosticCodes.InconsistentDedent src

            testCase "multi-line () and [] suppress NEWLINE, INDENT and DEDENT"
            <| fun () ->
                let src =
                    "x = (\n"
                    + "    1 +\n"
                    + "        2\n"
                    + ")\n"
                    + "v = [\n"
                    + "    10,\n"
                    + "    20\n"
                    + "]\n"

                let kinds = kindsOf src
                Expect.isFalse (List.contains TokenKind.Indent kinds) "Não deve emitir INDENT dentro de ()/[]"
                Expect.isFalse (List.contains TokenKind.Dedent kinds) "Não deve emitir DEDENT dentro de ()/[]"

                Expect.equal
                    kinds
                    [
                        TokenKind.Ident "x"
                        TokenKind.Eq
                        TokenKind.LParen
                        TokenKind.Num 1.0
                        TokenKind.Plus
                        TokenKind.Num 2.0
                        TokenKind.RParen
                        TokenKind.Newline
                        TokenKind.Ident "v"
                        TokenKind.Eq
                        TokenKind.LBracket
                        TokenKind.Num 10.0
                        TokenKind.Comma
                        TokenKind.Num 20.0
                        TokenKind.RBracket
                        TokenKind.Newline
                        TokenKind.Eof
                    ]
                    "Continuação implícita em () e [] deve suprimir quebras de linha"

            testCase "nested #[[ ... #[[ ... ]] ... ]] comments lex cleanly and preserve line numbers"
            <| fun () ->
                let src =
                    "x = 1 #[[ nota inline ]] + 2\n"
                    + "#[[ externo\n"
                    + "  #[[ interno ]]\n"
                    + "  ainda comentario\n"
                    + "]]\n"
                    + "y = 3\n"

                match Lexer.tokenize src with
                | Error diag -> failtestf "Erro inesperado: %A" diag
                | Ok tokens ->
                    let yTok = tokens |> List.find (fun t -> t.Kind = TokenKind.Ident "y")
                    Expect.equal yTok.Span.StartLine 6 "Linha após comentário multilinha deve ser 6"
                    let kinds = tokens |> List.map (fun t -> t.Kind)

                    Expect.equal
                        kinds
                        [
                            TokenKind.Ident "x"
                            TokenKind.Eq
                            TokenKind.Num 1.0
                            TokenKind.Plus
                            TokenKind.Num 2.0
                            TokenKind.Newline
                            TokenKind.Ident "y"
                            TokenKind.Eq
                            TokenKind.Num 3.0
                            TokenKind.Newline
                            TokenKind.Eof
                        ]
                        "Comentários inline e aninhados devem ser ignorados"

            testCase "unclosed #[[ and unclosed nested #[[ ... #[[ ... ]] fail with LAE1002"
            <| fun () ->
                expectLexError DiagnosticCodes.UnclosedBlockComment "#[[ sem fechar"
                expectLexError DiagnosticCodes.UnclosedBlockComment "#[[ externo #[[ interno ]]"

            testCase
                "double-quoted strings parse UTF-8 and valid escapes, rejecting invalid escapes and unclosed strings"
            <| fun () ->
                let src = "s = \"olá\\nmundo\\t\\\"\\\\\\r\"\n"
                let kinds = kindsOf src

                Expect.equal
                    kinds
                    [
                        TokenKind.Ident "s"
                        TokenKind.Eq
                        TokenKind.String "olá\nmundo\t\"\\\r"
                        TokenKind.Newline
                        TokenKind.Eof
                    ]
                    "Escapes válidos e UTF-8 devem ser decodificados"

                expectLexError DiagnosticCodes.UnknownEscapeSequence "s = \"\\q\""
                expectLexError DiagnosticCodes.UnclosedString "s = \"sem fechar\nx = 1"
                expectLexError DiagnosticCodes.UnclosedString "s = \"sem fechar"

            testCase "Unicode identifiers lex as Ident while ASCII keywords lex as keyword tokens"
            <| fun () ->
                let src =
                    "número ação_1 próximo _índice func estrutura se senao enquanto para em passo retorna const pare continue verdadeiro falso nulo nega e ou\n"

                let kinds = kindsOf src

                Expect.equal
                    kinds
                    [
                        TokenKind.Ident "número"
                        TokenKind.Ident "ação_1"
                        TokenKind.Ident "próximo"
                        TokenKind.Ident "_índice"
                        TokenKind.KwFunc
                        TokenKind.KwEstrutura
                        TokenKind.KwSe
                        TokenKind.KwSenao
                        TokenKind.KwEnquanto
                        TokenKind.KwPara
                        TokenKind.KwEm
                        TokenKind.KwPasso
                        TokenKind.KwRetorna
                        TokenKind.KwConst
                        TokenKind.KwPare
                        TokenKind.KwContinue
                        TokenKind.Bool true
                        TokenKind.Bool false
                        TokenKind.Null
                        TokenKind.KwNega
                        TokenKind.KwE
                        TokenKind.KwOu
                        TokenKind.Newline
                        TokenKind.Eof
                    ]
                    "Identificadores Unicode e palavras-chave ASCII devem ser classificados corretamente"

            testCase "0..5 lexes as Num DotDot Num, 3.5 as float, and **p/***p as repeated Star"
            <| fun () ->
                let kinds1 = kindsOf "0..5"

                Expect.equal
                    kinds1
                    [
                        TokenKind.Num 0.0
                        TokenKind.DotDot
                        TokenKind.Num 5.0
                        TokenKind.Newline
                        TokenKind.Eof
                    ]
                    "0..5 não deve conflitar com float"

                let kinds2 = kindsOf "3.5"

                Expect.equal
                    kinds2
                    [ TokenKind.Num 3.5; TokenKind.Newline; TokenKind.Eof ]
                    "3.5 deve usar CultureInfo.InvariantCulture"

                let kinds3 = kindsOf "**p ***q"

                Expect.equal
                    kinds3
                    [
                        TokenKind.Star
                        TokenKind.Star
                        TokenKind.Ident "p"
                        TokenKind.Star
                        TokenKind.Star
                        TokenKind.Star
                        TokenKind.Ident "q"
                        TokenKind.Newline
                        TokenKind.Eof
                    ]
                    "** e *** devem ser emitidos como múltiplos Star"

            testProperty "Lexer.tokenize never throws unhandled CLR exceptions on arbitrary input"
            <| fun (s: string) ->
                match Lexer.tokenize s with
                | Ok _
                | Error _ -> true
        ]
