module Lae.Tests.ParserTests

open Expecto
open Lae.Core.Diagnostics
open Lae.Core.Ast
open Lae.Core

let private parseOk (source: string) : Program =
    match Parser.parse source with
    | Ok prog -> prog
    | Error diag -> failtestf "Parser falhou inesperadamente:\n%s" (Diagnostics.formatDiagnostic source diag)

let private parseSingleExpr (source: string) : Expr =
    let prog = parseOk source
    match prog.Statements with
    | [ SExpr (e, _) ] -> e
    | other -> failtestf "Esperava única SExpr, obteve: %A" other

let private expectSyntaxError (expectedCode: string) (source: string) =
    match Parser.parse source with
    | Ok prog -> failtestf "Esperava erro %s mas obteve AST: %A" expectedCode prog
    | Error diag ->
        Expect.equal diag.Code expectedCode (sprintf "Código esperado %s para: %s" expectedCode source)
        Expect.equal diag.Category DiagnosticCategory.Syntax "Categoria deve ser Syntax"
        Expect.isFalse (diag.Message.Contains("parse error")) "Mensagem não deve vazar inglês bruto do FsYacc"
        Expect.isSome diag.Hint "Erro de sintaxe deve incluir dica didática"

[<Tests>]
let parserTests =
    testList "Parser" [
        testCase "Level 1 vs 2: &a->prox, &v[i], **p, ***p" <| fun () ->
            match parseSingleExpr "&a->prox" with
            | EUnary (UnaryOp.AddrOf, EFieldAccess (EVar ("a", _), "prox", _), _) -> ()
            | other -> failtestf "AST inesperada para &a->prox: %A" other

            match parseSingleExpr "&v[i]" with
            | EUnary (UnaryOp.AddrOf, EIndex (EVar ("v", _), EVar ("i", _), _), _) -> ()
            | other -> failtestf "AST inesperada para &v[i]: %A" other

            match parseSingleExpr "**p" with
            | EUnary (UnaryOp.Deref, EUnary (UnaryOp.Deref, EVar ("p", _), _), _) -> ()
            | other -> failtestf "AST inesperada para **p: %A" other

            match parseSingleExpr "***p" with
            | EUnary (UnaryOp.Deref, EUnary (UnaryOp.Deref, EUnary (UnaryOp.Deref, EVar ("p", _), _), _), _) -> ()
            | other -> failtestf "AST inesperada para ***p: %A" other

        testCase "Level 2 vs 3 vs 4: -2 * 3 + 4 // 2 % 3" <| fun () ->
            match parseSingleExpr "-2 * 3 + 4 // 2 % 3" with
            | EBinOp (
                BinOp.Add,
                EBinOp (BinOp.Mul, EUnary (UnaryOp.Neg, ENum (2.0, _), _), ENum (3.0, _), _),
                EBinOp (BinOp.Mod, EBinOp (BinOp.FloorDiv, ENum (4.0, _), ENum (2.0, _), _), ENum (3.0, _), _),
                _) -> ()
            | other -> failtestf "AST inesperada para -2 * 3 + 4 // 2 %% 3: %A" other

        testCase "Level 4 vs 5 vs 6: 1 + 2 .. 3 * 4 and x em 0..5" <| fun () ->
            match parseSingleExpr "1 + 2 .. 3 * 4" with
            | ERange (
                EBinOp (BinOp.Add, ENum (1.0, _), ENum (2.0, _), _),
                EBinOp (BinOp.Mul, ENum (3.0, _), ENum (4.0, _), _),
                _) -> ()
            | other -> failtestf "AST inesperada para 1 + 2 .. 3 * 4: %A" other

            match parseSingleExpr "x em 0..5" with
            | EBinOp (BinOp.In, EVar ("x", _), ERange (ENum (0.0, _), ENum (5.0, _), _), _) -> ()
            | other -> failtestf "AST inesperada para x em 0..5: %A" other

        testCase "Level 6 vs 7 vs 8 vs 9 vs 10: nega strictly below comparisons/em, and < or" <| fun () ->
            match parseSingleExpr "nega a == b" with
            | EUnary (UnaryOp.Not, EBinOp (BinOp.Eq, EVar ("a", _), EVar ("b", _), _), _) -> ()
            | other -> failtestf "AST inesperada para nega a == b: %A" other

            match parseSingleExpr "nega x em v" with
            | EUnary (UnaryOp.Not, EBinOp (BinOp.In, EVar ("x", _), EVar ("v", _), _), _) -> ()
            | other -> failtestf "AST inesperada para nega x em v: %A" other

            match parseSingleExpr "nega a < b e c != d ou f" with
            | EBinOp (
                BinOp.Or,
                EBinOp (
                    BinOp.And,
                    EUnary (UnaryOp.Not, EBinOp (BinOp.Lt, EVar ("a", _), EVar ("b", _), _), _),
                    EBinOp (BinOp.NotEq, EVar ("c", _), EVar ("d", _), _),
                    _),
                EVar ("f", _),
                _) -> ()
            | other -> failtestf "AST inesperada para nega a < b e c != d ou f: %A" other

        testCase "Level 11: assignments, const, and compound assignments" <| fun () ->
            let prog = parseOk "const N = 10\nx = 1 + 2\nx += 3\n"
            match prog.Statements with
            | [ SConst ("N", None, ENum (10.0, _), _)
                SAssign (EVar ("x", _), None, AssignOp.Assign, EBinOp (BinOp.Add, ENum (1.0, _), ENum (2.0, _), _), _)
                SAssign (EVar ("x", _), None, AssignOp.AddAssign, ENum (3.0, _), _) ] -> ()
            | other -> failtestf "AST inesperada para atribuições: %A" other

        testCase "indented se/senao se/senao and func/retorna blocks with exact SourceSpan" <| fun () ->
            let src =
                "func dobro(n):\n" +
                "    se n > 0:\n" +
                "        retorna n * 2\n" +
                "    senao:\n" +
                "        retorna 0\n"
            let prog = parseOk src
            match prog.Statements with
            | [ SFuncDecl ("dobro", [ { Name = "n"; TypeAnnotation = None } ], None, [ SIf ([ (EBinOp (BinOp.Gt, EVar ("n", _), ENum (0.0, _), _), [ SReturn (Some _, None, ret1Span) ], _) ], Some [ SReturn (Some _, None, ret2Span) ], ifSpan) ], fnSpan) ] ->
                Expect.equal fnSpan.StartLine 1 "func começa na linha 1"
                Expect.equal ifSpan.StartLine 2 "se começa na linha 2"
                Expect.equal ret1Span.StartLine 3 "primeiro retorna na linha 3"
                Expect.equal ret2Span.StartLine 5 "segundo retorna na linha 5"
            | other -> failtestf "AST inesperada para func/se: %A" other

        testCase "empty and comment-only inputs parse cleanly to empty Program" <| fun () ->
            Expect.equal (parseOk "").Statements [] "Entrada vazia deve gerar programa vazio"
            Expect.equal (parseOk "# apenas comentario\n#[[ bloco ]]\n").Statements [] "Apenas comentários deve gerar programa vazio"

        testCase "PT-BR syntax errors emit LAE2002 (missing colon), LAE2003 (unclosed delimiter), and LAE2001" <| fun () ->
            expectSyntaxError DiagnosticCodes.MissingColon "se x == 1\n    y = 2\n"
            expectSyntaxError DiagnosticCodes.UnclosedDelimiter "x = (1 + 2\n"
            expectSyntaxError DiagnosticCodes.UnclosedDelimiter "v = [1, 2\n"
            expectSyntaxError DiagnosticCodes.UnexpectedToken "x = + *\n"

        testProperty "Parser.parse never throws unhandled CLR exceptions on arbitrary input" <| fun (s: string) ->
            match Parser.parse s with
            | Ok _
            | Error _ -> true
    ]
