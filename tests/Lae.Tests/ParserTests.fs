module Lae.Tests.ParserTests

open System
open System.IO
open Expecto
open Lae.Core.Diagnostics
open Lae.Core.Ast
open Lae.Core

let private findRepoFile (fileName: string) : string =
    let rec walk (dir: DirectoryInfo) =
        let candidate = Path.Combine(dir.FullName, fileName)

        if File.Exists(candidate) then
            candidate
        elif isNull dir.Parent then
            failtestf "Não foi possível localizar '%s' subindo a partir de '%s'." fileName AppContext.BaseDirectory
        else
            walk dir.Parent

    walk (DirectoryInfo(AppContext.BaseDirectory))

let rec private collectAllStmts (stmts: Stmt list) : Stmt list =
    stmts
    |> List.collect (fun s ->
        let nested =
            match s with
            | SIf(branches, elseOpt, _) ->
                let bStmts = branches |> List.collect (fun (_, body, _) -> collectAllStmts body)
                let eStmts = elseOpt |> Option.map collectAllStmts |> Option.defaultValue []
                bStmts @ eStmts
            | SWhile(_, body, _)
            | SForRange(_, _, _, _, body, _)
            | SForEach(_, _, body, _)
            | SFuncDecl(_, _, _, body, _) -> collectAllStmts body
            | _ -> []

        s :: nested)

let private parseOk (source: string) : Program =
    match Parser.parse source with
    | Ok prog -> prog
    | Error diag -> failtestf "Parser falhou inesperadamente:\n%s" (Diagnostics.formatDiagnostic source diag)

let private parseSingleExpr (source: string) : Expr =
    let prog = parseOk source

    match prog.Statements with
    | [ SExpr(e, _) ] -> e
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
    testList
        "Parser"
        [
            testCase "Level 1 vs 2: &a->prox, &v[i], **p, ***p"
            <| fun () ->
                match parseSingleExpr "&a->prox" with
                | EUnary(UnaryOp.AddrOf, EFieldAccess(EVar("a", _), "prox", _), _) -> ()
                | other -> failtestf "AST inesperada para &a->prox: %A" other

                match parseSingleExpr "&v[i]" with
                | EUnary(UnaryOp.AddrOf, EIndex(EVar("v", _), EVar("i", _), _), _) -> ()
                | other -> failtestf "AST inesperada para &v[i]: %A" other

                match parseSingleExpr "**p" with
                | EUnary(UnaryOp.Deref, EUnary(UnaryOp.Deref, EVar("p", _), _), _) -> ()
                | other -> failtestf "AST inesperada para **p: %A" other

                match parseSingleExpr "***p" with
                | EUnary(UnaryOp.Deref, EUnary(UnaryOp.Deref, EUnary(UnaryOp.Deref, EVar("p", _), _), _), _) -> ()
                | other -> failtestf "AST inesperada para ***p: %A" other

            testCase "Level 2 vs 3 vs 4: -2 * 3 + 4 // 2 % 3"
            <| fun () ->
                match parseSingleExpr "-2 * 3 + 4 // 2 % 3" with
                | EBinOp(BinOp.Add,
                         EBinOp(BinOp.Mul, EUnary(UnaryOp.Neg, ENum(2.0, _), _), ENum(3.0, _), _),
                         EBinOp(BinOp.Mod, EBinOp(BinOp.FloorDiv, ENum(4.0, _), ENum(2.0, _), _), ENum(3.0, _), _),
                         _) -> ()
                | other -> failtestf "AST inesperada para -2 * 3 + 4 // 2 %% 3: %A" other

            testCase "Level 4 vs 5 vs 6: 1 + 2 .. 3 * 4 and x em 0..5"
            <| fun () ->
                match parseSingleExpr "1 + 2 .. 3 * 4" with
                | ERange(EBinOp(BinOp.Add, ENum(1.0, _), ENum(2.0, _), _),
                         EBinOp(BinOp.Mul, ENum(3.0, _), ENum(4.0, _), _),
                         _) -> ()
                | other -> failtestf "AST inesperada para 1 + 2 .. 3 * 4: %A" other

                match parseSingleExpr "x em 0..5" with
                | EBinOp(BinOp.In, EVar("x", _), ERange(ENum(0.0, _), ENum(5.0, _), _), _) -> ()
                | other -> failtestf "AST inesperada para x em 0..5: %A" other

            testCase "Level 6 vs 7 vs 8 vs 9 vs 10: nega strictly below comparisons/em, and < or"
            <| fun () ->
                match parseSingleExpr "nega a == b" with
                | EUnary(UnaryOp.Not, EBinOp(BinOp.Eq, EVar("a", _), EVar("b", _), _), _) -> ()
                | other -> failtestf "AST inesperada para nega a == b: %A" other

                match parseSingleExpr "nega x em v" with
                | EUnary(UnaryOp.Not, EBinOp(BinOp.In, EVar("x", _), EVar("v", _), _), _) -> ()
                | other -> failtestf "AST inesperada para nega x em v: %A" other

                match parseSingleExpr "nega a < b e c != d ou f" with
                | EBinOp(BinOp.Or,
                         EBinOp(BinOp.And,
                                EUnary(UnaryOp.Not, EBinOp(BinOp.Lt, EVar("a", _), EVar("b", _), _), _),
                                EBinOp(BinOp.NotEq, EVar("c", _), EVar("d", _), _),
                                _),
                         EVar("f", _),
                         _) -> ()
                | other -> failtestf "AST inesperada para nega a < b e c != d ou f: %A" other

            testCase "Level 11: assignments, const, and compound assignments"
            <| fun () ->
                let prog = parseOk "const N = 10\nx = 1 + 2\nx += 3\n"

                match prog.Statements with
                | [ SConst("N", None, ENum(10.0, _), _)
                    SAssign(EVar("x", _), None, AssignOp.Assign, EBinOp(BinOp.Add, ENum(1.0, _), ENum(2.0, _), _), _)
                    SAssign(EVar("x", _), None, AssignOp.AddAssign, ENum(3.0, _), _) ] -> ()
                | other -> failtestf "AST inesperada para atribuições: %A" other

            testCase "indented se/senao se/senao and func/retorna blocks with exact SourceSpan"
            <| fun () ->
                let src =
                    "func dobro(n):\n"
                    + "    se n > 0:\n"
                    + "        retorna n * 2\n"
                    + "    senao:\n"
                    + "        retorna 0\n"

                let prog = parseOk src

                match prog.Statements with
                | [ SFuncDecl("dobro",
                              [ { Name = "n"; TypeAnnotation = None } ],
                              None,
                              [ SIf([ (EBinOp(BinOp.Gt, EVar("n", _), ENum(0.0, _), _),
                                       [ SReturn(Some _, None, ret1Span) ],
                                       _) ],
                                    Some [ SReturn(Some _, None, ret2Span) ],
                                    ifSpan) ],
                              fnSpan) ] ->
                    Expect.equal fnSpan.StartLine 1 "func começa na linha 1"
                    Expect.equal ifSpan.StartLine 2 "se começa na linha 2"
                    Expect.equal ret1Span.StartLine 3 "primeiro retorna na linha 3"
                    Expect.equal ret2Span.StartLine 5 "segundo retorna na linha 5"
                | other -> failtestf "AST inesperada para func/se: %A" other

            testCase "empty and comment-only inputs parse cleanly to empty Program"
            <| fun () ->
                Expect.equal (parseOk "").Statements [] "Entrada vazia deve gerar programa vazio"

                Expect.equal
                    (parseOk "# apenas comentario\n#[[ bloco ]]\n").Statements
                    []
                    "Apenas comentários deve gerar programa vazio"

            testCase "PT-BR syntax errors emit LAE2002 (missing colon), LAE2003 (unclosed delimiter), and LAE2001"
            <| fun () ->
                expectSyntaxError DiagnosticCodes.MissingColon "se x == 1\n    y = 2\n"
                expectSyntaxError DiagnosticCodes.UnclosedDelimiter "x = (1 + 2\n"
                expectSyntaxError DiagnosticCodes.UnclosedDelimiter "v = [1, 2\n"
                expectSyntaxError DiagnosticCodes.UnexpectedToken "x = + *\n"

            testCase
                "PARSE-03: informative type annotations on vars, const, registro fields, func params and return types"
            <| fun () ->
                let src =
                    "a: Num = 1\n"
                    + "b: Bool = verdadeiro\n"
                    + "c: String = \"ola\"\n"
                    + "p1: *Num = nulo\n"
                    + "p2: **Num = nulo\n"
                    + "p3: ***No = nulo\n"
                    + "arvore: NoArvore = nulo\n"
                    + "semTipo = 42\n"
                    + "const LIM: Num = 10\n"
                    + "const SEM = 20\n"
                    + "registro No:\n"
                    + "    valor: Num\n"
                    + "    prox: *No = nulo\n"
                    + "    livre\n"
                    + "    padrao = 0\n"
                    + "func f(x: Num, y, p: **No) -> *No:\n"
                    + "    retorna nulo\n"
                    + "func g():\n"
                    + "    retorna\n"

                let prog = parseOk src

                match prog.Statements with
                | [ SAssign(EVar("a", _), Some(TName("Num", _)), AssignOp.Assign, _, _)
                    SAssign(EVar("b", _), Some(TName("Bool", _)), AssignOp.Assign, _, _)
                    SAssign(EVar("c", _), Some(TName("String", _)), AssignOp.Assign, _, _)
                    SAssign(EVar("p1", _), Some(TPointer(TName("Num", _), _)), AssignOp.Assign, _, _)
                    SAssign(EVar("p2", _), Some(TPointer(TPointer(TName("Num", _), _), _)), AssignOp.Assign, _, _)
                    SAssign(EVar("p3", _),
                            Some(TPointer(TPointer(TPointer(TName("No", _), _), _), _)),
                            AssignOp.Assign,
                            _,
                            _)
                    SAssign(EVar("arvore", _), Some(TName("NoArvore", _)), AssignOp.Assign, _, _)
                    SAssign(EVar("semTipo", _), None, AssignOp.Assign, _, _)
                    SConst("LIM", Some(TName("Num", _)), _, _)
                    SConst("SEM", None, _, _)
                    SStructDecl("No",
                                [ {
                                      Name = "valor"
                                      TypeAnnotation = Some(TName("Num", _))
                                      DefaultValue = None
                                  }
                                  {
                                      Name = "prox"
                                      TypeAnnotation = Some(TPointer(TName("No", _), _))
                                      DefaultValue = Some(ENull _)
                                  }
                                  {
                                      Name = "livre"
                                      TypeAnnotation = None
                                      DefaultValue = None
                                  }
                                  {
                                      Name = "padrao"
                                      TypeAnnotation = None
                                      DefaultValue = Some(ENum(0.0, _))
                                  } ],
                                _)
                    SFuncDecl("f",
                              [ {
                                    Name = "x"
                                    TypeAnnotation = Some(TName("Num", _))
                                }
                                { Name = "y"; TypeAnnotation = None }
                                {
                                    Name = "p"
                                    TypeAnnotation = Some(TPointer(TPointer(TName("No", _), _), _))
                                } ],
                              Some(TPointer(TName("No", _), _)),
                              _,
                              _)
                    SFuncDecl("g", [], None, [ SReturn(None, None, _) ], _) ] -> ()
                | other -> failtestf "AST inesperada para anotações PARSE-03: %A" other

            testCase "PARSE-04: named args with ':', loops, all 8 jump forms, compound assigns, and vectors"
            <| fun () ->
                let src =
                    "n = No(valor: 9, prox: b)\n"
                    + "m = criar(1, nome: \"ok\")\n"
                    + "v = [1, 2, 3]\n"
                    + "v[0] += 1\n"
                    + "v[0] -= 1\n"
                    + "v[0] *= 2\n"
                    + "v[0] /= 2\n"
                    + "v[0] //= 1\n"
                    + "v[0] %= 3\n"
                    + "enquanto x < 10:\n"
                    + "    pare\n"
                    + "    pare se x == 5\n"
                    + "    continue\n"
                    + "    continue se x == 3\n"
                    + "para i em 0..5:\n"
                    + "    x = i\n"
                    + "para i em 5..0 passo -2:\n"
                    + "    x = i\n"
                    + "para elem em v:\n"
                    + "    x = elem\n"
                    + "func testar(k):\n"
                    + "    retorna se k == 0\n"
                    + "    retorna 1 se k == 1\n"
                    + "    retorna 2\n"
                    + "    retorna\n"

                let prog = parseOk src

                match prog.Statements with
                | [ SAssign(_,
                            None,
                            AssignOp.Assign,
                            ECall(EVar("No", _), [ Named("valor", ENum(9.0, _), _); Named("prox", EVar("b", _), _) ], _),
                            _)
                    SAssign(_,
                            None,
                            AssignOp.Assign,
                            ECall(EVar("criar", _), [ Positional(ENum(1.0, _)); Named("nome", EString("ok", _), _) ], _),
                            _)
                    SAssign(_, None, AssignOp.Assign, EVectorLiteral([ ENum(1.0, _); ENum(2.0, _); ENum(3.0, _) ], _), _)
                    SAssign(EIndex _, None, AssignOp.AddAssign, _, _)
                    SAssign(EIndex _, None, AssignOp.SubAssign, _, _)
                    SAssign(EIndex _, None, AssignOp.MulAssign, _, _)
                    SAssign(EIndex _, None, AssignOp.DivAssign, _, _)
                    SAssign(EIndex _, None, AssignOp.FloorDivAssign, _, _)
                    SAssign(EIndex _, None, AssignOp.ModAssign, _, _)
                    SWhile(_, [ SBreak(None, _); SBreak(Some _, _); SContinue(None, _); SContinue(Some _, _) ], _)
                    SForRange("i", ENum(0.0, _), ENum(5.0, _), None, _, _)
                    SForRange("i", ENum(5.0, _), ENum(0.0, _), Some(EUnary(UnaryOp.Neg, ENum(2.0, _), _)), _, _)
                    SForEach("elem", EVar("v", _), _, _)
                    SFuncDecl("testar",
                              [ { Name = "k"; TypeAnnotation = None } ],
                              None,
                              [ SReturn(None, Some _, _)
                                SReturn(Some(ENum(1.0, _)), Some _, _)
                                SReturn(Some(ENum(2.0, _)), None, _)
                                SReturn(None, None, _) ],
                              _) ] -> ()
                | other -> failtestf "AST inesperada para PARSE-04: %A" other

            testCase "PARSE-04 negative: 'passo' on non-range 'para' returns didactic PT-BR LAE2001"
            <| fun () ->
                match Parser.parse "para x em v passo 2:\n    imprima(x)\n" with
                | Ok prog -> failtestf "Esperava erro LAE2001 para 'passo' em vetor, mas obteve AST: %A" prog
                | Error diag ->
                    Expect.equal diag.Code DiagnosticCodes.UnexpectedToken "Código deve ser LAE2001"
                    Expect.equal diag.Category DiagnosticCategory.Syntax "Categoria deve ser Syntax"
                    Expect.stringContains diag.Message "'passo'" "Mensagem deve mencionar 'passo'"
                    Expect.isSome diag.Hint "Deve incluir dica didática em PT-BR"

            testCase "Normative PARSE-04: full 607-line exemplo_completo.lae parses verbatim with all statement kinds"
            <| fun () ->
                let path = findRepoFile "exemplo_completo.lae"
                let source = File.ReadAllText(path)
                let prog = parseOk source
                Expect.isNonEmpty prog.Statements "exemplo_completo.lae deve produzir instruções"
                let allStmts = collectAllStmts prog.Statements

                Expect.isTrue
                    (allStmts
                     |> List.exists (function
                         | SStructDecl _ -> true
                         | _ -> false))
                    "Deve conter SStructDecl"

                Expect.isTrue
                    (allStmts
                     |> List.exists (function
                         | SFuncDecl _ -> true
                         | _ -> false))
                    "Deve conter SFuncDecl"

                Expect.isTrue
                    (allStmts
                     |> List.exists (function
                         | SConst _ -> true
                         | _ -> false))
                    "Deve conter SConst"

                Expect.isTrue
                    (allStmts
                     |> List.exists (function
                         | SIf _ -> true
                         | _ -> false))
                    "Deve conter SIf"

                Expect.isTrue
                    (allStmts
                     |> List.exists (function
                         | SWhile _ -> true
                         | _ -> false))
                    "Deve conter SWhile"

                Expect.isTrue
                    (allStmts
                     |> List.exists (function
                         | SForRange _ -> true
                         | _ -> false))
                    "Deve conter SForRange"

                Expect.isTrue
                    (allStmts
                     |> List.exists (function
                         | SForEach _ -> true
                         | _ -> false))
                    "Deve conter SForEach"

                Expect.isTrue
                    (allStmts
                     |> List.exists (function
                         | SReturn _ -> true
                         | _ -> false))
                    "Deve conter SReturn"

                Expect.isTrue
                    (allStmts
                     |> List.exists (function
                         | SBreak _ -> true
                         | _ -> false))
                    "Deve conter SBreak"

                Expect.isTrue
                    (allStmts
                     |> List.exists (function
                         | SContinue _ -> true
                         | _ -> false))
                    "Deve conter SContinue"

            testCase "Optional brace blocks work alongside colon blocks for all constructs"
            <| fun () ->
                let src =
                    "registro No {\n"
                    + "    valor: Num\n"
                    + "    prox: No\n"
                    + "}\n"
                    + "registro Ponto { x: Num }\n"
                    + "func soma(a, b) {\n"
                    + "    se a > 0 {\n"
                    + "        retorna a + b\n"
                    + "    } senao se b > 0:\n"
                    + "        retorna b\n"
                    + "    senao {\n"
                    + "        retorna 0\n"
                    + "    }\n"
                    + "}\n"
                    + "func dobro(x) { retorna x * 2 }\n"
                    + "func vazia() {}\n"
                    + "enquanto falso {\n"
                    + "    pare\n"
                    + "}\n"
                    + "para i em 0..2 {\n"
                    + "    se i == 1:\n"
                    + "        continue\n"
                    + "    imprima(i)\n"
                    + "}\n"

                let prog = parseOk src

                match prog.Statements with
                | [ SStructDecl("No", [ { Name = "valor" }; { Name = "prox" } ], _)
                    SStructDecl("Ponto", [ { Name = "x" } ], _)
                    SFuncDecl("soma", _, None, [ SIf([ _; _ ], Some _, _) ], _)
                    SFuncDecl("dobro", _, None, [ SReturn(Some _, None, _) ], _)
                    SFuncDecl("vazia", [], None, [], _)
                    SWhile(_, [ SBreak(None, _) ], _)
                    SForRange("i", _, _, None, [ SIf _; SExpr _ ], _) ] -> ()
                | other -> failtestf "AST inesperada para blocos com chaves: %A" other

            testCase "Unclosed brace reports LAE2003 UnclosedDelimiter"
            <| fun () ->
                match Parser.parse "se verdadeiro {\n    imprima(1)\n" with
                | Ok prog -> failtestf "Esperava erro LAE2003 para chave não fechada, mas obteve AST: %A" prog
                | Error diag ->
                    Expect.equal diag.Code DiagnosticCodes.UnclosedDelimiter "Código deve ser LAE2003"
                    Expect.stringContains diag.Message "'}'" "Mensagem deve indicar '}'"

            testProperty "Parser.parse never throws unhandled CLR exceptions on arbitrary input"
            <| fun (s: string) ->
                match Parser.parse s with
                | Ok _
                | Error _ -> true
        ]
