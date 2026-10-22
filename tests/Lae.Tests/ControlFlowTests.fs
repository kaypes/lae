module Lae.Tests.ControlFlowTests

open System.Threading
open Expecto
open Lae.Core.Diagnostics
open Lae.Core.Memory
open Lae.Core.Machine
open Lae.Core.Api

let private createOk (source: string) (sink: (string -> unit) option) : ExecutionSession =
    match LaeEngine.createSession source sink with
    | Ok session -> session
    | Error diag -> failtestf "Falha inesperada ao criar sessão:\n%s" (formatDiagnostic source diag)

let private runOk (source: string) : ExecutionSession =
    let s = createOk source None
    let _ = s.RunToEnd(CancellationToken.None)
    Expect.equal s.Status ExecutionStatus.Completed (sprintf "Esperava Completed, obteve %A" s.Status)
    s

let private runFault (source: string) : Diagnostic =
    let s = createOk source None

    match s.RunToEnd(CancellationToken.None) with
    | Failed(diag, _) -> diag
    | other -> failtestf "Esperava Failed, obteve %A" other

let private getGlobalVar (session: ExecutionSession) (name: string) : Value =
    let snap = session.CurrentSnapshot
    let globalFrame = snap.Frames |> List.last

    match Map.tryFind name globalFrame.Variables with
    | Some cid -> snap.Cells[cid].Value
    | None -> failtestf "Variável global '%s' não encontrada no snapshot." name

let private hasGlobalVar (session: ExecutionSession) (name: string) : bool =
    let snap = session.CurrentSnapshot
    let globalFrame = snap.Frames |> List.last
    Map.containsKey name globalFrame.Variables

[<Tests>]
let controlFlowTests =
    testList
        "ControlFlow"
        [
            testCase "EXEC-02: Recursive functions isolate per-frame locals and invalidate popped frames"
            <| fun () ->
                let src =
                    "func fatorial(n):\n"
                    + "    retorna 1 se n <= 1\n"
                    + "    retorna n * fatorial(n - 1)\n"
                    + "\n"
                    + "func fib(n):\n"
                    + "    retorna n se n <= 1\n"
                    + "    a = fib(n - 1)\n"
                    + "    b = fib(n - 2)\n"
                    + "    retorna a + b\n"
                    + "\n"
                    + "f5 = fatorial(5)\n"
                    + "fib7 = fib(7)\n"

                let s = runOk src
                Expect.equal (getGlobalVar s "f5") (VNum 120.0) "fatorial(5) == 120"
                Expect.equal (getGlobalVar s "fib7") (VNum 13.0) "fib(7) == 13"

                let evts = List.ofSeq s.Events

                let entered =
                    evts
                    |> List.choose (function
                        | CallEntered(_, fid, _) -> Some fid
                        | _ -> None)

                let exited =
                    evts
                    |> List.choose (function
                        | CallExited(_, fid, _, _) -> Some fid
                        | _ -> None)

                let invalidated =
                    evts
                    |> List.choose (function
                        | CellInvalidated cid -> Some cid
                        | _ -> None)

                Expect.equal entered.Length exited.Length "Cada CallEntered deve ter um CallExited correspondente"
                Expect.isGreaterThan invalidated.Length 0 "Teardown de frames deve emitir CellInvalidated"

                // Every non-global cell must be dead after completion
                let finalCells = s.CurrentSnapshot.Cells

                for kv in finalCells do
                    match kv.Value.Lifetime with
                    | StackFrame _ ->
                        Expect.isFalse kv.Value.Alive (sprintf "Célula de frame %A deveria estar invalidada" kv.Key)
                    | _ -> ()

            testCase "EXEC-02: Pass-by-value arguments and shared enclosing frame for se/enquanto blocks"
            <| fun () ->
                let src =
                    "func tenta_alterar(x):\n"
                    + "    x = x + 100\n"
                    + "    retorna x\n"
                    + "\n"
                    + "orig = 7\n"
                    + "res = tenta_alterar(orig)\n"
                    + "\n"
                    + "se verdadeiro:\n"
                    + "    criada_no_se = 42\n"
                    + "\n"
                    + "i = 0\n"
                    + "enquanto i < 3:\n"
                    + "    ultima_iter = i\n"
                    + "    i += 1\n"

                let s = runOk src
                Expect.equal (getGlobalVar s "orig") (VNum 7.0) "Passagem por valor não altera variável do chamador"
                Expect.equal (getGlobalVar s "res") (VNum 107.0) "Retorno reflete cópia modificada"
                Expect.equal (getGlobalVar s "criada_no_se") (VNum 42.0) "Bloco 'se' compartilha o frame envolvente"
                Expect.equal (getGlobalVar s "ultima_iter") (VNum 2.0) "Bloco 'enquanto' compartilha o frame envolvente"

            testCase "EXEC-02: Local-by-default scoping shadows global and compound assignment never mutates globals"
            <| fun () ->
                let srcShadow =
                    "g = 10\n"
                    + "func shadowing():\n"
                    + "    lido = g\n"
                    + "    g = 99\n"
                    + "    retorna lido + g\n"
                    + "r = shadowing()\n"

                let s = runOk srcShadow
                Expect.equal (getGlobalVar s "g") (VNum 10.0) "Atribuição local 'g = 99' não altera global 'g'"

                Expect.equal
                    (getGlobalVar s "r")
                    (VNum 109.0)
                    "Leitura antes do shadow lê global (10) e depois usa local (99)"

                let srcCompoundGlobal =
                    "g = 10\n" + "func tenta_compound():\n" + "    g += 1\n" + "tenta_compound()\n"

                let diag = runFault srcCompoundGlobal

                Expect.equal
                    diag.Code
                    DiagnosticCodes.UndefinedVariable
                    "g += 1 em função onde g é apenas global deve falhar com LAE3003"

            testCase "EXEC-02: Compound assignments support all 6 operators and reject const targets with LAE3004"
            <| fun () ->
                let src =
                    "x = 10\n"
                    + "x += 5\n"
                    + "x -= 3\n"
                    + "x *= 2\n"
                    + "x /= 4\n"
                    + "y = 17\n"
                    + "y //= 5\n"
                    + "z = 17\n"
                    + "z %= 5\n"

                let s = runOk src
                Expect.equal (getGlobalVar s "x") (VNum 6.0) "((10 + 5 - 3) * 2) / 4 == 6"
                Expect.equal (getGlobalVar s "y") (VNum 3.0) "17 //= 5 == 3"
                Expect.equal (getGlobalVar s "z") (VNum 2.0) "17 %= 5 == 2"

                let diagConst = runFault "const c = 10\nc += 1\n"

                Expect.equal
                    diagConst.Code
                    DiagnosticCodes.ConstReassignment
                    "Atribuição composta em const deve falhar com LAE3004"

                let diagUndef = runFault "nao_existe += 1\n"

                Expect.equal
                    diagUndef.Code
                    DiagnosticCodes.UndefinedVariable
                    "Atribuição composta em variável indefinida deve falhar com LAE3003"

            testCase "EXEC-02: Positional and named call arguments bind cleanly and reject malformed calls with LAE3002"
            <| fun () ->
                let src =
                    "func calc(a, b, c):\n"
                    + "    retorna a * 100 + b * 10 + c\n"
                    + "r1 = calc(1, 2, 3)\n"
                    + "r2 = calc(1, c: 3, b: 2)\n"
                    + "r3 = calc(c: 9, a: 7, b: 8)\n"

                let s = runOk src
                Expect.equal (getGlobalVar s "r1") (VNum 123.0) "Posicional pura"
                Expect.equal (getGlobalVar s "r2") (VNum 123.0) "Mista posicional + nomeada fora de ordem"
                Expect.equal (getGlobalVar s "r3") (VNum 789.0) "Totalmente nomeada fora de ordem"

                let dPosAfterNamed = runFault "func f(a, b):\n    retorna a + b\nx = f(a: 1, 2)\n"
                Expect.equal dPosAfterNamed.Code DiagnosticCodes.TypeError "Posicional após nomeado -> LAE3002"

                let dUnknown = runFault "func f(a):\n    retorna a\nx = f(z: 1)\n"
                Expect.equal dUnknown.Code DiagnosticCodes.TypeError "Parâmetro desconhecido -> LAE3002"

                let dDup = runFault "func f(a, b):\n    retorna a + b\nx = f(1, a: 2)\n"
                Expect.equal dDup.Code DiagnosticCodes.TypeError "Parâmetro duplicado -> LAE3002"

                let dMissing = runFault "func f(a, b):\n    retorna a + b\nx = f(a: 1)\n"
                Expect.equal dMissing.Code DiagnosticCodes.TypeError "Parâmetro faltando -> LAE3002"

                let dImprimaNamed = runFault "imprima(msg: 1)\n"
                Expect.equal dImprimaNamed.Code DiagnosticCodes.TypeError "imprima com argumento nomeado -> LAE3002"

            testCase "EXEC-02: Implicit retorna returns nulo; guarded retorna short-circuits expr when guard is falso"
            <| fun () ->
                let src =
                    "func sem_retorno():\n"
                    + "    x = 1\n"
                    + "\n"
                    + "func safe_div(x):\n"
                    + "    retorna 1 / x se x != 0\n"
                    + "    retorna -1\n"
                    + "\n"
                    + "func retorna_vazio(flag):\n"
                    + "    retorna se flag\n"
                    + "    retorna 99\n"
                    + "\n"
                    + "r1 = sem_retorno()\n"
                    + "r2 = safe_div(0)\n"
                    + "r3 = safe_div(2)\n"
                    + "r4 = retorna_vazio(verdadeiro)\n"
                    + "r5 = retorna_vazio(falso)\n"

                let s = runOk src
                Expect.equal (getGlobalVar s "r1") VNull "Retorno implícito retorna nulo"
                Expect.equal (getGlobalVar s "r2") (VNum -1.0) "Guarda falsa não avalia 1 / 0"
                Expect.equal (getGlobalVar s "r3") (VNum 0.5) "Guarda verdadeira avalia 1 / 2"
                Expect.equal (getGlobalVar s "r4") VNull "'retorna se verdadeiro' retorna nulo"
                Expect.equal (getGlobalVar s "r5") (VNum 99.0) "'retorna se falso' prossegue"

                let dNonBoolGuard = runFault "func f():\n    retorna 1 se 42\nf()\n"
                Expect.equal dNonBoolGuard.Code DiagnosticCodes.TypeError "Guarda não booleana em retorna -> LAE3002"

            testCase
                "EXEC-02: pare and continue (unguarded and guarded) unwind within loop and stop at KReturnFrame with LAE3010"
            <| fun () ->
                let src =
                    "i = 0\n"
                    + "soma = 0\n"
                    + "enquanto i < 10:\n"
                    + "    i += 1\n"
                    + "    continue se i % 2 == 0\n"
                    + "    pare se i > 7\n"
                    + "    soma += i\n"

                let s = runOk src
                // Odd numbers <= 7: 1 + 3 + 5 + 7 = 16
                Expect.equal (getGlobalVar s "soma") (VNum 16.0) "soma de ímpares até 7 com continue se / pare se == 16"

                // LAE3010: pare outside loop
                let dBreakGlobal = runFault "pare\n"
                Expect.equal dBreakGlobal.Code DiagnosticCodes.InvalidControlFlow "pare global -> LAE3010"

                // LAE3010: continue outside loop
                let dContGlobal = runFault "continue\n"
                Expect.equal dContGlobal.Code DiagnosticCodes.InvalidControlFlow "continue global -> LAE3010"

                // LAE3010: retorna at global scope
                let dRetGlobal = runFault "retorna 1\n"
                Expect.equal dRetGlobal.Code DiagnosticCodes.InvalidControlFlow "retorna global -> LAE3010"

                // LAE3010: pare inside function called from a loop must NOT unwind caller's loop (T-02-03)
                let srcCrossFrame =
                    "func ilegal():\n"
                    + "    pare\n"
                    + "i = 0\n"
                    + "enquanto i < 3:\n"
                    + "    ilegal()\n"
                    + "    i += 1\n"

                let dCrossBreak = runFault srcCrossFrame

                Expect.equal
                    dCrossBreak.Code
                    DiagnosticCodes.InvalidControlFlow
                    "pare dentro de função chamada em laço deve parar em KReturnFrame com LAE3010"

                let srcCrossCont =
                    "func ilegal_c():\n"
                    + "    continue\n"
                    + "i = 0\n"
                    + "enquanto i < 3:\n"
                    + "    ilegal_c()\n"
                    + "    i += 1\n"

                let dCrossCont = runFault srcCrossCont

                Expect.equal
                    dCrossCont.Code
                    DiagnosticCodes.InvalidControlFlow
                    "continue dentro de função chamada em laço deve parar em KReturnFrame com LAE3010"

                // Non-bool guard on pare/continue -> LAE3002
                let dGuardBreak = runFault "enquanto verdadeiro:\n    pare se 1\n"
                Expect.equal dGuardBreak.Code DiagnosticCodes.TypeError "Guarda não booleana em pare se -> LAE3002"

                let dGuardCont = runFault "enquanto verdadeiro:\n    continue se \"sim\"\n"
                Expect.equal dGuardCont.Code DiagnosticCodes.TypeError "Guarda não booleana em continue se -> LAE3002"

            testCase "EXEC-03: Inclusive para ranges (ascending, descending, single-element, and empty without binding)"
            <| fun () ->
                let src =
                    "soma_asc = 0\n"
                    + "cont_asc = 0\n"
                    + "para i em 0..3:\n"
                    + "    soma_asc += i\n"
                    + "    cont_asc += 1\n"
                    + "\n"
                    + "soma_desc = 0\n"
                    + "cont_desc = 0\n"
                    + "para j em 5..1 passo -2:\n"
                    + "    soma_desc += j\n"
                    + "    cont_desc += 1\n"
                    + "\n"
                    + "soma_um = 0\n"
                    + "para k em 3..3:\n"
                    + "    soma_um += k\n"
                    + "\n"
                    + "cont_vazio1 = 0\n"
                    + "para v1 em 0..-1:\n"
                    + "    cont_vazio1 += 1\n"
                    + "\n"
                    + "cont_vazio2 = 0\n"
                    + "para v2 em 1..5 passo -1:\n"
                    + "    cont_vazio2 += 1\n"

                let s = runOk src
                Expect.equal (getGlobalVar s "soma_asc") (VNum 6.0) "0 + 1 + 2 + 3 == 6"
                Expect.equal (getGlobalVar s "cont_asc") (VNum 4.0) "0..3 executa 4 iterações"
                Expect.equal (getGlobalVar s "i") (VNum 3.0) "i permanece visível no frame envolvente após laço"
                Expect.equal (getGlobalVar s "soma_desc") (VNum 9.0) "5 + 3 + 1 == 9"
                Expect.equal (getGlobalVar s "cont_desc") (VNum 3.0) "5..1 passo -2 executa 3 iterações"
                Expect.equal (getGlobalVar s "soma_um") (VNum 3.0) "3..3 executa 1 iteração com k == 3"
                Expect.equal (getGlobalVar s "cont_vazio1") (VNum 0.0) "0..-1 executa 0 iterações"
                Expect.equal (getGlobalVar s "cont_vazio2") (VNum 0.0) "1..5 passo -1 executa 0 iterações"
                Expect.isFalse (hasGlobalVar s "v1") "0..-1 não deve vincular v1 em Locals"
                Expect.isFalse (hasGlobalVar s "v2") "1..5 passo -1 não deve vincular v2 em Locals"

            testCase "EXEC-03: Bounds and step evaluated once; body mutation of loop var does not alter sequence"
            <| fun () ->
                let output = ResizeArray<string>()

                let src =
                    "func inicio():\n"
                    + "    imprima(\"ini\")\n"
                    + "    retorna 1\n"
                    + "func fim():\n"
                    + "    imprima(\"fim\")\n"
                    + "    retorna 5\n"
                    + "func passo_fn():\n"
                    + "    imprima(\"passo\")\n"
                    + "    retorna 2\n"
                    + "\n"
                    + "soma = 0\n"
                    + "para i em inicio()..fim() passo passo_fn():\n"
                    + "    soma += i\n"
                    + "    i = 999\n"

                let s = createOk src (Some(fun line -> output.Add(line)))
                let _ = s.RunToEnd(CancellationToken.None)
                Expect.equal s.Status ExecutionStatus.Completed "Deve completar sem erro"

                Expect.equal
                    (List.ofSeq output)
                    [ "ini"; "fim"; "passo" ]
                    "Limites e passo devem ser avaliados exatamente uma vez antes da iteração"

                Expect.equal
                    (getGlobalVar s "soma")
                    (VNum 9.0)
                    "Mutação i = 999 no corpo não altera sequência 1, 3, 5 (soma == 9)"

            testCase "EXEC-03: pare and continue (unguarded and guarded) inside para loops"
            <| fun () ->
                let src =
                    "soma = 0\n"
                    + "para i em 1..10:\n"
                    + "    continue se i % 2 == 0\n"
                    + "    pare se i > 7\n"
                    + "    soma += i\n"
                    + "\n"
                    + "soma2 = 0\n"
                    + "para j em 1..5:\n"
                    + "    se j == 3:\n"
                    + "        continue\n"
                    + "    se j == 5:\n"
                    + "        pare\n"
                    + "    soma2 += j\n"

                let s = runOk src
                Expect.equal (getGlobalVar s "soma") (VNum 16.0) "1 + 3 + 5 + 7 == 16"
                Expect.equal (getGlobalVar s "soma2") (VNum 7.0) "1 + 2 + 4 == 7"

            testCase
                "EXEC-03: Validation errors — const loop var (LAE3004), non-integer (LAE3006), non-numeric (LAE3002), passo 0 (LAE3007)"
            <| fun () ->
                let dConst = runFault "const i = 0\npara i em 1..3:\n    x = i\n"
                Expect.equal dConst.Code DiagnosticCodes.ConstReassignment "const i + para i -> LAE3004"

                let dFloatStart = runFault "para i em 0.5..3:\n    x = i\n"
                Expect.equal dFloatStart.Code DiagnosticCodes.IntegerRequired "Limite inicial float -> LAE3006"

                let dFloatEnd = runFault "para i em 1..3.5:\n    x = i\n"
                Expect.equal dFloatEnd.Code DiagnosticCodes.IntegerRequired "Limite final float -> LAE3006"

                let dFloatStep = runFault "para i em 1..5 passo 0.5:\n    x = i\n"
                Expect.equal dFloatStep.Code DiagnosticCodes.IntegerRequired "Passo float -> LAE3006"

                let dStrStart = runFault "para i em \"a\"..3:\n    x = i\n"
                Expect.equal dStrStart.Code DiagnosticCodes.TypeError "Limite inicial string -> LAE3002"

                let dStrEnd = runFault "para i em 1..\"b\":\n    x = i\n"
                Expect.equal dStrEnd.Code DiagnosticCodes.TypeError "Limite final string -> LAE3002"

                let dBoolStep = runFault "para i em 1..5 passo verdadeiro:\n    x = i\n"
                Expect.equal dBoolStep.Code DiagnosticCodes.TypeError "Passo bool -> LAE3002"

                let dZeroStep = runFault "para i em 1..5 passo 0:\n    x = i\n"
                Expect.equal dZeroStep.Code DiagnosticCodes.ZeroStep "passo 0 -> LAE3007"
        ]
