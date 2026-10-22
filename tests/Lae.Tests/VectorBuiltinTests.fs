module Lae.Tests.VectorBuiltinTests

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

let private runOkWithOutput (source: string) : ExecutionSession * string list =
    let lines = ResizeArray<string>()
    let s = createOk source (Some lines.Add)
    let _ = s.RunToEnd(CancellationToken.None)
    Expect.equal s.Status ExecutionStatus.Completed (sprintf "Esperava Completed, obteve %A" s.Status)
    s, List.ofSeq lines

let private runOk (source: string) : ExecutionSession = runOkWithOutput source |> fst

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

[<Tests>]
let vectorBuiltinTests =
    testList
        "VectorBuiltin"
        [
            testCase
                "MEM-04: demonstrar_vetores with dynamic literals, adicionar/inserir/remover, &v[i] identity, and 2D matrices"
            <| fun () ->
                let src =
                    "vazio = []\n"
                    + "afirme(tamanho(vazio) == 0)\n"
                    + "adicionar(vazio, 42)\n"
                    + "afirme(tamanho(vazio) == 1 e vazio[0] == 42)\n"
                    + "\n"
                    + "v = [10, 20, 30]\n"
                    + "p = &v[1]\n"
                    + "inserir(v, 0, 5)\n"
                    + "afirme(v[0] == 5 e v[2] == 20)\n"
                    + "afirme(*p == 20)\n"
                    + "*p = 25\n"
                    + "afirme(v[2] == 25)\n"
                    + "removido = remover(v, 0)\n"
                    + "afirme(removido == 5 e tamanho(v) == 3)\n"
                    + "afirme(*p == 25 e v[1] == 25)\n"
                    + "\n"
                    + "misto = [1, \"dois\", verdadeiro, nulo]\n"
                    + "afirme(tamanho(misto) == 4 e misto[1] == \"dois\")\n"
                    + "\n"
                    + "matriz = [[1, 2], [3, 4]]\n"
                    + "adicionar(matriz[0], 99)\n"
                    + "afirme(tamanho(matriz[0]) == 3 e tamanho(matriz[1]) == 2)\n"
                    + "pm = &matriz[1][1]\n"
                    + "*pm += 6\n"
                    + "afirme(matriz[1][1] == 10)\n"

                let _ = runOk src
                ()

            testCase "MEM-04 & EXEC-04: ordenar_vetor (bubble sort) and busca_binaria from exemplo_completo.lae"
            <| fun () ->
                let src =
                    "func ordenar_vetor(v):\n"
                    + "    n = tamanho(v)\n"
                    + "    retorna se n < 2\n"
                    + "    para i em 0..(n - 2):\n"
                    + "        para j em 0..(n - i - 2):\n"
                    + "            se v[j] > v[j + 1]:\n"
                    + "                temp = v[j]\n"
                    + "                v[j] = v[j + 1]\n"
                    + "                v[j + 1] = temp\n"
                    + "\n"
                    + "func busca_binaria(v, valor):\n"
                    + "    inicio = 0\n"
                    + "    fim = tamanho(v) - 1\n"
                    + "    enquanto inicio <= fim:\n"
                    + "        meio = inicio + (fim - inicio) // 2\n"
                    + "        retorna meio se v[meio] == valor\n"
                    + "        se v[meio] < valor:\n"
                    + "            inicio = meio + 1\n"
                    + "        senao:\n"
                    + "            fim = meio - 1\n"
                    + "    retorna -1\n"
                    + "\n"
                    + "v = [7, 3, 9, 1, 5]\n"
                    + "ordenar_vetor(v)\n"
                    + "imprima(v)\n"
                    + "idx7 = busca_binaria(v, 7)\n"
                    + "idx8 = busca_binaria(v, 8)\n"
                    + "afirme(idx7 == 3)\n"
                    + "afirme(idx8 == -1)\n"

                let s, output = runOkWithOutput src
                Expect.equal output [ "[1, 3, 5, 7, 9]" ] "imprima(v) deve formatar vetor ordenado"
                Expect.equal (getGlobalVar s "idx7") (VNum 3.0) "busca_binaria(v, 7) == 3"
                Expect.equal (getGlobalVar s "idx8") (VNum -1.0) "busca_binaria(v, 8) == -1"

            testCase "MEM-04: para x em v supports pare, pare se, continue, continue se, and empty vectors"
            <| fun () ->
                let src =
                    "soma = 0\n"
                    + "para x em [1, 2, 3, 4, 5, 6, 7]:\n"
                    + "    continue se x % 2 == 0\n"
                    + "    pare se x > 5\n"
                    + "    soma += x\n"
                    + "\n"
                    + "cont_vazio = 0\n"
                    + "para y em []:\n"
                    + "    cont_vazio += 1\n"
                    + "\n"
                    + "tem_3 = 3 em [1, 2, 3]\n"
                    + "tem_9 = 9 em [1, 2, 3]\n"
                    + "tem_sub = \"ae\" em \"lae\"\n"
                    + "sem_sub = \"zz\" em \"lae\"\n"

                let s = runOk src
                Expect.equal (getGlobalVar s "soma") (VNum 9.0) "1 + 3 + 5 == 9 (pula pares e para em 7)"
                Expect.equal (getGlobalVar s "cont_vazio") (VNum 0.0) "Laço sobre [] não executa corpo"
                Expect.equal (getGlobalVar s "tem_3") (VBool true) "3 em [1, 2, 3] é verdadeiro"
                Expect.equal (getGlobalVar s "tem_9") (VBool false) "9 em [1, 2, 3] é falso"
                Expect.equal (getGlobalVar s "tem_sub") (VBool true) "\"ae\" em \"lae\" é verdadeiro"
                Expect.equal (getGlobalVar s "sem_sub") (VBool false) "\"zz\" em \"lae\" é falso"

            testCase "MEM-03 & MEM-04: Compound assignment on lvalues evaluates target strictly once"
            <| fun () ->
                let src =
                    "chamadas = [0]\n"
                    + "func prox_idx():\n"
                    + "    chamadas[0] += 1\n"
                    + "    retorna 2\n"
                    + "\n"
                    + "valores = [10, 20, 30]\n"
                    + "valores[prox_idx()] += 5\n"
                    + "total_chamadas = chamadas[0]\n"
                    + "v2 = valores[2]\n"

                let s = runOk src

                Expect.equal
                    (getGlobalVar s "total_chamadas")
                    (VNum 1.0)
                    "Expressão de índice em += deve ser avaliada exatamente 1 vez"

                Expect.equal (getGlobalVar s "v2") (VNum 35.0) "valores[2] += 5 deve resultar em 35"

            testCase "MEM-04 & MEM-05: Dereferencing removed vector cell returns LAE3005 mentioning removed element"
            <| fun () ->
                let src = "v = [10, 20]\n" + "p = &v[0]\n" + "remover(v, 0)\n" + "x = *p\n"
                let diag = runFault src

                Expect.equal
                    diag.Code
                    DiagnosticCodes.InvalidCellAccess
                    "Célula de vetor removida deve retornar LAE3005"

                Expect.stringContains diag.Message "removida" "Mensagem deve indicar que a célula do vetor foi removida"

            testCase "MEM-05: Cyclic vector formats safely with <ciclo vetor#...> without stack overflow"
            <| fun () ->
                let src = "v = [1]\n" + "v[0] = v\n" + "imprima(v)\n"
                let _, output = runOkWithOutput src
                Expect.equal output.Length 1 "imprima(v) deve produzir 1 linha"
                Expect.stringContains output[0] "<ciclo vetor#" "Saída deve conter marcador <ciclo vetor#...>"

            testCase "DIAG-02: All didactic PT-BR runtime and syntax error paths produce structured Diagnostics"
            <| fun () ->
                let dDivZero = runFault "x = 10 / 0\n"
                Expect.equal dDivZero.Code DiagnosticCodes.DivisionByZero "Divisão por zero -> LAE3001"

                let dModZero = runFault "x = 10 % 0\n"
                Expect.equal dModZero.Code DiagnosticCodes.DivisionByZero "Módulo por zero -> LAE3001"

                let dZeroStep = runFault "para i em 0..10 passo 0:\n    imprima(i)\n"
                Expect.equal dZeroStep.Code DiagnosticCodes.ZeroStep "passo 0 -> LAE3007"

                let dOob = runFault "v = [1, 2]\nx = v[5]\n"
                Expect.equal dOob.Code DiagnosticCodes.IndexOutOfBounds "Índice OOB -> LAE3012"

                let dNegIdx = runFault "v = [1, 2]\nx = v[-1]\n"
                Expect.equal dNegIdx.Code DiagnosticCodes.IndexOutOfBounds "Índice negativo -> LAE3012"

                let dFloatIdx = runFault "v = [1, 2]\nx = v[1.5]\n"
                Expect.equal dFloatIdx.Code DiagnosticCodes.IntegerRequired "Índice não inteiro -> LAE3006"

                let dConst = runFault "const K = 5\nK = 6\n"
                Expect.equal dConst.Code DiagnosticCodes.ConstReassignment "Reatribuição const -> LAE3004"

                let dAssert = runFault "afirme(falso, \"falha didatica\")\n"
                Expect.equal dAssert.Code DiagnosticCodes.AssertionFailed "afirme(falso) -> LAE3014"
                Expect.stringContains dAssert.Message "falha didatica" "Mensagem customizada de afirme preservada"

                let dNumConv = runFault "x = Num(\"abc\")\n"
                Expect.equal dNumConv.Code DiagnosticCodes.InvalidConversion "Num(\"abc\") -> LAE3015"

                match LaeEngine.createSession "se verdadeiro:\n  x = 1\n   y = 2\n" None with
                | Error diag ->
                    Expect.isTrue
                        (diag.Code = DiagnosticCodes.InconsistentDedent
                         || diag.Code = DiagnosticCodes.TabIndentation
                         || diag.Code = DiagnosticCodes.UnexpectedToken)
                        (sprintf "Erro de indentação deve retornar código LAE estruturado, obteve %s" diag.Code)
                | Ok _ -> failtest "Esperava erro de indentação ao criar sessão"
        ]
