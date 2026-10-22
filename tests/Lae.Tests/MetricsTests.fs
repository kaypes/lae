module Lae.Tests.MetricsTests

open System.Threading
open Expecto
open Lae.Core.Diagnostics
open Lae.Core.Metrics
open Lae.Core.Machine
open Lae.Core.Api

let private runProgram (source: string) : ExecutionSession =
    match LaeEngine.createSession source None with
    | Error diag -> failtestf "Erro ao criar sessão: %A" diag
    | Ok session ->
        let outcome = session.RunToEnd(CancellationToken.None)

        match outcome, session.Status with
        | (Finished _ | Stepped _), ExecutionStatus.Completed -> session
        | _ -> failtestf "Esperava Completed, mas obteve outcome=%A status=%A" outcome session.Status

let private runExpectingFault (source: string) (expectedCode: string) : ExecutionSession =
    match LaeEngine.createSession source None with
    | Error diag -> failtestf "Erro ao criar sessão: %A" diag
    | Ok session ->
        let outcome = session.RunToEnd(CancellationToken.None)

        match outcome, session.Status with
        | Failed(diag, _), ExecutionStatus.Faulted _ ->
            Expect.equal diag.Code expectedCode (sprintf "Código de erro esperado %s" expectedCode)
            session
        | _ -> failtestf "Esperava Faulted(%s), mas obteve outcome=%A status=%A" expectedCode outcome session.Status

[<Tests>]
let metricsTests =
    testList
        "Metrics"
        [
            testCase
                "tracer slice: end-to-end DSA vs Interpreter metrics across inserir, remover, em, deref, struct field, and user func"
            <| fun () ->
                let source =
                    """estrutura No:
    v: Num = 0

func dobra(x):
    retorna x * 2

v = [10, 30]
inserir(v, 1, 20)
r = remover(v, 0)
achou = 30 em v
p = &r
y = *p
a = No(v: dobra(y))
z = a->v
"""

                let session = runProgram source
                let dsa = session.DsaMetrics
                let interp = session.InterpreterMetrics

                Expect.equal dsa.VectorInsertOps 1L "1 inserir"
                Expect.equal dsa.VectorRemoveOps 1L "1 remover"
                Expect.equal dsa.VectorShifts 3L "inserir(v, 1, 20) shifts 1 + remover(v, 0) shifts 2 = 3"
                Expect.equal dsa.MembershipScans 1L "1 busca em"
                Expect.equal dsa.MembershipProbes 2L "30 está no índice 1 de [20, 30] -> 2 probes"
                Expect.equal dsa.Comparisons 2L "2 comparações no scan de vetor"
                Expect.equal dsa.PointerDereferences 2L "1 *p + 1 a->v = 2"
                Expect.equal dsa.Calls 1L "1 chamada de função do usuário (dobra), built-ins não contam"

                Expect.isGreaterThan interp.TotalSteps 0L "TotalSteps > 0"
                Expect.isGreaterThanOrEqual interp.CekTransitions interp.TotalSteps "CekTransitions >= TotalSteps"
                Expect.equal interp.SnapshotsCaptured (int64 session.History.Count) "SnapshotsCaptured == History.Count"
                Expect.isGreaterThanOrEqual interp.GcCollections 1L "GC coletou ao sair de dobra"

                Expect.equal session.CurrentSnapshot.Metrics.Dsa dsa "Snapshot atual preserva DsaMetrics"

                Expect.equal
                    session.CurrentSnapshot.Metrics.Interpreter
                    interp
                    "Snapshot atual preserva InterpreterMetrics"

                Expect.equal session.Metrics.Dsa dsa "MetricsReport.Dsa == DsaMetrics"
                Expect.equal session.Metrics.Interpreter interp "MetricsReport.Interpreter == InterpreterMetrics"

            testCase
                "tamanho charges O(1) VectorLengthOps and TotalOperations on empty vector, non-empty vector, and string"
            <| fun () ->
                let sEmpty = runProgram "v = []\nn = tamanho(v)\n"
                Expect.equal sEmpty.DsaMetrics.VectorLengthOps 1L "tamanho([]) -> 1 VectorLengthOps"
                Expect.equal sEmpty.DsaMetrics.TotalOperations 2L "1 alocação de literal [] + 1 tamanho = 2"

                let sFour = runProgram "v = [1, 2, 3, 4]\nn = tamanho(v)\n"
                Expect.equal sFour.DsaMetrics.VectorLengthOps 1L "tamanho([1,2,3,4]) -> 1 VectorLengthOps"
                Expect.equal sFour.DsaMetrics.TotalOperations 2L "1 literal de vetor + 1 tamanho = 2 (O(1))"

                let sStr = runProgram "n = tamanho(\"abc\")\n"
                Expect.equal sStr.DsaMetrics.VectorLengthOps 1L "tamanho(\"abc\") -> 1 VectorLengthOps"
                Expect.equal sStr.DsaMetrics.TotalOperations 1L "tamanho(\"abc\") -> 1 TotalOperations"

            testCase
                "vector indexing, &v[i], v[i] = x, v[i] += k (single lvalue eval), and para-each match exact VectorIndexOps"
            <| fun () ->
                let sCompound = runProgram "v = [10, 20, 30]\nv[0] += 5\n"

                Expect.equal
                    sCompound.DsaMetrics.VectorIndexOps
                    1L
                    "v[0] += 5 avalia lvalue uma única vez -> 1 VectorIndexOps"

                Expect.equal sCompound.DsaMetrics.Writes 1L "v[0] += 5 realiza 1 escrita"
                Expect.equal sCompound.DsaMetrics.TotalOperations 3L "1 literal [] + 1 index + 1 soma composta = 3"

                let sAll =
                    runProgram
                        """v = [10, 20, 30]
a = v[1]
p = &v[2]
v[0] = 9
v[0] += 5
soma = 0
para x em v:
    soma += x
vazio = []
para y em vazio:
    soma += y
"""
                // v[1] (1) + &v[2] (1) + v[0] = 9 (1) + v[0] += 5 (1) + para x em v (3) + para y em [] (0) = 7
                Expect.equal
                    sAll.DsaMetrics.VectorIndexOps
                    7L
                    "Total exato de 7 VectorIndexOps (incluindo 3 do para-each e 0 no vetor vazio)"

                Expect.equal sAll.DsaMetrics.Calls 0L "Nenhuma chamada de função do usuário"

            testCase
                "adicionar charges amortized O(1): VectorAppendOps + 1, Allocations + 1, TotalOperations + 1 regardless of vector size"
            <| fun () ->
                let sSmall = runProgram "v = []\nadicionar(v, 1)\n"
                let sLarge = runProgram "v = [1, 2, 3, 4, 5, 6]\nadicionar(v, 7)\n"

                Expect.equal sSmall.DsaMetrics.VectorAppendOps 1L "1 append no vetor vazio"
                Expect.equal sLarge.DsaMetrics.VectorAppendOps 1L "1 append no vetor de tamanho 6"
                Expect.equal sSmall.DsaMetrics.TotalOperations 2L "1 literal + 1 append = 2"

                Expect.equal
                    sLarge.DsaMetrics.TotalOperations
                    2L
                    "1 literal + 1 append = 2 (O(1) independente do tamanho)"
                // sSmall allocations: 1 (v var) + 1 (empty vec) + 1 (append elem) = 3
                Expect.equal sSmall.DsaMetrics.Allocations 3L "Alocação de v + vetor vazio + 1 célula de adicionar"
                // sLarge allocations: 1 (v var) + 1 (vec) + 6 (initial elems) + 1 (append elem) = 9
                Expect.equal
                    sLarge.DsaMetrics.Allocations
                    9L
                    "Alocação de v + vetor + 6 elementos + 1 célula de adicionar"

            testCase "inserir and remover charge exact O(n) VectorShifts for end, middle, and front positions"
            <| fun () ->
                // inserir at end (i = len = 3 -> 0 shifts)
                let sInsEnd = runProgram "v = [1, 2, 3]\ninserir(v, 3, 4)\n"
                Expect.equal sInsEnd.DsaMetrics.VectorInsertOps 1L "1 inserir no fim"
                Expect.equal sInsEnd.DsaMetrics.VectorShifts 0L "inserir no fim -> 0 shifts"
                Expect.equal sInsEnd.DsaMetrics.TotalOperations 2L "1 literal + (1 + 0) inserir = 2"

                // inserir at front (i = 0, len = 3 -> 3 shifts)
                let sInsFront = runProgram "v = [1, 2, 3]\ninserir(v, 0, 0)\n"
                Expect.equal sInsFront.DsaMetrics.VectorInsertOps 1L "1 inserir no início"
                Expect.equal sInsFront.DsaMetrics.VectorShifts 3L "inserir no início -> len (3) shifts"
                Expect.equal sInsFront.DsaMetrics.TotalOperations 5L "1 literal + (1 + 3) inserir = 5"

                // inserir in middle (i = 1, len = 4 -> 3 shifts)
                let sInsMid = runProgram "v = [1, 2, 3, 4]\ninserir(v, 1, 99)\n"
                Expect.equal sInsMid.DsaMetrics.VectorInsertOps 1L "1 inserir no meio"
                Expect.equal sInsMid.DsaMetrics.VectorShifts 3L "inserir em i=1 de len=4 -> 3 shifts"

                // remover at end (i = len - 1 = 2 -> 0 shifts)
                let sRemEnd = runProgram "v = [1, 2, 3]\nr = remover(v, 2)\n"
                Expect.equal sRemEnd.DsaMetrics.VectorRemoveOps 1L "1 remover no fim"
                Expect.equal sRemEnd.DsaMetrics.VectorShifts 0L "remover no fim -> 0 shifts"
                Expect.equal sRemEnd.DsaMetrics.TotalOperations 2L "1 literal + (1 + 0) remover = 2"

                // remover at front (i = 0, len = 4 -> 3 shifts)
                let sRemFront = runProgram "v = [1, 2, 3, 4]\nr = remover(v, 0)\n"
                Expect.equal sRemFront.DsaMetrics.VectorRemoveOps 1L "1 remover no início"
                Expect.equal sRemFront.DsaMetrics.VectorShifts 3L "remover no início -> len - 1 (3) shifts"
                Expect.equal sRemFront.DsaMetrics.TotalOperations 5L "1 literal + (1 + 3) remover = 5"

            testCase
                "membership operator 'em' charges exact MembershipScans, MembershipProbes, Comparisons, and TotalOperations"
            <| fun () ->
                // Empty vector: 1 scan, 0 probes, 0 comparisons, 1 TotalOperations (plus 1 for vector literal)
                let sEmpty = runProgram "v = []\na = 10 em v\n"
                Expect.equal sEmpty.DsaMetrics.MembershipScans 1L "1 scan em vetor vazio"
                Expect.equal sEmpty.DsaMetrics.MembershipProbes 0L "0 probes em vetor vazio"
                Expect.equal sEmpty.DsaMetrics.Comparisons 0L "0 comparações em vetor vazio"
                Expect.equal sEmpty.DsaMetrics.TotalOperations 2L "1 literal [] + 1 operação mínima do 'em' = 2"

                // Hit at index k = 2 -> probes = 3, comparisons = 3
                let sHit = runProgram "v = [10, 20, 30, 40]\na = 30 em v\n"
                Expect.equal sHit.DsaMetrics.MembershipScans 1L "1 scan com acerto"
                Expect.equal sHit.DsaMetrics.MembershipProbes 3L "Acerto no índice 2 -> 3 probes"
                Expect.equal sHit.DsaMetrics.Comparisons 3L "3 comparações em vetor"
                Expect.equal sHit.DsaMetrics.TotalOperations 4L "1 literal + 3 probes = 4"

                // Miss on length n = 4 -> probes = 4, comparisons = 4
                let sMiss = runProgram "v = [10, 20, 30, 40]\na = 99 em v\n"
                Expect.equal sMiss.DsaMetrics.MembershipScans 1L "1 scan sem acerto"
                Expect.equal sMiss.DsaMetrics.MembershipProbes 4L "Miss em vetor de 4 -> 4 probes"
                Expect.equal sMiss.DsaMetrics.Comparisons 4L "4 comparações em vetor"
                Expect.equal sMiss.DsaMetrics.TotalOperations 5L "1 literal + 4 probes = 5"

                // Substring scan on string: MembershipScans + 1, Comparisons stays 0 (not vector scan)
                let sStr = runProgram "a = \"lae\" em \"linguagem lae\"\n"
                Expect.equal sStr.DsaMetrics.MembershipScans 1L "1 scan em string"
                Expect.equal sStr.DsaMetrics.MembershipProbes 1L "1 probe em string"
                Expect.equal sStr.DsaMetrics.Comparisons 0L "Substring em string não infla Comparisons de vetor"
                Expect.equal sStr.DsaMetrics.TotalOperations 1L "1 operação em string"

            testCase
                "pointer dereferences (*, **, write paths, -> read & write) increment PointerDereferences; failed *nulo does not"
            <| fun () ->
                let source =
                    """estrutura No:
    val: Num = 0
    prox: *No = nulo

x = 1
p = &x
pp = &p
a = *p
b = **pp
*p = 10
**pp = 20
n1 = No(val: 1, prox: nulo)
n2 = No(val: 2, prox: nulo)
v1 = n1->val
n1->prox = n2
"""

                let session = runProgram source
                // *p (1) + **pp (2) + *p = 10 (1) + **pp = 20 (2) + n1->val (1) + n1->prox = n2 (1) = 8
                Expect.equal
                    session.DsaMetrics.PointerDereferences
                    8L
                    "Todos os 4 caminhos de desreferência (*, **, leitura/escrita, -> leitura/escrita) somam 8"

                let sNull = runExpectingFault "p = nulo\nx = *p\n" DiagnosticCodes.NullDereference

                Expect.equal
                    sNull.DsaMetrics.PointerDereferences
                    0L
                    "Desreferência falha (*nulo) não incrementa PointerDereferences"

                let sNullField =
                    runExpectingFault "p = nulo\nx = p->val\n" DiagnosticCodes.NullDereference

                Expect.equal
                    sNullField.DsaMetrics.PointerDereferences
                    0L
                    "Acesso de campo falho (nulo->val) não incrementa PointerDereferences"

            testCase "user func calls increment DsaMetrics.Calls while native built-ins do not"
            <| fun () ->
                let source =
                    """func soma(a, b):
    retorna a + b

v = [1, 2]
adicionar(v, 3)
n = tamanho(v)
afirme(n == 3)
imprima(n)
r1 = soma(1, 2)
r2 = soma(r1, n)
"""

                let session = runProgram source

                Expect.equal
                    session.DsaMetrics.Calls
                    2L
                    "Apenas as 2 chamadas de soma() contam em DsaMetrics.Calls; built-ins não inflam Calls"

            testCase
                "InterpreterMetrics tracks overhead separately and StepBack/Seek expose historical metrics without mutating live DsaMetrics"
            <| fun () ->
                let source =
                    """func inc(x):
    retorna x + 1

a = 1
b = inc(a)
c = b + 2
"""

                match LaeEngine.createSession source None with
                | Error diag -> failtestf "Erro ao criar sessão: %A" diag
                | Ok session ->
                    // Snapshot 0 before any step
                    let snap0 = session.CurrentSnapshot
                    Expect.equal snap0.Metrics.Dsa DsaMetrics.empty "Snapshot 0 tem DsaMetrics zerado"
                    Expect.equal snap0.Metrics.Interpreter.TotalSteps 0L "Snapshot 0 tem TotalSteps = 0"

                    Expect.equal
                        snap0.Metrics.Interpreter.SnapshotsCaptured
                        1L
                        "Snapshot 0 já registra 1 snapshot capturado"

                    let outcome = session.RunToEnd(CancellationToken.None)

                    match outcome, session.Status with
                    | (Finished _ | Stepped _), ExecutionStatus.Completed -> ()
                    | _ -> failtestf "Esperava Completed, obteve %A / %A" outcome session.Status

                    let finalDsa = session.DsaMetrics
                    let finalInterp = session.InterpreterMetrics

                    Expect.isGreaterThan finalInterp.TotalSteps 0L "TotalSteps > 0"

                    Expect.isGreaterThanOrEqual
                        finalInterp.CekTransitions
                        finalInterp.TotalSteps
                        "CekTransitions >= TotalSteps"

                    Expect.isGreaterThanOrEqual finalInterp.GcCollections 1L "GC executado no retorno de inc"

                    Expect.equal
                        finalInterp.SnapshotsCaptured
                        (int64 session.History.Count)
                        "SnapshotsCaptured == History.Count"

                    Expect.equal finalInterp.SnapshotsDropped 0L "Nenhum snapshot descartado"

                    // Navigate backwards with StepBack and Seek(0)
                    let prevSnap = session.StepBack()

                    Expect.isLessThan
                        prevSnap.Metrics.Interpreter.TotalSteps
                        finalInterp.TotalSteps
                        "StepBack expõe TotalSteps histórico menor"

                    let firstSnap = session.Seek(0)
                    Expect.equal firstSnap.Metrics.Dsa DsaMetrics.empty "Seek(0) expõe DsaMetrics vazio do Snapshot 0"
                    Expect.equal firstSnap.Metrics.Interpreter.TotalSteps 0L "Seek(0) expõe TotalSteps = 0"

                    // Live DsaMetrics and InterpreterMetrics remain completely untouched by navigation
                    Expect.equal session.DsaMetrics finalDsa "StepBack/Seek não alteram DsaMetrics vivo"

                    Expect.equal
                        session.InterpreterMetrics
                        finalInterp
                        "StepBack/Seek não alteram InterpreterMetrics vivo"
        ]
