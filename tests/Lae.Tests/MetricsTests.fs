module Lae.Tests.MetricsTests

open System.Threading
open Expecto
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

[<Tests>]
let metricsTests =
    testList "Metrics" [
        testCase "tracer slice: end-to-end DSA vs Interpreter metrics across inserir, remover, em, deref, struct field, and user func" <| fun () ->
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
            Expect.equal session.CurrentSnapshot.Metrics.Interpreter interp "Snapshot atual preserva InterpreterMetrics"
            Expect.equal session.Metrics.Dsa dsa "MetricsReport.Dsa == DsaMetrics"
            Expect.equal session.Metrics.Interpreter interp "MetricsReport.Interpreter == InterpreterMetrics"
    ]
