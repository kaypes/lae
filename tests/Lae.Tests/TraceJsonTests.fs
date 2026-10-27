module Lae.Tests.TraceJsonTests

open System.Text.Json
open System.Threading
open Expecto
open Lae.Core.Diagnostics
open Lae.Core.Memory
open Lae.Core.Metrics
open Lae.Core.Machine
open Lae.Core.Snapshot
open Lae.Core.Api

let private createSession (src: string) (opts: ExecutionOptions) : ExecutionSession =
    match LaeEngine.createSessionWithOptions src opts with
    | Ok s -> s
    | Error diag -> failtestf "Erro inesperado ao criar sessão:\n%s" (formatDiagnostic src diag)

[<Tests>]
let traceJsonTests =
    testList "TraceJson" [

        testCase "End-to-end tracer: pointer + vector program exports valid schemaVersion='1.0' snapshot and trace JSON" <| fun () ->
            let src =
                "estrutura No:\n" +
                "    valor: Num\n" +
                "    prox: *No\n" +
                "n = No(10, nulo)\n" +
                "v = [1, 2, 3]\n" +
                "p = &v[1]\n" +
                "*p = 20\n" +
                "imprima(n->valor, v[1])\n"

            let s = createSession src ExecutionOptions.defaults
            let _ = s.RunToEnd(CancellationToken.None)
            Expect.equal s.Status ExecutionStatus.Completed "Programa deve completar"
            Expect.equal s.TraceStatus TraceStatus.Active "TraceStatus padrão deve permanecer Active"

            let snapJson = s.ExportSnapshotJson()
            use snapDoc = JsonDocument.Parse(snapJson)
            let snapRoot = snapDoc.RootElement
            Expect.equal (snapRoot.GetProperty("schemaVersion").GetString()) "1.0" "Snapshot JSON schemaVersion deve ser '1.0'"

            let snapObj = snapRoot.GetProperty("snapshot")
            Expect.isGreaterThan (snapObj.GetProperty("cells").GetArrayLength()) 0 "Snapshot JSON deve conter células"
            Expect.equal (snapObj.GetProperty("structs").GetArrayLength()) 1 "Snapshot JSON deve conter 1 estrutura"
            Expect.equal (snapObj.GetProperty("vectors").GetArrayLength()) 1 "Snapshot JSON deve conter 1 vetor"
            Expect.equal (snapObj.GetProperty("metrics").GetProperty("dsa").GetProperty("pointerDereferences").GetInt64()) 2L "Deve registrar 2 derefs (*p = 20 e n->valor)"

            let traceJson = s.ExportTraceJson(true)
            use traceDoc = JsonDocument.Parse(traceJson)
            let traceRoot = traceDoc.RootElement
            Expect.equal (traceRoot.GetProperty("schemaVersion").GetString()) "1.0" "Trace JSON schemaVersion deve ser '1.0'"
            Expect.equal (traceRoot.GetProperty("traceStatus").GetProperty("kind").GetString()) "active" "traceStatus.kind deve ser 'active'"
            Expect.equal (traceRoot.GetProperty("finalStatus").GetProperty("kind").GetString()) "completed" "finalStatus.kind deve ser 'completed'"
            Expect.equal (traceRoot.GetProperty("snapshots").GetArrayLength()) s.History.Count "Trace JSON deve conter todos os snapshots gravados"
            Expect.equal (traceRoot.GetProperty("output").GetArrayLength()) 1 "Trace JSON deve conter 1 linha de saída"
            Expect.equal ((traceRoot.GetProperty("output")[0]).GetString()) "10 20" "Saída deve ser '10 20'"
    ]
