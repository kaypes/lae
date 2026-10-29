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

        testCase "TraceOptions.disabled sets Disabled status, History.Count=1, 0 events, accurate CurrentSnapshot, and identical DsaMetrics/Output" <| fun () ->
            let src =
                "v = [10, 20, 30]\n" +
                "adicionar(v, 40)\n" +
                "inserir(v, 1, 15)\n" +
                "soma = 0\n" +
                "para x em v:\n" +
                "    soma += x\n" +
                "imprima(soma)\n"

            let enabledSession = createSession src ExecutionOptions.defaults
            let _ = enabledSession.RunToEnd(CancellationToken.None)
            Expect.equal enabledSession.Status ExecutionStatus.Completed "Sessão habilitada deve completar"

            let disabledOpts = { ExecutionOptions.defaults with Trace = TraceOptions.disabled }
            let disabledSession = createSession src disabledOpts
            let _ = disabledSession.RunToEnd(CancellationToken.None)

            Expect.equal disabledSession.Status ExecutionStatus.Completed "Sessão desabilitada deve completar"
            Expect.equal disabledSession.TraceStatus TraceStatus.Disabled "TraceStatus deve ser Disabled"
            Expect.equal disabledSession.History.Count 1 "Histórico com tracing desabilitado deve conter apenas Snapshot 0"
            Expect.equal disabledSession.Events.Count 0 "RecordEvents=false deve registrar 0 eventos"

            let liveSnap = disabledSession.CurrentSnapshot
            Expect.equal liveSnap.Status ExecutionStatus.Completed "CurrentSnapshot sob demanda deve refletir Completed"
            Expect.equal liveSnap.Output [ "115" ] "CurrentSnapshot sob demanda deve conter a saída final"
            Expect.equal liveSnap.Output enabledSession.CurrentSnapshot.Output "Saída deve ser idêntica"
            Expect.equal disabledSession.DsaMetrics enabledSession.DsaMetrics "DsaMetrics deve ser 100% idêntico com tracing desabilitado"

        testCase "MaxTraceSnapshots with TruncateAndContinue preserves prefix, increments SnapshotsDropped, and keeps DsaMetrics invariant" <| fun () ->
            let src =
                "soma = 0\n" +
                "para i em 1..6:\n" +
                "    soma += i\n" +
                "imprima(soma)\n"

            let fullSession = createSession src ExecutionOptions.defaults
            let _ = fullSession.RunToEnd(CancellationToken.None)
            Expect.equal fullSession.Status ExecutionStatus.Completed "Sessão completa deve finalizar"

            let truncOpts =
                { ExecutionOptions.defaults with
                    Trace =
                        { TraceOptions.defaults with
                            MaxTraceSnapshots = Some 3
                            LimitPolicy = TruncateAndContinue } }

            let truncSession = createSession src truncOpts
            let _ = truncSession.RunToEnd(CancellationToken.None)

            Expect.equal truncSession.Status ExecutionStatus.Completed "TruncateAndContinue deve completar normalmente"
            Expect.equal truncSession.History.Count 3 "Prefixo gravado deve permanecer exatamente com 3 snapshots"
            Expect.equal truncSession.DsaMetrics fullSession.DsaMetrics "DsaMetrics deve ser 100% idêntico sob truncamento"
            Expect.equal truncSession.InterpreterMetrics.SnapshotsCaptured 3L "SnapshotsCaptured deve ser exatamente 3"

            match truncSession.TraceStatus with
            | TraceStatus.Truncated (maxSnaps, dropped) ->
                Expect.equal maxSnaps 3 "maxSnapshots reportado deve ser 3"
                Expect.isGreaterThan dropped 0 "droppedSnapshots deve ser > 0"
                Expect.equal truncSession.InterpreterMetrics.SnapshotsDropped (int64 dropped) "InterpreterMetrics.SnapshotsDropped deve coincidir com TraceStatus.Truncated"
            | other ->
                failtestf "Esperava TraceStatus.Truncated, obteve %A" other

            // Prefix navigable via StepBack and Seek
            let s1 = truncSession.StepBack()
            Expect.equal s1.StepIndex 1 "StepBack a partir do índice 2 deve ir ao Snapshot 1"
            let s0 = truncSession.Seek(0)
            Expect.equal s0.StepIndex 0 "Seek(0) deve ir ao Snapshot 0"
            let s2 = truncSession.Seek(2)
            Expect.equal s2.StepIndex 2 "Seek(2) deve ir ao Snapshot 2"

        testCase "MaxTraceSnapshots with StopExecution faults deterministically with LAE3017 preserving snapshots and prior output" <| fun () ->
            let src =
                "imprima(\"linha1\")\n" +
                "imprima(\"linha2\")\n" +
                "imprima(\"linha3\")\n" +
                "imprima(\"linha4\")\n"

            let stopOpts =
                { ExecutionOptions.defaults with
                    Trace =
                        { TraceOptions.defaults with
                            MaxTraceSnapshots = Some 3
                            LimitPolicy = StopExecution } }

            let s = createSession src stopOpts
            match s.RunToEnd(CancellationToken.None) with
            | Failed (diag, _) ->
                Expect.equal diag.Code DiagnosticCodes.TraceLimitExceeded "Deve falhar com LAE3017"
                Expect.equal diag.Category Runtime "Categoria deve ser Runtime"
                Expect.isSome diag.Hint "Deve fornecer dica didática em PT-BR"
                Expect.equal s.Status (ExecutionStatus.Faulted diag) "Status da sessão deve ser Faulted LAE3017"
                Expect.equal s.TraceStatus (TraceStatus.LimitReached 3) "TraceStatus deve ser LimitReached 3"
                Expect.equal s.History.Count 3 "Os 3 snapshots gravados antes da parada devem ser preservados"
                Expect.equal s.History[2].Output [ "linha1"; "linha2" ] "Saídas anteriores ao limite devem ser preservadas"
            | other ->
                failtestf "Esperava Failed LAE3017, obteve %A" other

        testCase "MaxMemoryCells faults with LAE3016 on reachable growth but succeeds when temporary objects are reclaimed by GC" <| fun () ->
            // 1. Reachable growth beyond 20 live cells must fault with LAE3016
            let leakySrc =
                "v = []\n" +
                "imprima(\"antes\")\n" +
                "para i em 1..40:\n" +
                "    adicionar(v, i)\n"

            let memOpts =
                { ExecutionOptions.defaults with
                    Limits = { ExecutionLimits.defaultLimits with MaxMemoryCells = Some 20 } }

            let leakySession = createSession leakySrc memOpts
            match leakySession.RunToEnd(CancellationToken.None) with
            | Failed (diag, _) ->
                Expect.equal diag.Code DiagnosticCodes.MemoryLimitExceeded "Crescimento vivo acima de MaxMemoryCells deve falhar com LAE3016"
                Expect.equal diag.Category Runtime "Categoria deve ser Runtime"
                Expect.isSome diag.Hint "Deve fornecer dica didática em PT-BR"
                Expect.equal leakySession.CurrentSnapshot.Output [ "antes" ] "Saída antes do fault deve ser preservada"
                Expect.isGreaterThan leakySession.History.Count 2 "Histórico de snapshots deve ser preservado"
            | other ->
                failtestf "Esperava Failed LAE3016, obteve %A" other

            // 2. Temporary unreachable structs exceeding 20 total allocations must succeed because GC runs before faulting
            let tempSrc =
                "estrutura Caixa:\n" +
                "    a: Num\n" +
                "    b: Num\n" +
                "x = nulo\n" +
                "para i em 1..25:\n" +
                "    x = Caixa(i, i + 1)\n" +
                "imprima(x->a)\n"

            let tempSession = createSession tempSrc memOpts
            let _ = tempSession.RunToEnd(CancellationToken.None)
            Expect.equal tempSession.Status ExecutionStatus.Completed "Alocações temporárias recicladas pelo GC não devem disparar LAE3016"
            Expect.equal tempSession.CurrentSnapshot.Output [ "25" ] "Última estrutura alocada deve estar intacta"
            Expect.isGreaterThan tempSession.InterpreterMetrics.GcCollections 0L "GC deve ter sido executado para coletar lixo antes de checar limite"

        testCase "StepBack and Seek clamp cleanly, ExportSnapshotJson exports viewed historical snapshot, and Step snaps back to latest" <| fun () ->
            let src =
                "x = 1\n" +
                "x = 2\n" +
                "x = 3\n" +
                "x = 4\n"

            let s = createSession src ExecutionOptions.defaults
            let _ = s.Step() // step 1: x = 1
            let _ = s.Step() // step 2: x = 2
            let _ = s.Step() // step 3: x = 3
            Expect.equal s.History.Count 4 "Deve haver Snapshots 0..3"

            // Clamp negative and out-of-range Seek
            let clampedLow = s.Seek(-10)
            Expect.equal clampedLow.StepIndex 0 "Seek(-10) deve limitar ao Snapshot 0"
            let stillZero = s.StepBack()
            Expect.equal stillZero.StepIndex 0 "StepBack no Snapshot 0 deve permanecer em 0"

            let clampedHigh = s.Seek(999)
            Expect.equal clampedHigh.StepIndex 3 "Seek(999) deve limitar ao último snapshot (3)"

            // Navigate back to Snapshot 1 and verify ExportSnapshotJson exports Snapshot 1
            let snap1 = s.Seek(1)
            Expect.equal snap1.StepIndex 1 "Seek(1) deve posicionar no Snapshot 1"
            let snap1Json = s.ExportSnapshotJson()
            use snap1Doc = JsonDocument.Parse(snap1Json)
            Expect.equal (snap1Doc.RootElement.GetProperty("snapshot").GetProperty("stepIndex").GetInt32()) 1 "ExportSnapshotJson deve exportar o snapshot histórico visualizado (stepIndex=1)"

            // Calling Step() after StepBack/Seek snaps back to latest and advances to step 4
            let _ = s.Step()
            Expect.equal s.CurrentSnapshot.StepIndex 4 "Step() após Seek deve retornar ao mais recente e avançar para step 4"
            Expect.equal s.History.Count 5 "Histórico deve conter Snapshots 0..4"
    ]
