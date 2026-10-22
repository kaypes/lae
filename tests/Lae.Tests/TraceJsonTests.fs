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
    testList
        "TraceJson"
        [

            testCase
                "End-to-end tracer: pointer + vector program exports valid schemaVersion='1.0' snapshot and trace JSON"
            <| fun () ->
                let src =
                    "estrutura No:\n"
                    + "    valor: Num\n"
                    + "    prox: *No\n"
                    + "n = No(10, nulo)\n"
                    + "v = [1, 2, 3]\n"
                    + "p = &v[1]\n"
                    + "*p = 20\n"
                    + "imprima(n->valor, v[1])\n"

                let s = createSession src ExecutionOptions.defaults
                let _ = s.RunToEnd(CancellationToken.None)
                Expect.equal s.Status ExecutionStatus.Completed "Programa deve completar"
                Expect.equal s.TraceStatus TraceStatus.Active "TraceStatus padrão deve permanecer Active"

                let snapJson = s.ExportSnapshotJson()
                use snapDoc = JsonDocument.Parse(snapJson)
                let snapRoot = snapDoc.RootElement

                Expect.equal
                    (snapRoot.GetProperty("schemaVersion").GetString())
                    "1.0"
                    "Snapshot JSON schemaVersion deve ser '1.0'"

                let snapObj = snapRoot.GetProperty("snapshot")

                Expect.isGreaterThan
                    (snapObj.GetProperty("cells").GetArrayLength())
                    0
                    "Snapshot JSON deve conter células"

                Expect.equal (snapObj.GetProperty("structs").GetArrayLength()) 1 "Snapshot JSON deve conter 1 estrutura"
                Expect.equal (snapObj.GetProperty("vectors").GetArrayLength()) 1 "Snapshot JSON deve conter 1 vetor"

                Expect.equal
                    (snapObj.GetProperty("metrics").GetProperty("dsa").GetProperty("pointerDereferences").GetInt64())
                    2L
                    "Deve registrar 2 derefs (*p = 20 e n->valor)"

                let traceJson = s.ExportTraceJson(true)
                use traceDoc = JsonDocument.Parse(traceJson)
                let traceRoot = traceDoc.RootElement

                Expect.equal
                    (traceRoot.GetProperty("schemaVersion").GetString())
                    "1.0"
                    "Trace JSON schemaVersion deve ser '1.0'"

                Expect.equal
                    (traceRoot.GetProperty("traceStatus").GetProperty("kind").GetString())
                    "active"
                    "traceStatus.kind deve ser 'active'"

                Expect.equal
                    (traceRoot.GetProperty("finalStatus").GetProperty("kind").GetString())
                    "completed"
                    "finalStatus.kind deve ser 'completed'"

                Expect.equal
                    (traceRoot.GetProperty("snapshots").GetArrayLength())
                    s.History.Count
                    "Trace JSON deve conter todos os snapshots gravados"

                Expect.equal
                    (traceRoot.GetProperty("output").GetArrayLength())
                    1
                    "Trace JSON deve conter 1 linha de saída"

                Expect.equal ((traceRoot.GetProperty("output")[0]).GetString()) "10 20" "Saída deve ser '10 20'"

            testCase
                "TraceOptions.disabled sets Disabled status, History.Count=1, 0 events, accurate CurrentSnapshot, and identical DsaMetrics/Output"
            <| fun () ->
                let src =
                    "v = [10, 20, 30]\n"
                    + "adicionar(v, 40)\n"
                    + "inserir(v, 1, 15)\n"
                    + "soma = 0\n"
                    + "para x em v:\n"
                    + "    soma += x\n"
                    + "imprima(soma)\n"

                let enabledSession = createSession src ExecutionOptions.defaults
                let _ = enabledSession.RunToEnd(CancellationToken.None)
                Expect.equal enabledSession.Status ExecutionStatus.Completed "Sessão habilitada deve completar"

                let disabledOpts =
                    { ExecutionOptions.defaults with
                        Trace = TraceOptions.disabled
                    }

                let disabledSession = createSession src disabledOpts
                let _ = disabledSession.RunToEnd(CancellationToken.None)

                Expect.equal disabledSession.Status ExecutionStatus.Completed "Sessão desabilitada deve completar"
                Expect.equal disabledSession.TraceStatus TraceStatus.Disabled "TraceStatus deve ser Disabled"

                Expect.equal
                    disabledSession.History.Count
                    1
                    "Histórico com tracing desabilitado deve conter apenas Snapshot 0"

                Expect.equal disabledSession.Events.Count 0 "RecordEvents=false deve registrar 0 eventos"

                let liveSnap = disabledSession.CurrentSnapshot

                Expect.equal
                    liveSnap.Status
                    ExecutionStatus.Completed
                    "CurrentSnapshot sob demanda deve refletir Completed"

                Expect.equal liveSnap.Output [ "115" ] "CurrentSnapshot sob demanda deve conter a saída final"
                Expect.equal liveSnap.Output enabledSession.CurrentSnapshot.Output "Saída deve ser idêntica"

                Expect.equal
                    disabledSession.DsaMetrics
                    enabledSession.DsaMetrics
                    "DsaMetrics deve ser 100% idêntico com tracing desabilitado"

            testCase
                "MaxTraceSnapshots with TruncateAndContinue preserves prefix, increments SnapshotsDropped, and keeps DsaMetrics invariant"
            <| fun () ->
                let src = "soma = 0\n" + "para i em 1..6:\n" + "    soma += i\n" + "imprima(soma)\n"

                let fullSession = createSession src ExecutionOptions.defaults
                let _ = fullSession.RunToEnd(CancellationToken.None)
                Expect.equal fullSession.Status ExecutionStatus.Completed "Sessão completa deve finalizar"

                let truncOpts =
                    { ExecutionOptions.defaults with
                        Trace =
                            { TraceOptions.defaults with
                                MaxTraceSnapshots = Some 3
                                LimitPolicy = TruncateAndContinue
                            }
                    }

                let truncSession = createSession src truncOpts
                let _ = truncSession.RunToEnd(CancellationToken.None)

                Expect.equal
                    truncSession.Status
                    ExecutionStatus.Completed
                    "TruncateAndContinue deve completar normalmente"

                Expect.equal truncSession.History.Count 3 "Prefixo gravado deve permanecer exatamente com 3 snapshots"

                Expect.equal
                    truncSession.DsaMetrics
                    fullSession.DsaMetrics
                    "DsaMetrics deve ser 100% idêntico sob truncamento"

                Expect.equal
                    truncSession.InterpreterMetrics.SnapshotsCaptured
                    3L
                    "SnapshotsCaptured deve ser exatamente 3"

                match truncSession.TraceStatus with
                | TraceStatus.Truncated(maxSnaps, dropped) ->
                    Expect.equal maxSnaps 3 "maxSnapshots reportado deve ser 3"
                    Expect.isGreaterThan dropped 0 "droppedSnapshots deve ser > 0"

                    Expect.equal
                        truncSession.InterpreterMetrics.SnapshotsDropped
                        (int64 dropped)
                        "InterpreterMetrics.SnapshotsDropped deve coincidir com TraceStatus.Truncated"
                | other -> failtestf "Esperava TraceStatus.Truncated, obteve %A" other

                // Prefix navigable via StepBack and Seek
                let s1 = truncSession.StepBack()
                Expect.equal s1.StepIndex 1 "StepBack a partir do índice 2 deve ir ao Snapshot 1"
                let s0 = truncSession.Seek(0)
                Expect.equal s0.StepIndex 0 "Seek(0) deve ir ao Snapshot 0"
                let s2 = truncSession.Seek(2)
                Expect.equal s2.StepIndex 2 "Seek(2) deve ir ao Snapshot 2"

            testCase
                "MaxTraceSnapshots with StopExecution faults deterministically with LAE3017 preserving snapshots and prior output"
            <| fun () ->
                let src =
                    "imprima(\"linha1\")\n"
                    + "imprima(\"linha2\")\n"
                    + "imprima(\"linha3\")\n"
                    + "imprima(\"linha4\")\n"

                let stopOpts =
                    { ExecutionOptions.defaults with
                        Trace =
                            { TraceOptions.defaults with
                                MaxTraceSnapshots = Some 3
                                LimitPolicy = StopExecution
                            }
                    }

                let s = createSession src stopOpts

                match s.RunToEnd(CancellationToken.None) with
                | Failed(diag, _) ->
                    Expect.equal diag.Code DiagnosticCodes.TraceLimitExceeded "Deve falhar com LAE3017"
                    Expect.equal diag.Category Runtime "Categoria deve ser Runtime"
                    Expect.isSome diag.Hint "Deve fornecer dica didática em PT-BR"
                    Expect.equal s.Status (ExecutionStatus.Faulted diag) "Status da sessão deve ser Faulted LAE3017"
                    Expect.equal s.TraceStatus (TraceStatus.LimitReached 3) "TraceStatus deve ser LimitReached 3"
                    Expect.equal s.History.Count 3 "Os 3 snapshots gravados antes da parada devem ser preservados"

                    Expect.equal
                        s.History[2].Output
                        [ "linha1"; "linha2" ]
                        "Saídas anteriores ao limite devem ser preservadas"
                | other -> failtestf "Esperava Failed LAE3017, obteve %A" other

            testCase
                "MaxMemoryCells faults with LAE3016 on reachable growth but succeeds when temporary objects are reclaimed by GC"
            <| fun () ->
                // 1. Reachable growth beyond 20 live cells must fault with LAE3016
                let leakySrc =
                    "v = []\n"
                    + "imprima(\"antes\")\n"
                    + "para i em 1..40:\n"
                    + "    adicionar(v, i)\n"

                let memOpts =
                    { ExecutionOptions.defaults with
                        Limits =
                            { ExecutionLimits.defaultLimits with
                                MaxMemoryCells = Some 20
                            }
                    }

                let leakySession = createSession leakySrc memOpts

                match leakySession.RunToEnd(CancellationToken.None) with
                | Failed(diag, _) ->
                    Expect.equal
                        diag.Code
                        DiagnosticCodes.MemoryLimitExceeded
                        "Crescimento vivo acima de MaxMemoryCells deve falhar com LAE3016"

                    Expect.equal diag.Category Runtime "Categoria deve ser Runtime"
                    Expect.isSome diag.Hint "Deve fornecer dica didática em PT-BR"

                    Expect.equal
                        leakySession.CurrentSnapshot.Output
                        [ "antes" ]
                        "Saída antes do fault deve ser preservada"

                    Expect.isGreaterThan leakySession.History.Count 2 "Histórico de snapshots deve ser preservado"
                | other -> failtestf "Esperava Failed LAE3016, obteve %A" other

                // 2. Temporary unreachable structs exceeding 20 total allocations must succeed because GC runs before faulting
                let tempSrc =
                    "estrutura Caixa:\n"
                    + "    a: Num\n"
                    + "    b: Num\n"
                    + "x = nulo\n"
                    + "para i em 1..25:\n"
                    + "    x = Caixa(i, i + 1)\n"
                    + "imprima(x->a)\n"

                let tempSession = createSession tempSrc memOpts
                let _ = tempSession.RunToEnd(CancellationToken.None)

                Expect.equal
                    tempSession.Status
                    ExecutionStatus.Completed
                    "Alocações temporárias recicladas pelo GC não devem disparar LAE3016"

                Expect.equal tempSession.CurrentSnapshot.Output [ "25" ] "Última estrutura alocada deve estar intacta"

                Expect.isGreaterThan
                    tempSession.InterpreterMetrics.GcCollections
                    0L
                    "GC deve ter sido executado para coletar lixo antes de checar limite"

            testCase
                "StepBack and Seek clamp cleanly, ExportSnapshotJson exports viewed historical snapshot, and Step snaps back to latest"
            <| fun () ->
                let src = "x = 1\n" + "x = 2\n" + "x = 3\n" + "x = 4\n"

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

                Expect.equal
                    (snap1Doc.RootElement.GetProperty("snapshot").GetProperty("stepIndex").GetInt32())
                    1
                    "ExportSnapshotJson deve exportar o snapshot histórico visualizado (stepIndex=1)"

                // Calling Step() after StepBack/Seek snaps back to latest and advances to step 4
                let _ = s.Step()

                Expect.equal
                    s.CurrentSnapshot.StepIndex
                    4
                    "Step() após Seek deve retornar ao mais recente e avançar para step 4"

                Expect.equal s.History.Count 5 "Histórico deve conter Snapshots 0..4"

            testCase
                "Byte-for-byte determinism: repeated runs of pointer/struct/vector program yield identical compact and indented JSON"
            <| fun () ->
                let src =
                    "estrutura No:\n"
                    + "    valor: Num\n"
                    + "    prox: *No\n"
                    + "a = No(1, nulo)\n"
                    + "b = No(2, a)\n"
                    + "v = [10, 20, 30]\n"
                    + "p = &v[2]\n"
                    + "inserir(v, 0, 5)\n"
                    + "*p = 99\n"
                    + "imprima(b->valor, b->prox->valor, *p)\n"

                let s1 = createSession src ExecutionOptions.defaults
                let _ = s1.RunToEnd(CancellationToken.None)
                let s2 = createSession src ExecutionOptions.defaults
                let _ = s2.RunToEnd(CancellationToken.None)

                Expect.equal
                    (s1.ExportTraceJson(false))
                    (s2.ExportTraceJson(false))
                    "ExportTraceJson(false) deve ser idêntico byte-a-byte entre execuções"

                Expect.equal
                    (s1.ExportTraceJson(true))
                    (s2.ExportTraceJson(true))
                    "ExportTraceJson(true) deve ser idêntico byte-a-byte entre execuções"

                Expect.equal
                    (s1.ExportSnapshotJson(false))
                    (s2.ExportSnapshotJson(false))
                    "ExportSnapshotJson(false) deve ser idêntico byte-a-byte entre execuções"

            testCase
                "TRACE-03 empty & null probe: empty source and nulo/empty vector produce valid schemaVersion='1.0' JSON and clamped Seek"
            <| fun () ->
                // 1. Empty program
                let emptySession = createSession "" ExecutionOptions.defaults
                Expect.equal emptySession.History.Count 1 "Programa vazio deve ter Snapshot 0"
                Expect.equal (emptySession.Seek(-5)).StepIndex 0 "Seek(-5) em histórico de 1 snapshot deve limitar a 0"
                Expect.equal (emptySession.Seek(99)).StepIndex 0 "Seek(99) em histórico de 1 snapshot deve limitar a 0"

                let emptySnapJson = emptySession.ExportSnapshotJson()
                use emptySnapDoc = JsonDocument.Parse(emptySnapJson)
                let snapEl = emptySnapDoc.RootElement.GetProperty("snapshot")

                Expect.equal
                    (emptySnapDoc.RootElement.GetProperty("schemaVersion").GetString())
                    "1.0"
                    "schemaVersion deve ser '1.0'"

                Expect.equal
                    (snapEl.GetProperty("frames").GetArrayLength())
                    1
                    "Programa vazio deve ter 1 frame (<global>)"

                Expect.equal
                    ((snapEl.GetProperty("frames")[0]).GetProperty("name").GetString())
                    "<global>"
                    "Frame único deve ser <global>"

                Expect.equal (snapEl.GetProperty("cells").GetArrayLength()) 0 "Programa vazio deve ter 0 células"
                Expect.equal (snapEl.GetProperty("structs").GetArrayLength()) 0 "Programa vazio deve ter 0 estruturas"
                Expect.equal (snapEl.GetProperty("vectors").GetArrayLength()) 0 "Programa vazio deve ter 0 vetores"

                Expect.equal
                    (snapEl.GetProperty("output").GetArrayLength())
                    0
                    "Programa vazio deve ter 0 linhas de saída"

                let emptyTraceJson = emptySession.ExportTraceJson()
                use emptyTraceDoc = JsonDocument.Parse(emptyTraceJson)

                Expect.equal
                    (emptyTraceDoc.RootElement.GetProperty("schemaVersion").GetString())
                    "1.0"
                    "Trace JSON vazio deve ter schemaVersion='1.0'"

                // 2. nulo value and empty vector
                let nullSrc = "x = nulo\n" + "v = []\n"
                let nullSession = createSession nullSrc ExecutionOptions.defaults
                let _ = nullSession.RunToEnd(CancellationToken.None)
                let nullSnapJson = nullSession.ExportSnapshotJson()
                use nullDoc = JsonDocument.Parse(nullSnapJson)
                let cellsEl = nullDoc.RootElement.GetProperty("snapshot").GetProperty("cells")
                let mutable foundNullCell = false

                for c in cellsEl.EnumerateArray() do
                    let origin = c.GetProperty("origin")

                    if
                        origin.GetProperty("kind").GetString() = "globalVar"
                        && origin.GetProperty("name").GetString() = "x"
                    then
                        foundNullCell <- true

                        Expect.equal
                            (c.GetProperty("value").GetProperty("kind").GetString())
                            "null"
                            "Valor nulo deve serializar como kind='null'"

                        Expect.equal
                            (c.GetProperty("pointerTarget").GetProperty("kind").GetString())
                            "nullTarget"
                            "PointerTarget de nulo deve ser kind='nullTarget'"

                Expect.isTrue foundNullCell "Célula global 'x' deve estar presente no JSON"

            testCase "Cyclic struct and cyclic vector serialize cleanly without StackOverflow or JsonException"
            <| fun () ->
                let src =
                    "estrutura No:\n"
                    + "    valor: Num\n"
                    + "    prox: *No\n"
                    + "a = No(7, nulo)\n"
                    + "a->prox = a\n"
                    + "v = []\n"
                    + "adicionar(v, v)\n"

                let s = createSession src ExecutionOptions.defaults
                let _ = s.RunToEnd(CancellationToken.None)
                Expect.equal s.Status ExecutionStatus.Completed "Programa com ciclos deve completar normalmente"

                let snapJson = s.ExportSnapshotJson()
                use snapDoc = JsonDocument.Parse(snapJson)

                Expect.equal
                    (snapDoc.RootElement.GetProperty("schemaVersion").GetString())
                    "1.0"
                    "Snapshot cíclico deve ter schemaVersion='1.0'"

                Expect.equal
                    (snapDoc.RootElement.GetProperty("snapshot").GetProperty("structs").GetArrayLength())
                    1
                    "Struct cíclica presente"

                Expect.equal
                    (snapDoc.RootElement.GetProperty("snapshot").GetProperty("vectors").GetArrayLength())
                    1
                    "Vetor cíclico presente"

                let traceJson = s.ExportTraceJson()
                use traceDoc = JsonDocument.Parse(traceJson)

                Expect.equal
                    (traceDoc.RootElement.GetProperty("snapshots").GetArrayLength())
                    s.History.Count
                    "Trace cíclico completo deve serializar sem erro"

            testCase
                "TRACE-03 encoding probe: Unicode, PT-BR accents, escapes, and emojis round-trip verbatim and tamanho matches UTF-16 Length"
            <| fun () ->
                let expectedStr = "olá \"mundo\" \\ ação 🚀"

                let src =
                    "s = \"olá \\\"mundo\\\" \\\\ ação 🚀\"\n" + "n = tamanho(s)\n" + "imprima(s)\n"

                let s = createSession src ExecutionOptions.defaults
                let _ = s.RunToEnd(CancellationToken.None)
                Expect.equal s.Status ExecutionStatus.Completed "Programa Unicode deve completar"

                // Verify tamanho(s) matches .NET UTF-16 string.Length
                let gFrame = s.CurrentSnapshot.Frames |> List.last
                let nVal = s.CurrentSnapshot.Cells[gFrame.Variables["n"]].Value

                Expect.equal
                    nVal
                    (VNum(float expectedStr.Length))
                    "tamanho(s) deve coincidir com .NET UTF-16 string.Length"

                // Verify JSON round-trip preserves exact string and PT-BR characters
                let snapJson = s.ExportSnapshotJson()
                Expect.isTrue (snapJson.Contains("ação")) "JSON deve preservar caracteres PT-BR UTF-8 diretamente"
                use snapDoc = JsonDocument.Parse(snapJson)
                let outArr = snapDoc.RootElement.GetProperty("snapshot").GetProperty("output")

                Expect.equal
                    (outArr[0].GetString())
                    expectedStr
                    "String com acentos, aspas, barras e emoji deve fazer round-trip exato via JsonDocument.Parse"

            testCase
                "Full trace JSON exposes complete schema fields with strictly ascending sorted cell/struct/vector IDs"
            <| fun () ->
                let src =
                    "estrutura Par:\n"
                    + "    z: Num\n"
                    + "    a: Num\n"
                    + "p1 = Par(1, 2)\n"
                    + "p2 = Par(3, 4)\n"
                    + "v1 = [10, 20]\n"
                    + "v2 = [30]\n"
                    + "imprima(p1->a + p2->z + v1[0] + v2[0])\n"

                let s = createSession src ExecutionOptions.defaults
                let _ = s.RunToEnd(CancellationToken.None)
                let traceJson = s.ExportTraceJson()
                use doc = JsonDocument.Parse(traceJson)
                let root = doc.RootElement

                Expect.equal
                    (root.GetProperty("schemaVersion").GetString())
                    TraceJson.SchemaVersion
                    "schemaVersion presente"

                Expect.equal
                    (root.GetProperty("traceStatus").GetProperty("kind").GetString())
                    "active"
                    "traceStatus presente"

                Expect.equal
                    (root.GetProperty("finalStatus").GetProperty("kind").GetString())
                    "completed"
                    "finalStatus presente"

                Expect.isGreaterThan
                    (root.GetProperty("metrics").GetProperty("dsa").GetProperty("allocations").GetInt64())
                    0L
                    "metrics.dsa.allocations > 0"

                Expect.isGreaterThan
                    (root.GetProperty("metrics").GetProperty("interpreter").GetProperty("totalSteps").GetInt64())
                    0L
                    "metrics.interpreter.totalSteps > 0"

                Expect.equal (root.GetProperty("output").GetArrayLength()) 1 "output presente"

                let snapshotsEl = root.GetProperty("snapshots")
                let lastSnap = snapshotsEl[snapshotsEl.GetArrayLength() - 1]

                let assertStrictlyAscending (arr: JsonElement) (label: string) =
                    let mutable prev = -1

                    for item in arr.EnumerateArray() do
                        let id = item.GetProperty("id").GetInt32()

                        Expect.isGreaterThan
                            id
                            prev
                            (sprintf "IDs em %s devem estar em ordem estritamente crescente" label)

                        prev <- id

                assertStrictlyAscending (lastSnap.GetProperty("cells")) "cells"
                assertStrictlyAscending (lastSnap.GetProperty("structs")) "structs"
                assertStrictlyAscending (lastSnap.GetProperty("vectors")) "vectors"
        ]
