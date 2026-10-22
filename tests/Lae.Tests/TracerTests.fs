module Lae.Tests.TracerTests

open System.Threading
open Expecto
open Lae.Core.Diagnostics
open Lae.Core.Memory
open Lae.Core.Metrics
open Lae.Core.Machine
open Lae.Core.Api

[<Tests>]
let tracerTests =
    testList
        "Tracer"
        [
            testCase "x = 1 + 2 executes end-to-end into VNum 3.0 with Snapshot 0 and Snapshot 1" (fun () ->
                let session =
                    match LaeEngine.createSession "x = 1 + 2" None with
                    | Ok s -> s
                    | Error d -> failtestf "Esperava criação de sessão com sucesso, mas obteve erro: %A" d

                // Snapshot 0: initial state before first statement (0 vars)
                Expect.equal session.History.Count 1 "Deve iniciar com Snapshot 0"
                let snap0 = session.CurrentSnapshot
                Expect.equal snap0.StepIndex 0 "Snapshot 0 deve ter StepIndex = 0"
                Expect.isEmpty (snap0.Frames |> List.last).Variables "Snapshot 0 deve ter 0 variáveis"

                // Step 1 macro-step
                let outcome = session.Step()

                match outcome with
                | Stepped(stepIdx, events) ->
                    Expect.equal stepIdx 1 "Primeiro passo deve ter stepIndex = 1"

                    let hasAlloc =
                        events
                        |> List.exists (function
                            | CellAllocated(_, GlobalVar "x", VNum 3.0) -> true
                            | _ -> false)

                    let hasStepDone =
                        events
                        |> List.exists (function
                            | StepCompleted(1, _) -> true
                            | _ -> false)

                    Expect.isTrue hasAlloc "Deve emitir CellAllocated para x = VNum 3.0"
                    Expect.isTrue hasStepDone "Deve emitir StepCompleted para passo 1"
                | other -> failtestf "Esperava Stepped, mas obteve %A" other

                // Snapshot 1: x = VNum 3.0
                Expect.equal session.History.Count 2 "Deve ter Snapshot 0 e Snapshot 1"
                let snap1 = session.CurrentSnapshot
                Expect.equal snap1.StepIndex 1 "Snapshot 1 deve ter StepIndex = 1"
                let globalFrame1 = snap1.Frames |> List.last
                let xCellId = globalFrame1.Variables["x"]
                let xCell = snap1.Cells[xCellId]
                Expect.equal xCell.Value (VNum 3.0) "x deve valer VNum 3.0"
                Expect.equal xCell.FormattedValue "3" "3.0 deve formatar como '3' sem .0"

                // StepBack / Seek(0) returns Snapshot 0 without corrupting Snapshot 1
                let backSnap = session.StepBack()
                Expect.equal backSnap.StepIndex 0 "StepBack deve retornar ao Snapshot 0"
                Expect.isEmpty (backSnap.Frames |> List.last).Variables "Snapshot 0 permanece intacto com 0 variáveis"

                let seek0 = session.Seek(0)
                Expect.equal seek0.StepIndex 0 "Seek(0) deve retornar Snapshot 0"

                let seek1 = session.Seek(1)
                Expect.equal seek1.StepIndex 1 "Seek(1) deve retornar Snapshot 1 intacto"
                let xCellAgain = seek1.Cells[(seek1.Frames |> List.last).Variables["x"]]
                Expect.equal xCellAgain.Value (VNum 3.0) "Snapshot 1 não pode ter sido corrompido")

            testCase "Invalid lexical character returns fail-fast Error with LAE1xxx code" (fun () ->
                match LaeEngine.createSession "x = @" None with
                | Ok _ -> failtest "Esperava erro léxico para caractere inválido '@'"
                | Error diag ->
                    Expect.equal diag.Category Lexical "Categoria deve ser Lexical"

                    Expect.isTrue
                        (diag.Code.StartsWith("LAE1"))
                        (sprintf "Código deve iniciar com LAE1, obtido %s" diag.Code)

                    Expect.equal diag.Span.StartLine 1 "Linha deve ser 1"
                    Expect.equal diag.Span.StartCol 5 "Coluna deve ser 5")

            testCase
                "Typed procedural func + enquanto executes end-to-end and ignores TypeAnnotation at runtime"
                (fun () ->
                    let src =
                        "func soma(n: Num) -> Num:\n"
                        + "    total: Num = 0\n"
                        + "    i: Num = 1\n"
                        + "    enquanto i <= n:\n"
                        + "        total += i\n"
                        + "        i += 1\n"
                        + "    retorna total\n"
                        + "resultado: Num = soma(5)\n"
                        + "x: Num = \"dinamico\"\n"
                        + "y: Num = nulo\n"

                    let session =
                        match LaeEngine.createSession src None with
                        | Ok s -> s
                        | Error d -> failtestf "Esperava criação de sessão com sucesso, mas obteve erro: %A" d

                    let _ = session.RunToEnd(CancellationToken.None)
                    Expect.equal session.Status ExecutionStatus.Completed "Sessão deve concluir sem erros"
                    Expect.isGreaterThan session.History.Count 1 "SnapshotHistory deve registrar múltiplos snapshots"
                    let snap = session.CurrentSnapshot
                    let globalFrame = snap.Frames |> List.last
                    let resVal = snap.Cells[globalFrame.Variables["resultado"]].Value
                    let xVal = snap.Cells[globalFrame.Variables["x"]].Value
                    let yVal = snap.Cells[globalFrame.Variables["y"]].Value
                    Expect.equal resVal (VNum 15.0) "soma(5) deve retornar 15"
                    Expect.equal xVal (VString "dinamico") "TypeAnnotation não deve impor checagem de tipo em runtime"
                    Expect.equal yVal VNull "Atribuir nulo a variável anotada deve executar sem erro")

            testCase
                "TRACE-04: ExecutionLimits.defaultLimits is finite and ExecutionLimits.unlimited opts out"
                (fun () ->
                    Expect.equal
                        ExecutionLimits.defaultLimits.MaxSteps
                        (Some 100_000)
                        "defaultLimits.MaxSteps deve ser Some 100_000"

                    Expect.equal
                        ExecutionLimits.defaultLimits.MaxCallDepth
                        (Some 256)
                        "defaultLimits.MaxCallDepth deve ser Some 256"

                    Expect.equal ExecutionLimits.unlimited.MaxSteps None "unlimited.MaxSteps deve ser None"
                    Expect.equal ExecutionLimits.unlimited.MaxCallDepth None "unlimited.MaxCallDepth deve ser None"

                    Expect.isNone
                        ExecutionOptions.defaults.OutputSink
                        "ExecutionOptions.defaults.OutputSink deve ser None"

                    Expect.equal
                        ExecutionOptions.defaults.Limits
                        ExecutionLimits.defaultLimits
                        "ExecutionOptions.defaults.Limits deve usar defaultLimits")

            testCase
                "TRACE-04: Infinite loop halts deterministically at MaxSteps with LAE3008 preserving Output, Frames, Cells, and History"
                (fun () ->
                    let sinkLines = ResizeArray<string>()

                    let src =
                        "i = 0\n"
                        + "imprima(\"inicio\")\n"
                        + "enquanto verdadeiro:\n"
                        + "    i += 1\n"
                        + "    imprima(i)\n"

                    let opts: ExecutionOptions =
                        { ExecutionOptions.defaults with
                            OutputSink = Some(fun s -> sinkLines.Add(s))
                            Limits =
                                { ExecutionLimits.defaultLimits with
                                    MaxSteps = Some 12
                                    MaxCallDepth = Some 10
                                }
                        }

                    let session =
                        match LaeEngine.createSessionWithOptions src opts with
                        | Ok s -> s
                        | Error d -> failtestf "Esperava sessão válida, obteve %A" d

                    match session.RunToEnd(CancellationToken.None) with
                    | Failed(diag, _) ->
                        Expect.equal diag.Code DiagnosticCodes.MaxStepsExceeded "Deve falhar com LAE3008"
                        Expect.equal diag.Category Runtime "Categoria deve ser Runtime"
                        Expect.isSome diag.Hint "Deve incluir dica didática em PT-BR"

                        Expect.equal
                            session.Status
                            (ExecutionStatus.Faulted diag)
                            "Status da sessão deve ser Faulted diag"

                        Expect.equal
                            session.CurrentSnapshot.Status
                            (ExecutionStatus.Faulted diag)
                            "CurrentSnapshot.Status deve ser Faulted diag"

                        // Output preserved in both sink and Faulted snapshot
                        Expect.isGreaterThan
                            session.CurrentSnapshot.Output.Length
                            1
                            "Saída capturada antes da falha deve ser preservada no snapshot"

                        Expect.equal
                            session.CurrentSnapshot.Output[0]
                            "inicio"
                            "Primeira linha de saída deve ser 'inicio'"

                        Expect.equal
                            (List.ofSeq sinkLines)
                            session.CurrentSnapshot.Output
                            "OutputSink e Snapshot.Output devem coincidir"

                        // Frames and Cells preserved
                        let globalFrame = session.CurrentSnapshot.Frames |> List.last

                        Expect.isTrue
                            (globalFrame.Variables.ContainsKey("i"))
                            "Variável 'i' deve ser preservada no frame global"

                        let iVal = session.CurrentSnapshot.Cells[globalFrame.Variables["i"]].Value

                        match iVal with
                        | VNum n -> Expect.isGreaterThan n 0.0 "Valor de 'i' acumulado antes da falha deve ser > 0"
                        | other -> failtestf "Esperava VNum para 'i', obteve %A" other

                        // Faulted event emitted
                        let hasFaultedEvent =
                            session.Events
                            |> Seq.exists (function
                                | ExecutionEvent.Faulted d -> d.Code = DiagnosticCodes.MaxStepsExceeded
                                | _ -> false)

                        Expect.isTrue hasFaultedEvent "ExecutionEvent.Faulted com LAE3008 deve ser emitido"

                        // SnapshotHistory preserved and navigable via StepBack and Seek
                        let totalSnaps = session.History.Count

                        Expect.isGreaterThan
                            totalSnaps
                            3
                            "SnapshotHistory deve preservar todos os snapshots anteriores mais o snapshot Faulted"

                        let prevSnap = session.StepBack()

                        Expect.notEqual
                            prevSnap.Status
                            (ExecutionStatus.Faulted diag)
                            "Snapshot anterior ao Faulted não deve estar Faulted"

                        let snap0 = session.Seek(0)
                        Expect.equal snap0.StepIndex 0 "Seek(0) deve navegar até Snapshot 0"
                        Expect.isEmpty snap0.Output "Snapshot 0 permanece intacto sem saída"
                    | other -> failtestf "Esperava Failed LAE3008, obteve %A" other)

            testCase
                "TRACE-04: Infinite 'enquanto verdadeiro: continue' cannot starve MaxSteps and halts with LAE3008"
                (fun () ->
                    let src = "enquanto verdadeiro:\n" + "    continue\n"

                    let opts: ExecutionOptions =
                        { ExecutionOptions.defaults with
                            OutputSink = None
                            Limits =
                                { ExecutionLimits.defaultLimits with
                                    MaxSteps = Some 15
                                    MaxCallDepth = Some 10
                                }
                        }

                    let session =
                        match LaeEngine.createSessionWithOptions src opts with
                        | Ok s -> s
                        | Error d -> failtestf "Esperava sessão válida, obteve %A" d

                    match session.RunToEnd(CancellationToken.None) with
                    | Failed(diag, _) ->
                        Expect.equal
                            diag.Code
                            DiagnosticCodes.MaxStepsExceeded
                            "continue infinito deve falhar com LAE3008"

                        Expect.equal session.CurrentSnapshot.StepIndex 15 "Deve parar exatamente em MaxSteps = 15"
                    | other -> failtestf "Esperava Failed LAE3008, obteve %A" other)

            testCase
                "TRACE-04: MaxCallDepth exact boundary allows depth N and faults on N + 1 with LAE3009 preserving stack, output, and history"
                (fun () ->
                    let src =
                        "func desce(n: Num) -> Num:\n"
                        + "    imprima(n)\n"
                        + "    retorna 0 se n <= 1\n"
                        + "    retorna 1 + desce(n - 1)\n"
                        + "r = desce(5)\n"

                    let opts: ExecutionOptions =
                        { ExecutionOptions.defaults with
                            OutputSink = None
                            Limits =
                                { ExecutionLimits.defaultLimits with
                                    MaxSteps = Some 10_000
                                    MaxCallDepth = Some 5
                                }
                        }

                    // Exactly 5 active function frames (+ <global> = 6 frames) must succeed
                    let okSession =
                        match LaeEngine.createSessionWithOptions src opts with
                        | Ok s -> s
                        | Error d -> failtestf "Esperava sessão válida, obteve %A" d

                    let _ = okSession.RunToEnd(CancellationToken.None)

                    Expect.equal
                        okSession.Status
                        ExecutionStatus.Completed
                        "5 chamadas aninhadas devem completar com MaxCallDepth = Some 5"

                    let okGlobal = okSession.CurrentSnapshot.Frames |> List.last

                    Expect.equal
                        okSession.CurrentSnapshot.Cells[okGlobal.Variables["r"]].Value
                        (VNum 4.0)
                        "desce(5) deve retornar 4"

                    // 6th active call must fault with LAE3009
                    let failSrc =
                        "func desce(n: Num) -> Num:\n"
                        + "    imprima(n)\n"
                        + "    retorna 0 se n <= 1\n"
                        + "    retorna 1 + desce(n - 1)\n"
                        + "r = desce(6)\n"

                    let failSession =
                        match LaeEngine.createSessionWithOptions failSrc opts with
                        | Ok s -> s
                        | Error d -> failtestf "Esperava sessão válida, obteve %A" d

                    match failSession.RunToEnd(CancellationToken.None) with
                    | Failed(diag, _) ->
                        Expect.equal
                            diag.Code
                            DiagnosticCodes.MaxCallDepthExceeded
                            "6ª chamada deve falhar com LAE3009"

                        Expect.stringContains diag.Message "5" "Mensagem PT-BR deve mencionar o limite configurado (5)"

                        Expect.equal
                            failSession.CurrentSnapshot.Status
                            (ExecutionStatus.Faulted diag)
                            "CurrentSnapshot deve registrar Faulted"
                        // 5 active 'desce' frames + 1 '<global>' frame = 6 frames preserved
                        Expect.equal
                            failSession.CurrentSnapshot.Frames.Length
                            6
                            "Pilha de chamadas (5 ativos + <global>) deve ser preservada"

                        Expect.equal
                            failSession.CurrentSnapshot.Output
                            [ "6"; "5"; "4"; "3"; "2" ]
                            "Saídas antes da falha devem ser preservadas"

                        let hasFaultedEvent =
                            failSession.Events
                            |> Seq.exists (function
                                | ExecutionEvent.Faulted d -> d.Code = DiagnosticCodes.MaxCallDepthExceeded
                                | _ -> false)

                        Expect.isTrue hasFaultedEvent "ExecutionEvent.Faulted com LAE3009 deve ser emitido"
                        let back = failSession.StepBack()

                        Expect.notEqual
                            back.Status
                            (ExecutionStatus.Faulted diag)
                            "StepBack após LAE3009 deve navegar para snapshot anterior"

                        let snap0 = failSession.Seek(0)
                        Expect.equal snap0.StepIndex 0 "Seek(0) após LAE3009 deve retornar Snapshot 0"
                    | other -> failtestf "Esperava Failed LAE3009, obteve %A" other)

            testCase
                "TRACE-04: Deep recursion (MaxCallDepth = 500) executes iteratively on heap without StackOverflowException"
                (fun () ->
                    let src = "func rec(n):\n" + "    retorna rec(n + 1)\n" + "x = rec(1)\n"

                    let opts: ExecutionOptions =
                        { ExecutionOptions.defaults with
                            OutputSink = None
                            Limits =
                                { ExecutionLimits.defaultLimits with
                                    MaxSteps = Some 50_000
                                    MaxCallDepth = Some 500
                                }
                        }

                    let session =
                        match LaeEngine.createSessionWithOptions src opts with
                        | Ok s -> s
                        | Error d -> failtestf "Esperava sessão válida, obteve %A" d

                    match session.RunToEnd(CancellationToken.None) with
                    | Failed(diag, _) ->
                        Expect.equal
                            diag.Code
                            DiagnosticCodes.MaxCallDepthExceeded
                            "Recursão profunda deve falhar limpo com LAE3009"

                        Expect.equal
                            session.CurrentSnapshot.Frames.Length
                            501
                            "Deve preservar 500 frames ativos + <global> sem StackOverflowException"
                    | other -> failtestf "Esperava Failed LAE3009 em profundidade 500, obteve %A" other)
        ]
