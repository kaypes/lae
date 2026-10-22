module Lae.Tests.MachineTests

open System.Threading
open Expecto
open Lae.Core.Diagnostics
open Lae.Core.Memory
open Lae.Core.Metrics
open Lae.Core.Machine
open Lae.Core.Api

let private createOk (source: string) (sink: (string -> unit) option) : ExecutionSession =
    match LaeEngine.createSession source sink with
    | Ok session -> session
    | Error diag -> failtestf "Falha inesperada ao criar sessão:\n%s" (formatDiagnostic source diag)

let private getGlobalVar (session: ExecutionSession) (name: string) : Value =
    let snap = session.CurrentSnapshot
    let globalFrame = snap.Frames |> List.last

    match Map.tryFind name globalFrame.Variables with
    | Some cid -> snap.Cells[cid].Value
    | None -> failtestf "Variável global '%s' não encontrada no snapshot." name

[<Tests>]
let machineTests =
    testList
        "Machine"
        [
            testCase "Short-circuit e/ou avoid evaluating RHS when decided, and reject non-Bool with LAE3002 (D-04)"
            <| fun () ->
                let s1 = createOk "a = falso e (1 / 0 == 0)\nb = verdadeiro ou (1 / 0 == 0)\n" None
                let _ = s1.RunToEnd(CancellationToken.None)
                Expect.equal s1.Status ExecutionStatus.Completed "Curto-circuito deve completar sem divisão por zero"
                Expect.equal (getGlobalVar s1 "a") (VBool false) "falso e (...) == falso"
                Expect.equal (getGlobalVar s1 "b") (VBool true) "verdadeiro ou (...) == verdadeiro"

                let s2 = createOk "x = 1 e verdadeiro\n" None

                match s2.RunToEnd(CancellationToken.None) with
                | Failed(diag, _) ->
                    Expect.equal diag.Code DiagnosticCodes.TypeError "1 e verdadeiro deve falhar com LAE3002"
                | other -> failtestf "Esperava Failed LAE3002, obteve %A" other

                let s3 = createOk "x = verdadeiro e 1\n" None

                match s3.RunToEnd(CancellationToken.None) with
                | Failed(diag, _) ->
                    Expect.equal diag.Code DiagnosticCodes.TypeError "verdadeiro e 1 deve falhar com LAE3002"
                | other -> failtestf "Esperava Failed LAE3002, obteve %A" other

            testCase "Empty program initializes Snapshot 0 (Ready) and RunToEnd completes with 0 steps"
            <| fun () ->
                let s = createOk "" None
                Expect.equal s.History.Count 1 "Snapshot 0 deve existir antes da execução"
                Expect.equal s.CurrentSnapshot.StepIndex 0 "Snapshot 0 tem StepIndex = 0"
                Expect.equal s.CurrentSnapshot.Status ExecutionStatus.Ready "Snapshot 0 tem Status = Ready"

                match s.RunToEnd(CancellationToken.None) with
                | Finished(totalSteps, _) ->
                    Expect.equal totalSteps 0 "Programa vazio executa 0 passos"
                    Expect.equal s.Status ExecutionStatus.Completed "Status final deve ser Completed"
                | other -> failtestf "Esperava Finished 0, obteve %A" other

            testCase "Macro-step granularity: StepInto, StepOver, and StepOut on func dobro(n)"
            <| fun () ->
                let src =
                    "func dobro(n):\n" + "    retorna n * 2\n" + "r = dobro(5)\n" + "z = r + 1\n"

                // 1) StepInto enters dobro, exits dobro, assigns r = 10, then z = 11
                let sInto = createOk src None
                let _ = sInto.StepInto() // declare func dobro
                let _ = sInto.StepInto() // CallEntered dobro
                Expect.equal sInto.CurrentSnapshot.Frames.Length 2 "StepInto deve entrar no frame de dobro"
                let _ = sInto.StepInto() // CallExited dobro (returns 10)
                Expect.equal sInto.CurrentSnapshot.Frames.Length 1 "CallExited deve voltar ao frame <global>"
                let _ = sInto.StepInto() // assign r = 10
                Expect.equal (getGlobalVar sInto "r") (VNum 10.0) "r deve ser 10 após atribuição"
                let _ = sInto.StepInto() // assign z = 11
                Expect.equal (getGlobalVar sInto "z") (VNum 11.0) "z deve ser 11"

                // 2) StepOver skips inside dobro in one user-visible action
                let sOver = createOk src None
                let _ = sOver.StepOver() // declare func dobro
                let _ = sOver.StepOver() // complete entire r = dobro(5)
                Expect.equal sOver.CurrentSnapshot.Frames.Length 1 "StepOver deve permanecer em <global>"
                Expect.equal (getGlobalVar sOver "r") (VNum 10.0) "r deve já estar atribuído após StepOver"

                // 3) StepOut while inside dobro returns directly to caller frame
                let sOut = createOk src None
                let _ = sOut.StepInto() // declare func
                let _ = sOut.StepInto() // enter dobro
                Expect.equal sOut.CurrentSnapshot.Frames.Length 2 "Deve estar dentro de dobro"
                let _ = sOut.StepOut() // exit dobro
                Expect.equal sOut.CurrentSnapshot.Frames.Length 1 "StepOut deve sair de dobro para <global>"

            testCase "Line breakpoints and cooperative Pause/Resume/CancellationToken preserve CEK state (D-12)"
            <| fun () ->
                let src = "a = 1\nb = 2\nc = 3\n"
                let s = createOk src None
                s.AddBreakpoint(2)

                match s.RunToEnd(CancellationToken.None) with
                | HitBreakpoint(2, _) ->
                    Expect.equal s.Status ExecutionStatus.Paused "Deve pausar no breakpoint da linha 2"
                    Expect.equal (getGlobalVar s "a") (VNum 1.0) "Linha 1 já deve ter sido executada"
                | other -> failtestf "Esperava HitBreakpoint 2, obteve %A" other

                // Cooperative Pause()
                s.Pause()

                match s.RunToEnd(CancellationToken.None) with
                | StoppedPaused _ ->
                    Expect.equal s.Status ExecutionStatus.Paused "Pause() deve interromper cooperativamente"
                | other -> failtestf "Esperava StoppedPaused, obteve %A" other

                // Cooperative CancellationToken
                use cts = new CancellationTokenSource()
                cts.Cancel()

                match s.Resume(cts.Token) with
                | StoppedPaused _ ->
                    Expect.equal
                        s.Status
                        ExecutionStatus.Paused
                        "CancellationToken cancelado deve interromper cooperativamente"
                | other -> failtestf "Esperava StoppedPaused por CancellationToken, obteve %A" other

                // Resume finishes cleanly from line 2 through line 3
                let _ = s.Resume(CancellationToken.None)
                Expect.equal s.Status ExecutionStatus.Completed "Resume deve completar execução"
                Expect.equal (getGlobalVar s "b") (VNum 2.0) "b == 2"
                Expect.equal (getGlobalVar s "c") (VNum 3.0) "c == 3"

            testCase
                "Immutable Snapshot 0 + SnapshotHistory with StepBack and Seek without mutating live CEK state (D-10)"
            <| fun () ->
                let src = "x = 1\nx = 2\nx = 3\n"
                let s = createOk src None
                Expect.equal s.History.Count 1 "Snapshot 0 inicial"

                let _ = s.Step() // x = 1
                let _ = s.Step() // x = 2
                Expect.equal s.History.Count 3 "Snapshots 0, 1, 2"

                let snap1 = s.StepBack()
                Expect.equal snap1.StepIndex 1 "StepBack volta ao snapshot 1"
                let xAt1 = snap1.Cells[snap1.Frames[0].Variables["x"]].Value
                Expect.equal xAt1 (VNum 1.0) "Snapshot 1 deve preservar x = 1 imutavelmente"

                let snap0 = s.Seek(0)
                Expect.equal snap0.StepIndex 0 "Seek(0) volta ao snapshot 0"
                Expect.isFalse (snap0.Frames[0].Variables.ContainsKey("x")) "Snapshot 0 ainda não possui x"

                // Live CEK state unaffected: next Step() executes x = 3 and snaps cursor to latest
                let _ = s.Step()
                Expect.equal s.CurrentSnapshot.StepIndex 3 "Próximo Step avança a partir da fronteira viva"
                Expect.equal (getGlobalVar s "x") (VNum 3.0) "x deve ser 3 no snapshot 3"
                // Earlier snapshot 2 still holds x = 2
                let snap2 = s.Seek(2)
                let xAt2 = snap2.Cells[snap2.Frames[0].Variables["x"]].Value
                Expect.equal xAt2 (VNum 2.0) "Snapshot 2 permanece imutável com x = 2"

            testCase "All 11 ExecutionEvent cases are emitted across lifecycle and memory mutations (D-11)"
            <| fun () ->
                let capturedOutput = ResizeArray<string>()

                let src =
                    "func inc(v):\n"
                    + "    v = v + 1\n"
                    + "    retorna v\n"
                    + "a = inc(4)\n"
                    + "imprima(a)\n"

                let s = createOk src (Some(fun line -> capturedOutput.Add(line)))
                s.AddBreakpoint(5)

                let _ = s.RunToEnd(CancellationToken.None) // hits breakpoint at line 5
                s.Pause()
                let _ = s.RunToEnd(CancellationToken.None) // hits cooperative pause
                let _ = s.Resume(CancellationToken.None) // runs imprima(a) and completes

                Expect.equal (List.ofSeq capturedOutput) [ "5" ] "imprima deve despachar para o sink injetado"

                let evts = List.ofSeq s.Events
                let has pred = List.exists pred evts

                Expect.isTrue
                    (has (function
                        | StepCompleted _ -> true
                        | _ -> false))
                    "StepCompleted"

                Expect.isTrue
                    (has (function
                        | CallEntered _ -> true
                        | _ -> false))
                    "CallEntered"

                Expect.isTrue
                    (has (function
                        | CallExited _ -> true
                        | _ -> false))
                    "CallExited"

                Expect.isTrue
                    (has (function
                        | OutputWritten("5", _) -> true
                        | _ -> false))
                    "OutputWritten"

                Expect.isTrue
                    (has (function
                        | BreakpointHit(5, _) -> true
                        | _ -> false))
                    "BreakpointHit"

                Expect.isTrue
                    (has (function
                        | ExecutionEvent.Paused _ -> true
                        | _ -> false))
                    "Paused"

                Expect.isTrue
                    (has (function
                        | ExecutionEvent.Completed _ -> true
                        | _ -> false))
                    "Completed"

                Expect.isTrue
                    (has (function
                        | CellAllocated _ -> true
                        | _ -> false))
                    "CellAllocated"

                Expect.isTrue
                    (has (function
                        | CellWritten _ -> true
                        | _ -> false))
                    "CellWritten"

                Expect.isTrue
                    (has (function
                        | CellInvalidated _ -> true
                        | _ -> false))
                    "CellInvalidated"

                // Also verify Faulted event
                let sFault = createOk "x = 1 / 0\n" None
                let _ = sFault.RunToEnd(CancellationToken.None)
                let faultEvts = List.ofSeq sFault.Events

                Expect.isTrue
                    (List.exists
                        (function
                        | ExecutionEvent.Faulted d -> d.Code = DiagnosticCodes.DivisionByZero
                        | _ -> false)
                        faultEvts)
                    "Faulted"

            testCase "Deeply nested expression (500 chained + 1 terms) executes iteratively without stack overflow"
            <| fun () ->
                let expr = "0" + String.replicate 500 " + 1"
                let s = createOk ("soma = " + expr + "\n") None
                let _ = s.RunToEnd(CancellationToken.None)
                Expect.equal s.Status ExecutionStatus.Completed "Expressão profunda deve completar iterativamente"
                Expect.equal (getGlobalVar s "soma") (VNum 500.0) "Soma de 500 uns deve ser 500"

            testCase
                "Procedural E2E: Typed procedural program with const, recursive guarded retorna, para passo, +=, StepOver/StepOut, StepBack/Seek, and ExecutionOptions"
            <| fun () ->
                let src =
                    "const BASE: Num = 1\n"
                    + "func fatorial(n: Num) -> Num:\n"
                    + "    retorna BASE se n <= 1\n"
                    + "    retorna n * fatorial(n - 1)\n"
                    + "soma: Num = 0\n"
                    + "para i em 1..5 passo 2:\n"
                    + "    f: Num = fatorial(n: i)\n"
                    + "    soma += f\n"
                    + "    imprima(i, f)\n"

                let capturedOutput = ResizeArray<string>()

                let opts: ExecutionOptions =
                    { ExecutionOptions.defaults with
                        OutputSink = Some(fun line -> capturedOutput.Add(line))
                        Limits =
                            { ExecutionLimits.defaultLimits with
                                MaxSteps = Some 5_000
                                MaxCallDepth = Some 32
                            }
                    }

                let s =
                    match LaeEngine.createSessionWithOptions src opts with
                    | Ok session -> session
                    | Error diag -> failtestf "Falha inesperada ao criar sessão:\n%s" (formatDiagnostic src diag)

                // StepOver top-level setup statements (const BASE, func fatorial, soma = 0)
                let _ = s.StepOver()
                let _ = s.StepOver()
                let _ = s.StepOver()
                Expect.equal s.CurrentSnapshot.Frames.Length 1 "Deve permanecer em <global> após StepOver inicial"

                // StepInto enters para body and fatorial(n: 1), then StepOut returns to <global>
                let _ = s.StepInto()
                Expect.equal s.CurrentSnapshot.Frames.Length 2 "StepInto deve entrar no frame de fatorial"
                let _ = s.StepOut()
                Expect.equal s.CurrentSnapshot.Frames.Length 1 "StepOut deve retornar ao frame <global>"

                // Complete execution with RunToEnd
                let _ = s.RunToEnd(CancellationToken.None)
                Expect.equal s.Status ExecutionStatus.Completed "Programa procedural deve completar sem erros"
                Expect.equal (getGlobalVar s "BASE") (VNum 1.0) "const BASE == 1"
                Expect.equal (getGlobalVar s "soma") (VNum 127.0) "1! + 3! + 5! == 1 + 6 + 120 == 127"
                Expect.equal (getGlobalVar s "f") (VNum 120.0) "Último fatorial calculado == 120"
                Expect.equal (getGlobalVar s "i") (VNum 5.0) "Último valor de i == 5"

                let expectedLines = [ "1 1"; "3 6"; "5 120" ]

                Expect.equal
                    (List.ofSeq capturedOutput)
                    expectedLines
                    "OutputSink deve capturar todas as linhas de imprima"

                Expect.equal
                    s.CurrentSnapshot.Output
                    expectedLines
                    "Snapshot final deve conter todas as linhas de imprima"

                // Lifecycle events emitted across recursive calls
                let evts = List.ofSeq s.Events

                Expect.isTrue
                    (List.exists
                        (function
                        | CallEntered("fatorial", _, _) -> true
                        | _ -> false)
                        evts)
                    "CallEntered para fatorial"

                Expect.isTrue
                    (List.exists
                        (function
                        | CallExited("fatorial", _, _, _) -> true
                        | _ -> false)
                        evts)
                    "CallExited para fatorial"

                Expect.isTrue
                    (List.exists
                        (function
                        | CellInvalidated _ -> true
                        | _ -> false)
                        evts)
                    "CellInvalidated ao encerrar frames recursivos"

                // History navigation via StepBack and Seek
                let lastIdx = s.History.Count - 1
                Expect.isGreaterThan lastIdx 5 "Histórico deve registrar múltiplos snapshots"
                let backSnap = s.StepBack()
                Expect.equal backSnap.StepIndex (s.History[lastIdx - 1].StepIndex) "StepBack deve recuar um snapshot"
                let snap0 = s.Seek(0)
                Expect.equal snap0.StepIndex 0 "Seek(0) deve retornar Snapshot 0"
                Expect.isEmpty snap0.Output "Snapshot 0 deve ter saída vazia"
                Expect.isEmpty (snap0.Frames |> List.last).Variables "Snapshot 0 deve ter 0 variáveis"
                let snapEnd = s.Seek(lastIdx)
                let endGlobal = snapEnd.Frames |> List.last

                Expect.equal
                    snapEnd.Cells[endGlobal.Variables["soma"]].Value
                    (VNum 127.0)
                    "Seek ao final deve preservar soma == 127"
        ]
