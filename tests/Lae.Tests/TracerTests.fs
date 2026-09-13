module Lae.Tests.TracerTests

open Expecto
open Lae.Core.Diagnostics
open Lae.Core.Memory
open Lae.Core.Machine
open Lae.Core.Api

[<Tests>]
let tracerTests =
    testList "Tracer" [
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
            | Stepped (stepIdx, events) ->
                Expect.equal stepIdx 1 "Primeiro passo deve ter stepIndex = 1"
                let hasAlloc =
                    events
                    |> List.exists (function
                        | CellAllocated (_, GlobalVar "x", VNum 3.0) -> true
                        | _ -> false)
                let hasStepDone =
                    events
                    |> List.exists (function
                        | StepCompleted (1, _) -> true
                        | _ -> false)
                Expect.isTrue hasAlloc "Deve emitir CellAllocated para x = VNum 3.0"
                Expect.isTrue hasStepDone "Deve emitir StepCompleted para passo 1"
            | other ->
                failtestf "Esperava Stepped, mas obteve %A" other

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
            Expect.equal xCellAgain.Value (VNum 3.0) "Snapshot 1 não pode ter sido corrompido"
        )

        testCase "Invalid lexical character returns fail-fast Error with LAE1xxx code" (fun () ->
            match LaeEngine.createSession "x = @" None with
            | Ok _ ->
                failtest "Esperava erro léxico para caractere inválido '@'"
            | Error diag ->
                Expect.equal diag.Category Lexical "Categoria deve ser Lexical"
                Expect.isTrue (diag.Code.StartsWith("LAE1")) (sprintf "Código deve iniciar com LAE1, obtido %s" diag.Code)
                Expect.equal diag.Span.StartLine 1 "Linha deve ser 1"
                Expect.equal diag.Span.StartCol 5 "Coluna deve ser 5"
        )
    ]
