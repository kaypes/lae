module Lae.Tests.RuntimeTests

open Expecto
open Lae.Core
open Lae.Core.Builtins
open Lae.Core.Machine
open Lae.Core.Metrics

[<Tests>]
let instructions =
    testCase "Mantém operandos pendentes vivos quando uma função retorna"
    <| fun () ->
        let source =
            "func cria():\n    retorna [14]\n"
            + "v = [[13], cria()]\n"
            + "imprima(v[0][0], v[1][0])\n"

        let program =
            Parser.parse source |> Result.defaultWith (fun error -> failtest error.Message)

        let machine = create program BuiltinContext.empty ExecutionLimits.defaultLimits
        let effects = ResizeArray<ExecutionEvent>()

        while machine.Status <> ExecutionStatus.Completed do
            match step machine with
            | Stepped(_, events)
            | Finished(_, events) -> effects.AddRange events
            | Failed(error, _) -> failtest error.Message
            | outcome -> failtestf "Resultado inesperado: %A" outcome

        Expect.sequenceEqual machine.Output [ "13 14" ] "Os dois vetores internos devem permanecer vivos"

        let calls =
            effects
            |> Seq.choose (function
                | CallEntered(name, _, _)
                | CallExited(name, _, _, _) -> Some name
                | _ -> None)

        Expect.sequenceEqual calls [ "cria"; "cria" ] "A chamada registra sua entrada e seu retorno"
