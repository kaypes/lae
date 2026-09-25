open System.Threading
open Lae.Core.Diagnostics
open Lae.Core.Machine
open Lae.Core.Api

[<EntryPoint>]
let main _args =
    let source =
        "const SAUDACAO = \"lae fase 1\"\n" +
        "q = -7 // 2\n" +
        "r = -7 % 2\n" +
        "ok = verdadeiro ou (1 / 0 == 0)\n" +
        "msg = SAUDACAO + \": ok\"\n" +
        "imprima(msg, q, r, ok)\n"

    match LaeEngine.createSession source (Some (fun line -> printfn "%s" line)) with
    | Error diag ->
        eprintfn "%s" (formatDiagnostic source diag)
        1
    | Ok session ->
        match session.RunToEnd(CancellationToken.None) with
        | Failed (diag, _) ->
            eprintfn "%s" (formatDiagnostic source diag)
            1
        | _ ->
            printfn "lae ok (passos=%d, snapshots=%d)" session.CurrentSnapshot.StepIndex session.History.Count
            0
