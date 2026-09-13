open System.Threading
open Lae.Core.Diagnostics
open Lae.Core.Api

[<EntryPoint>]
let main _args =
    let source = "x = 1 + 2"
    match LaeEngine.createSession source None with
    | Error diag ->
        eprintfn "%s" (formatDiagnostic source diag)
        1
    | Ok session ->
        let _outcome = session.RunToEnd(CancellationToken.None)
        let snap = session.CurrentSnapshot
        let globalFrame = snap.Frames |> List.last
        match Map.tryFind "x" globalFrame.Variables with
        | Some cid ->
            let cell = snap.Cells[cid]
            printfn "lae tracer ok: x = %s (snapshots=%d)" cell.FormattedValue session.History.Count
            0
        | None ->
            eprintfn "lae tracer falhou: variável 'x' não encontrada no snapshot."
            1
