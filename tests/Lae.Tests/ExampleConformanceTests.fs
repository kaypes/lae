module Lae.Tests.ExampleConformanceTests

open System
open System.IO
open Expecto
open Lae.Core.Api
open Lae.Tests.CliIntegrationTests

let private examplePath =
    Path.Combine(AppContext.BaseDirectory, "exemplo_completo.lae")

let private expectedPath =
    Path.Combine(AppContext.BaseDirectory, "Fixtures", "exemplo_completo.stdout.txt")

let readExample () = File.ReadAllText(examplePath)

let private expected () =
    File.ReadAllText(expectedPath).Replace("\r\n", "\n")

[<Tests>]
let exampleConformance =
    testList
        "ExampleConformance"
        [
            testCase "CoreExample completa os onze blocos e reproduz a saída normativa"
            <| fun _ ->
                let source = readExample ()

                let session =
                    match LaeEngine.createSession source None with
                    | Ok session -> session
                    | Error diagnostic -> failtest (Lae.Core.LaeEngine.FormatDiagnostic(source, diagnostic))

                session.RunToEnd() |> ignore

                match session.TryGetFault() with
                | true, diagnostic -> failtest (Lae.Core.LaeEngine.FormatDiagnostic(source, diagnostic))
                | _ -> Expect.isTrue session.IsCompleted "O programa inteiro deve concluir"

                Expect.equal session.Output.Count 148 "Número de linhas emitidas"
                let actual = String.Join("\n", session.Output) + "\n"
                Expect.sequenceEqual (actual.Split('\n')) ((expected ()).Split('\n')) "Saída normativa do core"

            testCase "CliExample compara toda a saída do executável"
            <| fun _ ->
                let code, output, errors = CliProcess.run [ examplePath ] ""
                Expect.equal (code, errors) (0, "") "O executável conclui sem diagnóstico"

                Expect.sequenceEqual
                    (output.Replace("\r\n", "\n").Split('\n'))
                    ((expected ()).Split('\n'))
                    "Saída normativa da CLI"
        ]
