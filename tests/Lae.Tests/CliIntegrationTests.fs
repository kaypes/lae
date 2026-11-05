module Lae.Tests.CliIntegrationTests

open System
open System.Diagnostics
open System.IO
open System.Text.Json
open System.Threading
open Expecto
open Lae.Core.Api

module CliProcess =
    let run (arguments: string list) (input: string) =
        let host =
            match Environment.GetEnvironmentVariable("DOTNET_HOST_PATH") with
            | null
            | "" -> "dotnet"
            | path -> path

        let startInfo =
            ProcessStartInfo(
                host,
                UseShellExecute = false,
                RedirectStandardInput = true,
                RedirectStandardOutput = true,
                RedirectStandardError = true
            )

        startInfo.ArgumentList.Add(Path.Combine(AppContext.BaseDirectory, "Lae.Cli.dll"))
        arguments |> List.iter startInfo.ArgumentList.Add

        use child = Process.Start(startInfo)
        use deadline = new CancellationTokenSource(TimeSpan.FromSeconds(15.0))
        let output = child.StandardOutput.ReadToEndAsync(deadline.Token)
        let errors = child.StandardError.ReadToEndAsync(deadline.Token)

        try
            child.StandardInput.WriteAsync(input.AsMemory(), deadline.Token).GetAwaiter().GetResult()
            child.StandardInput.Close()
            child.WaitForExitAsync(deadline.Token).GetAwaiter().GetResult()
            child.ExitCode, output.GetAwaiter().GetResult(), errors.GetAwaiter().GetResult()
        with :? OperationCanceledException ->
            if not child.HasExited then
                child.Kill(true)
                child.WaitForExit()

            failtest "A CLI não encerrou em 15 segundos."

let withScript (source: string) check =
    let directory = Directory.CreateTempSubdirectory("lae-")

    try
        let path = Path.Combine(directory.FullName, "arquivo [com espaços].lae")
        File.WriteAllText(path, source)
        check path
    finally
        directory.Delete(true)

let private run args = CliProcess.run args ""

[<Tests>]
let cliRunner =
    testList
        "CliRunner"
        [
            testCase "Executa arquivo em um caminho com espaços e colchetes"
            <| fun _ ->
                withScript "imprima(3)\n" (fun path ->
                    Expect.equal (run [ path ]) (0, "3" + Environment.NewLine, "") "stdout é do programa")

            testCase "Mostra ajuda e rejeita argumentos inválidos em português"
            <| fun _ ->
                let code, output, errors = run [ "--ajuda" ]
                Expect.equal (code, errors) (0, "") "Ajuda tem sucesso"
                Expect.stringContains output "Exemplo" "Ajuda em português"

                for option in [ "--max-passos"; "--metricas"; "--trace"; "--trace-json" ] do
                    Expect.stringContains output option "Ajuda lista as opções"

                for args in [ [ "--desconhecido" ]; [ "--trace-json" ]; [ "a.lae"; "b.lae" ] ] do
                    let code, output, errors = run args
                    Expect.equal (code, output) (2, "") "Uso inválido"
                    Expect.stringContains errors "Erro de uso" "Diagnóstico em português"

            testCase "Distingue erro de arquivo e erros da linguagem"
            <| fun _ ->
                withScript "imprima(3)\n" (fun path ->
                    let code, output, errors = run [ path + ".ausente.lae" ]
                    Expect.equal (code, output) (1, "") "Arquivo ausente"
                    Expect.stringContains errors "Não foi possível ler" "Mensagem de leitura"
                    Expect.stringContains errors "[com espaços]" "Caminho literal")

                for source, diagnostic in [ "x =\n", "LAE2001"; "imprima(1 / 0)\n", "LAE3001" ] do
                    withScript source (fun path ->
                        let code, _, errors = run [ path ]
                        Expect.equal code 1 "Erro da linguagem"
                        Expect.stringContains errors diagnostic "Código do core"
                        Expect.stringContains errors "^" "Cursor da fonte"
                        Expect.isFalse (errors.Contains("\u001b")) "Saída redirecionada sem ANSI")

                withScript "imprima(\u001b[31m)\n" (fun path ->
                    let code, _, errors = run [ path ]
                    Expect.equal code 1 "Caractere de controle inválido na fonte"
                    Expect.stringContains errors "LAE1006" "Diagnóstico léxico preservado"
                    Expect.isFalse (errors.Contains("\u001b")) "Diagnóstico não repassa escapes da fonte")

            testCase "Valida MaxSteps e aplica o limite exato"
            <| fun _ ->
                withScript "imprima(1)\nimprima(2)\n" (fun path ->
                    for raw in [ "0"; "-1"; "1.5"; "2147483648" ] do
                        let code, output, _ = run [ "--max-passos"; raw; path ]
                        Expect.equal (code, output) (2, "") "Limite inválido"

                    let code, output, errors = run [ "--max-passos"; "1"; path ]
                    Expect.equal (code, output) (1, "1" + Environment.NewLine) "O segundo passo não executa"
                    Expect.stringContains errors "LAE3008" "Limite informado pelo core"

                    for raw in [ "2"; "3" ] do
                        Expect.equal
                            (run [ "--max-passos"; raw; path ])
                            (0, String.Join(Environment.NewLine, [ "1"; "2"; "" ]), "")
                            "Limite suficiente")

            testCase "Métricas e traces conservam stdout e usam o core"
            <| fun _ ->
                let source = "imprima(2 < 3)\n"

                withScript source (fun path ->
                    let expected = "verdadeiro" + Environment.NewLine
                    let target = Path.ChangeExtension(path, ".json")

                    let session =
                        match LaeEngine.createSession source None with
                        | Ok session -> session
                        | Error diagnostic -> failtest diagnostic.Message

                    session.RunToEnd() |> ignore

                    let code, output, errors =
                        run [ "--metricas"; "--trace"; "--trace-json"; target; path ]

                    Expect.equal (code, output) (0, expected) "Saída da linguagem intacta"
                    Expect.stringContains errors $"Comparações: {session.DsaMetrics.Comparisons}" "Métricas do core"
                    Expect.stringContains errors "Passo 1" "Trace textual"
                    use trace = JsonDocument.Parse(File.ReadAllText(target))
                    Expect.equal (trace.RootElement.GetProperty("schemaVersion").GetString()) "1.0" "Versão do core"

                    Expect.isGreaterThan
                        (trace.RootElement.GetProperty("snapshots").GetArrayLength())
                        1
                        "Snapshots do core"

                    Expect.equal
                        (run [ "--metricas"; path ] |> fun (code, output, _) -> code, output)
                        (0, expected)
                        "Métricas isoladas"

                    Expect.equal
                        (run [ "--trace"; path ] |> fun (code, output, _) -> code, output)
                        (0, expected)
                        "Trace isolado"

                    File.WriteAllText(target, "preservar")
                    let code, _, errors = run [ "--trace-json"; target; path ]
                    Expect.equal code 1 "Destino existente falha"
                    Expect.stringContains errors "Não foi possível gravar" "Erro de I/O em português"
                    Expect.equal (File.ReadAllText(target)) "preservar" "Arquivo preservado"

                    let code, _, _ = run [ "--trace-json"; path; path ]
                    Expect.equal code 1 "A fonte não pode ser sobrescrita"
                    Expect.equal (File.ReadAllText(path)) source "Fonte preservada")

            testCase "Exporta o trace disponível após falha em runtime"
            <| fun _ ->
                withScript "imprima(1)\nimprima(1 / 0)\n" (fun path ->
                    let target = Path.ChangeExtension(path, ".json")
                    let code, output, errors = run [ "--trace-json"; target; path ]
                    Expect.equal (code, output) (1, "1" + Environment.NewLine) "Falha mantém as saídas anteriores"
                    Expect.stringContains errors "LAE3001" "Diagnóstico original"
                    Expect.isTrue (File.Exists target) "Trace parcial exportado")
        ]
