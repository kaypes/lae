module Lae.Cli.Program

open System
open System.Globalization
open System.IO
open System.Text
open Argu
open Spectre.Console
open Lae.Core
open Lae.Core.Metrics
open Lae.Core.Snapshot

[<DisableHelpFlags>]
type private Arguments =
    | [<MainCommand; Unique>] Arquivo of caminho: string
    | [<Unique>] Ajuda
    | [<Unique>] Repl
    | [<Unique>] Max_Passos of inteiro: string
    | [<Unique>] Metricas
    | [<Unique>] Trace
    | [<Unique>] Trace_Json of destino: string
    interface IArgParserTemplate with
        member arg.Usage =
            match arg with
            | Arquivo _ -> "Arquivo .lae a executar."
            | Ajuda -> "Mostra esta ajuda."
            | Repl -> "Abre o REPL interativo."
            | Max_Passos _ -> "Limita o número de passos de execução."
            | Metricas -> "Mostra as métricas de DSA."
            | Trace -> "Mostra os passos do rastreamento."
            | Trace_Json _ -> "Grava o rastreamento em um novo arquivo JSON."

let private help =
    """Uso: lae [opções] <arquivo.lae>
     lae [--repl] [--max-passos <inteiro>]

  --ajuda                  Mostra esta ajuda
  --repl                   Abre o REPL interativo
  --max-passos <inteiro>   Limita os passos (inteiro positivo)
  --metricas               Mostra as métricas de DSA em stderr
  --trace                  Mostra passos, linhas e estados em stderr
  --trace-json <destino>   Grava em um novo arquivo JSON

Exemplo: lae --metricas exemplo_completo.lae"""

let private usageError message =
    Console.Error.WriteLine("Erro de uso. " + message)
    Console.Error.WriteLine("Consulte lae --ajuda.")
    2

let private reportError (message: string) =
    let message =
        message.Replace("\r\n", "\n").ToCharArray()
        |> Array.map (fun ch -> if Char.IsControl(ch) && ch <> '\n' && ch <> '\t' then '�' else ch)
        |> String

    if Console.IsErrorRedirected || not (isNull (Environment.GetEnvironmentVariable("NO_COLOR"))) then
        Console.Error.WriteLine(message)
    else
        let console = AnsiConsole.Create(AnsiConsoleSettings(Out = AnsiConsoleOutput(Console.Error)))
        console.Write(Text(message, Style(Color.Red)))
        Console.Error.WriteLine()

let private readLimits (arguments: ParseResults<Arguments>) =
    match arguments.TryGetResult Max_Passos with
    | None -> Ok ExecutionLimits.defaultLimits
    | Some raw ->
        match Int32.TryParse(raw, NumberStyles.None, CultureInfo.InvariantCulture) with
        | true, steps when steps > 0 ->
            Ok { ExecutionLimits.defaultLimits with MaxSteps = Some steps }
        | _ -> Error "Informe um inteiro positivo em --max-passos."

let private writeMetrics (metrics: DsaMetrics) =
    Console.Error.WriteLine(
        $"Métricas de DSA\nOperações: {metrics.TotalOperations}\nComparações: {metrics.Comparisons}\nAlocações: {metrics.Allocations}\nEscritas: {metrics.Writes}\nChamadas: {metrics.Calls}\nDesreferências: {metrics.PointerDereferences}\nAcessos por índice: {metrics.VectorIndexOps}\nConsultas de tamanho: {metrics.VectorLengthOps}\nAdições: {metrics.VectorAppendOps}\nInserções: {metrics.VectorInsertOps}\nRemoções: {metrics.VectorRemoveOps}\nDeslocamentos: {metrics.VectorShifts}\nBuscas de pertinência: {metrics.MembershipScans}\nElementos examinados: {metrics.MembershipProbes}")

let private writeTrace (session: ExecutionSession) =
    for snapshot in session.History do
        let status =
            match snapshot.Status with
            | Machine.ExecutionStatus.Ready -> "pronto"
            | Machine.ExecutionStatus.Running -> "em execução"
            | Machine.ExecutionStatus.Paused -> "pausado"
            | Machine.ExecutionStatus.Completed -> "concluído"
            | Machine.ExecutionStatus.Faulted _ -> "falhou"

        Console.Error.WriteLine($"Passo {snapshot.StepIndex} | linha {snapshot.CurrentSpan.StartLine} | {status}")

let private writeTraceFile (path: string) (session: ExecutionSession) =
    let json = session.ExportTraceJson(true)
    try
        use stream = new FileStream(path, FileMode.CreateNew, FileAccess.Write, FileShare.None)
        use writer = new StreamWriter(stream, UTF8Encoding(false))
        writer.Write(json)
        true
    with
    | :? IOException
    | :? UnauthorizedAccessException
    | :? ArgumentException ->
        reportError $"Não foi possível gravar o trace em '{path}'. Verifique o caminho, as permissões e se o arquivo já existe."
        false

let private executeFile (path: string) limits (arguments: ParseResults<Arguments>) =
    let source =
        try Ok (File.ReadAllText(path))
        with
        | :? IOException
        | :? UnauthorizedAccessException
        | :? ArgumentException ->
            Error $"Não foi possível ler o arquivo '{path}'. Verifique o caminho e as permissões."

    match source with
    | Error message ->
        reportError message
        1
    | Ok source ->
        let jsonPath = arguments.TryGetResult Trace_Json
        let textTrace = arguments.Contains Trace
        let trace = if textTrace || jsonPath.IsSome then TraceOptions.defaults else TraceOptions.disabled
        let options: Api.ExecutionOptions =
            { Limits = limits
              Trace = trace
              OutputSink = Some (fun line -> Console.WriteLine(line)) }

        match Api.LaeEngine.createSessionWithOptions source options with
        | Error diagnostic ->
            reportError (LaeEngine.FormatDiagnostic(source, diagnostic))
            1
        | Ok session ->
            session.RunToEnd() |> ignore

            match session.TryGetFault() with
            | true, diagnostic -> reportError (LaeEngine.FormatDiagnostic(source, diagnostic))
            | false, _ when not session.IsCompleted -> reportError "A execução foi interrompida."
            | _ -> ()

            if arguments.Contains Metricas then writeMetrics session.DsaMetrics
            if textTrace then writeTrace session

            match session.TraceStatus with
            | TraceStatus.Truncated (maximum, dropped) ->
                Console.Error.WriteLine($"Trace truncado. Limite de {maximum} snapshots, {dropped} descartados.")
            | _ -> ()

            let exported = jsonPath |> Option.forall (fun target -> writeTraceFile target session)
            if session.IsCompleted && exported then 0 else 1

[<EntryPoint>]
let main args =
    let parser = ArgumentParser.Create<Arguments>(programName = "lae")
    try
        let arguments = parser.ParseCommandLine(args)
        if arguments.Contains Ajuda then
            Console.WriteLine(help)
            0
        else
            match readLimits arguments, arguments.TryGetResult Arquivo with
            | Error message, _ -> usageError message
            | Ok _, Some path when path.StartsWith("--", StringComparison.Ordinal) || not (String.Equals(Path.GetExtension(path), ".lae", StringComparison.OrdinalIgnoreCase)) ->
                usageError "Informe um arquivo com extensão .lae."
            | Ok _, Some _ when arguments.Contains Arguments.Repl ->
                usageError "Use --repl sem indicar um arquivo."
            | Ok limits, Some path -> executeFile path limits arguments
            | Ok _, None when arguments.Contains Metricas || arguments.Contains Trace || arguments.Contains Trace_Json ->
                usageError "As opções de métricas e trace exigem um arquivo .lae."
            | Ok limits, None -> Repl.run limits reportError
    with :? ArguParseException ->
        usageError "Confira as opções e os argumentos informados."
