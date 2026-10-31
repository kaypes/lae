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
type private Argument =
    | [<MainCommand; Unique>] Arquivo of string
    | [<Unique>] Ajuda
    | [<Unique>] Repl
    | [<Unique>] Metricas
    | [<Unique>] Trace
    | [<Unique>] Trace_Json of string
    | [<Unique>] Max_Passos of string

    interface IArgParserTemplate with
        member option.Usage =
            match option with
            | Arquivo _ -> "Arquivo da linguagem com a extensão .lae."
            | Ajuda -> "Mostra as opções de uso."
            | Repl -> "Abre o interpretador interativo."
            | Metricas -> "Exibe os custos de DSA."
            | Trace -> "Exibe o rastreamento em texto."
            | Trace_Json _ -> "Salva o rastreamento em um arquivo novo."
            | Max_Passos _ -> "Define o limite de passos."

let private usage =
    """Uso: lae [opções] <arquivo.lae>
     lae [--repl] [--max-passos <inteiro>]

  --ajuda                Mostra esta ajuda
  --repl                 Inicia o interpretador interativo
  --max-passos <limite>  Limita os passos de execução
  --metricas             Mostra os custos de DSA em stderr
  --trace                Mostra o rastreamento em stderr
  --trace-json <caminho> Grava o rastreamento em um novo arquivo

Exemplo: lae --metricas exemplo_completo.lae"""

let private report (message: string) =
    let safe =
        message.Replace("\r\n", "\n")
        |> String.map (fun character ->
            match character with
            | '\n'
            | '\t' -> character
            | value when Char.IsControl value -> '�'
            | value -> value)

    if
        Console.IsErrorRedirected
        || Environment.GetEnvironmentVariable("NO_COLOR") <> null
    then
        Console.Error.WriteLine safe
    else
        let ansi =
            AnsiConsole.Create(AnsiConsoleSettings(Out = AnsiConsoleOutput(Console.Error)))

        ansi.Write(Text(safe, Style(Color.Red)))
        Console.Error.WriteLine()

let private misuse message =
    report $"Erro de uso. {message}\nConsulte lae --ajuda."
    2

let private limits =
    function
    | None -> Ok ExecutionLimits.defaultLimits
    | Some(text: string) ->
        match Int32.TryParse(text, NumberStyles.None, CultureInfo.InvariantCulture) with
        | true, value when value > 0 ->
            Ok
                { ExecutionLimits.defaultLimits with
                    MaxSteps = Some value
                }
        | _ -> Error "Informe um inteiro positivo em --max-passos."

let private displayMetrics (metrics: DsaMetrics) =
    Console.Error.WriteLine "Métricas de DSA"

    let counters =
        [
            "Operações", metrics.TotalOperations
            "Comparações", metrics.Comparisons
            "Alocações", metrics.Allocations
            "Escritas", metrics.Writes
            "Chamadas", metrics.Calls
            "Desreferências", metrics.PointerDereferences
            "Acessos por índice", metrics.VectorIndexOps
            "Consultas de tamanho", metrics.VectorLengthOps
            "Adições", metrics.VectorAppendOps
            "Inserções", metrics.VectorInsertOps
            "Remoções", metrics.VectorRemoveOps
            "Deslocamentos", metrics.VectorShifts
            "Buscas de pertinência", metrics.MembershipScans
            "Elementos examinados", metrics.MembershipProbes
        ]

    for label, count in counters do
        Console.Error.WriteLine $"{label}: {count}"

let private displayTrace (session: ExecutionSession) =
    for snapshot in session.History do
        let status =
            match snapshot.Status with
            | Machine.ExecutionStatus.Ready -> "pronto"
            | Machine.ExecutionStatus.Running -> "em execução"
            | Machine.ExecutionStatus.Paused -> "pausado"
            | Machine.ExecutionStatus.Completed -> "concluído"
            | Machine.ExecutionStatus.Faulted _ -> "falhou"

        Console.Error.WriteLine $"Passo {snapshot.StepIndex} | linha {snapshot.CurrentSpan.StartLine} | {status}"

let private io action fallback =
    try
        Ok(action ())
    with
    | :? IOException
    | :? UnauthorizedAccessException
    | :? ArgumentException -> Error fallback

let private exportJson path (session: ExecutionSession) =
    let write () =
        let json = session.ExportTraceJson(true)
        use stream = new FileStream(path, FileMode.CreateNew)
        use writer = new StreamWriter(stream, UTF8Encoding(false))
        writer.Write json

    match
        io write $"Não foi possível gravar o rastreamento em '{path}'. Confira o caminho e se o arquivo já existe."
    with
    | Ok() -> true
    | Error message ->
        report message
        false

let private runFile options path limits =
    let source =
        io (fun () -> File.ReadAllText path) $"Não foi possível ler '{path}'. Confira o caminho e as permissões."

    let arguments: ParseResults<Argument> = options
    let json = arguments.TryGetResult Trace_Json
    let printTrace = arguments.Contains Trace

    match source with
    | Error message ->
        report message
        1
    | Ok text ->
        let trace =
            if json.IsSome || printTrace then
                TraceOptions.defaults
            else
                TraceOptions.disabled

        let settings: Api.ExecutionOptions =
            {
                OutputSink = Some Console.WriteLine
                Limits = limits
                Trace = trace
            }

        match Api.LaeEngine.createSessionWithOptions text settings with
        | Error error ->
            report (LaeEngine.FormatDiagnostic(text, error))
            1
        | Ok session ->
            match session.RunToEnd() with
            | Machine.Failed(error, _) -> report (LaeEngine.FormatDiagnostic(text, error))
            | _ when not session.IsCompleted -> report "A execução foi interrompida."
            | _ -> ()

            if arguments.Contains Metricas then
                displayMetrics session.DsaMetrics

            if printTrace then
                displayTrace session

            match session.TraceStatus with
            | Truncated(limit, dropped) -> report $"Trace truncado. Limite de {limit} snapshots, {dropped} descartados."
            | _ -> ()

            let exported =
                json |> Option.forall (fun destination -> exportJson destination session)

            if session.IsCompleted && exported then 0 else 1

[<EntryPoint>]
let main args =
    let parser = ArgumentParser.Create<Argument>(programName = "lae")

    try
        let options = parser.ParseCommandLine args

        if options.Contains Ajuda then
            Console.WriteLine usage
            0
        else
            match limits (options.TryGetResult Max_Passos), options.TryGetResult Arquivo with
            | Error message, _ -> misuse message
            | Ok _, Some _ when options.Contains Repl -> misuse "Use --repl sem indicar um arquivo."
            | Ok _, Some path when
                not (String.Equals(Path.GetExtension path, ".lae", StringComparison.OrdinalIgnoreCase))
                ->
                misuse "Informe um arquivo com extensão .lae."
            | Ok config, Some path -> runFile options path config
            | Ok _, None when
                options.Contains Metricas
                || options.Contains Trace
                || options.Contains Trace_Json
                ->
                misuse "Métricas e rastreamento exigem um arquivo .lae."
            | Ok config, None ->
                Repl.run config report
                0
    with :? ArguParseException ->
        misuse "Confira as opções e os argumentos informados."
