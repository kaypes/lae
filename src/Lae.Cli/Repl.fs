module Lae.Cli.Repl

open System
open System.Text
open System.Threading
open System.Threading.Tasks
open PrettyPrompt
open PrettyPrompt.Consoles
open PrettyPrompt.Highlighting
open Lae.Core
open Lae.Core.Tokens

let private controls =
    """Comandos do REPL
  :ajuda   Mostra os comandos
  :vars    Lista as variáveis
  :limpar  Reinicia a sessão
  :sair    Encerra a sessão (ou Ctrl+C)

Enter continua após ':', '{' ou dentro de um delimitador aberto.
Shift+Enter adiciona uma linha. Enter avalia o trecho completo.
Com entrada redirecionada, uma linha vazia, o retorno à margem ou o fim da entrada conclui o bloco."""

let private tokenKind (line: Lexer.ReplLine) = line.FirstToken |> Option.map _.Kind

let private readPipe (dispatch: CancellationToken -> string -> bool) =
    let source = StringBuilder()
    let mutable layout = Lexer.initialReplLayout
    let mutable block = false
    let mutable header = None
    let mutable running = true

    let submit () =
        let text = source.ToString()
        source.Clear() |> ignore
        layout <- Lexer.initialReplLayout
        block <- false
        header <- None
        running <- dispatch CancellationToken.None text

    let rec append (text: string) =
        let info = Lexer.scanReplLine layout text

        let closesBlock =
            if layout.IsContinuing || not block then
                false
            elif String.IsNullOrWhiteSpace text then
                true
            else
                match header, info.ContentColumn with
                | Some(margin, kind), Some column when column <= margin ->
                    not (
                        column = margin
                        && kind = Some TokenKind.KwSe
                        && tokenKind info = Some TokenKind.KwSenao
                    )
                | _ -> false

        if closesBlock then
            submit ()

            if running && not (String.IsNullOrWhiteSpace text) then
                append text
        elif source.Length = 0 && text.StartsWith(':') then
            running <- dispatch CancellationToken.None text
        else
            if header.IsNone then
                header <- info.ContentColumn |> Option.map (fun margin -> margin, tokenKind info)

            source.AppendLine(text) |> ignore
            layout <- info.Layout
            block <- block || info.OpensBlock

            if not block && not layout.IsContinuing then
                submit ()

    while running do
        match Console.ReadLine() with
        | null ->
            if source.Length > 0 then
                submit ()

            running <- false
        | line -> append line

let private analyze (text: string) =
    let lines = text.ReplaceLineEndings("\n").Split('\n')
    let last = lines.Length - 1
    let mutable layout = Lexer.initialReplLayout

    for index in 0 .. last - 1 do
        layout <- (Lexer.scanReplLine layout lines[index]).Layout

    lines[last], Lexer.scanReplLine layout lines[last]

type private MultilineInput() =
    inherit PromptCallbacks()

    override _.TransformKeyPressAsync(text, caret, input, _) =
        let key = input.ConsoleKeyInfo

        if key.Key = ConsoleKey.Enter && key.Modifiers = enum 0 && caret = text.Length then
            let _, status = analyze text

            if status.Layout.IsContinuing || status.OpensBlock then
                KeyPress(ConsoleKeyInfo('\r', ConsoleKey.Enter, true, false, false))
            else
                input
        else
            input
        |> Task.FromResult

    override _.FormatInput(text, caret, input, _) =
        if
            input.ConsoleKeyInfo.Key = ConsoleKey.Enter
            && caret > 0
            && text[caret - 1] = '\n'
        then
            let previous, status = analyze (text.Substring(0, caret - 1))
            let baseIndent = previous.Length - previous.TrimStart(' ').Length
            let indent = baseIndent + if status.OpensBlock || status.OpensBrace then 4 else 0
            Task.FromResult(struct (text.Insert(caret, String(' ', indent)), caret + indent))
        else
            Task.FromResult(struct (text, caret))

let private terminal dispatch =
    let configuration = PromptConfiguration()
    configuration.Prompt <- FormattedString("lae> ")
    let prompt = new Prompt(callbacks = MultilineInput(), configuration = configuration)

    try
        let mutable running = true

        while running do
            let line = prompt.ReadLineAsync().GetAwaiter().GetResult()

            if line.IsSuccess then
                running <- dispatch line.CancellationToken line.Text
            else
                running <- false
    finally
        (prompt :> IAsyncDisposable).DisposeAsync().AsTask().GetAwaiter().GetResult()

let run limits report =
    let session = LaeEngine.CreateRepl(Action<string>(Console.WriteLine), limits)

    let dispatch token (source: string) =
        match source.Trim() with
        | ":sair" -> false
        | command ->
            match command with
            | "" -> ()
            | ":ajuda" -> Console.WriteLine controls
            | ":limpar" ->
                session.Reset()
                Console.WriteLine "Sessão limpa."
            | ":vars" ->
                let variables = session.GetVariables()

                if variables.Count = 0 then
                    Console.WriteLine "Nenhuma variável."

                for variable in variables do
                    Console.WriteLine $"{variable.Name} = {variable.FormattedValue}"
            | text when text.StartsWith(':') && not (text.Contains '\n') ->
                report "Comando desconhecido. Consulte :ajuda."
            | _ ->
                match session.Evaluate(source, token) with
                | Ok result when result.HasValue && (result.FormattedValue <> "nulo" || result.Output.Count = 0) ->
                    Console.WriteLine result.FormattedValue
                | Ok _ -> ()
                | Error error -> report (LaeEngine.FormatDiagnostic(source, error))

            true

    if Console.IsInputRedirected || Console.IsOutputRedirected then
        readPipe dispatch
    else
        terminal dispatch
