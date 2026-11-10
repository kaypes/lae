module Lae.Cli.Repl

open System
open System.Text
open System.Threading
open System.Threading.Tasks
open PrettyPrompt
open PrettyPrompt.Consoles
open PrettyPrompt.Highlighting
open Lae.Core
open Lae.Core.Snapshot

type private Layout =
    { Brackets: int
      Comments: int }

let private initialLayout = { Brackets = 0; Comments = 0 }

let private continuing layout = layout.Brackets > 0 || layout.Comments > 0

// Track submission boundaries. The core still parses and diagnoses the full source.
let private scanLine layout (line: string) =
    let mutable layout = layout
    let mutable first = -1
    let mutable colon = false
    let mutable index = 0
    let starts (prefix: string) =
        line.AsSpan(index).StartsWith(prefix.AsSpan(), StringComparison.Ordinal)

    while index < line.Length do
        if starts "#[[" then
            layout <- { layout with Comments = layout.Comments + 1 }
            index <- index + 3
        elif layout.Comments > 0 then
            if starts "]]" then
                layout <- { layout with Comments = layout.Comments - 1 }
                index <- index + 2
            else
                index <- index + 1
        else
            match line[index] with
            | ' ' -> index <- index + 1
            | '#' -> index <- line.Length
            | token ->
                if first < 0 then first <- index
                colon <- token = ':' && layout.Brackets = 0
                index <- index + 1
                match token with
                | '(' | '[' -> layout <- { layout with Brackets = layout.Brackets + 1 }
                | ')' | ']' -> layout <- { layout with Brackets = max 0 (layout.Brackets - 1) }
                | '"' ->
                    let mutable closed = false
                    while index < line.Length && not closed do
                        match line[index] with
                        | '\\' -> index <- index + 2
                        | '"' ->
                            closed <- true
                            index <- index + 1
                        | _ -> index <- index + 1
                | _ -> ()

    layout, first, colon

let private startsKeyword (keyword: string) (line: string) =
    let code = line.TrimStart(' ')
    code.StartsWith(keyword, StringComparison.Ordinal)
    && (code.Length = keyword.Length || Char.IsWhiteSpace(code[keyword.Length])
        || code[keyword.Length] = ':' || code[keyword.Length] = '(' || code[keyword.Length] = '#')

let private redirected dispatch =
    let buffer = StringBuilder()
    let mutable layout = initialLayout
    let mutable block = false
    let mutable indentation = -1
    let mutable conditional = false

    let submit () =
        let text = buffer.ToString()
        buffer.Clear() |> ignore
        layout <- initialLayout
        block <- false
        indentation <- -1
        conditional <- false
        dispatch CancellationToken.None text

    let rec readLine (line: string) =
        let nextLayout, first, colon = scanLine layout line
        if not (continuing layout) && block && String.IsNullOrWhiteSpace(line) then
            submit ()
        elif not (continuing layout) && block && first >= 0 && first <= indentation
             && not (conditional && first = indentation && startsKeyword "senao" line) then
            submit () && readLine line
        elif buffer.Length = 0 && line.StartsWith(":", StringComparison.Ordinal) then
            dispatch CancellationToken.None line
        else
            if first >= 0 && indentation < 0 then
                indentation <- first
                conditional <- startsKeyword "se" (line.Substring(first))

            buffer.AppendLine(line) |> ignore
            layout <- nextLayout
            block <- block || colon
            if block || continuing layout then true else submit ()

    let mutable active = true
    while active do
        match Console.In.ReadLine() with
        | null ->
            if buffer.Length > 0 then submit () |> ignore
            active <- false
        | line -> active <- readLine line

let private promptLine (text: string) =
    let lines = text.Split('\n')
    let layout =
        lines
        |> Seq.take (lines.Length - 1)
        |> Seq.fold (fun state line -> let next, _, _ = scanLine state (line.TrimEnd('\r')) in next) initialLayout

    let line = lines[lines.Length - 1].TrimEnd('\r')
    let next, _, colon = scanLine layout line
    line, next, colon

type private ReplCallbacks() =
    inherit PromptCallbacks()

    override _.TransformKeyPressAsync(text, caret, keyPress, _) =
        let key = keyPress.ConsoleKeyInfo
        if key.Key = ConsoleKey.Enter && key.Modifiers = enum<ConsoleModifiers> 0 && caret = text.Length then
            let _, layout, colon = promptLine text
            if continuing layout || colon then
                Task.FromResult(KeyPress(ConsoleKeyInfo('\r', ConsoleKey.Enter, true, false, false)))
            else
                Task.FromResult(keyPress)
        else
            Task.FromResult(keyPress)

    override _.FormatInput(text, caret, keyPress, _) =
        let key = keyPress.ConsoleKeyInfo
        if key.Key = ConsoleKey.Enter && caret > 0 && text[caret - 1] = '\n' then
            let previous, _, colon = promptLine (text.Substring(0, caret - 1))
            let indentation = previous.Length - previous.TrimStart(' ').Length
            let spaces = String(' ', indentation + if colon then 4 else 0)
            Task.FromResult(struct (text.Insert(caret, spaces), caret + spaces.Length))
        else
            Task.FromResult(struct (text, caret))

let private help =
    """Comandos do REPL
  :ajuda   Mostra esta ajuda
  :vars    Lista as variáveis
  :limpar  Reinicia a sessão
  :sair    Encerra o REPL

No terminal, Enter continua após ':' ou dentro de parênteses e colchetes.
Use Shift+Enter para inserir outra linha e Enter para avaliar o bloco.
Na entrada redirecionada, uma linha vazia, o retorno à margem ou o fim da entrada conclui o bloco."""

let run limits reportError =
    let session =
        Api.LaeEngine.createReplWithOptions
            { Limits = limits
              Trace = TraceOptions.disabled
              OutputSink = Some (fun line -> Console.WriteLine(line)) }

    let dispatch (token: CancellationToken) (text: string) =
        let command = text.Trim()
        match command with
        | "" -> true
        | ":sair" -> false
        | ":ajuda" ->
            Console.WriteLine(help)
            true
        | ":vars" ->
            let variables = session.GetVariables()
            if variables.Count = 0 then Console.WriteLine("Nenhuma variável.")
            for variable in variables do
                Console.WriteLine($"{variable.Name} = {variable.FormattedValue}")
            true
        | ":limpar" ->
            session.Reset()
            Console.WriteLine("Sessão limpa.")
            true
        | _ when command.StartsWith(":", StringComparison.Ordinal) && not (command.Contains '\n') ->
            reportError "Comando desconhecido. Consulte :ajuda."
            true
        | _ ->
            match session.Evaluate(text, token) with
            | Error diagnostic -> reportError (LaeEngine.FormatDiagnostic(text, diagnostic))
            | Ok result ->
                if result.HasValue && (result.Output.Count = 0 || result.FormattedValue <> "nulo") then
                    Console.WriteLine(result.FormattedValue)
            true

    if Console.IsInputRedirected || Console.IsOutputRedirected then
        redirected dispatch
    else
        let configuration = PromptConfiguration()
        configuration.Prompt <- FormattedString("lae> ")
        let prompt = new Prompt(callbacks = ReplCallbacks(), configuration = configuration)
        try
            let mutable active = true
            while active do
                let result = prompt.ReadLineAsync().GetAwaiter().GetResult()
                if result.IsSuccess then
                    active <- dispatch result.CancellationToken result.Text
        finally
            (prompt :> IAsyncDisposable).DisposeAsync().AsTask().GetAwaiter().GetResult()
    0
