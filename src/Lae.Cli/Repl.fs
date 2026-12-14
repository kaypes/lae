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
open Lae.Core.Tokens

let private redirected dispatch =
    let buffer = StringBuilder()
    let mutable layout = Lexer.initialReplLayout
    let mutable block = false
    let mutable indentation = -1
    let mutable conditional = false

    let submit () =
        let text = buffer.ToString()
        buffer.Clear() |> ignore
        layout <- Lexer.initialReplLayout
        block <- false
        indentation <- -1
        conditional <- false
        dispatch CancellationToken.None text

    let rec readLine (line: string) =
        let info = Lexer.scanReplLine layout line
        let atMargin =
            info.Indentation |> Option.exists (fun column -> column <= indentation)
        let followsConditional =
            conditional && info.Indentation = Some indentation && info.FirstKind = Some TokenKind.KwSenao

        if not layout.IsContinuing && block && String.IsNullOrWhiteSpace(line) then
            submit ()
        elif not layout.IsContinuing && block && atMargin && not followsConditional then
            submit () && readLine line
        elif buffer.Length = 0 && line.StartsWith(":", StringComparison.Ordinal) then
            dispatch CancellationToken.None line
        else
            match info.Indentation with
            | Some column when indentation < 0 ->
                indentation <- column
                conditional <- info.FirstKind = Some TokenKind.KwSe
            | _ -> ()

            buffer.AppendLine(line) |> ignore
            layout <- info.Layout
            block <- block || info.OpensBlock
            if block || layout.IsContinuing then true else submit ()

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
        |> Seq.fold (fun state line -> (Lexer.scanReplLine state (line.TrimEnd('\r'))).Layout) Lexer.initialReplLayout

    let line = lines[lines.Length - 1].TrimEnd('\r')
    line, Lexer.scanReplLine layout line

type private ReplCallbacks() =
    inherit PromptCallbacks()

    override _.TransformKeyPressAsync(text, caret, keyPress, _) =
        let key = keyPress.ConsoleKeyInfo
        if key.Key = ConsoleKey.Enter && key.Modifiers = enum<ConsoleModifiers> 0 && caret = text.Length then
            let _, info = promptLine text
            if info.Layout.IsContinuing || info.OpensBlock then
                Task.FromResult(KeyPress(ConsoleKeyInfo('\r', ConsoleKey.Enter, true, false, false)))
            else
                Task.FromResult(keyPress)
        else
            Task.FromResult(keyPress)

    override _.FormatInput(text, caret, keyPress, _) =
        let key = keyPress.ConsoleKeyInfo
        if key.Key = ConsoleKey.Enter && caret > 0 && text[caret - 1] = '\n' then
            let previous, info = promptLine (text.Substring(0, caret - 1))
            let indentation = previous.Length - previous.TrimStart(' ').Length
            let spaces = String(' ', indentation + if info.OpensBlock then 4 else 0)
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
