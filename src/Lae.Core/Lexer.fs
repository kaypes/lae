namespace Lae.Core

open FSharp.Text.Lexing
open Lae.Core.Diagnostics
open Lae.Core.Tokens
open Lae.Core.Internal

module Lexer =
    type private TokenReader(source: string, startingDepth: int) =
        let input = LexBuffer<char>.FromString source
        let mutable depth = startingDepth
        let mutable opening = SourceSpan.zero

        do input.EndPos <- Position.FirstLine ""

        member _.CommentDepth = depth
        member _.CommentStart = opening

        member _.Next() =
            let rec advance () =
                let item =
                    if depth = 0 then
                        Scanner.code input
                    else
                        Scanner.comment input

                match item with
                | OpenComment location ->
                    if depth = 0 then
                        opening <- location

                    depth <- depth + 1
                    advance ()
                | CloseComment ->
                    depth <- depth - 1
                    advance ()
                | Lexeme token -> Ok token
                | Invalid error -> Error error

            advance ()

    let private updateDepth depth =
        function
        | TokenKind.LParen
        | TokenKind.LBracket -> depth + 1
        | TokenKind.RParen
        | TokenKind.RBracket -> max 0 (depth - 1)
        | _ -> depth

    let tokenize source =
        let scanner = TokenReader(Option.ofObj source |> Option.defaultValue "", 0)
        let output = ResizeArray<Token>()
        let mutable margins = [ 0 ]
        let mutable braceMargins: int list = []
        let mutable delimiters = 0
        let mutable atMargin = true
        let mutable finished = false
        let mutable error = None

        let emit kind location =
            output.Add { Kind = kind; Span = location }

        let dedent column location =
            while margins.Head > column do
                margins <- margins.Tail
                emit TokenKind.Dedent location

        while not finished && error.IsNone do
            match scanner.Next() with
            | Error diagnostic -> error <- Some diagnostic
            | Ok token ->
                match token.Kind with
                | TokenKind.Eof ->
                    if scanner.CommentDepth > 0 then
                        error <-
                            Diagnostic.lexical
                                DiagnosticCodes.UnclosedBlockComment
                                "Comentário de bloco não foi fechado."
                                scanner.CommentStart
                                (Some "Feche cada '#[[' com ']]'.")
                            |> Some
                    else
                        if not atMargin then
                            emit TokenKind.Newline token.Span

                        dedent 0 token.Span
                        output.Add token
                        finished <- true
                | TokenKind.Newline ->
                    if delimiters = 0 && not atMargin then
                        output.Add token
                        atMargin <- true
                | kind ->
                    if atMargin then
                        let column = token.Span.StartCol - 1

                        if column > margins.Head then
                            margins <- column :: margins
                            emit TokenKind.Indent token.Span
                        else
                            dedent column token.Span

                            if column <> margins.Head then
                                error <-
                                    Diagnostic.lexical
                                        DiagnosticCodes.InconsistentDedent
                                        "Indentação não corresponde a um bloco aberto."
                                        token.Span
                                        (Some "Alinhe com a margem de um bloco existente.")
                                    |> Some

                        atMargin <- false

                    delimiters <- updateDepth delimiters kind

                    match kind with
                    | TokenKind.LBrace -> braceMargins <- margins.Head :: braceMargins
                    | TokenKind.RBrace ->
                        match braceMargins with
                        | target :: rest ->
                            braceMargins <- rest
                            dedent target token.Span
                        | [] -> ()
                    | _ -> ()

                    output.Add token

        match error with
        | Some diagnostic -> Error diagnostic
        | None -> Ok(List.ofSeq output)

    type ReplLayout =
        private
            {
                Comments: int
                Delimiters: int
                Braces: int
            }

        member this.IsContinuing =
            this.Comments <> 0 || this.Delimiters <> 0 || this.Braces <> 0

    type ReplLine =
        {
            Layout: ReplLayout
            FirstToken: Token option
            ContentColumn: int option
            OpensBlock: bool
            OpensBrace: bool
        }

    let initialReplLayout = { Comments = 0; Delimiters = 0; Braces = 0 }

    let scanReplLine layout line =
        let scanner = TokenReader(line, layout.Comments)
        let mutable delimiters = layout.Delimiters
        let mutable braces = layout.Braces
        let mutable first = None
        let mutable column = None
        let mutable opensBlock = false
        let mutable opensBrace = false
        let mutable doneLine = false

        while not doneLine do
            match scanner.Next() with
            | Ok { Kind = TokenKind.Eof }
            | Ok { Kind = TokenKind.Newline } -> doneLine <- true
            | Ok token ->
                if first.IsNone then
                    first <- Some token
                    column <- Some(token.Span.StartCol - 1)

                delimiters <- updateDepth delimiters token.Kind

                match token.Kind with
                | TokenKind.LBrace -> braces <- braces + 1
                | TokenKind.RBrace -> braces <- max 0 (braces - 1)
                | _ -> ()

                opensBlock <- token.Kind = TokenKind.Colon && delimiters = 0
                opensBrace <- token.Kind = TokenKind.LBrace && delimiters = 0
            | Error diagnostic ->
                if column.IsNone then
                    column <- Some(diagnostic.Span.StartCol - 1)

                delimiters <- 0
                braces <- 0
                opensBlock <- false
                opensBrace <- false
                doneLine <- true

        {
            Layout =
                {
                    Comments = scanner.CommentDepth
                    Delimiters = delimiters
                    Braces = braces
                }
            FirstToken = first
            ContentColumn = column
            OpensBlock = opensBlock
            OpensBrace = opensBrace
        }
