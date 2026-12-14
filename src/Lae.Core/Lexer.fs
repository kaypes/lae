namespace Lae.Core

open FSharp.Text.Lexing
open Lae.Core.Diagnostics
open Lae.Core.Tokens
open Lae.Core.Internal

module Lexer =

    let private mapRawToken (raw: RawToken) : Result<Token, Diagnostic> =
        match raw with
        | RawToken.LexError diag -> Error diag
        | RawToken.Num (v, sp) -> Ok { Kind = TokenKind.Num v; Span = sp }
        | RawToken.String (v, sp) -> Ok { Kind = TokenKind.String v; Span = sp }
        | RawToken.Ident (n, sp) -> Ok { Kind = TokenKind.Ident n; Span = sp }
        | RawToken.Bool (b, sp) -> Ok { Kind = TokenKind.Bool b; Span = sp }
        | RawToken.Null sp -> Ok { Kind = TokenKind.Null; Span = sp }
        | RawToken.KwFunc sp -> Ok { Kind = TokenKind.KwFunc; Span = sp }
        | RawToken.KwEstrutura sp -> Ok { Kind = TokenKind.KwEstrutura; Span = sp }
        | RawToken.KwSe sp -> Ok { Kind = TokenKind.KwSe; Span = sp }
        | RawToken.KwSenao sp -> Ok { Kind = TokenKind.KwSenao; Span = sp }
        | RawToken.KwEnquanto sp -> Ok { Kind = TokenKind.KwEnquanto; Span = sp }
        | RawToken.KwPara sp -> Ok { Kind = TokenKind.KwPara; Span = sp }
        | RawToken.KwEm sp -> Ok { Kind = TokenKind.KwEm; Span = sp }
        | RawToken.KwPasso sp -> Ok { Kind = TokenKind.KwPasso; Span = sp }
        | RawToken.KwRetorna sp -> Ok { Kind = TokenKind.KwRetorna; Span = sp }
        | RawToken.KwConst sp -> Ok { Kind = TokenKind.KwConst; Span = sp }
        | RawToken.KwPare sp -> Ok { Kind = TokenKind.KwPare; Span = sp }
        | RawToken.KwContinue sp -> Ok { Kind = TokenKind.KwContinue; Span = sp }
        | RawToken.KwE sp -> Ok { Kind = TokenKind.KwE; Span = sp }
        | RawToken.KwOu sp -> Ok { Kind = TokenKind.KwOu; Span = sp }
        | RawToken.KwNega sp -> Ok { Kind = TokenKind.KwNega; Span = sp }
        | RawToken.Plus sp -> Ok { Kind = TokenKind.Plus; Span = sp }
        | RawToken.Minus sp -> Ok { Kind = TokenKind.Minus; Span = sp }
        | RawToken.Star sp -> Ok { Kind = TokenKind.Star; Span = sp }
        | RawToken.Slash sp -> Ok { Kind = TokenKind.Slash; Span = sp }
        | RawToken.SlashSlash sp -> Ok { Kind = TokenKind.SlashSlash; Span = sp }
        | RawToken.Percent sp -> Ok { Kind = TokenKind.Percent; Span = sp }
        | RawToken.DotDot sp -> Ok { Kind = TokenKind.DotDot; Span = sp }
        | RawToken.Arrow sp -> Ok { Kind = TokenKind.Arrow; Span = sp }
        | RawToken.Amp sp -> Ok { Kind = TokenKind.Amp; Span = sp }
        | RawToken.Eq sp -> Ok { Kind = TokenKind.Eq; Span = sp }
        | RawToken.EqEq sp -> Ok { Kind = TokenKind.EqEq; Span = sp }
        | RawToken.BangEq sp -> Ok { Kind = TokenKind.BangEq; Span = sp }
        | RawToken.Lt sp -> Ok { Kind = TokenKind.Lt; Span = sp }
        | RawToken.LtEq sp -> Ok { Kind = TokenKind.LtEq; Span = sp }
        | RawToken.Gt sp -> Ok { Kind = TokenKind.Gt; Span = sp }
        | RawToken.GtEq sp -> Ok { Kind = TokenKind.GtEq; Span = sp }
        | RawToken.PlusEq sp -> Ok { Kind = TokenKind.PlusEq; Span = sp }
        | RawToken.MinusEq sp -> Ok { Kind = TokenKind.MinusEq; Span = sp }
        | RawToken.StarEq sp -> Ok { Kind = TokenKind.StarEq; Span = sp }
        | RawToken.SlashEq sp -> Ok { Kind = TokenKind.SlashEq; Span = sp }
        | RawToken.SlashSlashEq sp -> Ok { Kind = TokenKind.SlashSlashEq; Span = sp }
        | RawToken.PercentEq sp -> Ok { Kind = TokenKind.PercentEq; Span = sp }
        | RawToken.LParen sp -> Ok { Kind = TokenKind.LParen; Span = sp }
        | RawToken.RParen sp -> Ok { Kind = TokenKind.RParen; Span = sp }
        | RawToken.LBracket sp -> Ok { Kind = TokenKind.LBracket; Span = sp }
        | RawToken.RBracket sp -> Ok { Kind = TokenKind.RBracket; Span = sp }
        | RawToken.Comma sp -> Ok { Kind = TokenKind.Comma; Span = sp }
        | RawToken.Colon sp -> Ok { Kind = TokenKind.Colon; Span = sp }
        | RawToken.Newline sp -> Ok { Kind = TokenKind.Newline; Span = sp }
        | RawToken.Eof sp -> Ok { Kind = TokenKind.Eof; Span = sp }

    let private updateBracketDepth depth kind =
        match kind with
        | TokenKind.LParen
        | TokenKind.LBracket -> depth + 1
        | TokenKind.RParen
        | TokenKind.RBracket -> max 0 (depth - 1)
        | _ -> depth

    type ReplLayout =
        private
            { BracketDepth: int
              CommentDepth: int }
        member this.IsContinuing = this.BracketDepth > 0 || this.CommentDepth > 0

    type ReplLine =
        { Layout: ReplLayout
          FirstKind: TokenKind option
          Indentation: int option
          OpensBlock: bool }

    let initialReplLayout = { BracketDepth = 0; CommentDepth = 0 }

    /// Scans one input line using the same lexical rules as file execution.
    let scanReplLine (layout: ReplLayout) (line: string) : ReplLine =
        let lexbuf = LexBuffer<char>.FromString line
        lexbuf.EndPos <- Position.FirstLine ""
        let mutable bracketDepth = layout.BracketDepth
        let mutable commentDepth = 0
        let mutable firstKind = None
        let mutable indentation = None
        let mutable opensBlock = false
        let onUnclosedComment depth = commentDepth <- depth
        let tokenize () = RawLexer.tokenize onUnclosedComment lexbuf
        let mutable raw =
            if layout.CommentDepth > 0 then
                RawLexer.blockComment onUnclosedComment layout.CommentDepth SourceSpan.zero lexbuf
            else
                tokenize ()

        let mutable scanning = true
        while scanning do
            match mapRawToken raw with
            | Ok { Kind = TokenKind.Eof }
            | Ok { Kind = TokenKind.Newline } ->
                scanning <- false
            | Ok tok ->
                if indentation.IsNone then
                    indentation <- Some (tok.Span.StartCol - 1)
                    firstKind <- Some tok.Kind

                bracketDepth <- updateBracketDepth bracketDepth tok.Kind
                opensBlock <- tok.Kind = TokenKind.Colon && bracketDepth = 0
                raw <- tokenize ()
            | Error diag ->
                if commentDepth = 0 then
                    if indentation.IsNone then
                        indentation <- Some (diag.Span.StartCol - 1)
                    opensBlock <- false
                    bracketDepth <- 0

                scanning <- false

        { Layout = { BracketDepth = bracketDepth; CommentDepth = commentDepth }
          FirstKind = firstKind
          Indentation = indentation
          OpensBlock = opensBlock }

    /// Tokenizes lae source fail-fast (D-15) with Python-style offside-rule indentation,
    /// bracket-depth newline suppression, blank/comment line skipping, and EOF dedents.
    let tokenize (source: string) : Result<Token list, Diagnostic> =
        let safeSource = if isNull source then "" else source
        let lexbuf = LexBuffer<char>.FromString safeSource
        lexbuf.EndPos <- Position.FirstLine ""
        let acc = ResizeArray<Token>()
        let mutable indentStack = [ 0 ]
        let mutable bracketDepth = 0
        let mutable atLineStart = true
        let mutable lastWasContent = false
        let mutable firstError: Diagnostic option = None
        let mutable doneLexing = false

        let processIndent (tok: Token) =
            let indent = max 0 (tok.Span.StartCol - 1)
            let current = List.head indentStack
            if indent > current then
                indentStack <- indent :: indentStack
                acc.Add({ Kind = TokenKind.Indent; Span = tok.Span })
            elif indent < current then
                let mutable stack = indentStack
                while (match stack with h :: _ -> h > indent | [] -> false) do
                    stack <- List.tail stack
                    acc.Add({ Kind = TokenKind.Dedent; Span = tok.Span })
                match stack with
                | h :: _ when h = indent ->
                    indentStack <- stack
                | _ ->
                    firstError <-
                        Some (
                            Diagnostic.lexical
                                DiagnosticCodes.InconsistentDedent
                                (sprintf "Indentação inconsistente na coluna %d: não corresponde a nenhum bloco aberto." tok.Span.StartCol)
                                tok.Span
                                (Some "Alinhe esta linha exatamente com um nível de indentação anterior.")
                        )

        while not doneLexing && firstError.IsNone do
            let raw = RawLexer.tokenize ignore lexbuf
            match mapRawToken raw with
            | Error diag ->
                firstError <- Some diag
            | Ok tok ->
                match tok.Kind with
                | TokenKind.Eof ->
                    if lastWasContent then
                        acc.Add({ Kind = TokenKind.Newline; Span = tok.Span })
                        lastWasContent <- false
                    while indentStack.Length > 1 do
                        indentStack <- List.tail indentStack
                        acc.Add({ Kind = TokenKind.Dedent; Span = tok.Span })
                    acc.Add(tok)
                    doneLexing <- true

                | TokenKind.Newline ->
                    if bracketDepth > 0 then
                        // Implicit line continuation inside (...) or [...]
                        ()
                    elif atLineStart then
                        // Blank line or comment-only line: skip without touching indentStack
                        ()
                    else
                        acc.Add(tok)
                        lastWasContent <- false
                        atLineStart <- true

                | _ ->
                    if atLineStart && bracketDepth = 0 then
                        processIndent tok
                        atLineStart <- false

                    if firstError.IsNone then
                        bracketDepth <- updateBracketDepth bracketDepth tok.Kind
                        acc.Add(tok)
                        lastWasContent <- true

        match firstError with
        | Some diag -> Error diag
        | None -> Ok (List.ofSeq acc)
