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

    /// Tokenizes lae source fail-fast (D-15), returning the first lexical Diagnostic on error.
    let tokenize (source: string) : Result<Token list, Diagnostic> =
        let lexbuf = LexBuffer<char>.FromString source
        lexbuf.EndPos <- Position.FirstLine ""
        let acc = ResizeArray<Token>()
        let mutable firstError: Diagnostic option = None
        let mutable doneLexing = false
        let mutable lastWasContent = false

        while not doneLexing && firstError.IsNone do
            let raw = RawLexer.tokenize lexbuf
            match mapRawToken raw with
            | Error diag ->
                firstError <- Some diag
            | Ok tok ->
                match tok.Kind with
                | TokenKind.Eof ->
                    if lastWasContent then
                        acc.Add({ Kind = TokenKind.Newline; Span = tok.Span })
                    acc.Add(tok)
                    doneLexing <- true
                | TokenKind.Newline ->
                    if lastWasContent then
                        acc.Add(tok)
                        lastWasContent <- false
                | _ ->
                    acc.Add(tok)
                    lastWasContent <- true

        match firstError with
        | Some diag -> Error diag
        | None -> Ok (List.ofSeq acc)
