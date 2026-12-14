namespace Lae.Core

open Lae.Core.Diagnostics

module Tokens =
    [<RequireQualifiedAccess>]
    type TokenKind =
        | Num of float
        | String of string
        | Ident of string
        | Bool of bool
        | Null
        | KwFunc
        | KwRegistro
        | KwSe
        | KwSenao
        | KwEnquanto
        | KwPara
        | KwEm
        | KwPasso
        | KwRetorna
        | KwConst
        | KwPare
        | KwContinue
        | KwE
        | KwOu
        | KwNega
        | Plus
        | Minus
        | Star
        | Slash
        | SlashSlash
        | Percent
        | DotDot
        | Arrow
        | Amp
        | Eq
        | EqEq
        | BangEq
        | Lt
        | LtEq
        | Gt
        | GtEq
        | PlusEq
        | MinusEq
        | StarEq
        | SlashEq
        | SlashSlashEq
        | PercentEq
        | LParen
        | RParen
        | LBracket
        | RBracket
        | LBrace
        | RBrace
        | Comma
        | Colon
        | Newline
        | Indent
        | Dedent
        | Eof

    type Token = { Kind: TokenKind; Span: SourceSpan }

    module internal Vocabulary =
        let words =
            Map.ofList
                [
                    "func", TokenKind.KwFunc
                    "registro", TokenKind.KwRegistro
                    "se", TokenKind.KwSe
                    "senao", TokenKind.KwSenao
                    "enquanto", TokenKind.KwEnquanto
                    "para", TokenKind.KwPara
                    "em", TokenKind.KwEm
                    "passo", TokenKind.KwPasso
                    "retorna", TokenKind.KwRetorna
                    "const", TokenKind.KwConst
                    "pare", TokenKind.KwPare
                    "continue", TokenKind.KwContinue
                    "e", TokenKind.KwE
                    "ou", TokenKind.KwOu
                    "nega", TokenKind.KwNega
                    "verdadeiro", TokenKind.Bool true
                    "falso", TokenKind.Bool false
                    "nulo", TokenKind.Null
                ]

        let symbols =
            Map.ofList
                [
                    "+", TokenKind.Plus
                    "-", TokenKind.Minus
                    "*", TokenKind.Star
                    "/", TokenKind.Slash
                    "//", TokenKind.SlashSlash
                    "%", TokenKind.Percent
                    "..", TokenKind.DotDot
                    "->", TokenKind.Arrow
                    "&", TokenKind.Amp
                    "=", TokenKind.Eq
                    "==", TokenKind.EqEq
                    "!=", TokenKind.BangEq
                    "<", TokenKind.Lt
                    "<=", TokenKind.LtEq
                    ">", TokenKind.Gt
                    ">=", TokenKind.GtEq
                    "+=", TokenKind.PlusEq
                    "-=", TokenKind.MinusEq
                    "*=", TokenKind.StarEq
                    "/=", TokenKind.SlashEq
                    "//=", TokenKind.SlashSlashEq
                    "%=", TokenKind.PercentEq
                    "(", TokenKind.LParen
                    ")", TokenKind.RParen
                    "[", TokenKind.LBracket
                    "]", TokenKind.RBracket
                    "{", TokenKind.LBrace
                    "}", TokenKind.RBrace
                    ",", TokenKind.Comma
                    ":", TokenKind.Colon
                ]

        let private names =
            Seq.append (Map.toSeq words) (Map.toSeq symbols)
            |> Seq.map (fun (text, kind) -> kind, text)
            |> Map.ofSeq

        let describe =
            function
            | TokenKind.Num n -> $"número '%g{n}'"
            | TokenKind.String _ -> "texto"
            | TokenKind.Ident name -> $"identificador '{name}'"
            | TokenKind.Eof -> "fim do arquivo"
            | TokenKind.Newline -> "quebra de linha"
            | TokenKind.Indent -> "início de bloco"
            | TokenKind.Dedent -> "fim de bloco"
            | kind -> $"'{names[kind]}'"

    type internal Scan =
        | Lexeme of Token
        | OpenComment of SourceSpan
        | CloseComment
        | Invalid of Diagnostic
