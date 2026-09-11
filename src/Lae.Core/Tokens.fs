namespace Lae.Core

open Lae.Core.Diagnostics

module Tokens =

    /// Raw tokens emitted by FsLex (RawLexer.fsl) before the layout filter (Lexer.fs).
    [<RequireQualifiedAccess>]
    type RawToken =
        | Num of value: float * span: SourceSpan
        | String of value: string * span: SourceSpan
        | Ident of name: string * span: SourceSpan
        | Bool of value: bool * span: SourceSpan
        | Null of span: SourceSpan
        // Keywords
        | KwFunc of span: SourceSpan
        | KwEstrutura of span: SourceSpan
        | KwSe of span: SourceSpan
        | KwSenao of span: SourceSpan
        | KwEnquanto of span: SourceSpan
        | KwPara of span: SourceSpan
        | KwEm of span: SourceSpan
        | KwPasso of span: SourceSpan
        | KwRetorna of span: SourceSpan
        | KwConst of span: SourceSpan
        | KwPare of span: SourceSpan
        | KwContinue of span: SourceSpan
        | KwE of span: SourceSpan
        | KwOu of span: SourceSpan
        | KwNega of span: SourceSpan
        // Operators & punctuation
        | Plus of span: SourceSpan
        | Minus of span: SourceSpan
        | Star of span: SourceSpan
        | Slash of span: SourceSpan
        | SlashSlash of span: SourceSpan
        | Percent of span: SourceSpan
        | DotDot of span: SourceSpan
        | Arrow of span: SourceSpan
        | Amp of span: SourceSpan
        | Eq of span: SourceSpan
        | EqEq of span: SourceSpan
        | BangEq of span: SourceSpan
        | Lt of span: SourceSpan
        | LtEq of span: SourceSpan
        | Gt of span: SourceSpan
        | GtEq of span: SourceSpan
        | PlusEq of span: SourceSpan
        | MinusEq of span: SourceSpan
        | StarEq of span: SourceSpan
        | SlashEq of span: SourceSpan
        | SlashSlashEq of span: SourceSpan
        | PercentEq of span: SourceSpan
        | LParen of span: SourceSpan
        | RParen of span: SourceSpan
        | LBracket of span: SourceSpan
        | RBracket of span: SourceSpan
        | Comma of span: SourceSpan
        | Colon of span: SourceSpan
        // Layout & control
        | Newline of span: SourceSpan
        | Eof of span: SourceSpan
        | LexError of diag: Diagnostic

    /// Post-layout token kinds consumed by Parser.fs / Grammar.fsy.
    [<RequireQualifiedAccess>]
    type TokenKind =
        | Num of float
        | String of string
        | Ident of string
        | Bool of bool
        | Null
        // Keywords
        | KwFunc
        | KwEstrutura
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
        // Operators & punctuation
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
        | Comma
        | Colon
        // Layout
        | Newline
        | Indent
        | Dedent
        | Eof

    type Token =
        { Kind: TokenKind
          Span: SourceSpan }
