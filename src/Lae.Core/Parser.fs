namespace Lae.Core

open FSharp.Text.Lexing
open Lae.Core.Diagnostics
open Lae.Core.Tokens
open Lae.Core.Internal

module Parser =
    let private generated =
        function
        | TokenKind.Num value -> Syntax.NUM value
        | TokenKind.Bool value -> Syntax.BOOL value
        | TokenKind.String value -> Syntax.STRING value
        | TokenKind.Ident value -> Syntax.IDENT value
        | TokenKind.KwFunc -> Syntax.FUNC
        | TokenKind.KwRegistro -> Syntax.REGISTRO
        | TokenKind.KwSe -> Syntax.SE
        | TokenKind.KwSenao -> Syntax.SENAO
        | TokenKind.KwEnquanto -> Syntax.ENQUANTO
        | TokenKind.KwPara -> Syntax.PARA
        | TokenKind.KwEm -> Syntax.EM
        | TokenKind.KwPasso -> Syntax.PASSO
        | TokenKind.KwRetorna -> Syntax.RETORNA
        | TokenKind.KwConst -> Syntax.CONST
        | TokenKind.KwPare -> Syntax.PARE
        | TokenKind.KwContinue -> Syntax.CONTINUE
        | TokenKind.KwE -> Syntax.E
        | TokenKind.KwOu -> Syntax.OU
        | TokenKind.KwNega -> Syntax.NEGA
        | TokenKind.Null -> Syntax.NULL
        | TokenKind.Plus -> Syntax.PLUS
        | TokenKind.Minus -> Syntax.MINUS
        | TokenKind.Star -> Syntax.STAR
        | TokenKind.Slash -> Syntax.SLASH
        | TokenKind.SlashSlash -> Syntax.SLASHSLASH
        | TokenKind.Percent -> Syntax.PERCENT
        | TokenKind.DotDot -> Syntax.DOTDOT
        | TokenKind.Arrow -> Syntax.ARROW
        | TokenKind.Amp -> Syntax.AMP
        | TokenKind.Eq -> Syntax.EQ
        | TokenKind.EqEq -> Syntax.EQEQ
        | TokenKind.BangEq -> Syntax.BANGEQ
        | TokenKind.Lt -> Syntax.LT
        | TokenKind.LtEq -> Syntax.LTEQ
        | TokenKind.Gt -> Syntax.GT
        | TokenKind.GtEq -> Syntax.GTEQ
        | TokenKind.PlusEq -> Syntax.PLUSEQ
        | TokenKind.MinusEq -> Syntax.MINUSEQ
        | TokenKind.StarEq -> Syntax.STAREQ
        | TokenKind.SlashEq -> Syntax.SLASHEQ
        | TokenKind.SlashSlashEq -> Syntax.SLASHSLASHEQ
        | TokenKind.PercentEq -> Syntax.PERCENTEQ
        | TokenKind.LParen -> Syntax.LPAREN
        | TokenKind.RParen -> Syntax.RPAREN
        | TokenKind.LBracket -> Syntax.LBRACKET
        | TokenKind.RBracket -> Syntax.RBRACKET
        | TokenKind.LBrace -> Syntax.LBRACE
        | TokenKind.RBrace -> Syntax.RBRACE
        | TokenKind.Comma -> Syntax.COMMA
        | TokenKind.Colon -> Syntax.COLON
        | TokenKind.Newline -> Syntax.NEWLINE
        | TokenKind.Indent -> Syntax.INDENT
        | TokenKind.Dedent -> Syntax.DEDENT
        | TokenKind.Eof -> Syntax.EOF

    let private position line offset =
        { Position.FirstLine "" with
            pos_lnum = line
            pos_orig_lnum = line
            pos_cnum = offset
        }

    let parseTokens (tokens: Token list) =
        let input = LexBuffer<char>.FromString ""
        let mutable unread = tokens

        let mutable current =
            {
                Kind = TokenKind.Eof
                Span = SourceSpan.zero
            }

        let next (buffer: LexBuffer<char>) =
            match unread with
            | token :: rest ->
                unread <- rest
                current <- token
            | [] -> current <- { current with Kind = TokenKind.Eof }

            let span = current.Span
            buffer.StartPos <- position span.StartLine (span.StartCol - 1)
            buffer.EndPos <- position span.EndLine span.EndCol
            generated current.Kind

        try
            Ok(Syntax.program next input)
        with
        | SyntaxErrors.InvalidProduction error -> Error error
        | SyntaxErrors.Expected candidates ->
            let shifts = candidates |> List.map Syntax.tokenTagToTokenId
            let found = Vocabulary.describe current.Kind

            let diagnostic code message tip =
                Diagnostic.syntax code message current.Span (Some tip) |> Error

            if List.contains Syntax.TOKEN_COLON shifts && current.Kind = TokenKind.Newline then
                diagnostic
                    DiagnosticCodes.MissingColon
                    $"Esperado ':' antes de {found}."
                    "Coloque ':' no final do cabeçalho do bloco."
            elif
                List.contains Syntax.TOKEN_RPAREN shifts
                || List.contains Syntax.TOKEN_RBRACKET shifts
                || List.contains Syntax.TOKEN_RBRACE shifts
            then
                let delimiter =
                    if List.contains Syntax.TOKEN_RPAREN shifts then
                        ')'
                    elif List.contains Syntax.TOKEN_RBRACKET shifts then
                        ']'
                    else
                        '}'

                diagnostic
                    DiagnosticCodes.UnclosedDelimiter
                    $"Esperado '{delimiter}' antes de {found}."
                    "Verifique os delimitadores abertos desta expressão."
            else
                diagnostic
                    DiagnosticCodes.UnexpectedToken
                    $"Sintaxe inesperada perto de {found}."
                    "Verifique a expressão ou instrução no local indicado."

    let parse source =
        Lexer.tokenize source |> Result.bind parseTokens
