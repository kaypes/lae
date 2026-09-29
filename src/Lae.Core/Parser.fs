namespace Lae.Core

open FSharp.Text.Lexing
open Lae.Core.Diagnostics
open Lae.Core.Tokens
open Lae.Core.Ast
open Lae.Core.Internal

module Parser =

    let private toPosition (line: int) (col1Based: int) : Position =
        let l = max 1 line
        { pos_fname = ""
          pos_lnum = l
          pos_orig_lnum = l
          pos_bol = 0
          pos_cnum = max 0 (col1Based - 1) }

    let private toGrammarToken (tok: Token) : Grammar.token =
        match tok.Kind with
        | TokenKind.Num v -> Grammar.NUM v
        | TokenKind.String s -> Grammar.STRING s
        | TokenKind.Ident s -> Grammar.IDENT s
        | TokenKind.Bool b -> Grammar.BOOL b
        | TokenKind.Null -> Grammar.NULL
        | TokenKind.KwFunc -> Grammar.KW_FUNC
        | TokenKind.KwEstrutura -> Grammar.KW_ESTRUTURA
        | TokenKind.KwSe -> Grammar.KW_SE
        | TokenKind.KwSenao -> Grammar.KW_SENAO
        | TokenKind.KwEnquanto -> Grammar.KW_ENQUANTO
        | TokenKind.KwPara -> Grammar.KW_PARA
        | TokenKind.KwEm -> Grammar.KW_EM
        | TokenKind.KwPasso -> Grammar.KW_PASSO
        | TokenKind.KwRetorna -> Grammar.KW_RETORNA
        | TokenKind.KwConst -> Grammar.KW_CONST
        | TokenKind.KwPare -> Grammar.KW_PARE
        | TokenKind.KwContinue -> Grammar.KW_CONTINUE
        | TokenKind.KwE -> Grammar.KW_E
        | TokenKind.KwOu -> Grammar.KW_OU
        | TokenKind.KwNega -> Grammar.KW_NEGA
        | TokenKind.Plus -> Grammar.PLUS
        | TokenKind.Minus -> Grammar.MINUS
        | TokenKind.Star -> Grammar.STAR
        | TokenKind.Slash -> Grammar.SLASH
        | TokenKind.SlashSlash -> Grammar.SLASHSLASH
        | TokenKind.Percent -> Grammar.PERCENT
        | TokenKind.DotDot -> Grammar.DOTDOT
        | TokenKind.Arrow -> Grammar.ARROW
        | TokenKind.Amp -> Grammar.AMP
        | TokenKind.Eq -> Grammar.EQ
        | TokenKind.EqEq -> Grammar.EQEQ
        | TokenKind.BangEq -> Grammar.BANGEQ
        | TokenKind.Lt -> Grammar.LT
        | TokenKind.LtEq -> Grammar.LTEQ
        | TokenKind.Gt -> Grammar.GT
        | TokenKind.GtEq -> Grammar.GTEQ
        | TokenKind.PlusEq -> Grammar.PLUSEQ
        | TokenKind.MinusEq -> Grammar.MINUSEQ
        | TokenKind.StarEq -> Grammar.STAREQ
        | TokenKind.SlashEq -> Grammar.SLASHEQ
        | TokenKind.SlashSlashEq -> Grammar.SLASHSLASHEQ
        | TokenKind.PercentEq -> Grammar.PERCENTEQ
        | TokenKind.LParen -> Grammar.LPAREN
        | TokenKind.RParen -> Grammar.RPAREN
        | TokenKind.LBracket -> Grammar.LBRACKET
        | TokenKind.RBracket -> Grammar.RBRACKET
        | TokenKind.Comma -> Grammar.COMMA
        | TokenKind.Colon -> Grammar.COLON
        | TokenKind.Newline -> Grammar.NEWLINE
        | TokenKind.Indent -> Grammar.INDENT
        | TokenKind.Dedent -> Grammar.DEDENT
        | TokenKind.Eof -> Grammar.EOF

    let private describeTokenObj (tokObj: obj option) : string =
        match tokObj with
        | None -> "fim do arquivo"
        | Some (:? Grammar.token as t) ->
            match t with
            | Grammar.EOF -> "fim do arquivo"
            | Grammar.NEWLINE -> "quebra de linha"
            | Grammar.INDENT -> "bloco indentado"
            | Grammar.DEDENT -> "fim de bloco"
            | Grammar.NUM v -> sprintf "número '%g'" v
            | Grammar.STRING _ -> "texto"
            | Grammar.IDENT s -> sprintf "identificador '%s'" s
            | Grammar.BOOL true -> "'verdadeiro'"
            | Grammar.BOOL false -> "'falso'"
            | Grammar.NULL -> "'nulo'"
            | Grammar.KW_FUNC -> "'func'"
            | Grammar.KW_ESTRUTURA -> "'estrutura'"
            | Grammar.KW_SE -> "'se'"
            | Grammar.KW_SENAO -> "'senao'"
            | Grammar.KW_ENQUANTO -> "'enquanto'"
            | Grammar.KW_PARA -> "'para'"
            | Grammar.KW_EM -> "'em'"
            | Grammar.KW_PASSO -> "'passo'"
            | Grammar.KW_RETORNA -> "'retorna'"
            | Grammar.KW_CONST -> "'const'"
            | Grammar.KW_PARE -> "'pare'"
            | Grammar.KW_CONTINUE -> "'continue'"
            | Grammar.KW_E -> "'e'"
            | Grammar.KW_OU -> "'ou'"
            | Grammar.KW_NEGA -> "'nega'"
            | Grammar.PLUS -> "'+'"
            | Grammar.MINUS -> "'-'"
            | Grammar.STAR -> "'*'"
            | Grammar.SLASH -> "'/'"
            | Grammar.SLASHSLASH -> "'//'"
            | Grammar.PERCENT -> "'%'"
            | Grammar.DOTDOT -> "'..'"
            | Grammar.ARROW -> "'->'"
            | Grammar.AMP -> "'&'"
            | Grammar.EQ -> "'='"
            | Grammar.EQEQ -> "'=='"
            | Grammar.BANGEQ -> "'!='"
            | Grammar.LT -> "'<'"
            | Grammar.LTEQ -> "'<='"
            | Grammar.GT -> "'>'"
            | Grammar.GTEQ -> "'>='"
            | Grammar.PLUSEQ -> "'+='"
            | Grammar.MINUSEQ -> "'-='"
            | Grammar.STAREQ -> "'*='"
            | Grammar.SLASHEQ -> "'/='"
            | Grammar.SLASHSLASHEQ -> "'//='"
            | Grammar.PERCENTEQ -> "'%='"
            | Grammar.LPAREN -> "'('"
            | Grammar.RPAREN -> "')'"
            | Grammar.LBRACKET -> "'['"
            | Grammar.RBRACKET -> "']'"
            | Grammar.COMMA -> "','"
            | Grammar.COLON -> "':'"
        | Some _ -> "token inesperado"

    let private translateSyntaxError (currentToken: obj option) (shiftTokens: int list) (span: SourceSpan) : Diagnostic =
        let found = describeTokenObj currentToken
        let expectedIds =
            shiftTokens
            |> List.choose (fun tag ->
                try
                    Some (Grammar.tokenTagToTokenId tag)
                with _ ->
                    None)

        let expectsColon = List.contains Grammar.TOKEN_COLON expectedIds
        let expectsRParen = List.contains Grammar.TOKEN_RPAREN expectedIds
        let expectsRBracket = List.contains Grammar.TOKEN_RBRACKET expectedIds

        if expectsColon then
            Diagnostic.syntax
                DiagnosticCodes.MissingColon
                (sprintf "Esperado ':' antes de %s." found)
                span
                (Some "Adicione ':' ao final do cabeçalho do bloco (ex.: 'se condicao:', 'func nome():').")
        elif expectsRParen then
            Diagnostic.syntax
                DiagnosticCodes.UnclosedDelimiter
                (sprintf "Esperado ')' antes de %s." found)
                span
                (Some "Verifique se todos os parênteses abertos '(' foram fechados com ')'.")
        elif expectsRBracket then
            Diagnostic.syntax
                DiagnosticCodes.UnclosedDelimiter
                (sprintf "Esperado ']' antes de %s." found)
                span
                (Some "Verifique se todos os colchetes abertos '[' foram fechados com ']'.")
        else
            Diagnostic.syntax
                DiagnosticCodes.UnexpectedToken
                (sprintf "Erro de sintaxe inesperado próximo a %s." found)
                span
                (Some "Verifique a estrutura da instrução ou expressão nesta linha.")

    /// Parses a pre-lexed token stream fail-fast (D-15) into an AST with exact SourceSpans.
    /// 100% thread-safe: uses exception-carrying parse_error_rich with no shared mutable state.
    let parseTokens (tokens: Token list) : Result<Program, Diagnostic> =
        let mutable remaining = tokens
        let mutable lastSpan = SourceSpan.zero
        let lexbuf = LexBuffer<char>.FromString ""
        lexbuf.EndPos <- Position.FirstLine ""

        let nextToken (lb: LexBuffer<char>) : Grammar.token =
            match remaining with
            | [] ->
                lb.StartPos <- toPosition lastSpan.EndLine lastSpan.EndCol
                lb.EndPos <- toPosition lastSpan.EndLine (lastSpan.EndCol + 1)
                Grammar.EOF
            | tok :: rest ->
                remaining <- rest
                lastSpan <- tok.Span
                lb.StartPos <- toPosition tok.Span.StartLine tok.Span.StartCol
                lb.EndPos <- toPosition tok.Span.EndLine (tok.Span.EndCol + 1)
                toGrammarToken tok

        try
            Ok (Grammar.program nextToken lexbuf)
        with
        | LaeParseDiagnosticException diag ->
            Error diag
        | LaeSyntaxException (tokOpt, shiftTokens, span) ->
            let effectiveSpan =
                if span.StartLine = 1 && span.StartCol = 1 && lastSpan <> SourceSpan.zero then
                    lastSpan
                else
                    span
            Error (translateSyntaxError tokOpt shiftTokens effectiveSpan)
        | _ ->
            Error (translateSyntaxError None [] lastSpan)

    /// Tokenizes and parses lae source fail-fast (D-15).
    let parse (source: string) : Result<Program, Diagnostic> =
        match Lexer.tokenize source with
        | Error diag -> Error diag
        | Ok tokens -> parseTokens tokens
