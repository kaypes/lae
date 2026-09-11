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
        | TokenKind.Ident s -> Grammar.IDENT s
        | TokenKind.Plus -> Grammar.PLUS
        | TokenKind.Eq -> Grammar.EQ
        | TokenKind.Newline -> Grammar.NEWLINE
        | TokenKind.Indent -> Grammar.INDENT
        | TokenKind.Dedent -> Grammar.DEDENT
        | TokenKind.Eof -> Grammar.EOF
        | _ -> Grammar.EOF

    let private describeTokenObj (tokObj: obj option) : string =
        match tokObj with
        | None -> "fim do arquivo"
        | Some (:? Grammar.token as t) ->
            match t with
            | Grammar.EOF -> "fim do arquivo"
            | Grammar.NEWLINE -> "quebra de linha"
            | Grammar.INDENT -> "bloco indentado"
            | Grammar.DEDENT -> "fim de bloco"
            | Grammar.PLUS -> "'+'"
            | Grammar.EQ -> "'='"
            | Grammar.NUM v -> sprintf "número '%g'" v
            | Grammar.IDENT s -> sprintf "identificador '%s'" s
        | Some _ -> "token inesperado"

    let private translateSyntaxError (currentToken: obj option) (span: SourceSpan) : Diagnostic =
        let found = describeTokenObj currentToken
        Diagnostic.syntax
            DiagnosticCodes.UnexpectedToken
            (sprintf "Erro de sintaxe próximo a %s." found)
            span
            (Some "Verifique a estrutura da instrução ou expressão nesta linha.")

    /// Parses a pre-lexed token stream fail-fast (D-15) into an AST with exact SourceSpans.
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
        | LaeSyntaxException (tokOpt, _shiftTokens, span) ->
            let effectiveSpan =
                if span.StartLine = 1 && span.StartCol = 1 && lastSpan <> SourceSpan.zero then
                    lastSpan
                else
                    span
            Error (translateSyntaxError tokOpt effectiveSpan)
        | _ ->
            Error (translateSyntaxError None lastSpan)

    /// Tokenizes and parses lae source fail-fast (D-15).
    let parse (source: string) : Result<Program, Diagnostic> =
        match Lexer.tokenize source with
        | Error diag -> Error diag
        | Ok tokens -> parseTokens tokens
