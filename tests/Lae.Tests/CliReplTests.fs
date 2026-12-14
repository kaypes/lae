module Lae.Tests.CliReplTests

open System
open Expecto
open Lae.Tests.CliIntegrationTests

let private lines = String.concat Environment.NewLine

[<Tests>]
let cliRepl =
    testList
        "CliRepl"
        [
            testCase "Persiste estado, se recupera de erros e executa metacomandos"
            <| fun _ ->
                let code, output, errors =
                    CliProcess.run
                        []
                        (lines
                            [
                                "x = 4"
                                "x + 1"
                                "y ="
                                "1 / 0"
                                "imprima(x + 2)"
                                "nulo"
                                ":vars"
                                ":limpar"
                                ":vars"
                                ":ajuda"
                                ":sair"
                                "imprima(99)"
                            ])

                Expect.equal code 0 "Sai normalmente"

                Expect.isTrue
                    (output.StartsWith(
                        lines [ "5"; "6"; "nulo"; "x = 4"; "Sessão limpa."; "Nenhuma variável."; "" ],
                        StringComparison.Ordinal
                    ))
                    "Expressões, saída e variáveis aparecem uma vez"

                Expect.stringContains output "Comandos do REPL" "Ajuda em português"

                Expect.isFalse
                    (output.Contains("99") || output.Contains("lae>") || output.Contains("\u001b"))
                    "Sem execução após :sair, prompt ou ANSI no pipe"

                Expect.stringContains errors "LAE2001" "Erro sintático"
                Expect.stringContains errors "LAE3001" "Erro em runtime"

            testCase "Preserva blocos aninhados, comentários e continuação em colchetes"
            <| fun _ ->
                let code, output, errors =
                    CliProcess.run
                        [ "--repl" ]
                        (lines
                            [
                                "func escolha(x): # comentário após o cabeçalho"
                                "    se x == 1:"
                                "        retorna 10"
                                "    senao se x == 2:"
                                "        retorna 20"
                                "    senao:"
                                "        retorna 30"
                                "a = ["
                                "#[[ #[["
                                ":sair"
                                "]] ]]"
                                "    escolha(1),"
                                "    escolha(2),"
                                "    escolha(3)"
                                "]"
                                "imprima(a)"
                                "imprima(\":sair\")"
                            ])

                Expect.equal
                    (code, output, errors)
                    (0, lines [ "[10, 20, 30]"; ":sair"; "" ], "")
                    "Dedent, comentários e texto literal continuam pelo mesmo pipe"

            testCase "Reconhece se antes de colchete e mantém senao no mesmo envio"
            <| fun _ ->
                let code, output, errors =
                    CliProcess.run
                        []
                        (lines [ "se[falso][0]:"; "    imprima(1)"; "senao:"; "    imprima(2)"; "imprima(3)" ])

                Expect.equal
                    (code, output, errors)
                    (0, lines [ "2"; "3"; "" ], "")
                    "O REPL reconhece os tokens da linguagem"

            testCase "Metacomandos dentro de comentário aninhado ficam no comentário"
            <| fun _ ->
                let code, output, errors =
                    CliProcess.run [] (lines [ "#[["; "#[["; ":sair"; "]]"; "]]"; "imprima(42)" ])

                Expect.equal
                    (code, output, errors)
                    (0, lines [ "42"; "" ], "")
                    "Comentário aberto continua entre linhas"

            testCase "Finaliza condicional em linha vazia ou EOF"
            <| fun _ ->
                for ending in [ ""; Environment.NewLine + Environment.NewLine ] do
                    let code, output, errors =
                        CliProcess.run [] (lines [ "se falso:"; "    imprima(1)"; "senao:"; "    imprima(2)" ] + ending)

                    Expect.equal (code, output, errors) (0, lines [ "2"; "" ], "") "Senao acompanha o bloco original"

            testCase "Um limite por avaliação permite executar o próximo comando"
            <| fun _ ->
                let code, output, errors =
                    CliProcess.run
                        [ "--max-passos"; "10" ]
                        (lines [ "enquanto verdadeiro:"; "    x = 1"; ""; "imprima(7)" ])

                Expect.equal (code, output) (0, lines [ "7"; "" ]) "A sessão continua após o limite"
                Expect.stringContains errors "LAE3008" "Diagnóstico do limite"

            testCase "Aceita blocos com chaves e mistura chaves com dois pontos no REPL"
            <| fun _ ->
                let code, output, errors =
                    CliProcess.run
                        [ "--repl" ]
                        (lines
                            [
                                "registro Caixa {"
                                "    valor: Num"
                                "}"
                                "func avaliar(c) {"
                                "    se c->valor > 0 {"
                                "        retorna c->valor * 2"
                                "    } senao {"
                                "        retorna 0"
                                "    }"
                                "}"
                                "imprima(avaliar(Caixa(5)))"
                                "imprima(avaliar(Caixa(0)))"
                            ])

                Expect.equal (code, output, errors) (0, lines [ "10"; "0"; "" ], "") "Blocos com chaves executam no REPL"

            testCase "Rejeita opções incompatíveis com REPL"
            <| fun _ ->
                for args in
                    [
                        [ "--trace" ]
                        [ "--metricas" ]
                        [ "--trace-json"; "saida.json" ]
                        [ "--repl"; "exemplo_completo.lae" ]
                    ] do
                    let code, output, errors = CliProcess.run args ""
                    Expect.equal (code, output) (2, "") "Uso inválido"
                    Expect.stringContains errors "Erro de uso" "Diagnóstico em português"
        ]
