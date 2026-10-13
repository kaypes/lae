module Lae.Tests.StructPointerTests

open System.Threading
open Expecto
open Lae.Core.Diagnostics
open Lae.Core.Memory
open Lae.Core.Machine
open Lae.Core.Api

let private createOk (source: string) (sink: (string -> unit) option) : ExecutionSession =
    match LaeEngine.createSession source sink with
    | Ok session -> session
    | Error diag -> failtestf "Falha inesperada ao criar sessão:\n%s" (formatDiagnostic source diag)

let private runOk (source: string) : ExecutionSession =
    let s = createOk source None
    let _ = s.RunToEnd(CancellationToken.None)
    Expect.equal s.Status ExecutionStatus.Completed (sprintf "Esperava Completed, obteve %A" s.Status)
    s

let private runFault (source: string) : Diagnostic =
    let s = createOk source None
    match s.RunToEnd(CancellationToken.None) with
    | Failed (diag, _) -> diag
    | other -> failtestf "Esperava Failed, obteve %A" other

let private getGlobalVar (session: ExecutionSession) (name: string) : Value =
    let snap = session.CurrentSnapshot
    let globalFrame = snap.Frames |> List.last
    match Map.tryFind name globalFrame.Variables with
    | Some cid -> snap.Cells[cid].Value
    | None -> failtestf "Variável global '%s' não encontrada no snapshot." name

[<Tests>]
let structPointerTests =
    testList "StructPointer" [
        testCase "Tracer: struct constructors, ->, &, */**/***, lvalue/compound assignment, and identity equality" <| fun () ->
            let src =
                "estrutura No:\n" +
                "    valor: Num\n" +
                "    prox: *No\n" +
                "\n" +
                "a = No(10)\n" +
                "b = No(8, a)\n" +
                "c = No(valor: 9, prox: b)\n" +
                "outro = No(8, a)\n" +
                "\n" +
                "v_a_prox_eh_nulo = a->prox == nulo\n" +
                "mesmo_no = b == b\n" +
                "nos_distintos = outro != b\n" +
                "\n" +
                "alvo = &c->prox\n" +
                "(*alvo)->valor += 100\n" +
                "b_valor_depois = b->valor\n" +
                "\n" +
                "x = 10\n" +
                "p = &x\n" +
                "q = &p\n" +
                "r = &q\n" +
                "***r = 30\n" +
                "***r += 5\n" +
                "x_final = x\n" +
                "leitura_r = ***r\n" +
                "\n" +
                "a_prox_addr = &a->prox\n" +
                "*a_prox_addr = c\n" +
                "ciclo_ok = a->prox == c\n"
            let s = runOk src
            Expect.equal (getGlobalVar s "v_a_prox_eh_nulo") (VBool true) "Campo omitido sem default deve ser nulo"
            Expect.equal (getGlobalVar s "mesmo_no") (VBool true) "Identidade de ponteiro de estrutura (b == b)"
            Expect.equal (getGlobalVar s "nos_distintos") (VBool true) "Instâncias distintas com mesmos valores são != por identidade"
            Expect.equal (getGlobalVar s "b_valor_depois") (VNum 108.0) "(*alvo)->valor += 100 deve atualizar b->valor"
            Expect.equal (getGlobalVar s "x_final") (VNum 35.0) "***r = 30 e ***r += 5 devem atualizar x"
            Expect.equal (getGlobalVar s "leitura_r") (VNum 35.0) "***r deve ler 35"
            Expect.equal (getGlobalVar s "ciclo_ok") (VBool true) "&a->prox quando a->prox é nulo deve permitir escrita"
    ]
