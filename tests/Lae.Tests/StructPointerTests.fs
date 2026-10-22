module Lae.Tests.StructPointerTests

open System.Threading
open Expecto
open Lae.Core.Diagnostics
open Lae.Core.Memory
open Lae.Core.Builtins
open Lae.Core.Machine
open Lae.Core.Api
open Lae.Core.Lexer
open Lae.Core.Parser

let private createOk (source: string) (sink: (string -> unit) option) : ExecutionSession =
    match LaeEngine.createSession source sink with
    | Ok session -> session
    | Error diag -> failtestf "Falha inesperada ao criar sessão:\n%s" (formatDiagnostic source diag)

let private runOkWithOutput (source: string) : ExecutionSession * string list =
    let lines = ResizeArray<string>()
    let s = createOk source (Some lines.Add)
    let _ = s.RunToEnd(CancellationToken.None)
    Expect.equal s.Status ExecutionStatus.Completed (sprintf "Esperava Completed, obteve %A" s.Status)
    s, List.ofSeq lines

let private runOk (source: string) : ExecutionSession = runOkWithOutput source |> fst

let private runFault (source: string) : Diagnostic =
    let s = createOk source None

    match s.RunToEnd(CancellationToken.None) with
    | Failed(diag, _) -> diag
    | other -> failtestf "Esperava Failed, obteve %A" other

let private getGlobalVar (session: ExecutionSession) (name: string) : Value =
    let snap = session.CurrentSnapshot
    let globalFrame = snap.Frames |> List.last

    match Map.tryFind name globalFrame.Variables with
    | Some cid -> snap.Cells[cid].Value
    | None -> failtestf "Variável global '%s' não encontrada no snapshot." name

[<Tests>]
let structPointerTests =
    testList
        "StructPointer"
        [
            testCase "Tracer: struct constructors, ->, &, */**/***, lvalue/compound assignment, and identity equality"
            <| fun () ->
                let src =
                    "estrutura No:\n"
                    + "    valor: Num\n"
                    + "    prox: *No\n"
                    + "\n"
                    + "a = No(10)\n"
                    + "b = No(8, a)\n"
                    + "c = No(valor: 9, prox: b)\n"
                    + "outro = No(8, a)\n"
                    + "\n"
                    + "v_a_prox_eh_nulo = a->prox == nulo\n"
                    + "mesmo_no = b == b\n"
                    + "nos_distintos = outro != b\n"
                    + "\n"
                    + "alvo = &c->prox\n"
                    + "(*alvo)->valor += 100\n"
                    + "b_valor_depois = b->valor\n"
                    + "\n"
                    + "x = 10\n"
                    + "p = &x\n"
                    + "q = &p\n"
                    + "r = &q\n"
                    + "***r = 30\n"
                    + "***r += 5\n"
                    + "x_final = x\n"
                    + "leitura_r = ***r\n"
                    + "\n"
                    + "a_prox_addr = &a->prox\n"
                    + "*a_prox_addr = c\n"
                    + "ciclo_ok = a->prox == c\n"

                let s = runOk src
                Expect.equal (getGlobalVar s "v_a_prox_eh_nulo") (VBool true) "Campo omitido sem default deve ser nulo"
                Expect.equal (getGlobalVar s "mesmo_no") (VBool true) "Identidade de ponteiro de estrutura (b == b)"

                Expect.equal
                    (getGlobalVar s "nos_distintos")
                    (VBool true)
                    "Instâncias distintas com mesmos valores são != por identidade"

                Expect.equal
                    (getGlobalVar s "b_valor_depois")
                    (VNum 108.0)
                    "(*alvo)->valor += 100 deve atualizar b->valor"

                Expect.equal (getGlobalVar s "x_final") (VNum 35.0) "***r = 30 e ***r += 5 devem atualizar x"
                Expect.equal (getGlobalVar s "leitura_r") (VNum 35.0) "***r deve ler 35"

                Expect.equal
                    (getGlobalVar s "ciclo_ok")
                    (VBool true)
                    "&a->prox quando a->prox é nulo deve permitir escrita"

            testCase "MEM-03: demonstrar_ponteiros with multi-level *, **, *** and short-circuit null guards"
            <| fun () ->
                let src =
                    "func demonstrar_ponteiros():\n"
                    + "    x = 10\n"
                    + "    p = &x\n"
                    + "    q = &p\n"
                    + "    r = &q\n"
                    + "    *p = 20\n"
                    + "    afirme(x == 20)\n"
                    + "    ***r = 30\n"
                    + "    afirme(x == 30 e *p == 30 e **q == 30 e ***r == 30)\n"
                    + "    nulo_ptr = nulo\n"
                    + "    afirme(nulo_ptr == nulo ou *nulo_ptr == 0)\n"
                    + "    afirme(nega (nulo_ptr != nulo e *nulo_ptr > 0))\n"
                    + "    afirme(p != nulo e *p > 0)\n"
                    + "    retorna x\n"
                    + "\n"
                    + "res = demonstrar_ponteiros()\n"

                let s = runOk src
                Expect.equal (getGlobalVar s "res") (VNum 30.0) "demonstrar_ponteiros deve retornar 30"

            testCase "MEM-02: demonstrar_nos with positional/named constructors, omitted fields, &a->prox, and identity"
            <| fun () ->
                let src =
                    "estrutura No:\n"
                    + "    valor: Num\n"
                    + "    prox: *No\n"
                    + "\n"
                    + "func demonstrar_nos():\n"
                    + "    a = No(10)\n"
                    + "    b = No(8, a)\n"
                    + "    c = No(valor: 9, prox: b)\n"
                    + "    afirme(a->valor == 10 e a->prox == nulo)\n"
                    + "    afirme(b->valor == 8 e b->prox == a)\n"
                    + "    afirme(c->valor == 9 e c->prox == b)\n"
                    + "    outro = No(8, a)\n"
                    + "    afirme(outro != b)\n"
                    + "    mesmo = b\n"
                    + "    afirme(mesmo == b)\n"
                    + "    alvo = &c->prox\n"
                    + "    (*alvo)->valor = 80\n"
                    + "    afirme(b->valor == 80)\n"
                    + "    retorna b->valor\n"
                    + "\n"
                    + "res = demonstrar_nos()\n"

                let s = runOk src
                Expect.equal (getGlobalVar s "res") (VNum 80.0) "Modificação via (*alvo)->valor deve alterar b->valor"

            testCase "MEM-02: struct fields with explicit DefaultValue evaluate when omitted and can be overridden"
            <| fun () ->
                let src =
                    "estrutura Config:\n"
                    + "    limite: Num = 10 + 5\n"
                    + "    ativo: Bool = verdadeiro\n"
                    + "    nome: String\n"
                    + "\n"
                    + "c1 = Config()\n"
                    + "c2 = Config(limite: 99)\n"
                    + "c3 = Config(42, falso, \"ok\")\n"
                    + "afirme(c1->limite == 15 e c1->ativo == verdadeiro e c1->nome == nulo)\n"
                    + "afirme(c2->limite == 99 e c2->ativo == verdadeiro e c2->nome == nulo)\n"
                    + "afirme(c3->limite == 42 e c3->ativo == falso e c3->nome == \"ok\")\n"

                let _ = runOk src
                ()

            testCase "MEM-02 & MEM-03: Linked-list insertion sort from exemplo_completo.lae executes iteratively"
            <| fun () ->
                let src =
                    "estrutura No:\n"
                    + "    valor: Num\n"
                    + "    prox: *No\n"
                    + "\n"
                    + "func imprimir_lista(p):\n"
                    + "    retorna se p == nulo\n"
                    + "    imprima(p->valor)\n"
                    + "    imprimir_lista(p->prox)\n"
                    + "\n"
                    + "func buscar(p, valor):\n"
                    + "    enquanto p != nulo:\n"
                    + "        retorna p se p->valor == valor\n"
                    + "        p = p->prox\n"
                    + "    retorna nulo\n"
                    + "\n"
                    + "func tamanho_lista(p):\n"
                    + "    retorna 0 se p == nulo\n"
                    + "    retorna 1 + tamanho_lista(p->prox)\n"
                    + "\n"
                    + "func ordenar_lista(cabeca):\n"
                    + "    ordenada = nulo\n"
                    + "    enquanto cabeca != nulo:\n"
                    + "        atual = cabeca\n"
                    + "        cabeca = cabeca->prox\n"
                    + "        p = &ordenada\n"
                    + "        enquanto *p != nulo e (*p)->valor <= atual->valor:\n"
                    + "            p = &(*p)->prox\n"
                    + "        atual->prox = *p\n"
                    + "        *p = atual\n"
                    + "    retorna ordenada\n"
                    + "\n"
                    + "lista = No(7, No(3, No(9, No(1, No(5)))))\n"
                    + "imprima(\"Antes:\")\n"
                    + "imprimir_lista(lista)\n"
                    + "lista = ordenar_lista(lista)\n"
                    + "imprima(\"Depois:\")\n"
                    + "imprimir_lista(lista)\n"
                    + "afirme(tamanho_lista(lista) == 5)\n"
                    + "resultado = buscar(lista, 7)\n"
                    + "se resultado != nulo:\n"
                    + "    imprima(resultado->valor)\n"

                let _, output = runOkWithOutput src

                Expect.equal
                    output
                    [ "Antes:"; "7"; "3"; "9"; "1"; "5"; "Depois:"; "1"; "3"; "5"; "7"; "9"; "7" ]
                    "Ordenação de lista encadeada deve produzir saída idêntica a exemplo_completo.lae"

            testCase "MEM-02 & MEM-03: Binary Search Tree (inserir_arvore, em_ordem, altura) from exemplo_completo.lae"
            <| fun () ->
                let src =
                    "estrutura NoArvore:\n"
                    + "    valor: Num\n"
                    + "    esquerda: *NoArvore\n"
                    + "    direita: *NoArvore\n"
                    + "\n"
                    + "func inserir_arvore(p, valor):\n"
                    + "    se *p == nulo:\n"
                    + "        *p = NoArvore(valor)\n"
                    + "        retorna\n"
                    + "    se valor < (*p)->valor:\n"
                    + "        inserir_arvore(&(*p)->esquerda, valor)\n"
                    + "    senao:\n"
                    + "        inserir_arvore(&(*p)->direita, valor)\n"
                    + "\n"
                    + "func em_ordem(p):\n"
                    + "    retorna se p == nulo\n"
                    + "    em_ordem(p->esquerda)\n"
                    + "    imprima(p->valor)\n"
                    + "    em_ordem(p->direita)\n"
                    + "\n"
                    + "func altura(p):\n"
                    + "    retorna 0 se p == nulo\n"
                    + "    esq = altura(p->esquerda)\n"
                    + "    dir = altura(p->direita)\n"
                    + "    retorna 1 + esq se esq > dir\n"
                    + "    retorna 1 + dir\n"
                    + "\n"
                    + "raiz = nulo\n"
                    + "inserir_arvore(&raiz, 7)\n"
                    + "afirme(raiz->esquerda == nulo)\n"
                    + "afirme(raiz->direita == nulo)\n"
                    + "inserir_arvore(&raiz, 3)\n"
                    + "inserir_arvore(&raiz, 9)\n"
                    + "inserir_arvore(&raiz, 1)\n"
                    + "inserir_arvore(&raiz, 5)\n"
                    + "em_ordem(raiz)\n"
                    + "h = altura(raiz)\n"
                    + "afirme(h == 3)\n"

                let s, output = runOkWithOutput src
                Expect.equal output [ "1"; "3"; "5"; "7"; "9" ] "Percurso em_ordem deve imprimir 1, 3, 5, 7, 9"
                Expect.equal (getGlobalVar s "h") (VNum 3.0) "altura(raiz) deve ser 3"

            testCase "MEM-05: Escaping stack reference returns LAE3005 mentioning local variable"
            <| fun () ->
                let src =
                    "func f():\n"
                    + "    x = 10\n"
                    + "    retorna &x\n"
                    + "\n"
                    + "p = f()\n"
                    + "y = *p\n"

                let diag = runFault src
                Expect.equal diag.Code DiagnosticCodes.InvalidCellAccess "Referência escapante deve retornar LAE3005"
                Expect.stringContains diag.Message "escapante" "Mensagem deve explicar referência escapante"
                Expect.stringContains diag.Message "x" "Mensagem deve citar o nome da variável local 'x'"

            testCase "MEM-03 & DIAG-02: Mutating const variable through simulated pointer returns LAE3004"
            <| fun () ->
                let src = "const X = 1\n" + "p = &X\n" + "*p = 2\n"
                let diag = runFault src

                Expect.equal
                    diag.Code
                    DiagnosticCodes.ConstReassignment
                    "Mutação de const via ponteiro deve retornar LAE3004"

            testCase "DIAG-02: Null dereference, null field access, -> on VCellPtr hint, and undefined field errors"
            <| fun () ->
                let d1 = runFault "p = nulo\ny = *p\n"
                Expect.equal d1.Code DiagnosticCodes.NullDereference "*nulo deve retornar LAE3011"

                let d2 = runFault "p = nulo\ny = p->valor\n"
                Expect.equal d2.Code DiagnosticCodes.NullDereference "nulo->valor deve retornar LAE3011"

                let d3 =
                    runFault (
                        "estrutura No:\n"
                        + "    valor: Num\n"
                        + "a = No(1)\n"
                        + "p = &a\n"
                        + "y = p->valor\n"
                    )

                Expect.equal d3.Code DiagnosticCodes.TypeError "p->valor em VCellPtr deve retornar LAE3002"
                Expect.isSome d3.Hint "Deve oferecer dica didática"
                Expect.stringContains d3.Hint.Value "(*p)->valor" "Dica deve sugerir (*p)->valor"

                let d4 =
                    runFault ("estrutura No:\n" + "    valor: Num\n" + "a = No(1)\n" + "y = a->inexistente\n")

                Expect.equal d4.Code DiagnosticCodes.UndefinedField "Campo inexistente deve retornar LAE3013"

            testCase "MEM-05: Cyclic structs format safely without hanging and are reclaimed by Machine.collectGarbage"
            <| fun () ->
                let src =
                    "estrutura No:\n"
                    + "    valor: Num\n"
                    + "    prox: *No\n"
                    + "\n"
                    + "a = No(1)\n"
                    + "b = No(2)\n"
                    + "a->prox = b\n"
                    + "b->prox = a\n"
                    + "imprima(a)\n"
                    + "a = nulo\n"
                    + "b = nulo\n"

                let output = ResizeArray<string>()

                let program =
                    parse src |> Result.defaultWith (fun d -> failtestf "Parse falhou: %A" d)

                let state =
                    create program { OutputSink = Some output.Add } Lae.Core.Metrics.ExecutionLimits.defaultLimits

                while state.Status <> ExecutionStatus.Completed do
                    match step state with
                    | Failed(d, _) -> failtestf "Execução falhou: %A" d
                    | _ -> ()

                Expect.equal output.Count 1 "imprima(a) deve produzir exatamente 1 linha"
                Expect.stringContains output[0] "<ciclo No#" "Saída cíclica deve conter marcador <ciclo No#...>"

                let swept = collectGarbage state
                Expect.isGreaterThan swept 0 "Machine.collectGarbage deve coletar ciclo inalcançável"

                Expect.equal
                    (state.Memory.AllStructs() |> Seq.length)
                    0
                    "Nenhuma estrutura cíclica deve permanecer no heap após GC"
        ]
