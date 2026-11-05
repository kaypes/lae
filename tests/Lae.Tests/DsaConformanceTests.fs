module Lae.Tests.DsaConformanceTests

open Expecto
open Lae.Core
open Lae.Core.Diagnostics
open Lae.Core.Memory
open Lae.Core.Metrics
open Lae.Core.Snapshot

let private create source =
    match Api.LaeEngine.createSession source None with
    | Ok session -> session
    | Error diagnostic -> failtest (LaeEngine.FormatDiagnostic(source, diagnostic))

let private complete source =
    let session = create source
    session.RunToEnd() |> ignore

    match session.TryGetFault() with
    | true, diagnostic -> failtest (LaeEngine.FormatDiagnostic(source, diagnostic))
    | _ -> Expect.isTrue session.IsCompleted "Execução concluída"

    session

let private globalVariables (snapshot: ExecutionSnapshot) =
    (snapshot.Frames |> List.find (fun frame -> frame.Name = "<global>")).Variables

let private hasGlobal name snapshot =
    (globalVariables snapshot).ContainsKey name

let private variable snapshot name =
    snapshot.Cells[(globalVariables snapshot)[name]]

let private structId (cell: CellSnapshot) =
    match cell.Value with
    | VStructPtr id -> id
    | value -> failtestf "Esperava referência de estrutura, obtive %A" value

let private vectorId (cell: CellSnapshot) =
    match cell.Value with
    | VVectorRef id -> id
    | value -> failtestf "Esperava referência de vetor, obtive %A" value

let private field (snapshot: ExecutionSnapshot) id name =
    snapshot.Cells[snapshot.Structs[id].Fields[name]]

let private vectorCells (snapshot: ExecutionSnapshot) id =
    snapshot.Vectors[id].Elements |> List.map (fun cellId -> snapshot.Cells[cellId])

let private values (cells: CellSnapshot list) =
    cells |> List.map (fun cell -> cell.Value)

let private declarations =
    lazy
        (ExampleConformanceTests.readExample().Replace("\r\n", "\n").Split('\n')
         |> Array.takeWhile ((<>) "demonstrar_basico()")
         |> String.concat "\n")

let private measure setup operation report =
    let source =
        String.concat
            "\n"
            [
                declarations.Value
                setup
                "antes_dsa = 0"
                operation
                "depois_dsa = 0"
                report
            ]

    let session = complete source

    let snapshots =
        session.History
        |> Seq.skipWhile (hasGlobal "antes_dsa" >> not)
        |> Seq.takeWhile (hasGlobal "depois_dsa" >> not)
        |> Seq.toArray

    let first, last = Array.head snapshots, Array.last snapshots
    first, last, snapshots, List.ofSeq session.Output

let private cost (counter: DsaMetrics -> int64) (before: ExecutionSnapshot) (after: ExecutionSnapshot) =
    counter after.Metrics.Dsa - counter before.Metrics.Dsa

let private expectInvalidCell source hint =
    let session = create source
    session.RunToEnd() |> ignore
    let found, diagnostic = session.TryGetFault()
    Expect.isTrue found "A referência deve falhar ao ser desreferenciada"
    Expect.equal diagnostic.Code DiagnosticCodes.InvalidCellAccess "Código estável"
    Expect.stringContains diagnostic.Message hint "Explicação didática"
    let formatted = LaeEngine.FormatDiagnostic(source, diagnostic)
    Expect.stringContains formatted "x = *p" "Recorte original"
    Expect.stringContains formatted "^" "Cursor da falha"
    session

[<Tests>]
let dsaConformance =
    testList
        "DsaConformance"
        [
            testCase "Inserção em lista religa os mesmos nós e preserva a ordem dos iguais"
            <| fun _ ->
                let setup =
                    String.concat
                        "\n"
                        [
                            "primeiro = No(2)"
                            "segundo = No(1)"
                            "terceiro = No(2)"
                            "primeiro->prox = segundo"
                            "segundo->prox = terceiro"
                            "lista = primeiro"
                        ]

                let before, after, snapshots, output =
                    measure setup "lista = ordenar_lista(lista)" "imprimir_lista(lista)"

                let first = structId (variable before "primeiro")
                let second = structId (variable before "segundo")
                let third = structId (variable before "terceiro")

                let edge snapshot node =
                    (field snapshot node "prox").PointerTarget

                Expect.equal
                    (edge before first, edge before second)
                    (Some(HeapStruct second), Some(HeapStruct third))
                    "Lista inicial"

                Expect.equal (structId (variable after "lista")) second "Menor nó se torna a cabeça"

                Expect.equal
                    (edge after second, edge after first, edge after third)
                    (Some(HeapStruct first), Some(HeapStruct third), Some NullTarget)
                    "Ordenação estável por identidade"

                Expect.equal
                    (after.Structs |> Map.keys |> Set.ofSeq)
                    (before.Structs |> Map.keys |> Set.ofSeq)
                    "Nenhum nó foi substituído"

                Expect.isTrue
                    (snapshots
                     |> Array.exists (fun step -> step.Frames.Length > 1 && edge step second = Some(HeapStruct first)))
                    "Há uma aresta invertida durante a chamada"

                Expect.equal output [ "1"; "2"; "2" ] "Ordem observável"

                Expect.equal
                    (cost _.Comparisons before after)
                    12L
                    "Quatro condições externas e oito comparações internas"

                Expect.equal (cost _.PointerDereferences before after) 30L "Leituras de ponteiros e acessos a campos"

                for setup, expected in [ "lista = nulo", []; "lista = No(3)", [ "3" ] ] do
                    let _, _, _, output =
                        measure setup "lista = ordenar_lista(lista)" "imprimir_lista(lista)"

                    Expect.equal output expected "Lista vazia ou unitária"

            testCase "Bubble sort expõe trocas sem alterar a identidade das células"
            <| fun _ ->
                for input, expected, comparisons, accesses in
                    [
                        "[]", "[]", 1L, 0L
                        "[1]", "[1]", 1L, 0L
                        "[3, 2, 1]", "[1, 2, 3]", 4L, 18L
                        "[2, 1, 2]", "[1, 2, 2]", 4L, 10L
                    ] do
                    let before, after, snapshots, output =
                        measure ("v = " + input) "ordenar_vetor(v)" "imprima(v)"

                    let id = vectorId (variable before "v")
                    Expect.equal output [ expected ] "Vetor ordenado"
                    Expect.equal after.Vectors[id].Elements before.Vectors[id].Elements "Trocas preservam os CellIds"

                    Expect.equal
                        (cost _.Comparisons before after)
                        comparisons
                        "Guarda de tamanho e comparações entre valores"

                    Expect.equal
                        (cost _.VectorIndexOps before after)
                        accesses
                        "Dois acessos por comparação e quatro por troca"

                    if input = "[3, 2, 1]" then
                        let states = snapshots |> Array.map (fun step -> vectorCells step id |> values)
                        Expect.contains states [ VNum 2.; VNum 3.; VNum 1. ] "Estado depois da primeira troca"

                        let changed =
                            states
                            |> Seq.pairwise
                            |> Seq.sumBy (fun (a, b) ->
                                List.zip a b |> List.filter (fun (x, y) -> x <> y) |> List.length)

                        Expect.equal changed 6 "Três trocas com duas escritas de elemento cada"

            testCase "Busca binária mede acertos e ausências sem modificar o vetor"
            <| fun _ ->
                for input, key, found, comparisons, accesses in
                    [
                        "[]", 1, "-1", 1L, 0L
                        "[7]", 7, "0", 2L, 1L
                        "[7]", 6, "-1", 4L, 2L
                        "[1, 3, 5, 7, 9]", 1, "0", 5L, 3L
                        "[1, 3, 5, 7, 9]", 9, "4", 8L, 5L
                        "[1, 3, 5, 7, 9]", 8, "-1", 10L, 6L
                    ] do
                    let before, after, snapshots, output =
                        measure ("v = " + input) $"resultado = busca_binaria(v, {key})" "imprima(resultado)"

                    let id = vectorId (variable before "v")
                    let cells = vectorCells before id

                    for step in snapshots do
                        Expect.equal (vectorCells step id) cells "Células e valores permanecem intactos durante a busca"

                    Expect.equal output [ found ] "Índice ou -1"

                    Expect.equal
                        (cost _.Comparisons before after)
                        comparisons
                        "Guarda, igualdade e comparação de ordenação"

                    Expect.equal
                        (cost _.VectorIndexOps before after)
                        accesses
                        "Um acesso no acerto e dois em cada tentativa sem acerto"

            testCase "A ABB cria nós distintos, mantém suas arestas e percorre em ordem"
            <| fun _ ->
                let empty, single, _, singleOutput =
                    measure "raiz = nulo" "inserir_arvore(&raiz, 7)" "em_ordem(raiz)"

                let root = structId (variable single "raiz")
                Expect.equal (field single root "esquerda").PointerTarget (Some NullTarget) "Raiz sem filhos"
                Expect.equal singleOutput [ "7" ] "Percurso unitário"

                Expect.equal
                    (cost _.Comparisons empty single, cost _.PointerDereferences empty single)
                    (1L, 2L)
                    "Guarda da raiz e acesso à célula"

                let before, after, snapshots, output =
                    measure
                        "raiz = nulo\ninserir_arvore(&raiz, 7)"
                        "inserir_arvore(&raiz, 3)\ninserir_arvore(&raiz, 9)\ninserir_arvore(&raiz, 7)"
                        "em_ordem(raiz)"

                let root = structId (variable before "raiz")
                let left = structId (field after root "esquerda")
                let right = structId (field after root "direita")
                let duplicate = structId (field after right "esquerda")
                Expect.equal (structId (variable after "raiz")) root "Raiz preservada"

                Expect.equal
                    ((field after left "valor").Value, (field after right "valor").Value)
                    (VNum 3., VNum 9.)
                    "Filhos nos dois ramos"

                Expect.equal (field after duplicate "valor").Value (VNum 7.) "Chave igual entra no ramo direito da raiz"
                Expect.notEqual duplicate root "Chaves iguais têm identidade distinta"

                Expect.isTrue
                    (snapshots
                     |> Array.exists (fun step ->
                         (field step root "esquerda").PointerTarget = Some(HeapStruct left)
                         && (field step root "direita").PointerTarget = Some NullTarget))
                    "Snapshot da árvore antes da inserção direita"

                Expect.equal output [ "3"; "7"; "7"; "9" ] "Percurso em ordem"

                Expect.equal
                    (cost _.Comparisons before after, cost _.Calls before after)
                    (11L, 7L)
                    "Guardas e chamadas recursivas"

                Expect.equal
                    (cost _.Allocations before after, cost _.PointerDereferences before after)
                    (26L, 26L)
                    "Células, instâncias e acessos a ponteiros"

                let before, after, _, output =
                    measure "raiz = NoArvore(7, NoArvore(3), NoArvore(9, NoArvore(7), nulo))" "em_ordem(raiz)" ""

                Expect.equal after.Structs before.Structs "Percurso preserva as arestas da ABB"
                Expect.equal output [ "3"; "7"; "7"; "9" ] "Percurso isolado"

                Expect.equal
                    (cost _.Calls before after, cost _.Comparisons before after, cost _.PointerDereferences before after)
                    (9L, 9L, 12L)
                    "Quatro nós e cinco folhas nulas"

            testCase "O ponteiro escapado preserva o ID da célula local invalidada"
            <| fun _ ->
                let session =
                    expectInvalidCell
                        "func escapa():\n    local = 4\n    retorna &local\np = escapa()\nx = *p\n"
                        "escapante"

                let final = session.CurrentSnapshot

                match (variable final "p").Value with
                | VCellPtr id ->
                    match final.Cells[id].Origin with
                    | LocalVar(frame, "local") ->
                        Expect.equal
                            (variable final "p").PointerTarget
                            (Some(StackSlot(frame, "local", false)))
                            "A projeção preserva a origem"

                        Expect.isFalse final.Cells[id].Alive "A mesma célula está morta"

                        Expect.isTrue
                            (session.History
                             |> Seq.exists (fun snapshot -> snapshot.Cells.TryFind(id) |> Option.exists _.Alive))
                            "O ID pertencia a uma célula viva durante a chamada"
                    | origin -> failtestf "Origem inesperada %A" origin
                | value -> failtestf "Ponteiro inesperado %A" value

            testCase "Edições no vetor preservam os alvos até a remoção da célula"
            <| fun _ ->
                let source =
                    String.concat
                        "\n"
                        [
                            "v = [10, 20, 30]"
                            "p = &v[1]"
                            "outro = &v[2]"
                            "adicionar(v, 40)"
                            "inserir(v, 0, 5)"
                            "remover(v, 0)"
                            "remover(v, 0)"
                            "afirme(*p == 20)"
                            "remover(v, 0)"
                            "x = *p"
                        ]

                let session = expectInvalidCell source "removida"
                let first = session.History |> Seq.find (hasGlobal "p")
                let final = session.CurrentSnapshot
                let id = vectorId (variable first "v")
                let target = first.Vectors[id].Elements[1]
                let other = first.Vectors[id].Elements[2]
                let pointer = variable final "p"
                Expect.equal pointer.Value (VCellPtr target) "Ponteiro retém CellId original"

                Expect.equal
                    pointer.PointerTarget
                    (Some(VectorCell(id, None, false)))
                    "Somente a remoção do alvo o invalida"

                Expect.equal final.Cells[target].Origin (VectorElement id) "A célula morta conserva a origem"
                Expect.isFalse final.Cells[target].Alive "A célula removida está morta"
                Expect.equal (variable final "outro").Value (VCellPtr other) "Outro alvo mantém o ID"

                Expect.equal
                    (variable final "outro").PointerTarget
                    (Some(VectorCell(id, Some 0, true)))
                    "Outro alvo continua vivo"

                for index in [ 2; 0 ] do
                    Expect.isTrue
                        (session.History
                         |> Seq.filter (hasGlobal "p")
                         |> Seq.exists (fun snapshot ->
                             let current = variable snapshot "p"

                             current.Value = VCellPtr target
                             && current.PointerTarget = Some(VectorCell(id, Some index, true))))
                        "O alvo vivo acompanha a mudança de índice"

            testCase "GC preserva ciclos com raiz e recolhe os que ficam inalcançáveis"
            <| fun _ ->
                let source =
                    String.concat
                        "\n"
                        [
                            declarations.Value
                            "func coleta():"
                            "    retorna"
                            "a = No(1)"
                            "a->prox = a"
                            "v = [nulo]"
                            "v[0] = v"
                            "vivo = verdadeiro"
                            "coleta()"
                            "a = nulo"
                            "v = nulo"
                            "coleta()"
                        ]

                let session = complete source

                let live =
                    session.History
                    |> Seq.find (fun snapshot ->
                        hasGlobal "vivo" snapshot && snapshot.Metrics.Interpreter.GcCollections > 0L)

                let sid = structId (variable live "a")
                let vid = vectorId (variable live "v")

                Expect.equal
                    (field live sid "prox").PointerTarget
                    (Some(HeapStruct sid))
                    "Ciclo de estrutura sobrevive à coleta com raiz"

                Expect.equal
                    ((vectorCells live vid).Head.PointerTarget)
                    (Some(HeapVector vid))
                    "Ciclo de vetor sobrevive à coleta com raiz"

                let final = session.CurrentSnapshot

                Expect.isFalse
                    (final.Structs.ContainsKey sid || final.Vectors.ContainsKey vid)
                    "Os mesmos objetos são removidos ao perder as raízes"

                Expect.isGreaterThan
                    final.Metrics.Interpreter.GcSweptObjects
                    live.Metrics.Interpreter.GcSweptObjects
                    "O GC registra a coleta"
        ]
