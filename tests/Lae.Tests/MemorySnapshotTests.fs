module Lae.Tests.MemorySnapshotTests

open System.Threading
open Expecto
open Lae.Core.Diagnostics
open Lae.Core.Memory
open Lae.Core.Machine
open Lae.Core.Snapshot
open Lae.Core.Api

let private createOk (source: string) : ExecutionSession =
    match LaeEngine.createSession source None with
    | Ok session -> session
    | Error diag -> failtestf "Falha inesperada ao criar sessão:\n%s" (formatDiagnostic source diag)

let private getGlobalCell (snap: ExecutionSnapshot) (name: string) : CellSnapshot =
    let globalFrame = snap.Frames |> List.last

    match Map.tryFind name globalFrame.Variables with
    | Some cid -> snap.Cells[cid]
    | None -> failtestf "Variável global '%s' não encontrada no snapshot." name

[<Tests>]
let memorySnapshotTests =
    testList
        "MemorySnapshot"
        [
            testCase
                "TRACE-02 tracer: snapshot projects Structs, Vectors, Frames, Output, and exact PointerTarget variants"
            <| fun () ->
                let src =
                    "estrutura No:\n"
                    + "    valor: Num\n"
                    + "    prox: *No\n"
                    + "a = No(42)\n"
                    + "v = [10, 20]\n"
                    + "p = &a->prox\n"
                    + "q = &v[1]\n"
                    + "imprima(a->valor)\n"

                let session = createOk src
                let _ = session.RunToEnd(CancellationToken.None)
                Expect.equal session.Status ExecutionStatus.Completed "Programa tracer deve completar com sucesso"

                let snap = session.CurrentSnapshot
                Expect.equal snap.Frames.Length 1 "Deve haver 1 frame (<global>)"
                Expect.equal snap.Output [ "42" ] "Output acumulado deve conter '42'"

                let aCell = getGlobalCell snap "a"

                let sid =
                    match aCell.Value with
                    | VStructPtr id -> id
                    | other -> failtestf "Esperava VStructPtr em 'a', obteve %A" other

                Expect.equal aCell.PointerTarget (Some(PointerTarget.HeapStruct sid)) "a deve apontar para HeapStruct"

                let structSnap =
                    match Map.tryFind sid snap.Structs with
                    | Some s -> s
                    | None -> failtestf "StructSnapshot %A ausente em snap.Structs" sid

                Expect.equal structSnap.TypeName "No" "TypeName deve ser No"
                Expect.equal structSnap.FieldOrder [ "valor"; "prox" ] "FieldOrder deve preservar ordem declarada"
                Expect.equal snap.Cells[structSnap.Fields["valor"]].Value (VNum 42.0) "a->valor deve ser 42"

                Expect.equal
                    snap.Cells[structSnap.Fields["prox"]].PointerTarget
                    (Some NullTarget)
                    "a->prox deve ser NullTarget"

                let vCell = getGlobalCell snap "v"

                let vid =
                    match vCell.Value with
                    | VVectorRef id -> id
                    | other -> failtestf "Esperava VVectorRef em 'v', obteve %A" other

                Expect.equal vCell.PointerTarget (Some(PointerTarget.HeapVector vid)) "v deve apontar para HeapVector"

                let vecSnap =
                    match Map.tryFind vid snap.Vectors with
                    | Some v -> v
                    | None -> failtestf "VectorSnapshot %A ausente em snap.Vectors" vid

                Expect.equal vecSnap.Elements.Length 2 "Vetor v deve ter 2 elementos"
                Expect.equal snap.Cells[vecSnap.Elements[0]].Value (VNum 10.0) "v[0] == 10"
                Expect.equal snap.Cells[vecSnap.Elements[1]].Value (VNum 20.0) "v[1] == 20"

                let pCell = getGlobalCell snap "p"

                Expect.equal
                    pCell.PointerTarget
                    (Some(PointerTarget.StructField(sid, "prox", true)))
                    "p deve apontar para StructField (sid, prox, true)"

                let qCell = getGlobalCell snap "q"

                Expect.equal
                    qCell.PointerTarget
                    (Some(VectorCell(vid, Some 1, true)))
                    "q deve apontar para VectorCell (vid, Some 1, true)"

            testCase "TRACE-02: VectorCell PointerTarget tracks index shift on inserir and invalidation on remover"
            <| fun () ->
                let src =
                    "v = [10, 20, 30]\n" + "p = &v[1]\n" + "inserir(v, 0, 5)\n" + "remover(v, 2)\n"

                let session = createOk src
                let _ = session.Step() // v = [10, 20, 30]
                let _ = session.Step() // p = &v[1]
                let snapAfterPtr = session.CurrentSnapshot

                let vid =
                    match (getGlobalCell snapAfterPtr "v").Value with
                    | VVectorRef id -> id
                    | other -> failtestf "Esperava VVectorRef em 'v', obteve %A" other

                let pCellAfterPtr = getGlobalCell snapAfterPtr "p"

                let targetCid =
                    match pCellAfterPtr.Value with
                    | VCellPtr cid -> cid
                    | other -> failtestf "Esperava VCellPtr em 'p', obteve %A" other

                Expect.equal
                    pCellAfterPtr.PointerTarget
                    (Some(VectorCell(vid, Some 1, true)))
                    "Após p = &v[1], PointerTarget deve apontar para índice 1 vivo"

                let _ = session.Step() // inserir(v, 0, 5)
                let snapAfterInsert = session.CurrentSnapshot
                let pCellAfterInsert = getGlobalCell snapAfterInsert "p"

                Expect.equal
                    pCellAfterInsert.Value
                    (VCellPtr targetCid)
                    "CellId referenciado por p deve permanecer idêntico após inserir"

                Expect.equal
                    pCellAfterInsert.PointerTarget
                    (Some(VectorCell(vid, Some 2, true)))
                    "Após inserir(v, 0, 5), PointerTarget deve deslocar para índice 2 vivo"

                Expect.equal snapAfterInsert.Vectors[vid].Elements.Length 4 "Vetor deve ter 4 elementos após inserir"

                let _ = session.Step() // remover(v, 2)
                let snapAfterRemove = session.CurrentSnapshot
                let pCellAfterRemove = getGlobalCell snapAfterRemove "p"
                Expect.equal pCellAfterRemove.Value (VCellPtr targetCid) "CellId em p continua o mesmo após remover"

                Expect.equal
                    pCellAfterRemove.PointerTarget
                    (Some(VectorCell(vid, None, false)))
                    "Após remover(v, 2), PointerTarget deve ser VectorCell (vid, None, false)"

                Expect.equal snapAfterRemove.Vectors[vid].Elements.Length 3 "Vetor deve ter 3 elementos após remover"

            testCase "TRACE-02: StepBack and Seek preserve historical VectorSnapshot and PointerTarget immutably"
            <| fun () ->
                let src =
                    "v = [10, 20, 30]\n" + "p = &v[1]\n" + "inserir(v, 0, 5)\n" + "remover(v, 2)\n"

                let session = createOk src
                let _ = session.Step() // step 1: v = [10, 20, 30]
                let _ = session.Step() // step 2: p = &v[1]
                let _ = session.Step() // step 3: inserir(v, 0, 5)
                let insertSnapIndex = session.History.Count - 1
                let _ = session.Step() // step 4: remover(v, 2)

                let vid =
                    match (getGlobalCell session.CurrentSnapshot "v").Value with
                    | VVectorRef id -> id
                    | other -> failtestf "Esperava VVectorRef em 'v', obteve %A" other

                Expect.equal
                    (getGlobalCell session.CurrentSnapshot "p").PointerTarget
                    (Some(VectorCell(vid, None, false)))
                    "Snapshot final deve mostrar célula removida"

                let backSnap = session.StepBack()
                Expect.equal backSnap.StepIndex insertSnapIndex "StepBack deve retornar ao snapshot após inserir"

                Expect.equal
                    (getGlobalCell backSnap "p").PointerTarget
                    (Some(VectorCell(vid, Some 2, true)))
                    "Snapshot anterior via StepBack deve preservar VectorCell (vid, Some 2, true)"

                Expect.equal
                    backSnap.Vectors[vid].Elements.Length
                    4
                    "Snapshot anterior via StepBack deve preservar 4 elementos imutavelmente"

                let seekSnap = session.Seek(insertSnapIndex)

                Expect.equal
                    (getGlobalCell seekSnap "p").PointerTarget
                    (Some(VectorCell(vid, Some 2, true)))
                    "Snapshot via Seek deve preservar VectorCell (vid, Some 2, true)"

                Expect.equal
                    seekSnap.Vectors[vid].Elements.Length
                    4
                    "Snapshot via Seek deve preservar 4 elementos imutavelmente"

            testCase "TRACE-02: Escaping stack pointer projects as StackSlot (frameId, varName, false) after frame pop"
            <| fun () ->
                let src = "func f():\n" + "    x = 99\n" + "    retorna &x\n" + "p = f()\n"

                let session = createOk src
                let _ = session.RunToEnd(CancellationToken.None)

                Expect.equal
                    session.Status
                    ExecutionStatus.Completed
                    "Programa com retorno de &x (sem deref) deve completar"

                let snap = session.CurrentSnapshot
                let pCell = getGlobalCell snap "p"

                match pCell.PointerTarget with
                | Some(StackSlot(frameId, varName, alive)) ->
                    Expect.notEqual
                        frameId
                        (FrameId 0)
                        "frameId da variável local escapante não deve ser FrameId 0 (<global>)"

                    Expect.equal varName "x" "varName da referência escapante deve ser 'x'"
                    Expect.isFalse alive "alive deve ser false após o pop do frame de f()"
                | other -> failtestf "Esperava Some (StackSlot (frameId, \"x\", false)), obteve %A" other

            testCase
                "TRACE-02: Cyclic structs and self-referential vectors snapshot safely with cycle-safe FormattedValue"
            <| fun () ->
                let src =
                    "estrutura No:\n"
                    + "    valor: Num\n"
                    + "    prox: *No\n"
                    + "a = No(1)\n"
                    + "b = No(2)\n"
                    + "a->prox = b\n"
                    + "b->prox = a\n"
                    + "v = [1]\n"
                    + "v[0] = v\n"

                let session = createOk src
                let mutable steps = 0

                while session.Status <> ExecutionStatus.Completed && steps < 100 do
                    let _ = session.Step()
                    steps <- steps + 1

                Expect.equal
                    session.Status
                    ExecutionStatus.Completed
                    "Programa cíclico deve completar sem travar ou estourar pilha"

                let snap = session.CurrentSnapshot
                let aCell = getGlobalCell snap "a"
                let bCell = getGlobalCell snap "b"
                let vCell = getGlobalCell snap "v"

                let sidA =
                    match aCell.Value with
                    | VStructPtr id -> id
                    | other -> failtestf "Esperava VStructPtr em 'a', obteve %A" other

                let sidB =
                    match bCell.Value with
                    | VStructPtr id -> id
                    | other -> failtestf "Esperava VStructPtr em 'b', obteve %A" other

                let vid =
                    match vCell.Value with
                    | VVectorRef id -> id
                    | other -> failtestf "Esperava VVectorRef em 'v', obteve %A" other

                Expect.equal
                    snap.Cells[snap.Structs[sidA].Fields["prox"]].PointerTarget
                    (Some(PointerTarget.HeapStruct sidB))
                    "a->prox deve apontar para HeapStruct sidB"

                Expect.equal
                    snap.Cells[snap.Structs[sidB].Fields["prox"]].PointerTarget
                    (Some(PointerTarget.HeapStruct sidA))
                    "b->prox deve apontar para HeapStruct sidA"

                Expect.equal
                    snap.Cells[snap.Vectors[vid].Elements[0]].PointerTarget
                    (Some(PointerTarget.HeapVector vid))
                    "v[0] deve apontar para HeapVector vid"

                Expect.stringContains
                    aCell.FormattedValue
                    "<ciclo"
                    "FormattedValue de estrutura cíclica deve conter '<ciclo'"

                Expect.stringContains
                    vCell.FormattedValue
                    "<ciclo"
                    "FormattedValue de vetor cíclico deve conter '<ciclo'"

            testCase
                "TRACE-02: NullTarget, multi-frame recursive call stack, CurrentSpan, and accumulated imprima output"
            <| fun () ->
                let src =
                    "func fatorial(n):\n"
                    + "    se n <= 1:\n"
                    + "        retorna 1\n"
                    + "    retorna n * fatorial(n - 1)\n"
                    + "p = nulo\n"
                    + "r = fatorial(3)\n"
                    + "imprima(r)\n"

                let session = createOk src
                let mutable maxFrameDepth = 0
                let mutable deepSnapshot: ExecutionSnapshot option = None
                let mutable guard = 0

                while session.Status <> ExecutionStatus.Completed && guard < 200 do
                    let _ = session.Step()
                    let cur = session.CurrentSnapshot

                    if cur.Frames.Length > maxFrameDepth then
                        maxFrameDepth <- cur.Frames.Length
                        deepSnapshot <- Some cur

                    guard <- guard + 1

                Expect.equal session.Status ExecutionStatus.Completed "Programa fatorial deve completar"

                Expect.isGreaterThanOrEqual
                    maxFrameDepth
                    4
                    "fatorial(3) deve atingir >= 4 frames (<global> + 3 frames recursivos)"

                let deep =
                    match deepSnapshot with
                    | Some s -> s
                    | None -> failtest "Snapshot de pilha profunda não capturado"

                let localNCellIds =
                    deep.Frames
                    |> List.filter (fun f -> f.Name = "fatorial")
                    |> List.map (fun f -> f.Variables["n"])

                Expect.equal
                    (Set.ofList localNCellIds).Count
                    localNCellIds.Length
                    "Cada frame recursivo deve ter CellId isolado para 'n'"

                Expect.isGreaterThan deep.CurrentSpan.StartLine 0 "CurrentSpan deve ter linha válida durante recursão"

                let finalSnap = session.CurrentSnapshot
                let pCell = getGlobalCell finalSnap "p"
                Expect.equal pCell.PointerTarget (Some NullTarget) "p = nulo deve resolver para Some NullTarget"
                Expect.equal finalSnap.Output [ "6" ] "Output acumulado deve conter '6'"
        ]
