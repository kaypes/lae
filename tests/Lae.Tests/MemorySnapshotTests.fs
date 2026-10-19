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
    testList "MemorySnapshot" [
        testCase "TRACE-02 tracer: snapshot projects Structs, Vectors, Frames, Output, and exact PointerTarget variants" <| fun () ->
            let src =
                "estrutura No:\n" +
                "    valor: Num\n" +
                "    prox: *No\n" +
                "a = No(42)\n" +
                "v = [10, 20]\n" +
                "p = &a->prox\n" +
                "q = &v[1]\n" +
                "imprima(a->valor)\n"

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
            Expect.equal aCell.PointerTarget (Some (PointerTarget.HeapStruct sid)) "a deve apontar para HeapStruct"

            let structSnap =
                match Map.tryFind sid snap.Structs with
                | Some s -> s
                | None -> failtestf "StructSnapshot %A ausente em snap.Structs" sid
            Expect.equal structSnap.TypeName "No" "TypeName deve ser No"
            Expect.equal structSnap.FieldOrder [ "valor"; "prox" ] "FieldOrder deve preservar ordem declarada"
            Expect.equal snap.Cells[structSnap.Fields["valor"]].Value (VNum 42.0) "a->valor deve ser 42"
            Expect.equal snap.Cells[structSnap.Fields["prox"]].PointerTarget (Some NullTarget) "a->prox deve ser NullTarget"

            let vCell = getGlobalCell snap "v"
            let vid =
                match vCell.Value with
                | VVectorRef id -> id
                | other -> failtestf "Esperava VVectorRef em 'v', obteve %A" other
            Expect.equal vCell.PointerTarget (Some (PointerTarget.HeapVector vid)) "v deve apontar para HeapVector"

            let vecSnap =
                match Map.tryFind vid snap.Vectors with
                | Some v -> v
                | None -> failtestf "VectorSnapshot %A ausente em snap.Vectors" vid
            Expect.equal vecSnap.Elements.Length 2 "Vetor v deve ter 2 elementos"
            Expect.equal snap.Cells[vecSnap.Elements[0]].Value (VNum 10.0) "v[0] == 10"
            Expect.equal snap.Cells[vecSnap.Elements[1]].Value (VNum 20.0) "v[1] == 20"

            let pCell = getGlobalCell snap "p"
            Expect.equal pCell.PointerTarget (Some (PointerTarget.StructField (sid, "prox", true))) "p deve apontar para StructField (sid, prox, true)"

            let qCell = getGlobalCell snap "q"
            Expect.equal qCell.PointerTarget (Some (VectorCell (vid, Some 1, true))) "q deve apontar para VectorCell (vid, Some 1, true)"
    ]
