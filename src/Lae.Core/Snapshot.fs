namespace Lae.Core

open System.Collections.Generic
open Lae.Core.Diagnostics
open Lae.Core.Memory
open Lae.Core.Metrics
open Lae.Core.Machine

module Snapshot =

    type PointerTarget =
        | StackSlot of frameId: FrameId * varName: string * alive: bool
        | StructField of structId: StructId * fieldName: string * alive: bool
        | VectorCell of vectorId: VectorId * index: int option * alive: bool
        | HeapStruct of structId: StructId
        | HeapVector of vectorId: VectorId
        | NullTarget

    type StructSnapshot =
        { Id: StructId
          TypeName: string
          FieldOrder: string list
          Fields: Map<string, CellId> }

    type VectorSnapshot =
        { Id: VectorId
          Elements: CellId list }

    type CellSnapshot =
        { Id: CellId
          Value: Value
          FormattedValue: string
          PointerTarget: PointerTarget option
          Alive: bool
          IsConst: bool
          Origin: CellOrigin
          Lifetime: CellLifetime }

    type FrameSnapshot =
        { Id: FrameId
          Name: string
          Variables: Map<string, CellId>
          CallSpan: SourceSpan }

    type ExecutionSnapshot =
        { StepIndex: int
          CurrentSpan: SourceSpan
          Frames: FrameSnapshot list
          Cells: Map<CellId, CellSnapshot>
          Structs: Map<StructId, StructSnapshot>
          Vectors: Map<VectorId, VectorSnapshot>
          Output: string list
          Status: ExecutionStatus
          Metrics: MetricsReport }

    [<RequireQualifiedAccess>]
    module SnapshotBuilder =

        let private resolvePointerTarget
            (memory: CellStore)
            (vecIndexMap: Dictionary<CellId, VectorId * int>)
            (value: Value)
            : PointerTarget option =
            match value with
            | VNull -> Some NullTarget
            | VStructPtr sid -> Some (HeapStruct sid)
            | VVectorRef vid -> Some (HeapVector vid)
            | VCellPtr targetCid ->
                match memory.TryGet(targetCid) with
                | None -> None
                | Some targetCell ->
                    match targetCell.Origin with
                    | CellOrigin.GlobalVar name ->
                        Some (StackSlot (FrameId 0, name, targetCell.Alive))
                    | CellOrigin.LocalVar (fid, name) ->
                        Some (StackSlot (fid, name, targetCell.Alive))
                    | CellOrigin.StructField (sid, fieldName) ->
                        Some (PointerTarget.StructField (sid, fieldName, targetCell.Alive))
                    | CellOrigin.VectorElement vid ->
                        if targetCell.Alive then
                            match vecIndexMap.TryGetValue(targetCid) with
                            | true, (_, idx) -> Some (VectorCell (vid, Some idx, true))
                            | false, _ -> Some (VectorCell (vid, None, true))
                        else
                            Some (VectorCell (vid, None, false))
            | VNum _
            | VBool _
            | VString _ -> None

        /// Deep-projects live mutable MachineState into an immutable ExecutionSnapshot in O(|V| + |E|) without recursion (D-10, TRACE-02).
        let capture (state: MachineState) : ExecutionSnapshot =
            let vecIndexMap = Dictionary<CellId, VectorId * int>()
            for vec in state.Memory.AllVectors() do
                for idx = 0 to vec.Elements.Count - 1 do
                    vecIndexMap[vec.Elements[idx]] <- (vec.Id, idx)

            let structs =
                state.Memory.AllStructs()
                |> Seq.map (fun s ->
                    let fields =
                        s.Fields
                        |> Seq.map (fun kv -> kv.Key, kv.Value)
                        |> Map.ofSeq
                    let snap =
                        { Id = s.Id
                          TypeName = s.TypeName
                          FieldOrder = s.FieldOrder
                          Fields = fields }
                    s.Id, snap)
                |> Map.ofSeq

            let vectors =
                state.Memory.AllVectors()
                |> Seq.map (fun v ->
                    let snap =
                        { Id = v.Id
                          Elements = List.ofSeq v.Elements }
                    v.Id, snap)
                |> Map.ofSeq

            let frames =
                state.CallStack
                |> List.map (fun frame ->
                    let vars =
                        frame.Locals
                        |> Seq.map (fun kv -> kv.Key, kv.Value)
                        |> Map.ofSeq
                    { Id = frame.Id
                      Name = frame.Name
                      Variables = vars
                      CallSpan = frame.CallSpan })

            let cells =
                state.Memory.AllCells()
                |> Seq.map (fun cell ->
                    let snap =
                        { Id = cell.Id
                          Value = cell.Value
                          FormattedValue = formatValueWithStore state.Memory cell.Value
                          PointerTarget = resolvePointerTarget state.Memory vecIndexMap cell.Value
                          Alive = cell.Alive
                          IsConst = cell.IsConst
                          Origin = cell.Origin
                          Lifetime = cell.Lifetime }
                    cell.Id, snap)
                |> Map.ofSeq

            { StepIndex = state.StepCount
              CurrentSpan = state.CurrentSpan
              Frames = frames
              Cells = cells
              Structs = structs
              Vectors = vectors
              Output = List.ofSeq state.Output
              Status = state.Status
              Metrics = Machine.metricsReport state }

    /// Immutable snapshot history with a read-only navigation cursor (D-10).
    /// Moving the cursor via StepBack/Seek never mutates live MachineState.
    type SnapshotHistory(initialSnapshot: ExecutionSnapshot) =
        let snapshots = ResizeArray<ExecutionSnapshot>([ initialSnapshot ])
        let mutable cursor = 0

        member _.Count: int = snapshots.Count
        member _.CurrentIndex: int = cursor
        member _.Current: ExecutionSnapshot = snapshots[cursor]
        member _.All: IReadOnlyList<ExecutionSnapshot> = snapshots.AsReadOnly() :> IReadOnlyList<ExecutionSnapshot>

        member _.Append(snapshot: ExecutionSnapshot) : unit =
            snapshots.Add(snapshot)
            cursor <- snapshots.Count - 1

        member _.StepBack() : ExecutionSnapshot =
            if cursor > 0 then
                cursor <- cursor - 1
            snapshots[cursor]

        member _.Seek(index: int) : ExecutionSnapshot =
            let clamped = max 0 (min (snapshots.Count - 1) index)
            cursor <- clamped
            snapshots[cursor]

        member _.SnapToLatest() : unit =
            cursor <- snapshots.Count - 1
