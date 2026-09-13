namespace Lae.Core

open System.Collections.Generic
open Lae.Core.Diagnostics
open Lae.Core.Memory
open Lae.Core.Machine

module Snapshot =

    type CellSnapshot =
        { Id: CellId
          Value: Value
          FormattedValue: string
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
          Output: string list
          Status: ExecutionStatus }

    [<RequireQualifiedAccess>]
    module SnapshotBuilder =
        /// Deep-projects live mutable MachineState into an immutable ExecutionSnapshot (D-10).
        let capture (state: MachineState) : ExecutionSnapshot =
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
                          FormattedValue = formatValue cell.Value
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
              Output = List.ofSeq state.Output
              Status = state.Status }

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
