namespace Lae.Core

open System
open System.Collections.Generic
open System.Text.Encodings.Web
open System.Text.Json
open System.Text.Json.Serialization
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

    type TraceLimitPolicy =
        | TruncateAndContinue
        | StopExecution

    type TraceOptions =
        { Enabled: bool
          MaxTraceSnapshots: int option
          LimitPolicy: TraceLimitPolicy
          RecordEvents: bool }

    [<RequireQualifiedAccess>]
    module TraceOptions =
        let defaults: TraceOptions =
            { Enabled = true
              MaxTraceSnapshots = Some 10_000
              LimitPolicy = TruncateAndContinue
              RecordEvents = true }

        let disabled: TraceOptions =
            { Enabled = false
              MaxTraceSnapshots = None
              LimitPolicy = TruncateAndContinue
              RecordEvents = false }

    type TraceStatus =
        | Active
        | Disabled
        | Truncated of maxSnapshots: int * droppedSnapshots: int
        | LimitReached of maxSnapshots: int

    /// Immutable snapshot history with a read-only navigation cursor (D-10, TRACE-03).
    /// Moving the cursor via StepBack/Seek never mutates live MachineState.
    type SnapshotHistory(initialSnapshot: ExecutionSnapshot, traceOptions: TraceOptions) =
        let snapshots = ResizeArray<ExecutionSnapshot>([ initialSnapshot ])
        let mutable cursor = 0
        let mutable droppedCount = 0
        let mutable status =
            if traceOptions.Enabled then TraceStatus.Active else TraceStatus.Disabled

        new(initialSnapshot: ExecutionSnapshot) =
            SnapshotHistory(initialSnapshot, TraceOptions.defaults)

        member _.Count: int = snapshots.Count
        member _.CurrentIndex: int = cursor
        member _.Current: ExecutionSnapshot = snapshots[cursor]
        member _.All: IReadOnlyList<ExecutionSnapshot> = snapshots.AsReadOnly() :> IReadOnlyList<ExecutionSnapshot>
        member _.Status: TraceStatus = status
        member _.DroppedCount: int = droppedCount
        member _.CanAppend: bool =
            if not traceOptions.Enabled then
                false
            else
                match traceOptions.MaxTraceSnapshots with
                | Some maxSnaps -> snapshots.Count < maxSnaps
                | None -> true

        member _.TryRecord(capture: unit -> ExecutionSnapshot) : bool =
            if not traceOptions.Enabled then
                true
            else
                match traceOptions.MaxTraceSnapshots with
                | Some maxSnaps when snapshots.Count >= maxSnaps ->
                    match traceOptions.LimitPolicy with
                    | TruncateAndContinue ->
                        droppedCount <- droppedCount + 1
                        status <- TraceStatus.Truncated (maxSnaps, droppedCount)
                        true
                    | StopExecution ->
                        status <- TraceStatus.LimitReached maxSnaps
                        false
                | _ ->
                    let snapshot = capture ()
                    snapshots.Add(snapshot)
                    cursor <- snapshots.Count - 1
                    true

        member this.TryAppend(snapshot: ExecutionSnapshot) : bool =
            this.TryRecord(fun () -> snapshot)

        member this.Append(snapshot: ExecutionSnapshot) : unit =
            this.TryAppend(snapshot) |> ignore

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

    /// Versioned deterministic JSON serializer for ExecutionSnapshot and full trace sequences (TRACE-03).
    /// Uses pure BCL System.Text.Json over flat ID-indexed DTOs with sorted IDs and ordinal-sorted map keys.
    [<RequireQualifiedAccess>]
    module TraceJson =

        let [<Literal>] SchemaVersion = "1.0"

        type SourceSpanDto =
            { StartLine: int
              StartCol: int
              EndLine: int
              EndCol: int }

        type DsaMetricsDto =
            { Comparisons: int64
              Allocations: int64
              Writes: int64
              Calls: int64
              PointerDereferences: int64
              VectorIndexOps: int64
              VectorLengthOps: int64
              VectorAppendOps: int64
              VectorInsertOps: int64
              VectorRemoveOps: int64
              VectorShifts: int64
              MembershipScans: int64
              MembershipProbes: int64
              TotalOperations: int64 }

        type InterpreterMetricsDto =
            { TotalSteps: int64
              CekTransitions: int64
              GcCollections: int64
              GcSweptObjects: int64
              SnapshotsCaptured: int64
              SnapshotsDropped: int64 }

        type MetricsReportDto =
            { Dsa: DsaMetricsDto
              Interpreter: InterpreterMetricsDto }

        type ValueDto =
            { Kind: string
              Number: Nullable<float>
              Bool: Nullable<bool>
              Text: string
              TargetId: Nullable<int> }

        [<AllowNullLiteral>]
        type PointerTargetDto
            (
                kind: string,
                frameId: Nullable<int>,
                structId: Nullable<int>,
                vectorId: Nullable<int>,
                name: string,
                index: Nullable<int>,
                alive: Nullable<bool>
            ) =
            member _.Kind = kind
            member _.FrameId = frameId
            member _.StructId = structId
            member _.VectorId = vectorId
            member _.Name = name
            member _.Index = index
            member _.Alive = alive

        type CellOriginDto =
            { Kind: string
              FrameId: Nullable<int>
              StructId: Nullable<int>
              VectorId: Nullable<int>
              Name: string }

        type CellDto =
            { Id: int
              Value: ValueDto
              FormattedValue: string
              PointerTarget: PointerTargetDto
              Alive: bool
              IsConst: bool
              Origin: CellOriginDto
              Lifetime: string }

        type StructDto =
            { Id: int
              TypeName: string
              FieldOrder: string array
              Fields: SortedDictionary<string, int> }

        type VectorDto =
            { Id: int
              Elements: int array }

        type FrameDto =
            { Id: int
              Name: string
              Variables: SortedDictionary<string, int>
              CallSpan: SourceSpanDto }

        [<AllowNullLiteral>]
        type DiagnosticDto
            (
                code: string,
                category: string,
                message: string,
                span: SourceSpanDto,
                hint: string
            ) =
            member _.Code = code
            member _.Category = category
            member _.Message = message
            member _.Span = span
            member _.Hint = hint

        type ExecutionStatusDto =
            { Kind: string
              Diagnostic: DiagnosticDto }

        type ExecutionSnapshotDto =
            { StepIndex: int
              CurrentSpan: SourceSpanDto
              Frames: FrameDto array
              Cells: CellDto array
              Structs: StructDto array
              Vectors: VectorDto array
              Output: string array
              Status: ExecutionStatusDto
              Metrics: MetricsReportDto }

        type TraceStatusDto =
            { Kind: string
              MaxSnapshots: Nullable<int>
              DroppedSnapshots: Nullable<int> }

        type SnapshotEnvelopeDto =
            { SchemaVersion: string
              Snapshot: ExecutionSnapshotDto }

        type TraceEnvelopeDto =
            { SchemaVersion: string
              TraceStatus: TraceStatusDto
              FinalStatus: ExecutionStatusDto
              Metrics: MetricsReportDto
              Output: string array
              Snapshots: ExecutionSnapshotDto array }

        let private createJsonOptions (indented: bool) =
            let opts = JsonSerializerOptions()
            opts.PropertyNamingPolicy <- JsonNamingPolicy.CamelCase
            opts.DefaultIgnoreCondition <- JsonIgnoreCondition.WhenWritingNull
            opts.Encoder <- JavaScriptEncoder.UnsafeRelaxedJsonEscaping
            opts.WriteIndented <- indented
            opts

        let private compactOptions = createJsonOptions false
        let private indentedOptions = createJsonOptions true

        let private toSpanDto (s: SourceSpan) : SourceSpanDto =
            { StartLine = s.StartLine
              StartCol = s.StartCol
              EndLine = s.EndLine
              EndCol = s.EndCol }

        let private toDsaMetricsDto (m: DsaMetrics) : DsaMetricsDto =
            { Comparisons = m.Comparisons
              Allocations = m.Allocations
              Writes = m.Writes
              Calls = m.Calls
              PointerDereferences = m.PointerDereferences
              VectorIndexOps = m.VectorIndexOps
              VectorLengthOps = m.VectorLengthOps
              VectorAppendOps = m.VectorAppendOps
              VectorInsertOps = m.VectorInsertOps
              VectorRemoveOps = m.VectorRemoveOps
              VectorShifts = m.VectorShifts
              MembershipScans = m.MembershipScans
              MembershipProbes = m.MembershipProbes
              TotalOperations = m.TotalOperations }

        let private toInterpreterMetricsDto (m: InterpreterMetrics) : InterpreterMetricsDto =
            { TotalSteps = m.TotalSteps
              CekTransitions = m.CekTransitions
              GcCollections = m.GcCollections
              GcSweptObjects = m.GcSweptObjects
              SnapshotsCaptured = m.SnapshotsCaptured
              SnapshotsDropped = m.SnapshotsDropped }

        let private toMetricsReportDto (r: MetricsReport) : MetricsReportDto =
            { Dsa = toDsaMetricsDto r.Dsa
              Interpreter = toInterpreterMetricsDto r.Interpreter }

        let private toValueDto (v: Value) : ValueDto =
            match v with
            | VNum n ->
                { Kind = "num"
                  Number = Nullable n
                  Bool = Nullable()
                  Text = null
                  TargetId = Nullable() }
            | VBool b ->
                { Kind = "bool"
                  Number = Nullable()
                  Bool = Nullable b
                  Text = null
                  TargetId = Nullable() }
            | VString s ->
                { Kind = "string"
                  Number = Nullable()
                  Bool = Nullable()
                  Text = s
                  TargetId = Nullable() }
            | VNull ->
                { Kind = "null"
                  Number = Nullable()
                  Bool = Nullable()
                  Text = null
                  TargetId = Nullable() }
            | VCellPtr (CellId id) ->
                { Kind = "cellPtr"
                  Number = Nullable()
                  Bool = Nullable()
                  Text = null
                  TargetId = Nullable id }
            | VStructPtr (StructId id) ->
                { Kind = "structPtr"
                  Number = Nullable()
                  Bool = Nullable()
                  Text = null
                  TargetId = Nullable id }
            | VVectorRef (VectorId id) ->
                { Kind = "vectorRef"
                  Number = Nullable()
                  Bool = Nullable()
                  Text = null
                  TargetId = Nullable id }

        let private toPointerTargetDto (pt: PointerTarget option) : PointerTargetDto =
            match pt with
            | None -> null
            | Some (StackSlot (FrameId fid, name, alive)) ->
                PointerTargetDto("stackSlot", Nullable fid, Nullable(), Nullable(), name, Nullable(), Nullable alive)
            | Some (PointerTarget.StructField (StructId sid, name, alive)) ->
                PointerTargetDto("structField", Nullable(), Nullable sid, Nullable(), name, Nullable(), Nullable alive)
            | Some (VectorCell (VectorId vid, idxOpt, alive)) ->
                let idx =
                    match idxOpt with
                    | Some i -> Nullable i
                    | None -> Nullable()
                PointerTargetDto("vectorCell", Nullable(), Nullable(), Nullable vid, null, idx, Nullable alive)
            | Some (PointerTarget.HeapStruct (StructId sid)) ->
                PointerTargetDto("heapStruct", Nullable(), Nullable sid, Nullable(), null, Nullable(), Nullable())
            | Some (PointerTarget.HeapVector (VectorId vid)) ->
                PointerTargetDto("heapVector", Nullable(), Nullable(), Nullable vid, null, Nullable(), Nullable())
            | Some NullTarget ->
                PointerTargetDto("nullTarget", Nullable(), Nullable(), Nullable(), null, Nullable(), Nullable())

        let private toCellOriginDto (origin: CellOrigin) : CellOriginDto =
            match origin with
            | CellOrigin.GlobalVar name ->
                { Kind = "globalVar"
                  FrameId = Nullable()
                  StructId = Nullable()
                  VectorId = Nullable()
                  Name = name }
            | CellOrigin.LocalVar (FrameId fid, name) ->
                { Kind = "localVar"
                  FrameId = Nullable fid
                  StructId = Nullable()
                  VectorId = Nullable()
                  Name = name }
            | CellOrigin.StructField (StructId sid, name) ->
                { Kind = "structField"
                  FrameId = Nullable()
                  StructId = Nullable sid
                  VectorId = Nullable()
                  Name = name }
            | CellOrigin.VectorElement (VectorId vid) ->
                { Kind = "vectorElement"
                  FrameId = Nullable()
                  StructId = Nullable()
                  VectorId = Nullable vid
                  Name = null }

        let private toLifetimeString (lifetime: CellLifetime) : string =
            match lifetime with
            | Global -> "global"
            | StackFrame (FrameId fid) -> sprintf "stackFrame:%d" fid
            | CellLifetime.HeapStruct (StructId sid) -> sprintf "heapStruct:%d" sid
            | CellLifetime.HeapVector (VectorId vid) -> sprintf "heapVector:%d" vid

        let private toSortedCellMap (m: Map<string, CellId>) : SortedDictionary<string, int> =
            let dict = SortedDictionary<string, int>(StringComparer.Ordinal)
            for KeyValue (k, CellId id) in m do
                dict[k] <- id
            dict

        let private toDiagnosticDto (d: Diagnostic) : DiagnosticDto =
            let category =
                match d.Category with
                | Lexical -> "lexical"
                | Syntax -> "syntax"
                | Runtime -> "runtime"
            let hint =
                match d.Hint with
                | Some h -> h
                | None -> null
            DiagnosticDto(d.Code, category, d.Message, toSpanDto d.Span, hint)

        let private toExecutionStatusDto (status: ExecutionStatus) : ExecutionStatusDto =
            match status with
            | Ready -> { Kind = "ready"; Diagnostic = null }
            | Running -> { Kind = "running"; Diagnostic = null }
            | Paused -> { Kind = "paused"; Diagnostic = null }
            | Completed -> { Kind = "completed"; Diagnostic = null }
            | Faulted diag -> { Kind = "faulted"; Diagnostic = toDiagnosticDto diag }

        let private toTraceStatusDto (status: TraceStatus) : TraceStatusDto =
            match status with
            | Active ->
                { Kind = "active"
                  MaxSnapshots = Nullable()
                  DroppedSnapshots = Nullable() }
            | Disabled ->
                { Kind = "disabled"
                  MaxSnapshots = Nullable()
                  DroppedSnapshots = Nullable() }
            | Truncated (maxSnaps, dropped) ->
                { Kind = "truncated"
                  MaxSnapshots = Nullable maxSnaps
                  DroppedSnapshots = Nullable dropped }
            | LimitReached maxSnaps ->
                { Kind = "limitReached"
                  MaxSnapshots = Nullable maxSnaps
                  DroppedSnapshots = Nullable() }

        let private toSnapshotDto (snap: ExecutionSnapshot) : ExecutionSnapshotDto =
            let frames =
                snap.Frames
                |> List.map (fun f ->
                    let (FrameId fid) = f.Id
                    { Id = fid
                      Name = f.Name
                      Variables = toSortedCellMap f.Variables
                      CallSpan = toSpanDto f.CallSpan })
                |> Array.ofList

            let cells =
                snap.Cells
                |> Map.toSeq
                |> Seq.sortBy (fun (CellId id, _) -> id)
                |> Seq.map (fun (CellId id, c) ->
                    { Id = id
                      Value = toValueDto c.Value
                      FormattedValue = c.FormattedValue
                      PointerTarget = toPointerTargetDto c.PointerTarget
                      Alive = c.Alive
                      IsConst = c.IsConst
                      Origin = toCellOriginDto c.Origin
                      Lifetime = toLifetimeString c.Lifetime })
                |> Array.ofSeq

            let structs =
                snap.Structs
                |> Map.toSeq
                |> Seq.sortBy (fun (StructId id, _) -> id)
                |> Seq.map (fun (StructId id, s) ->
                    { Id = id
                      TypeName = s.TypeName
                      FieldOrder = Array.ofList s.FieldOrder
                      Fields = toSortedCellMap s.Fields })
                |> Array.ofSeq

            let vectors =
                snap.Vectors
                |> Map.toSeq
                |> Seq.sortBy (fun (VectorId id, _) -> id)
                |> Seq.map (fun (VectorId id, v) ->
                    { Id = id
                      Elements = v.Elements |> List.map (fun (CellId cid) -> cid) |> Array.ofList })
                |> Array.ofSeq

            { StepIndex = snap.StepIndex
              CurrentSpan = toSpanDto snap.CurrentSpan
              Frames = frames
              Cells = cells
              Structs = structs
              Vectors = vectors
              Output = Array.ofList snap.Output
              Status = toExecutionStatusDto snap.Status
              Metrics = toMetricsReportDto snap.Metrics }

        let serializeSnapshot (indented: bool) (snapshot: ExecutionSnapshot) : string =
            let envelope =
                { SchemaVersion = SchemaVersion
                  Snapshot = toSnapshotDto snapshot }
            let opts = if indented then indentedOptions else compactOptions
            JsonSerializer.Serialize(envelope, opts)

        let serializeTrace
            (indented: bool)
            (traceStatus: TraceStatus)
            (finalStatus: ExecutionStatus)
            (metrics: MetricsReport)
            (output: IReadOnlyList<string>)
            (snapshots: IReadOnlyList<ExecutionSnapshot>)
            : string =
            let snapDtos =
                snapshots
                |> Seq.map toSnapshotDto
                |> Array.ofSeq
            let envelope =
                { SchemaVersion = SchemaVersion
                  TraceStatus = toTraceStatusDto traceStatus
                  FinalStatus = toExecutionStatusDto finalStatus
                  Metrics = toMetricsReportDto metrics
                  Output = Array.ofSeq output
                  Snapshots = snapDtos }
            let opts = if indented then indentedOptions else compactOptions
            JsonSerializer.Serialize(envelope, opts)
