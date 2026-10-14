namespace Lae.Core

open System
open System.Collections.Generic
open System.Text.Encodings.Web
open System.Text.Json
open System.Text.Json.Serialization
open Lae.Core.Diagnostics
open Lae.Core.Machine
open Lae.Core.Memory
open Lae.Core.Metrics

module Snapshot =
    type PointerTarget =
        | StackSlot of frameId: FrameId * varName: string * alive: bool
        | StructField of structId: StructId * fieldName: string * alive: bool
        | VectorCell of vectorId: VectorId * index: int option * alive: bool
        | HeapStruct of structId: StructId
        | HeapVector of vectorId: VectorId
        | NullTarget

    type StructSnapshot =
        {
            Id: StructId
            TypeName: string
            FieldOrder: string list
            Fields: Map<string, CellId>
        }

    type VectorSnapshot = { Id: VectorId; Elements: CellId list }

    type CellSnapshot =
        {
            Id: CellId
            Value: Value
            FormattedValue: string
            PointerTarget: PointerTarget option
            Alive: bool
            IsConst: bool
            Origin: CellOrigin
            Lifetime: CellLifetime
        }

    type FrameSnapshot =
        {
            Id: FrameId
            Name: string
            Variables: Map<string, CellId>
            CallSpan: SourceSpan
        }

    type ExecutionSnapshot =
        {
            StepIndex: int
            CurrentSpan: SourceSpan
            Frames: FrameSnapshot list
            Cells: Map<CellId, CellSnapshot>
            Structs: Map<StructId, StructSnapshot>
            Vectors: Map<VectorId, VectorSnapshot>
            Output: string list
            Status: ExecutionStatus
            Metrics: MetricsReport
        }

    module SnapshotBuilder =
        let private readMap items =
            items |> Seq.map (fun (KeyValue(name, value)) -> name, value) |> Map.ofSeq

        let capture (state: MachineState) =
            let memory = state.Memory
            let indices = Dictionary<CellId, int>()

            let vectors =
                memory.AllVectors()
                |> Seq.map (fun vector ->
                    let elements = List.ofSeq vector.Elements
                    List.iteri (fun index cell -> indices[cell] <- index) elements
                    vector.Id, { Id = vector.Id; Elements = elements })
                |> Map.ofSeq

            let structures =
                memory.AllStructs()
                |> Seq.map (fun instance ->
                    instance.Id,
                    {
                        Id = instance.Id
                        TypeName = instance.TypeName
                        FieldOrder = instance.FieldOrder
                        Fields = readMap instance.Fields
                    })
                |> Map.ofSeq

            let pointerTarget =
                function
                | VNull -> Some NullTarget
                | VStructPtr id -> Some(HeapStruct id)
                | VVectorRef id -> Some(HeapVector id)
                | VCellPtr id ->
                    memory.TryGet id
                    |> Option.map (fun cell ->
                        match cell.Origin with
                        | GlobalVar name -> StackSlot(FrameId 0, name, cell.Alive)
                        | LocalVar(frame, name) -> StackSlot(frame, name, cell.Alive)
                        | CellOrigin.StructField(parent, name) -> StructField(parent, name, cell.Alive)
                        | VectorElement parent ->
                            match indices.TryGetValue id with
                            | true, index when cell.Alive -> VectorCell(parent, Some index, true)
                            | _ -> VectorCell(parent, None, cell.Alive))
                | _ -> None

            let cells =
                memory.AllCells()
                |> Seq.map (fun cell ->
                    cell.Id,
                    {
                        Id = cell.Id
                        Value = cell.Value
                        Alive = cell.Alive
                        IsConst = cell.IsConst
                        Origin = cell.Origin
                        Lifetime = cell.Lifetime
                        FormattedValue = formatValueWithStore memory cell.Value
                        PointerTarget = pointerTarget cell.Value
                    })
                |> Map.ofSeq

            let frames =
                state.CallStack
                |> List.map (fun frame ->
                    {
                        Id = frame.Id
                        Name = frame.Name
                        Variables = readMap frame.Locals
                        CallSpan = frame.CallSpan
                    })

            {
                StepIndex = state.StepCount
                CurrentSpan = state.CurrentSpan
                Status = state.Status
                Frames = frames
                Cells = cells
                Structs = structures
                Vectors = vectors
                Output = List.ofSeq state.Output
                Metrics = metricsReport state
            }

    type TraceLimitPolicy =
        | TruncateAndContinue
        | StopExecution

    type TraceOptions =
        {
            Enabled: bool
            MaxTraceSnapshots: int option
            LimitPolicy: TraceLimitPolicy
            RecordEvents: bool
        }

    module TraceOptions =
        let defaults: TraceOptions =
            {
                Enabled = true
                MaxTraceSnapshots = Some 10_000
                LimitPolicy = TruncateAndContinue
                RecordEvents = true
            }

        let disabled: TraceOptions =
            {
                Enabled = false
                MaxTraceSnapshots = None
                LimitPolicy = TruncateAndContinue
                RecordEvents = false
            }

    type TraceStatus =
        | Active
        | Disabled
        | Truncated of maxSnapshots: int * droppedSnapshots: int
        | LimitReached of maxSnapshots: int

    type SnapshotHistory(initial: ExecutionSnapshot, options: TraceOptions) =
        let snapshots = ResizeArray([ initial ])
        let mutable cursor = 0
        let mutable drops = 0
        let mutable status = if options.Enabled then Active else Disabled

        let atCapacity () =
            options.MaxTraceSnapshots
            |> Option.exists (fun limit -> snapshots.Count >= limit)

        new(initial) = SnapshotHistory(initial, TraceOptions.defaults)

        member _.Count = snapshots.Count
        member _.CurrentIndex = cursor
        member _.Current = snapshots[cursor]
        member _.All = snapshots.AsReadOnly() :> IReadOnlyList<ExecutionSnapshot>
        member _.Status = status
        member _.DroppedCount = drops
        member _.CanAppend = options.Enabled && not (atCapacity ())

        member _.TryRecord(capture: unit -> ExecutionSnapshot) =
            if not options.Enabled then
                true
            elif atCapacity () then
                let limit = options.MaxTraceSnapshots.Value

                match options.LimitPolicy with
                | TruncateAndContinue ->
                    drops <- drops + 1
                    status <- Truncated(limit, drops)
                    true
                | StopExecution ->
                    status <- LimitReached limit
                    false
            else
                snapshots.Add(capture ())
                cursor <- snapshots.Count - 1
                true

        member this.TryAppend(snapshot) = this.TryRecord(fun () -> snapshot)
        member this.Append(snapshot) = this.TryAppend(snapshot) |> ignore

        member _.Seek(index) =
            cursor <- Math.Clamp(index, 0, snapshots.Count - 1)
            snapshots[cursor]

        member this.StepBack() = this.Seek(cursor - 1)

        member this.SnapToLatest() =
            this.Seek(snapshots.Count - 1) |> ignore

    module TraceJson =
        [<Literal>]
        let SchemaVersion = "1.0"

        let private options indent =
            JsonSerializerOptions(
                PropertyNamingPolicy = JsonNamingPolicy.CamelCase,
                DefaultIgnoreCondition = JsonIgnoreCondition.WhenWritingNull,
                Encoder = JavaScriptEncoder.UnsafeRelaxedJsonEscaping,
                WriteIndented = indent
            )

        let private compact = options false
        let private indented = options true

        let private value =
            function
            | VNum amount ->
                {|
                    Kind = "num"
                    Number = box amount
                    Bool = null
                    Text = null
                    TargetId = null
                |}
            | VBool truth ->
                {|
                    Kind = "bool"
                    Number = null
                    Bool = box truth
                    Text = null
                    TargetId = null
                |}
            | VString text ->
                {|
                    Kind = "string"
                    Number = null
                    Bool = null
                    Text = text
                    TargetId = null
                |}
            | other ->
                let kind, id =
                    match other with
                    | VCellPtr(CellId id) -> "cellPtr", box id
                    | VStructPtr(StructId id) -> "structPtr", box id
                    | VVectorRef(VectorId id) -> "vectorRef", box id
                    | _ -> "null", null

                {|
                    Kind = kind
                    Number = null
                    Bool = null
                    Text = null
                    TargetId = id
                |}

        let private target pointer =
            let shape kind frame structId vector name index alive =
                box
                    {|
                        Kind = kind
                        FrameId = frame
                        StructId = structId
                        VectorId = vector
                        Name = name
                        Index = index
                        Alive = alive
                    |}

            let blank kind =
                shape kind null null null null null null

            match pointer with
            | Some(StackSlot(FrameId id, name, alive)) -> shape "stackSlot" (box id) null null name null (box alive)
            | Some(StructField(StructId id, name, alive)) ->
                shape "structField" null (box id) null name null (box alive)
            | Some(VectorCell(VectorId id, index, alive)) ->
                shape
                    "vectorCell"
                    null
                    null
                    (box id)
                    null
                    (index |> Option.map box |> Option.defaultValue null)
                    (box alive)
            | Some(HeapStruct(StructId id)) -> shape "heapStruct" null (box id) null null null null
            | Some(HeapVector(VectorId id)) -> shape "heapVector" null null (box id) null null null
            | Some NullTarget -> blank "nullTarget"
            | None -> null

        let private origin =
            function
            | GlobalVar name ->
                {|
                    Kind = "globalVar"
                    Name = name
                    FrameId = null
                    StructId = null
                    VectorId = null
                |}
            | LocalVar(FrameId id, name) ->
                {|
                    Kind = "localVar"
                    Name = name
                    FrameId = box id
                    StructId = null
                    VectorId = null
                |}
            | CellOrigin.StructField(StructId id, name) ->
                {|
                    Kind = "structField"
                    Name = name
                    FrameId = null
                    StructId = box id
                    VectorId = null
                |}
            | VectorElement(VectorId id) ->
                {|
                    Kind = "vectorElement"
                    Name = null
                    FrameId = null
                    StructId = null
                    VectorId = box id
                |}

        let private lifetime =
            function
            | Global -> "global"
            | StackFrame(FrameId id) -> $"stackFrame:{id}"
            | CellLifetime.HeapStruct(StructId id) -> $"heapStruct:{id}"
            | CellLifetime.HeapVector(VectorId id) -> $"heapVector:{id}"

        let private status =
            function
            | ExecutionStatus.Faulted error ->
                let category =
                    match error.Category with
                    | Lexical -> "lexical"
                    | Syntax -> "syntax"
                    | Runtime -> "runtime"

                let diagnostic =
                    {|
                        Code = error.Code
                        Category = category
                        Message = error.Message
                        Span = error.Span
                        Hint = Option.toObj error.Hint
                    |}

                {|
                    Kind = "faulted"
                    Diagnostic = box diagnostic
                |}
            | current ->
                {|
                    Kind = (string current).ToLowerInvariant()
                    Diagnostic = null
                |}

        let private historyStatus =
            function
            | Active ->
                {|
                    Kind = "active"
                    MaxSnapshots = Nullable<int>()
                    DroppedSnapshots = Nullable<int>()
                |}
            | Disabled ->
                {|
                    Kind = "disabled"
                    MaxSnapshots = Nullable()
                    DroppedSnapshots = Nullable()
                |}
            | Truncated(limit, count) ->
                {|
                    Kind = "truncated"
                    MaxSnapshots = Nullable limit
                    DroppedSnapshots = Nullable count
                |}
            | LimitReached limit ->
                {|
                    Kind = "limitReached"
                    MaxSnapshots = Nullable limit
                    DroppedSnapshots = Nullable()
                |}

        let private numbers cells =
            cells |> Map.map (fun _ (CellId id) -> id)

        let private project (snapshot: ExecutionSnapshot) =
            let frames =
                snapshot.Frames
                |> List.map (fun frame ->
                    let (FrameId id) = frame.Id

                    {|
                        Id = id
                        Name = frame.Name
                        Variables = numbers frame.Variables
                        CallSpan = frame.CallSpan
                    |})

            let cells =
                [|
                    for KeyValue(CellId id, cell) in snapshot.Cells ->
                        {|
                            Id = id
                            Value = value cell.Value
                            FormattedValue = cell.FormattedValue
                            PointerTarget = target cell.PointerTarget
                            Alive = cell.Alive
                            IsConst = cell.IsConst
                            Origin = origin cell.Origin
                            Lifetime = lifetime cell.Lifetime
                        |}
                |]

            let structs =
                [|
                    for KeyValue(StructId id, instance) in snapshot.Structs ->
                        {|
                            Id = id
                            TypeName = instance.TypeName
                            Fields = numbers instance.Fields
                            FieldOrder = instance.FieldOrder
                        |}
                |]

            let vectors =
                [|
                    for KeyValue(VectorId id, vector) in snapshot.Vectors ->
                        {|
                            Id = id
                            Elements = List.map (fun (CellId cell) -> cell) vector.Elements
                        |}
                |]

            {|
                StepIndex = snapshot.StepIndex
                CurrentSpan = snapshot.CurrentSpan
                Frames = frames
                Cells = cells
                Structs = structs
                Vectors = vectors
                Output = snapshot.Output
                Status = status snapshot.Status
                Metrics = snapshot.Metrics
            |}

        let private encode indent model =
            JsonSerializer.Serialize(model, if indent then indented else compact)

        let serializeSnapshot indent snapshot =
            encode
                indent
                {|
                    SchemaVersion = SchemaVersion
                    Snapshot = project snapshot
                |}

        let serializeTrace
            indent
            traceStatus
            finalStatus
            (metrics: MetricsReport)
            (output: IReadOnlyList<string>)
            snapshots
            =
            encode
                indent
                {|
                    SchemaVersion = SchemaVersion
                    TraceStatus = historyStatus traceStatus
                    FinalStatus = status finalStatus
                    Metrics = metrics
                    Output = output
                    Snapshots = snapshots |> Seq.map project |> Seq.toArray
                |}
