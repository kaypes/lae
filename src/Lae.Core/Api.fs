namespace Lae.Core

open System
open System.Collections.Generic
open System.Runtime.InteropServices
open System.Threading
open Lae.Core.Builtins
open Lae.Core.Diagnostics
open Lae.Core.Machine
open Lae.Core.Memory
open Lae.Core.Metrics
open Lae.Core.Snapshot

type LaeDiagnosticException(diagnostic: Diagnostic, ?formattedMessage: string) =
    inherit Exception(defaultArg formattedMessage $"Erro [{diagnostic.Code}]: {diagnostic.Message}")
    member _.Diagnostic = diagnostic

type ExecutionSession internal (state: MachineState, trace: TraceOptions) =
    let capture () =
        let metrics = state.InterpreterMetrics

        state.InterpreterMetrics <-
            { metrics with
                SnapshotsCaptured = metrics.SnapshotsCaptured + 1L
            }

        SnapshotBuilder.capture state

    let history =
        SnapshotHistory(
            (if trace.Enabled then
                 capture ()
             else
                 SnapshotBuilder.capture state),
            trace
        )

    let eventLog = ResizeArray<ExecutionEvent>()
    let events = eventLog.AsReadOnly() :> IReadOnlyList<ExecutionEvent>
    let output = state.Output.AsReadOnly() :> IReadOnlyList<string>

    let log emitted =
        if trace.RecordEvents then
            eventLog.AddRange emitted

    let terminal () =
        match state.Status with
        | ExecutionStatus.Completed -> Some(Finished(state.StepCount, []))
        | ExecutionStatus.Faulted error -> Some(Failed(error, []))
        | _ -> None

    let record captureState =
        let before = history.DroppedCount
        let didRecord = history.TryRecord captureState

        if history.DroppedCount > before then
            let metrics = state.InterpreterMetrics

            state.InterpreterMetrics <-
                { metrics with
                    SnapshotsDropped = metrics.SnapshotsDropped + 1L
                }

        didRecord

    let pause reason =
        state.Status <- ExecutionStatus.Paused
        log [ reason ]

    let interruption (ct: CancellationToken) skipBreakpoint =
        let location = state.CurrentSpan

        if state.PauseRequested || ct.IsCancellationRequested then
            state.PauseRequested <- false
            let event = ExecutionEvent.Paused(state.StepCount, location)
            pause event
            Some(StoppedPaused(state.StepCount, [ event ]))
        elif not skipBreakpoint && state.Breakpoints.Contains location.StartLine then
            let event = ExecutionEvent.BreakpointHit(location.StartLine, location)
            pause event
            Some(HitBreakpoint(location.StartLine, [ event ]))
        else
            None

    member _.Status = state.Status
    member _.History = history.All
    member _.Events = events
    member _.Output = output
    member _.TraceStatus = history.Status
    member _.DsaMetrics = state.DsaMetrics
    member _.InterpreterMetrics = state.InterpreterMetrics
    member _.Metrics = metricsReport state
    member _.IsCompleted = state.Status = ExecutionStatus.Completed

    member _.IsFaulted =
        match state.Status with
        | ExecutionStatus.Faulted _ -> true
        | _ -> false

    member _.CurrentSnapshot =
        if trace.Enabled then
            history.Current
        else
            SnapshotBuilder.capture state

    member _.AddBreakpoint(line) = state.Breakpoints.Add line |> ignore
    member _.RemoveBreakpoint(line) = state.Breakpoints.Remove line |> ignore
    member _.Pause() = state.PauseRequested <- true
    member _.StepBack() = history.StepBack()
    member _.Seek(index) = history.Seek index

    member _.TryGetFault([<Out>] diagnostic: byref<Diagnostic>) =
        match state.Status with
        | ExecutionStatus.Faulted error ->
            diagnostic <- error
            true
        | _ ->
            diagnostic <- Unchecked.defaultof<_>
            false

    member this.ExportSnapshotJson() = this.ExportSnapshotJson(false)

    member this.ExportSnapshotJson(indented: bool) =
        TraceJson.serializeSnapshot indented this.CurrentSnapshot

    member this.ExportTraceJson() = this.ExportTraceJson(false)

    member this.ExportTraceJson(indented: bool) =
        TraceJson.serializeTrace indented history.Status state.Status this.Metrics output history.All

    member _.Step() =
        history.SnapToLatest()

        match terminal () with
        | Some outcome -> outcome
        | None ->
            let outcome = Machine.step state

            match outcome with
            | Failed(_, emitted) ->
                log emitted
                record capture |> ignore
                outcome
            | Stepped(_, emitted)
            | Finished(_, emitted)
            | HitBreakpoint(_, emitted)
            | StoppedPaused(_, emitted) ->
                log emitted

                if record capture then
                    outcome
                else
                    let limit = defaultArg trace.MaxTraceSnapshots history.Count

                    let error =
                        Diagnostic.runtime
                            DiagnosticCodes.TraceLimitExceeded
                            $"Limite de {limit} snapshots atingido."
                            state.CurrentSpan
                            (Some "Aumente o limite de snapshots ou permita truncar o histórico.")

                    state.Status <- ExecutionStatus.Faulted error
                    let event = ExecutionEvent.Faulted error
                    log [ event ]
                    Failed(error, emitted @ [ event ])

    member this.StepInto() = this.Step()

    member private this.Run(ct, skipFirst, keepGoing) =
        let mutable skip = skipFirst
        let mutable last = Stepped(state.StepCount, [])
        let mutable running = true

        while running do
            match terminal () |> Option.orElseWith (fun () -> interruption ct skip) with
            | Some stop ->
                last <- stop
                running <- false
            | None ->
                skip <- false
                last <- this.Step()

                running <-
                    match last with
                    | Stepped _ -> (terminal ()).IsNone && keepGoing last
                    | _ -> false

        last

    member this.RunToEnd(ct: CancellationToken) = this.Run(ct, false, fun _ -> true)
    member this.RunToEnd() = this.RunToEnd(CancellationToken.None)

    member this.Resume(ct: CancellationToken) =
        state.PauseRequested <- false
        this.Run(ct, true, fun _ -> true)

    member this.Resume() = this.Resume(CancellationToken.None)

    member this.StepOver() =
        let depth = state.CallStack.Length

        this.Run(
            CancellationToken.None,
            true,
            fun outcome ->
                state.CallStack.Length > depth
                || (state.CallStack.Length = depth
                    && (match outcome with
                        | Stepped(_, effects) ->
                            effects
                            |> List.exists (function
                                | CallExited _ -> true
                                | _ -> false)
                        | _ -> false))
        )

    member this.StepOut() =
        let depth = state.CallStack.Length

        if depth <= 1 then
            this.RunToEnd()
        else
            this.Run(CancellationToken.None, true, fun _ -> state.CallStack.Length >= depth)

type ReplVariableInfo =
    {
        Name: string
        FormattedValue: string
        TypeName: string
        IsConst: bool
    }

type ReplEvalResult =
    {
        Output: IReadOnlyList<string>
        HasValue: bool
        FormattedValue: string
        Value: Value option
        Metrics: MetricsReport
    }

type ReplSession internal (sink: BuiltinOutputSink option, limits: ExecutionLimits) =
    let newMachine () =
        create { Statements = [] } { OutputSink = sink } limits

    let mutable state = newMachine ()

    member _.Reset() = state <- newMachine ()
    member _.CurrentSnapshot = SnapshotBuilder.capture state
    member _.DsaMetrics = state.DsaMetrics
    member _.InterpreterMetrics = state.InterpreterMetrics
    member _.Metrics = metricsReport state
    member _.Output = state.Output.AsReadOnly() :> IReadOnlyList<string>

    member _.GetVariables() =
        let entries =
            [|
                for KeyValue(name, id) in state.GlobalFrame.Locals do
                    match state.Memory.TryGet id with
                    | Some cell when cell.Alive ->
                        yield
                            {
                                Name = name
                                TypeName = typeName cell.Value
                                IsConst = cell.IsConst
                                FormattedValue = formatValueWithStore state.Memory cell.Value
                            }
                    | _ -> ()
            |]

        Array.sortInPlaceWith (fun a b -> StringComparer.Ordinal.Compare(a.Name, b.Name)) entries
        Array.AsReadOnly entries :> IReadOnlyList<ReplVariableInfo>

    member _.Evaluate(source, ?ct: CancellationToken) =
        Parser.parse source
        |> Result.bind (fun program ->
            let token = defaultArg ct CancellationToken.None
            let offset = state.Output.Count
            prepareReplEvaluation state program
            let mutable error = None

            while state.Status <> ExecutionStatus.Completed && error.IsNone do
                if token.IsCancellationRequested then
                    error <-
                        Diagnostic.runtime
                            DiagnosticCodes.MaxStepsExceeded
                            "Avaliação cancelada."
                            state.CurrentSpan
                            (Some "Execute o trecho novamente para continuar.")
                        |> Some
                else
                    match Machine.step state with
                    | Failed(diagnostic, _) -> error <- Some diagnostic
                    | _ -> ()

            match error with
            | Some diagnostic ->
                unwindToGlobalAfterFault state
                Error diagnostic
            | None ->
                let rendered =
                    state.LastExprValue
                    |> Option.map (formatValueWithStore state.Memory)
                    |> Option.defaultValue ""

                Ok
                    {
                        Output = Array.AsReadOnly(state.Output |> Seq.skip offset |> Seq.toArray)
                        HasValue = Option.isSome state.LastExprValue
                        FormattedValue = rendered
                        Value = state.LastExprValue
                        Metrics = metricsReport state
                    })

    member this.TryEvaluate
        (source: string, [<Out>] result: byref<ReplEvalResult>, [<Out>] diagnostic: byref<Diagnostic>)
        =
        this.TryEvaluate(source, CancellationToken.None, &result, &diagnostic)

    member this.TryEvaluate
        (
            source: string,
            ct: CancellationToken,
            [<Out>] result: byref<ReplEvalResult>,
            [<Out>] diagnostic: byref<Diagnostic>
        ) =
        match this.Evaluate(source, ct) with
        | Ok evaluation ->
            result <- evaluation
            diagnostic <- Unchecked.defaultof<_>
            true
        | Error failure ->
            result <- Unchecked.defaultof<_>
            diagnostic <- failure
            false

module private SessionFactory =
    let limits (value: ExecutionLimits) =
        if isNull (box value) then
            ExecutionLimits.defaultLimits
        else
            value

    let trace (value: TraceOptions) =
        if isNull (box value) then TraceOptions.defaults else value

    let sink (callback: Action<string>) =
        Option.ofObj callback |> Option.map (fun target -> target.Invoke)

    let openSession source sink limits trace =
        Parser.parse source
        |> Result.map (fun program -> ExecutionSession(create program { OutputSink = sink } limits, trace))

[<AbstractClass; Sealed>]
type LaeEngine =
    static member CreateSession
        (
            source: string,
            [<Optional>] onOutput: Action<string>,
            [<Optional>] limits: ExecutionLimits,
            [<Optional>] trace: TraceOptions
        ) =
        match
            SessionFactory.openSession
                source
                (SessionFactory.sink onOutput)
                (SessionFactory.limits limits)
                (SessionFactory.trace trace)
        with
        | Ok session -> session
        | Error error -> raise (LaeDiagnosticException(error, formatDiagnostic source error))

    static member TryCreateSession
        (source: string, [<Out>] session: byref<ExecutionSession>, [<Out>] diagnostic: byref<Diagnostic>)
        =
        LaeEngine.TryCreateSession(
            source,
            null,
            ExecutionLimits.defaultLimits,
            TraceOptions.defaults,
            &session,
            &diagnostic
        )

    static member TryCreateSession
        (
            source: string,
            onOutput: Action<string>,
            limits: ExecutionLimits,
            trace: TraceOptions,
            [<Out>] session: byref<ExecutionSession>,
            [<Out>] diagnostic: byref<Diagnostic>
        ) =
        match
            SessionFactory.openSession
                source
                (SessionFactory.sink onOutput)
                (SessionFactory.limits limits)
                (SessionFactory.trace trace)
        with
        | Ok opened ->
            session <- opened
            diagnostic <- Unchecked.defaultof<_>
            true
        | Error error ->
            session <- Unchecked.defaultof<_>
            diagnostic <- error
            false

    static member CreateRepl() =
        ReplSession(None, ExecutionLimits.defaultLimits)

    static member CreateRepl(onOutput: Action<string>, [<Optional>] limits: ExecutionLimits) =
        ReplSession(SessionFactory.sink onOutput, SessionFactory.limits limits)

    static member FormatDiagnostic(source, diagnostic: Diagnostic) =
        if isNull (box diagnostic) then
            ""
        else
            formatDiagnostic source diagnostic

type internal PublicExecutionSession = ExecutionSession
type internal PublicReplSession = ReplSession

module Api =
    type ExecutionSession = PublicExecutionSession
    type ReplSession = PublicReplSession

    type ExecutionOptions =
        {
            OutputSink: BuiltinOutputSink option
            Limits: ExecutionLimits
            Trace: TraceOptions
        }

    module ExecutionOptions =
        let defaults =
            {
                OutputSink = None
                Limits = ExecutionLimits.defaultLimits
                Trace = TraceOptions.defaults
            }

    module LaeEngine =
        let createSessionWithOptions source options =
            SessionFactory.openSession source options.OutputSink options.Limits options.Trace

        let createSession source sink =
            createSessionWithOptions
                source
                { ExecutionOptions.defaults with
                    OutputSink = sink
                }

        let createReplWithOptions options =
            ReplSession(options.OutputSink, options.Limits)

        let createRepl sink =
            ReplSession(sink, ExecutionLimits.defaultLimits)
