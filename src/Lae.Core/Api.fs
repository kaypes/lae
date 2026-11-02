namespace Lae.Core

open System
open System.Collections.Generic
open System.Runtime.InteropServices
open System.Threading
open Lae.Core.Diagnostics
open Lae.Core.Ast
open Lae.Core.Memory
open Lae.Core.Builtins
open Lae.Core.Metrics
open Lae.Core.Machine
open Lae.Core.Snapshot

/// Exception carrying a structured PT-BR Diagnostic for C#-ergonomic throwing APIs.
type LaeDiagnosticException(diagnostic: Diagnostic, ?formattedMessage: string) =
    inherit Exception(defaultArg formattedMessage (sprintf "Erro [%s]: %s" diagnostic.Code diagnostic.Message))
    member _.Diagnostic: Diagnostic = diagnostic

/// Snapshot summary of a live global variable inside a persistent ReplSession.
type ReplVariableInfo =
    { Name: string
      FormattedValue: string
      TypeName: string
      IsConst: bool }

/// Outcome of evaluating a single command or block inside a persistent ReplSession.
type ReplEvalResult =
    { Output: IReadOnlyList<string>
      HasValue: bool
      FormattedValue: string
      Value: Value option
      Metrics: MetricsReport }

/// Stateful stepping session over a parsed lae program with immutable snapshot history.
/// Zero direct console I/O; safe to embed in CLI, web APIs, desktop apps, and Blazor.
type ExecutionSession internal (state: MachineState, traceOptions: TraceOptions) =
    let captureSnapshot () =
        state.InterpreterMetrics <-
            { state.InterpreterMetrics with
                SnapshotsCaptured = state.InterpreterMetrics.SnapshotsCaptured + 1L }
        SnapshotBuilder.capture state

    let initialSnapshot =
        if traceOptions.Enabled then
            captureSnapshot ()
        else
            SnapshotBuilder.capture state

    let history = SnapshotHistory(initialSnapshot, traceOptions)
    let eventLog = ResizeArray<ExecutionEvent>()

    let recordEvent (evt: ExecutionEvent) =
        if traceOptions.RecordEvents then
            eventLog.Add(evt)

    let recordEvents (evts: ExecutionEvent list) =
        if traceOptions.RecordEvents then
            for e in evts do
                eventLog.Add(e)

    let tryRecordSnapshot () : Result<unit, Diagnostic> =
        if not traceOptions.Enabled then
            Ok ()
        else
            let beforeDropped = history.DroppedCount
            let ok = history.TryRecord(captureSnapshot)
            if not ok then
                let maxSnaps = traceOptions.MaxTraceSnapshots |> Option.defaultValue history.Count
                let diag =
                    Diagnostic.runtime
                        DiagnosticCodes.TraceLimitExceeded
                        (sprintf "Limite máximo de %d snapshots de rastreamento atingido." maxSnaps)
                        state.CurrentSpan
                        (Some "Aumente 'MaxTraceSnapshots', use 'TruncateAndContinue' ou desabilite o rastreamento ('TraceOptions.disabled').")
                state.Status <- Faulted diag
                let faultEvt = ExecutionEvent.Faulted diag
                recordEvent faultEvt
                Error diag
            else
                if history.DroppedCount > beforeDropped then
                    state.InterpreterMetrics <-
                        { state.InterpreterMetrics with
                            SnapshotsDropped = state.InterpreterMetrics.SnapshotsDropped + 1L }
                Ok ()

    let isTerminal () =
        match state.Status with
        | Completed
        | Faulted _ -> true
        | _ -> false

    let checkBreakpoint (skipLine: int option) : StepOutcome option =
        if isTerminal () then
            None
        else
            let line = state.CurrentSpan.StartLine
            let isSkipped =
                match skipLine with
                | Some sl -> sl = line
                | None -> false
            if not isSkipped && state.Breakpoints.Contains(line) then
                state.Status <- Paused
                let evt = ExecutionEvent.BreakpointHit (line, state.CurrentSpan)
                recordEvent evt
                Some (HitBreakpoint (line, [ evt ]))
            else
                None

    member _.CurrentSnapshot: ExecutionSnapshot =
        if traceOptions.Enabled then
            history.Current
        else
            SnapshotBuilder.capture state

    member _.History: IReadOnlyList<ExecutionSnapshot> = history.All
    member _.Events: IReadOnlyList<ExecutionEvent> = eventLog.AsReadOnly() :> IReadOnlyList<ExecutionEvent>
    member _.Status: ExecutionStatus = state.Status
    member _.TraceStatus: TraceStatus = history.Status
    member _.DsaMetrics: DsaMetrics = state.DsaMetrics
    member _.InterpreterMetrics: InterpreterMetrics = state.InterpreterMetrics
    member _.Metrics: MetricsReport = Machine.metricsReport state
    member _.Output: IReadOnlyList<string> = state.Output.AsReadOnly() :> IReadOnlyList<string>

    member _.IsCompleted: bool =
        match state.Status with
        | Completed -> true
        | _ -> false

    member _.IsFaulted: bool =
        match state.Status with
        | Faulted _ -> true
        | _ -> false

    member _.TryGetFault([<Out>] diag: byref<Diagnostic>) : bool =
        match state.Status with
        | Faulted d ->
            diag <- d
            true
        | _ ->
            diag <- Unchecked.defaultof<Diagnostic>
            false

    member this.ExportSnapshotJson() : string =
        this.ExportSnapshotJson(false)

    member this.ExportSnapshotJson(indented: bool) : string =
        TraceJson.serializeSnapshot indented this.CurrentSnapshot

    member this.ExportTraceJson() : string =
        this.ExportTraceJson(false)

    member _.ExportTraceJson(indented: bool) : string =
        TraceJson.serializeTrace
            indented
            history.Status
            state.Status
            (Machine.metricsReport state)
            (state.Output.AsReadOnly() :> IReadOnlyList<string>)
            history.All

    member _.AddBreakpoint(line: int) : unit =
        state.Breakpoints.Add(line) |> ignore

    member _.RemoveBreakpoint(line: int) : unit =
        state.Breakpoints.Remove(line) |> ignore

    member _.Pause() : unit =
        state.PauseRequested <- true

    member _.StepBack() : ExecutionSnapshot =
        history.StepBack()

    member _.Seek(index: int) : ExecutionSnapshot =
        history.Seek(index)

    member _.Step() : StepOutcome =
        history.SnapToLatest()
        let outcome = Machine.step state
        match outcome with
        | Stepped (_, evts) ->
            recordEvents evts
            match tryRecordSnapshot () with
            | Ok () -> outcome
            | Error diag -> Failed (diag, [ ExecutionEvent.Faulted diag ])
        | Finished (_, evts) ->
            recordEvents evts
            if history.Current.Status <> Completed then
                match tryRecordSnapshot () with
                | Ok () -> outcome
                | Error diag -> Failed (diag, [ ExecutionEvent.Faulted diag ])
            else
                outcome
        | Failed (_, evts) ->
            recordEvents evts
            if traceOptions.Enabled then
                let beforeDropped = history.DroppedCount
                let _ = history.TryRecord(captureSnapshot)
                if history.DroppedCount > beforeDropped then
                    state.InterpreterMetrics <-
                        { state.InterpreterMetrics with
                            SnapshotsDropped = state.InterpreterMetrics.SnapshotsDropped + 1L }
            outcome
        | HitBreakpoint (_, evts)
        | StoppedPaused (_, evts) ->
            recordEvents evts
            match tryRecordSnapshot () with
            | Ok () -> outcome
            | Error diag -> Failed (diag, [ ExecutionEvent.Faulted diag ])

    member this.StepInto() : StepOutcome =
        this.Step()

    member this.StepOver() : StepOutcome =
        let startDepth = state.CallStack.Length
        let firstOutcome = this.Step()
        match firstOutcome with
        | Finished _
        | Failed _
        | HitBreakpoint _
        | StoppedPaused _ -> firstOutcome
        | Stepped _ ->
            let mutable lastOutcome = firstOutcome
            let mutable keepGoing =
                not (isTerminal ())
                && (state.CallStack.Length > startDepth
                    || (state.CallStack.Length = startDepth
                        && match state.Control with CVal _ -> true | _ -> false))
            while keepGoing do
                if state.PauseRequested then
                    state.Status <- Paused
                    let pauseEvt = ExecutionEvent.Paused (state.StepCount, state.CurrentSpan)
                    recordEvent pauseEvt
                    lastOutcome <- StoppedPaused (state.StepCount, [ pauseEvt ])
                    keepGoing <- false
                else
                    match checkBreakpoint None with
                    | Some bp ->
                        lastOutcome <- bp
                        keepGoing <- false
                    | None ->
                        let o = this.Step()
                        lastOutcome <- o
                        match o with
                        | Stepped _ ->
                            keepGoing <-
                                not (isTerminal ())
                                && (state.CallStack.Length > startDepth
                                    || (state.CallStack.Length = startDepth
                                        && match state.Control with CVal _ -> true | _ -> false))
                        | _ ->
                            keepGoing <- false
            lastOutcome

    member this.StepOut() : StepOutcome =
        let startDepth = state.CallStack.Length
        if startDepth <= 1 then
            this.RunToEnd(CancellationToken.None)
        else
            let mutable lastOutcome = Stepped (state.StepCount, [])
            let mutable keepGoing = not (isTerminal ())
            let mutable skipLine = Some state.CurrentSpan.StartLine
            while keepGoing do
                if state.PauseRequested then
                    state.Status <- Paused
                    let pauseEvt = ExecutionEvent.Paused (state.StepCount, state.CurrentSpan)
                    recordEvent pauseEvt
                    lastOutcome <- StoppedPaused (state.StepCount, [ pauseEvt ])
                    keepGoing <- false
                else
                    match checkBreakpoint skipLine with
                    | Some bp ->
                        lastOutcome <- bp
                        keepGoing <- false
                    | None ->
                        skipLine <- None
                        let o = this.Step()
                        lastOutcome <- o
                        match o with
                        | Stepped _ ->
                            if isTerminal () || state.CallStack.Length < startDepth then
                                keepGoing <- false
                        | _ ->
                            keepGoing <- false
            lastOutcome

    member private this.runLoop (ct: CancellationToken) (skipInitialBreakpoint: bool) : StepOutcome =
        let mutable keepGoing = true
        let mutable lastOutcome = Finished (state.StepCount, [])
        let mutable skipLine =
            if skipInitialBreakpoint then Some state.CurrentSpan.StartLine else None

        while keepGoing do
            if ct.IsCancellationRequested || state.PauseRequested then
                state.PauseRequested <- false
                state.Status <- Paused
                let pauseEvt = ExecutionEvent.Paused (state.StepCount, state.CurrentSpan)
                recordEvent pauseEvt
                lastOutcome <- StoppedPaused (state.StepCount, [ pauseEvt ])
                keepGoing <- false
            else
                match state.Status with
                | Completed ->
                    lastOutcome <- Finished (state.StepCount, [])
                    keepGoing <- false
                | Faulted diag ->
                    lastOutcome <- Failed (diag, [])
                    keepGoing <- false
                | _ ->
                    match checkBreakpoint skipLine with
                    | Some bp ->
                        lastOutcome <- bp
                        keepGoing <- false
                    | None ->
                        skipLine <- None
                        let outcome = this.Step()
                        lastOutcome <- outcome
                        match outcome with
                        | Stepped _ ->
                            if state.Status = Completed then
                                keepGoing <- false
                        | Finished _
                        | Failed _
                        | HitBreakpoint _
                        | StoppedPaused _ ->
                            keepGoing <- false

        lastOutcome

    member this.RunToEnd() : StepOutcome =
        this.RunToEnd(CancellationToken.None)

    member this.RunToEnd(ct: CancellationToken) : StepOutcome =
        this.runLoop ct false

    member this.Resume() : StepOutcome =
        this.Resume(CancellationToken.None)

    member this.Resume(ct: CancellationToken) : StepOutcome =
        state.PauseRequested <- false
        this.runLoop ct true

/// Persistent interactive REPL session keeping global variables, functions, structs,
/// and heap cells alive across Evaluate calls while recovering cleanly from faults.
type ReplSession internal (outputSink: BuiltinOutputSink option, limits: ExecutionLimits) =
    let createEmptyState () =
        Machine.create { Statements = [] } { OutputSink = outputSink } limits

    let mutable state = createEmptyState ()

    member _.CurrentSnapshot: ExecutionSnapshot = SnapshotBuilder.capture state
    member _.DsaMetrics: DsaMetrics = state.DsaMetrics
    member _.InterpreterMetrics: InterpreterMetrics = state.InterpreterMetrics
    member _.Metrics: MetricsReport = Machine.metricsReport state
    member _.Output: IReadOnlyList<string> = state.Output.AsReadOnly() :> IReadOnlyList<string>

    member _.Reset() : unit =
        state <- createEmptyState ()

    member _.GetVariables() : IReadOnlyList<ReplVariableInfo> =
        let globalFrame = List.last state.CallStack
        let vars = ResizeArray<ReplVariableInfo>()
        for kv in globalFrame.Locals do
            match state.Memory.TryGet(kv.Value) with
            | Some cell when cell.Alive ->
                vars.Add(
                    { Name = kv.Key
                      FormattedValue = formatValueWithStore state.Memory cell.Value
                      TypeName = typeName cell.Value
                      IsConst = cell.IsConst }
                )
            | _ -> ()
        vars.Sort(fun a b -> String.Compare(a.Name, b.Name, StringComparison.Ordinal))
        vars.AsReadOnly() :> IReadOnlyList<ReplVariableInfo>

    member _.Evaluate(source: string, ?ct: CancellationToken) : Result<ReplEvalResult, Diagnostic> =
        let safeSource = if isNull source then "" else source
        let token = defaultArg ct CancellationToken.None
        match Parser.parse safeSource with
        | Error diag -> Error diag
        | Ok program ->
            let outputStart = state.Output.Count
            Machine.prepareReplEvaluation state program
            let mutable keepGoing = true
            let mutable faultDiag: Diagnostic option = None

            while keepGoing do
                if token.IsCancellationRequested then
                    faultDiag <-
                        Some (
                            Diagnostic.runtime
                                DiagnosticCodes.MaxStepsExceeded
                                "Avaliação interrompida por cancelamento."
                                state.CurrentSpan
                                (Some "Tente novamente sem cancelar o token de execução.")
                        )
                    keepGoing <- false
                else
                    match Machine.step state with
                    | Stepped _ ->
                        if state.Status = Completed then
                            keepGoing <- false
                    | Finished _ ->
                        keepGoing <- false
                    | Failed (diag, _) ->
                        faultDiag <- Some diag
                        keepGoing <- false
                    | HitBreakpoint _
                    | StoppedPaused _ ->
                        keepGoing <- false

            match faultDiag with
            | Some diag ->
                Machine.unwindToGlobalAfterFault state
                Error diag
            | None ->
                let evalOutput = ResizeArray<string>()
                for i = outputStart to state.Output.Count - 1 do
                    evalOutput.Add(state.Output[i])
                let hasVal, formattedVal =
                    match state.LastExprValue with
                    | Some v -> true, formatValueWithStore state.Memory v
                    | None -> false, ""
                Ok
                    { Output = evalOutput.AsReadOnly() :> IReadOnlyList<string>
                      HasValue = hasVal
                      FormattedValue = formattedVal
                      Value = state.LastExprValue
                      Metrics = Machine.metricsReport state }

    member this.TryEvaluate(source: string, [<Out>] result: byref<ReplEvalResult>, [<Out>] diagnostic: byref<Diagnostic>) : bool =
        this.TryEvaluate(source, CancellationToken.None, &result, &diagnostic)

    member this.TryEvaluate
        (source: string, ct: CancellationToken, [<Out>] result: byref<ReplEvalResult>, [<Out>] diagnostic: byref<Diagnostic>)
        : bool =
        match this.Evaluate(source, ct) with
        | Ok res ->
            result <- res
            diagnostic <- Unchecked.defaultof<Diagnostic>
            true
        | Error diag ->
            result <- Unchecked.defaultof<ReplEvalResult>
            diagnostic <- diag
            false

/// Ergonomic C#-facing static entry point for embedding Lae.Core in .NET hosts.
[<AbstractClass; Sealed>]
type LaeEngine =
    static let toSink (onOutput: Action<string>) : BuiltinOutputSink option =
        if isNull onOutput then None else Some onOutput.Invoke

    static let safeSource (source: string) : string =
        if isNull source then "" else source

    static let safeLimits (limits: ExecutionLimits) : ExecutionLimits =
        if obj.ReferenceEquals(limits, null) then ExecutionLimits.defaultLimits else limits

    static let safeTrace (trace: TraceOptions) : TraceOptions =
        if obj.ReferenceEquals(trace, null) then TraceOptions.defaults else trace

    static member TryCreateSession
        (source: string, [<Out>] session: byref<ExecutionSession>, [<Out>] diagnostic: byref<Diagnostic>)
        : bool =
        LaeEngine.TryCreateSession(source, null, ExecutionLimits.defaultLimits, TraceOptions.defaults, &session, &diagnostic)

    static member TryCreateSession
        (
            source: string,
            onOutput: Action<string>,
            limits: ExecutionLimits,
            trace: TraceOptions,
            [<Out>] session: byref<ExecutionSession>,
            [<Out>] diagnostic: byref<Diagnostic>
        ) : bool =
        let src = safeSource source
        match Parser.parse src with
        | Error diag ->
            session <- Unchecked.defaultof<ExecutionSession>
            diagnostic <- diag
            false
        | Ok program ->
            let builtins = { OutputSink = toSink onOutput }
            let state = Machine.create program builtins (safeLimits limits)
            session <- ExecutionSession(state, safeTrace trace)
            diagnostic <- Unchecked.defaultof<Diagnostic>
            true

    static member CreateSession
        (
            source: string,
            [<Optional>] onOutput: Action<string>,
            [<Optional>] limits: ExecutionLimits,
            [<Optional>] trace: TraceOptions
        ) : ExecutionSession =
        let src = safeSource source
        let mutable session = Unchecked.defaultof<ExecutionSession>
        let mutable diag = Unchecked.defaultof<Diagnostic>
        if LaeEngine.TryCreateSession(src, onOutput, limits, trace, &session, &diag) then
            session
        else
            raise (LaeDiagnosticException(diag, formatDiagnostic src diag))

    static member CreateRepl() : ReplSession =
        ReplSession(None, ExecutionLimits.defaultLimits)

    static member CreateRepl(onOutput: Action<string>, [<Optional>] limits: ExecutionLimits) : ReplSession =
        ReplSession(toSink onOutput, safeLimits limits)

    static member FormatDiagnostic(source: string, diagnostic: Diagnostic) : string =
        if obj.ReferenceEquals(diagnostic, null) then
            ""
        else
            formatDiagnostic (safeSource source) diagnostic

type internal CoreExecutionSession = ExecutionSession
type internal CoreReplSession = ReplSession

module Api =

    type ExecutionSession = CoreExecutionSession
    type ReplSession = CoreReplSession

    type ExecutionOptions =
        { OutputSink: BuiltinOutputSink option
          Limits: ExecutionLimits
          Trace: TraceOptions }

    [<RequireQualifiedAccess>]
    module ExecutionOptions =
        let defaults: ExecutionOptions =
            { OutputSink = None
              Limits = ExecutionLimits.defaultLimits
              Trace = TraceOptions.defaults }

    [<RequireQualifiedAccess>]
    module LaeEngine =

        /// Parses source fail-fast and creates an ExecutionSession with explicit options positioned at Snapshot 0.
        let createSessionWithOptions (source: string) (options: ExecutionOptions) : Result<ExecutionSession, Diagnostic> =
            let src = if isNull source then "" else source
            match Parser.parse src with
            | Error diag -> Error diag
            | Ok program ->
                let builtins = { OutputSink = options.OutputSink }
                let state = Machine.create program builtins options.Limits
                Ok (CoreExecutionSession(state, options.Trace))

        /// Parses source fail-fast and creates an ExecutionSession positioned at Snapshot 0.
        let createSession (source: string) (outputSink: BuiltinOutputSink option) : Result<ExecutionSession, Diagnostic> =
            createSessionWithOptions source { ExecutionOptions.defaults with OutputSink = outputSink }

        /// Creates a persistent ReplSession with explicit ExecutionOptions.
        let createReplWithOptions (options: ExecutionOptions) : ReplSession =
            CoreReplSession(options.OutputSink, options.Limits)

        /// Creates a persistent ReplSession with optional output sink and default limits.
        let createRepl (outputSink: BuiltinOutputSink option) : ReplSession =
            CoreReplSession(outputSink, ExecutionLimits.defaultLimits)
