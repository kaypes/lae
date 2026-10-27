namespace Lae.Core

open System.Collections.Generic
open System.Threading
open Lae.Core.Diagnostics
open Lae.Core.Builtins
open Lae.Core.Metrics
open Lae.Core.Machine
open Lae.Core.Snapshot

module Api =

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

        member this.RunToEnd(ct: CancellationToken) : StepOutcome =
            this.runLoop ct false

        member this.Resume(ct: CancellationToken) : StepOutcome =
            state.PauseRequested <- false
            this.runLoop ct true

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
            match Parser.parse source with
            | Error diag -> Error diag
            | Ok program ->
                let builtins = { OutputSink = options.OutputSink }
                let state = Machine.create program builtins options.Limits
                Ok (ExecutionSession(state, options.Trace))

        /// Parses source fail-fast and creates an ExecutionSession positioned at Snapshot 0.
        let createSession (source: string) (outputSink: BuiltinOutputSink option) : Result<ExecutionSession, Diagnostic> =
            createSessionWithOptions source { ExecutionOptions.defaults with OutputSink = outputSink }
