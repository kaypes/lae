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
    type ExecutionSession internal (state: MachineState) =
        let captureSnapshot () =
            state.InterpreterMetrics <-
                { state.InterpreterMetrics with
                    SnapshotsCaptured = state.InterpreterMetrics.SnapshotsCaptured + 1L }
            SnapshotBuilder.capture state

        let history = SnapshotHistory(captureSnapshot ())
        let eventLog = ResizeArray<ExecutionEvent>()

        let recordEvents (evts: ExecutionEvent list) =
            for e in evts do
                eventLog.Add(e)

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
                    eventLog.Add(evt)
                    Some (HitBreakpoint (line, [ evt ]))
                else
                    None

        member _.CurrentSnapshot: ExecutionSnapshot = history.Current
        member _.History: IReadOnlyList<ExecutionSnapshot> = history.All
        member _.Events: IReadOnlyList<ExecutionEvent> = eventLog.AsReadOnly() :> IReadOnlyList<ExecutionEvent>
        member _.Status: ExecutionStatus = state.Status
        member _.DsaMetrics: DsaMetrics = state.DsaMetrics
        member _.InterpreterMetrics: InterpreterMetrics = state.InterpreterMetrics
        member _.Metrics: MetricsReport = Machine.metricsReport state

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
                history.Append(captureSnapshot ())
            | Finished (_, evts) ->
                recordEvents evts
                if history.Current.Status <> Completed then
                    history.Append(captureSnapshot ())
            | Failed (_, evts) ->
                recordEvents evts
                history.Append(captureSnapshot ())
            | HitBreakpoint (_, evts)
            | StoppedPaused (_, evts) ->
                recordEvents evts
                history.Append(captureSnapshot ())
            outcome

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
                        eventLog.Add(pauseEvt)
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
                        eventLog.Add(pauseEvt)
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
                    eventLog.Add(pauseEvt)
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
          Limits: ExecutionLimits }

    [<RequireQualifiedAccess>]
    module ExecutionOptions =
        let defaults: ExecutionOptions =
            { OutputSink = None
              Limits = ExecutionLimits.defaultLimits }

    [<RequireQualifiedAccess>]
    module LaeEngine =

        /// Parses source fail-fast and creates an ExecutionSession with explicit options positioned at Snapshot 0.
        let createSessionWithOptions (source: string) (options: ExecutionOptions) : Result<ExecutionSession, Diagnostic> =
            match Parser.parse source with
            | Error diag -> Error diag
            | Ok program ->
                let builtins = { OutputSink = options.OutputSink }
                let state = Machine.create program builtins options.Limits
                Ok (ExecutionSession(state))

        /// Parses source fail-fast and creates an ExecutionSession positioned at Snapshot 0.
        let createSession (source: string) (outputSink: BuiltinOutputSink option) : Result<ExecutionSession, Diagnostic> =
            createSessionWithOptions source { ExecutionOptions.defaults with OutputSink = outputSink }
