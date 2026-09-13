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
        let history = SnapshotHistory(SnapshotBuilder.capture state)
        let eventLog = ResizeArray<ExecutionEvent>()

        let recordEvents (evts: ExecutionEvent list) =
            for e in evts do
                eventLog.Add(e)

        member _.CurrentSnapshot: ExecutionSnapshot = history.Current
        member _.History: IReadOnlyList<ExecutionSnapshot> = history.All
        member _.Events: IReadOnlyList<ExecutionEvent> = eventLog.AsReadOnly() :> IReadOnlyList<ExecutionEvent>
        member _.Status: ExecutionStatus = state.Status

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
                history.Append(SnapshotBuilder.capture state)
            | Finished (_, evts) ->
                recordEvents evts
                if history.Current.Status <> Completed then
                    history.Append(SnapshotBuilder.capture state)
            | Failed (_, evts) ->
                recordEvents evts
                history.Append(SnapshotBuilder.capture state)
            | HitBreakpoint (_, evts)
            | StoppedPaused (_, evts) ->
                recordEvents evts
                history.Append(SnapshotBuilder.capture state)
            outcome

        member this.RunToEnd(ct: CancellationToken) : StepOutcome =
            state.PauseRequested <- false
            let mutable keepGoing = true
            let mutable lastOutcome = Finished (state.StepCount, [])

            while keepGoing do
                if ct.IsCancellationRequested || state.PauseRequested then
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

        member this.Resume(ct: CancellationToken) : StepOutcome =
            this.RunToEnd(ct)

    [<RequireQualifiedAccess>]
    module LaeEngine =

        /// Parses source fail-fast and creates an ExecutionSession positioned at Snapshot 0.
        let createSession (source: string) (outputSink: BuiltinOutputSink option) : Result<ExecutionSession, Diagnostic> =
            match Parser.parse source with
            | Error diag -> Error diag
            | Ok program ->
                let builtins = { OutputSink = outputSink }
                let state = Machine.create program builtins ExecutionLimits.defaultLimits
                Ok (ExecutionSession(state))
