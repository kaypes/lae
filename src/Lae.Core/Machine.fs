namespace Lae.Core

open System.Collections.Generic
open Lae.Core.Diagnostics
open Lae.Core.Ast
open Lae.Core.Memory
open Lae.Core.Metrics
open Lae.Core.Builtins

module Machine =

    /// Typed execution events covering lifecycle and memory mutations (D-11).
    type ExecutionEvent =
        | StepCompleted of stepIndex: int * span: SourceSpan
        | CallEntered of functionName: string * frameId: FrameId * span: SourceSpan
        | CallExited of functionName: string * frameId: FrameId * returnValue: Value * span: SourceSpan
        | OutputWritten of text: string * span: SourceSpan
        | BreakpointHit of line: int * span: SourceSpan
        | Paused of stepIndex: int * span: SourceSpan
        | Completed of totalSteps: int
        | Faulted of Diagnostic
        | CellAllocated of cellId: CellId * origin: CellOrigin * value: Value
        | CellWritten of cellId: CellId * oldValue: Value * newValue: Value
        | CellInvalidated of cellId: CellId

    type ExecutionStatus =
        | Ready
        | Running
        | Paused
        | Completed
        | Faulted of Diagnostic

    type StepOutcome =
        | Stepped of stepIndex: int * events: ExecutionEvent list
        | HitBreakpoint of line: int * events: ExecutionEvent list
        | StoppedPaused of stepIndex: int * events: ExecutionEvent list
        | Finished of totalSteps: int * events: ExecutionEvent list
        | Failed of Diagnostic * events: ExecutionEvent list

    type Control =
        | CStmt of Stmt
        | CExpr of Expr
        | CVal of Value
        | CBlock of Stmt list
        | CHalted

    type CallFrame =
        { Id: FrameId
          Name: string
          Locals: Dictionary<string, CellId>
          CallSpan: SourceSpan }

    type KontFrame =
        | KSeq of Stmt list
        | KAssign of name: string * op: AssignOp * span: SourceSpan
        | KDropExpr of span: SourceSpan
        | KBinOpRight of op: BinOp * right: Expr * span: SourceSpan
        | KBinOpEval of op: BinOp * leftVal: Value * span: SourceSpan

    type MachineState =
        { mutable Control: Control
          mutable CallStack: CallFrame list
          mutable Kont: KontFrame list
          Memory: CellStore
          mutable Metrics: CostMetrics
          Limits: ExecutionLimits
          Builtins: BuiltinContext
          mutable StepCount: int
          mutable Status: ExecutionStatus
          Output: ResizeArray<string>
          Breakpoints: HashSet<int>
          mutable PauseRequested: bool
          mutable CurrentSpan: SourceSpan
          mutable NextFrameId: int }

    let private nextStmtSpan (control: Control) (kont: KontFrame list) (fallback: SourceSpan) : SourceSpan =
        match control with
        | CStmt s -> Stmt.span s
        | CBlock (s :: _) -> Stmt.span s
        | _ ->
            kont
            |> List.tryPick (function
                | KSeq (s :: _) -> Some (Stmt.span s)
                | _ -> None)
            |> Option.defaultValue fallback

    let private lookupVar (callStack: CallFrame list) (name: string) : CellId option =
        match callStack with
        | [] -> None
        | top :: _ ->
            match top.Locals.TryGetValue(name) with
            | true, cid -> Some cid
            | false, _ ->
                let globalFrame = List.last callStack
                match globalFrame.Locals.TryGetValue(name) with
                | true, cid -> Some cid
                | false, _ -> None

    let private evalBinOp (op: BinOp) (left: Value) (right: Value) (span: SourceSpan) : Result<Value, Diagnostic> =
        match op, left, right with
        | BinOp.Add, VNum a, VNum b ->
            Ok (VNum (normalizeZero (a + b)))
        | BinOp.Add, VString a, VString b ->
            Ok (VString (a + b))
        | BinOp.Add, _, _ ->
            Error (
                Diagnostic.runtime
                    DiagnosticCodes.TypeError
                    "O operador '+' exige dois números ou duas strings."
                    span
                    (Some "Não é permitido somar tipos incompatíveis (ex.: String com Num).")
            )
        | _ ->
            Error (
                Diagnostic.runtime
                    DiagnosticCodes.UnsupportedOperation
                    "Operação binária ainda não implementada nesta etapa."
                    span
                    None
            )

    /// Creates initial CEK machine state positioned before the first statement (Snapshot 0).
    let create (program: Program) (builtins: BuiltinContext) (limits: ExecutionLimits) : MachineState =
        let globalFrame =
            { Id = FrameId 0
              Name = "<global>"
              Locals = Dictionary<string, CellId>()
              CallSpan = SourceSpan.zero }

        let initialSpan =
            match program.Statements with
            | first :: _ -> Stmt.span first
            | [] -> SourceSpan.zero

        { Control = CBlock program.Statements
          CallStack = [ globalFrame ]
          Kont = []
          Memory = CellStore()
          Metrics = CostMetrics.empty
          Limits = limits
          Builtins = builtins
          StepCount = 0
          Status = Ready
          Output = ResizeArray<string>()
          Breakpoints = HashSet<int>()
          PauseRequested = false
          CurrentSpan = initialSpan
          NextFrameId = 1 }

    /// Advances the iterative CEK machine by one macro-step (statement boundary per D-09).
    let step (state: MachineState) : StepOutcome =
        match state.Status with
        | Completed ->
            Finished (state.StepCount, [])
        | Faulted diag ->
            Failed (diag, [])
        | _ ->
            state.Status <- Running
            let events = ResizeArray<ExecutionEvent>()
            let mutable boundaryReached = false
            let mutable fault: Diagnostic option = None

            while not boundaryReached && fault.IsNone do
                match state.Control with
                | CHalted ->
                    state.Status <- Completed
                    events.Add(ExecutionEvent.Completed state.StepCount)
                    boundaryReached <- true

                | CBlock [] ->
                    match state.Kont with
                    | KSeq rest :: tail ->
                        state.Kont <- tail
                        state.Control <- CBlock rest
                    | [] ->
                        state.Control <- CHalted
                    | _ ->
                        state.Control <- CHalted

                | CBlock (stmt :: rest) ->
                    if not (List.isEmpty rest) then
                        state.Kont <- KSeq rest :: state.Kont
                    state.CurrentSpan <- Stmt.span stmt
                    state.Control <- CStmt stmt

                | CStmt stmt ->
                    let sp = Stmt.span stmt
                    state.CurrentSpan <- sp
                    match stmt with
                    | SAssign (EVar (name, _), op, valueExpr, assignSpan) ->
                        state.Kont <- KAssign (name, op, assignSpan) :: state.Kont
                        state.Control <- CExpr valueExpr
                    | SExpr (expr, exprSpan) ->
                        state.Kont <- KDropExpr exprSpan :: state.Kont
                        state.Control <- CExpr expr
                    | _ ->
                        let diag =
                            Diagnostic.runtime
                                DiagnosticCodes.UnsupportedOperation
                                "Instrução ainda não implementada nesta etapa."
                                sp
                                None
                        fault <- Some diag

                | CExpr expr ->
                    match expr with
                    | ENum (v, _) ->
                        state.Control <- CVal (VNum (normalizeZero v))
                    | EBool (b, _) ->
                        state.Control <- CVal (VBool b)
                    | EString (s, _) ->
                        state.Control <- CVal (VString s)
                    | ENull _ ->
                        state.Control <- CVal VNull
                    | EVar (name, sp) ->
                        match lookupVar state.CallStack name with
                        | None ->
                            fault <-
                                Some (
                                    Diagnostic.runtime
                                        DiagnosticCodes.UndefinedVariable
                                        (sprintf "Variável '%s' não foi definida." name)
                                        sp
                                        (Some (sprintf "Atribua um valor a '%s' antes de usá-la." name))
                                )
                        | Some cid ->
                            match state.Memory.Read(cid, sp) with
                            | Ok v -> state.Control <- CVal v
                            | Error diag -> fault <- Some diag
                    | EBinOp (op, lhs, rhs, sp) ->
                        state.Kont <- KBinOpRight (op, rhs, sp) :: state.Kont
                        state.Control <- CExpr lhs
                    | other ->
                        fault <-
                            Some (
                                Diagnostic.runtime
                                    DiagnosticCodes.UnsupportedOperation
                                    "Expressão ainda não implementada nesta etapa."
                                    (Expr.span other)
                                    None
                            )

                | CVal value ->
                    match state.Kont with
                    | [] ->
                        state.Control <- CHalted
                    | KBinOpRight (op, rhs, sp) :: rest ->
                        state.Kont <- KBinOpEval (op, value, sp) :: rest
                        state.Control <- CExpr rhs
                    | KBinOpEval (op, leftVal, sp) :: rest ->
                        state.Kont <- rest
                        state.Metrics <- { state.Metrics with Operations = state.Metrics.Operations + 1L }
                        match evalBinOp op leftVal value sp with
                        | Ok res -> state.Control <- CVal res
                        | Error diag -> fault <- Some diag
                    | KAssign (name, AssignOp.Assign, sp) :: rest ->
                        state.Kont <- rest
                        let topFrame = List.head state.CallStack
                        match topFrame.Locals.TryGetValue(name) with
                        | true, existingId ->
                            match state.Memory.Write(existingId, value, sp) with
                            | Error diag -> fault <- Some diag
                            | Ok oldVal ->
                                state.Metrics <- { state.Metrics with Writes = state.Metrics.Writes + 1L; Steps = state.Metrics.Steps + 1L }
                                events.Add(CellWritten (existingId, oldVal, value))
                                state.StepCount <- state.StepCount + 1
                                events.Add(StepCompleted (state.StepCount, sp))
                                state.Control <- CBlock []
                                state.CurrentSpan <- nextStmtSpan state.Control state.Kont sp
                                boundaryReached <- true
                        | false, _ ->
                            let origin, lifetime =
                                if topFrame.Id = FrameId 0 then
                                    GlobalVar name, Global
                                else
                                    LocalVar (topFrame.Id, name), StackFrame topFrame.Id
                            let cell = state.Memory.Allocate(value, false, origin, lifetime)
                            topFrame.Locals[name] <- cell.Id
                            state.Metrics <- { state.Metrics with Allocations = state.Metrics.Allocations + 1L; Steps = state.Metrics.Steps + 1L }
                            events.Add(CellAllocated (cell.Id, origin, value))
                            state.StepCount <- state.StepCount + 1
                            events.Add(StepCompleted (state.StepCount, sp))
                            state.Control <- CBlock []
                            state.CurrentSpan <- nextStmtSpan state.Control state.Kont sp
                            boundaryReached <- true
                    | KAssign (_, _, sp) :: _ ->
                        fault <-
                            Some (
                                Diagnostic.runtime
                                    DiagnosticCodes.UnsupportedOperation
                                    "Operador de atribuição composta ainda não implementado nesta etapa."
                                    sp
                                    None
                            )
                    | KDropExpr sp :: rest ->
                        state.Kont <- rest
                        state.Metrics <- { state.Metrics with Steps = state.Metrics.Steps + 1L }
                        state.StepCount <- state.StepCount + 1
                        events.Add(StepCompleted (state.StepCount, sp))
                        state.Control <- CBlock []
                        state.CurrentSpan <- nextStmtSpan state.Control state.Kont sp
                        boundaryReached <- true
                    | KSeq stmts :: rest ->
                        state.Kont <- rest
                        state.Control <- CBlock stmts

            match fault with
            | Some diag ->
                state.Status <- Faulted diag
                events.Add(ExecutionEvent.Faulted diag)
                Failed (diag, List.ofSeq events)
            | None ->
                match state.Status with
                | Completed -> Finished (state.StepCount, List.ofSeq events)
                | _ ->
                    // Check if no more statements remain after this macro-step
                    let hasMore =
                        match state.Control, state.Kont with
                        | CHalted, _ -> false
                        | CBlock [], [] -> false
                        | _ -> true
                    if not hasMore then
                        state.Control <- CHalted
                        state.Status <- Completed
                        events.Add(ExecutionEvent.Completed state.StepCount)
                    else
                        state.Status <- Paused
                    Stepped (state.StepCount, List.ofSeq events)
