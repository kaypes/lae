namespace Lae.Core

open System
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

    type FunctionDef =
        { Name: string
          Parameters: string list
          Body: Stmt list
          Span: SourceSpan }

    type StructDef =
        { Name: string
          Fields: StructFieldDecl list
          Span: SourceSpan }

    type EvaluatedArg =
        { Name: string option
          Value: Value
          Span: SourceSpan }

    type KontFrame =
        | KSeq of Stmt list
        | KAssign of name: string * span: SourceSpan
        | KAssignCompound of cellId: CellId * op: BinOp * span: SourceSpan
        | KConst of name: string * span: SourceSpan
        | KDropExpr of span: SourceSpan
        | KUnary of op: UnaryOp * span: SourceSpan
        | KBinOpRight of op: BinOp * right: Expr * span: SourceSpan
        | KBinOpEval of op: BinOp * leftVal: Value * span: SourceSpan
        | KAndRhs of rhs: Expr * span: SourceSpan
        | KOrRhs of rhs: Expr * span: SourceSpan
        | KBoolCheck of opName: string * span: SourceSpan
        | KIfCond of body: Stmt list * remainingBranches: (Expr * Stmt list * SourceSpan) list * elseBranch: Stmt list option * span: SourceSpan
        | KWhileCond of cond: Expr * body: Stmt list * span: SourceSpan
        | KWhileLoop of cond: Expr * body: Stmt list * span: SourceSpan
        | KForRangeStart of varName: string * endExpr: Expr * stepExpr: Expr option * body: Stmt list * span: SourceSpan
        | KForRangeEnd of varName: string * startVal: int64 * stepExpr: Expr option * body: Stmt list * span: SourceSpan
        | KForRangeStep of varName: string * startVal: int64 * endVal: int64 * body: Stmt list * span: SourceSpan
        | KForRangeLoop of varName: string * nextVal: int64 * endVal: int64 * stepVal: int64 * body: Stmt list * span: SourceSpan
        | KCallArgs of calleeName: string * evaluatedRev: EvaluatedArg list * remaining: CallArg list * span: SourceSpan
        | KReturnVal of span: SourceSpan
        | KReturnFrame of functionName: string * frameId: FrameId * callSpan: SourceSpan
        | KGuardReturn of valueExpr: Expr option * span: SourceSpan
        | KGuardBreak of span: SourceSpan
        | KGuardContinue of span: SourceSpan
        | KFieldAccess of fieldName: string * span: SourceSpan
        | KFieldAddr of fieldName: string * span: SourceSpan
        | KIndexTarget of indexExpr: Expr * isAddr: bool * span: SourceSpan
        | KIndexEval of vectorId: VectorId * isAddr: bool * span: SourceSpan
        | KDerefAddr of span: SourceSpan
        | KResolveLValAssign of binOp: BinOp option * rhsExpr: Expr * span: SourceSpan
        | KWriteCell of cellId: CellId * span: SourceSpan
        | KVectorLiteral of evaluatedRev: Value list * remaining: Expr list * span: SourceSpan
        | KStructDefaults of structDef: StructDef * boundValues: Value option array * nextFieldIdx: int * span: SourceSpan
        | KForEachInit of varName: string * body: Stmt list * span: SourceSpan
        | KForEachLoop of varName: string * vectorId: VectorId * nextIndex: int * body: Stmt list * span: SourceSpan

    type MachineState =
        { mutable Control: Control
          mutable CallStack: CallFrame list
          mutable Kont: KontFrame list
          Functions: Dictionary<string, FunctionDef>
          Structs: Dictionary<string, StructDef>
          Memory: CellStore
          mutable DsaMetrics: DsaMetrics
          mutable InterpreterMetrics: InterpreterMetrics
          Limits: ExecutionLimits
          Builtins: BuiltinContext
          mutable StepCount: int
          mutable Status: ExecutionStatus
          Output: ResizeArray<string>
          Breakpoints: HashSet<int>
          mutable PauseRequested: bool
          mutable CurrentSpan: SourceSpan
          mutable NextFrameId: int
          mutable AllocsSinceGc: int
          mutable LastExprValue: Value option }

    let private nextStmtSpan (control: Control) (kont: KontFrame list) (fallback: SourceSpan) : SourceSpan =
        match control with
        | CStmt s -> Stmt.span s
        | CBlock (s :: _) -> Stmt.span s
        | CVal _ -> fallback
        | _ ->
            kont
            |> List.tryPick (function
                | KSeq (s :: _) -> Some (Stmt.span s)
                | KWhileLoop (_, _, whileSpan) -> Some whileSpan
                | KForRangeLoop (_, _, _, _, _, forSpan) -> Some forSpan
                | KForEachLoop (_, _, _, _, forSpan) -> Some forSpan
                | KReturnFrame (_, _, callSpan) -> Some callSpan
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

    let private compoundToBinOp (op: AssignOp) : BinOp option =
        match op with
        | AssignOp.Assign -> None
        | AssignOp.AddAssign -> Some BinOp.Add
        | AssignOp.SubAssign -> Some BinOp.Sub
        | AssignOp.MulAssign -> Some BinOp.Mul
        | AssignOp.DivAssign -> Some BinOp.Div
        | AssignOp.FloorDivAssign -> Some BinOp.FloorDiv
        | AssignOp.ModAssign -> Some BinOp.Mod

    let private isComparisonOp (op: BinOp) : bool =
        match op with
        | BinOp.Eq
        | BinOp.NotEq
        | BinOp.Lt
        | BinOp.LtEq
        | BinOp.Gt
        | BinOp.GtEq -> true
        | _ -> false

    let private rangeContinues (current: int64) (endVal: int64) (stepVal: int64) : bool =
        if stepVal > 0L then current <= endVal else current >= endVal

    let private requireExactInt64 (value: Value) (label: string) (span: SourceSpan) : Result<int64, Diagnostic> =
        match value with
        | VNum n ->
            if isExactInteger n && n >= -9223372036854775808.0 && n < 9223372036854775808.0 then
                Ok (int64 n)
            else
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.IntegerRequired
                        (sprintf "O %s do intervalo em 'para' exige um número inteiro exato, mas recebeu %s." label (formatValue (VNum n)))
                        span
                        (Some "Use valores inteiros nos limites e no 'passo' do laço 'para'.")
                )
        | other ->
            Error (
                Diagnostic.runtime
                    DiagnosticCodes.TypeError
                    (sprintf "O %s do intervalo em 'para' exige um número (Num), mas recebeu %s." label (typeName other))
                    span
                    (Some "Forneça expressões numéricas inteiras para o intervalo e o 'passo'.")
            )

    let private bindCallArgs
        (calleeName: string)
        (paramNames: string list)
        (evalArgs: EvaluatedArg list)
        (callSpan: SourceSpan)
        : Result<Value list, Diagnostic> =
        let paramArr = Array.ofList paramNames
        let bound: Value option array = Array.create paramArr.Length None
        let mutable posIndex = 0
        let mutable seenNamed = false
        let mutable err: Diagnostic option = None

        for arg in evalArgs do
            if err.IsNone then
                match arg.Name with
                | None ->
                    if seenNamed then
                        err <-
                            Some (
                                Diagnostic.runtime
                                    DiagnosticCodes.TypeError
                                    (sprintf "Argumento posicional não pode aparecer após argumento nomeado na chamada de '%s'." calleeName)
                                    arg.Span
                                    (Some "Coloque todos os argumentos posicionais antes dos argumentos nomeados.")
                            )
                    elif posIndex >= paramArr.Length then
                        err <-
                            Some (
                                Diagnostic.runtime
                                    DiagnosticCodes.TypeError
                                    (sprintf "Função '%s' espera %d argumento(s), mas recebeu %d." calleeName paramArr.Length evalArgs.Length)
                                    callSpan
                                    (Some "Verifique a quantidade de argumentos passados na chamada.")
                            )
                    else
                        bound[posIndex] <- Some arg.Value
                        posIndex <- posIndex + 1
                | Some paramName ->
                    seenNamed <- true
                    match Array.tryFindIndex (fun p -> p = paramName) paramArr with
                    | None ->
                        err <-
                            Some (
                                Diagnostic.runtime
                                    DiagnosticCodes.TypeError
                                    (sprintf "Parâmetro nomeado '%s' não existe na função '%s'." paramName calleeName)
                                    arg.Span
                                    (Some "Verifique o nome do parâmetro na declaração da função.")
                            )
                    | Some idx ->
                        if bound[idx].IsSome then
                            err <-
                                Some (
                                    Diagnostic.runtime
                                        DiagnosticCodes.TypeError
                                        (sprintf "Parâmetro '%s' foi informado mais de uma vez na chamada de '%s'." paramName calleeName)
                                        arg.Span
                                        (Some "Passe cada parâmetro apenas uma vez.")
                                )
                        else
                            bound[idx] <- Some arg.Value

        match err with
        | Some d -> Error d
        | None ->
            match Array.tryFindIndex Option.isNone bound with
            | Some missingIdx ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.TypeError
                        (sprintf "Argumento obrigatório '%s' não foi informado na chamada de '%s'." paramArr[missingIdx] calleeName)
                        callSpan
                        (Some (sprintf "Função '%s' espera %d argumento(s)." calleeName paramArr.Length))
                )
            | None ->
                Ok (bound |> Array.map Option.get |> Array.toList)

    let private bindStructArgs
        (structDef: StructDef)
        (evalArgs: EvaluatedArg list)
        (callSpan: SourceSpan)
        : Result<Value option array, Diagnostic> =
        let fieldArr = Array.ofList structDef.Fields
        let bound: Value option array = Array.create fieldArr.Length None
        let mutable posIndex = 0
        let mutable seenNamed = false
        let mutable err: Diagnostic option = None

        for arg in evalArgs do
            if err.IsNone then
                match arg.Name with
                | None ->
                    if seenNamed then
                        err <-
                            Some (
                                Diagnostic.runtime
                                    DiagnosticCodes.TypeError
                                    (sprintf "Argumento posicional não pode aparecer após argumento nomeado no construtor de '%s'." structDef.Name)
                                    arg.Span
                                    (Some "Coloque todos os argumentos posicionais antes dos argumentos nomeados.")
                            )
                    elif posIndex >= fieldArr.Length then
                        err <-
                            Some (
                                Diagnostic.runtime
                                    DiagnosticCodes.TypeError
                                    (sprintf "Construtor de '%s' aceita no máximo %d campo(s), mas recebeu %d argumento(s)." structDef.Name fieldArr.Length evalArgs.Length)
                                    callSpan
                                    (Some "Verifique a quantidade de campos declarados na estrutura.")
                            )
                    else
                        bound[posIndex] <- Some arg.Value
                        posIndex <- posIndex + 1
                | Some fieldName ->
                    seenNamed <- true
                    match Array.tryFindIndex (fun (f: StructFieldDecl) -> f.Name = fieldName) fieldArr with
                    | None ->
                        let available =
                            if fieldArr.Length = 0 then
                                "Esta estrutura não possui campos."
                            else
                                sprintf "Campos disponíveis em '%s': %s." structDef.Name (fieldArr |> Array.map (fun f -> f.Name) |> String.concat ", ")
                        err <-
                            Some (
                                Diagnostic.runtime
                                    DiagnosticCodes.UndefinedField
                                    (sprintf "A estrutura '%s' não possui o campo '%s'." structDef.Name fieldName)
                                    arg.Span
                                    (Some available)
                            )
                    | Some idx ->
                        if bound[idx].IsSome then
                            err <-
                                Some (
                                    Diagnostic.runtime
                                        DiagnosticCodes.TypeError
                                        (sprintf "Campo '%s' foi informado mais de uma vez no construtor de '%s'." fieldName structDef.Name)
                                        arg.Span
                                        (Some "Informe cada campo apenas uma vez.")
                                )
                        else
                            bound[idx] <- Some arg.Value

        match err with
        | Some d -> Error d
        | None -> Ok bound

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
          Functions = Dictionary<string, FunctionDef>()
          Structs = Dictionary<string, StructDef>()
          Memory = CellStore()
          DsaMetrics = DsaMetrics.empty
          InterpreterMetrics = InterpreterMetrics.empty
          Limits = limits
          Builtins = builtins
          StepCount = 0
          Status = Ready
          Output = ResizeArray<string>()
          Breakpoints = HashSet<int>()
          PauseRequested = false
          CurrentSpan = initialSpan
          NextFrameId = 1
          AllocsSinceGc = 0
          LastExprValue = None }

    let private requireExactInt32 (value: Value) (label: string) (span: SourceSpan) : Result<int, Diagnostic> =
        match value with
        | VNum n ->
            if isExactInteger n && n >= float Int32.MinValue && n <= float Int32.MaxValue then
                Ok (int n)
            else
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.IntegerRequired
                        (sprintf "O %s exige um número inteiro exato, mas recebeu %s." label (formatValue (VNum n)))
                        span
                        (Some "Use um número inteiro sem casas decimais (ex.: 0, 1, 2).")
                )
        | other ->
            Error (
                Diagnostic.runtime
                    DiagnosticCodes.TypeError
                    (sprintf "O %s exige um número inteiro (Num), mas recebeu %s." label (typeName other))
                    span
                    (Some "Passe uma expressão numérica inteira para o índice.")
            )

    let metricsReport (state: MachineState) : MetricsReport =
        { Dsa = state.DsaMetrics
          Interpreter = state.InterpreterMetrics }

    /// Collects live roots from CallStack, Control, and Kont, then sweeps unreachable
    /// heap structs, vectors, cycles, and dead cells from CellStore (T-03-05).
    let collectGarbage (state: MachineState) : int =
        let rootCells = ResizeArray<CellId>()
        for frame in state.CallStack do
            for cid in frame.Locals.Values do
                rootCells.Add(cid)

        let rootValues = ResizeArray<Value>()
        match state.Control with
        | CVal v -> rootValues.Add(v)
        | _ -> ()

        match state.LastExprValue with
        | Some v -> rootValues.Add(v)
        | None -> ()

        for k in state.Kont do
            match k with
            | KBinOpEval (_, leftVal, _) -> rootValues.Add(leftVal)
            | KCallArgs (_, evalRev, _, _) ->
                for a in evalRev do
                    rootValues.Add(a.Value)
            | KVectorLiteral (evalRev, _, _) ->
                for v in evalRev do
                    rootValues.Add(v)
            | KStructDefaults (_, bound, _, _) ->
                for vOpt in bound do
                    match vOpt with
                    | Some v -> rootValues.Add(v)
                    | None -> ()
            | KIndexEval (vid, _, _) -> rootValues.Add(VVectorRef vid)
            | KForEachLoop (_, vid, _, _, _) -> rootValues.Add(VVectorRef vid)
            | KWriteCell (cid, _) -> rootValues.Add(VCellPtr cid)
            | KAssignCompound (cid, _, _) -> rootValues.Add(VCellPtr cid)
            | _ -> ()

        let swept = state.Memory.CollectUnreachable(rootValues, rootCells)
        state.AllocsSinceGc <- 0
        state.InterpreterMetrics <-
            { state.InterpreterMetrics with
                GcCollections = state.InterpreterMetrics.GcCollections + 1L
                GcSweptObjects = state.InterpreterMetrics.GcSweptObjects + int64 swept }
        swept

    /// Prepares an existing persistent REPL MachineState for a new parsed program while preserving
    /// global bindings, functions, structs, heap cells, output history, and cumulative InterpreterMetrics.
    /// Resets per-evaluation StepCount to 0 so ExecutionLimits.MaxSteps protects each command independently.
    let prepareReplEvaluation (state: MachineState) (program: Program) : unit =
        state.StepCount <- 0
        state.LastExprValue <- None
        state.Control <- CBlock program.Statements
        state.Kont <- []
        state.Status <- Ready
        state.PauseRequested <- false
        state.CurrentSpan <-
            match program.Statements with
            | first :: _ -> Stmt.span first
            | [] -> SourceSpan.zero

    /// Unwinds any non-global call frames and continuations after a runtime fault in REPL mode,
    /// invalidating popped stack frames and running GC while keeping <global> state intact.
    let unwindToGlobalAfterFault (state: MachineState) : unit =
        for frame in state.CallStack do
            if frame.Id <> FrameId 0 then
                state.Memory.InvalidateFrame(frame.Id) |> ignore
        let globalFrame = List.last state.CallStack
        state.CallStack <- [ globalFrame ]
        state.Kont <- []
        state.Control <- CHalted
        state.Status <- Ready
        state.PauseRequested <- false
        state.LastExprValue <- None
        collectGarbage state |> ignore

    /// Advances the pure iterative CEK machine by one macro-step (statement or function entry/return per D-09).
    /// Zero .NET call-stack recursion, zero OS threads.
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

            let popReturnFrame (retVal: Value) (retSpan: SourceSpan) =
                // Unwind continuation frames iteratively until KReturnFrame
                let mutable foundReturn: (string * FrameId * SourceSpan) option = None
                let mutable remainingKont = state.Kont
                while foundReturn.IsNone && not (List.isEmpty remainingKont) do
                    match remainingKont with
                    | KReturnFrame (fnName, frameId, callSpan) :: tail ->
                        foundReturn <- Some (fnName, frameId, callSpan)
                        remainingKont <- tail
                    | _ :: tail ->
                        remainingKont <- tail
                    | [] -> ()

                match foundReturn with
                | None ->
                    fault <-
                        Some (
                            Diagnostic.runtime
                                DiagnosticCodes.InvalidControlFlow
                                "'retorna' só pode ser usado dentro de uma função."
                                retSpan
                                (Some "Mova a instrução 'retorna' para dentro de um bloco 'func'.")
                        )
                | Some (fnName, frameId, callSpan) ->
                    state.Kont <- remainingKont
                    match state.CallStack with
                    | _ :: callerStack when not (List.isEmpty callerStack) ->
                        state.CallStack <- callerStack
                    | _ -> ()
                    let invalidatedIds = state.Memory.InvalidateFrame(frameId)
                    for cid in invalidatedIds do
                        events.Add(CellInvalidated cid)
                    state.StepCount <- state.StepCount + 1
                    state.InterpreterMetrics <- { state.InterpreterMetrics with TotalSteps = state.InterpreterMetrics.TotalSteps + 1L }
                    events.Add(CallExited (fnName, frameId, retVal, retSpan))
                    events.Add(StepCompleted (state.StepCount, retSpan))
                    state.Control <- CVal retVal
                    collectGarbage state |> ignore
                    state.CurrentSpan <- nextStmtSpan state.Control state.Kont callSpan
                    boundaryReached <- true

            let enterForRangeIteration
                (varName: string)
                (currentVal: int64)
                (endVal: int64)
                (stepVal: int64)
                (body: Stmt list)
                (forSpan: SourceSpan) =
                if rangeContinues currentVal endVal stepVal then
                    let topFrame = List.head state.CallStack
                    let numVal = VNum (float currentVal)
                    match topFrame.Locals.TryGetValue(varName) with
                    | true, existingId ->
                        match state.Memory.Write(existingId, numVal, forSpan) with
                        | Error diag -> fault <- Some diag
                        | Ok oldVal ->
                            state.DsaMetrics <- { state.DsaMetrics with Writes = state.DsaMetrics.Writes + 1L }
                            events.Add(CellWritten (existingId, oldVal, numVal))
                            state.Kont <- KForRangeLoop (varName, currentVal + stepVal, endVal, stepVal, body, forSpan) :: state.Kont
                            state.Control <- CBlock body
                    | false, _ ->
                        let origin, lifetime =
                            if topFrame.Id = FrameId 0 then
                                GlobalVar varName, Global
                            else
                                LocalVar (topFrame.Id, varName), StackFrame topFrame.Id
                        let cell = state.Memory.Allocate(numVal, false, origin, lifetime)
                        topFrame.Locals[varName] <- cell.Id
                        state.DsaMetrics <- { state.DsaMetrics with Allocations = state.DsaMetrics.Allocations + 1L }
                        events.Add(CellAllocated (cell.Id, origin, numVal))
                        state.Kont <- KForRangeLoop (varName, currentVal + stepVal, endVal, stepVal, body, forSpan) :: state.Kont
                        state.Control <- CBlock body
                else
                    state.StepCount <- state.StepCount + 1
                    state.InterpreterMetrics <- { state.InterpreterMetrics with TotalSteps = state.InterpreterMetrics.TotalSteps + 1L }
                    events.Add(StepCompleted (state.StepCount, forSpan))
                    state.Control <- CBlock []
                    state.CurrentSpan <- nextStmtSpan state.Control state.Kont forSpan
                    boundaryReached <- true

            let enterForEachIteration
                (varName: string)
                (vid: VectorId)
                (index: int)
                (body: Stmt list)
                (forSpan: SourceSpan) =
                match state.Memory.TryGetVector(vid) with
                | None ->
                    fault <-
                        Some (
                            Diagnostic.runtime
                                DiagnosticCodes.InvalidCellAccess
                                "Tentativa de iterar ('para ... em ...') sobre um vetor inexistente ou já coletado."
                                forSpan
                                (Some "Verifique se a referência para o vetor ainda é válida.")
                        )
                | Some vec ->
                    if index < vec.Elements.Count then
                        match state.Memory.Read(vec.Elements[index], forSpan) with
                        | Error diag -> fault <- Some diag
                        | Ok elemVal ->
                            state.DsaMetrics <-
                                { state.DsaMetrics with
                                    VectorIndexOps = state.DsaMetrics.VectorIndexOps + 1L
                                    TotalOperations = state.DsaMetrics.TotalOperations + 1L }
                            let topFrame = List.head state.CallStack
                            match topFrame.Locals.TryGetValue(varName) with
                            | true, existingId ->
                                match state.Memory.Write(existingId, elemVal, forSpan) with
                                | Error diag -> fault <- Some diag
                                | Ok oldVal ->
                                    state.DsaMetrics <- { state.DsaMetrics with Writes = state.DsaMetrics.Writes + 1L }
                                    events.Add(CellWritten (existingId, oldVal, elemVal))
                                    state.Kont <- KForEachLoop (varName, vid, index + 1, body, forSpan) :: state.Kont
                                    state.Control <- CBlock body
                            | false, _ ->
                                let origin, lifetime =
                                    if topFrame.Id = FrameId 0 then
                                        GlobalVar varName, Global
                                    else
                                        LocalVar (topFrame.Id, varName), StackFrame topFrame.Id
                                let cell = state.Memory.Allocate(elemVal, false, origin, lifetime)
                                topFrame.Locals[varName] <- cell.Id
                                state.DsaMetrics <- { state.DsaMetrics with Allocations = state.DsaMetrics.Allocations + 1L }
                                events.Add(CellAllocated (cell.Id, origin, elemVal))
                                state.Kont <- KForEachLoop (varName, vid, index + 1, body, forSpan) :: state.Kont
                                state.Control <- CBlock body
                    else
                        state.StepCount <- state.StepCount + 1
                        state.InterpreterMetrics <- { state.InterpreterMetrics with TotalSteps = state.InterpreterMetrics.TotalSteps + 1L }
                        events.Add(StepCompleted (state.StepCount, forSpan))
                        state.Control <- CBlock []
                        state.CurrentSpan <- nextStmtSpan state.Control state.Kont forSpan
                        boundaryReached <- true

            let unwindBreak (breakSpan: SourceSpan) =
                let mutable foundLoop = false
                let mutable hitBoundary = false
                let mutable remainingKont = state.Kont
                while not foundLoop && not hitBoundary do
                    match remainingKont with
                    | [] ->
                        hitBoundary <- true
                    | KReturnFrame _ :: _ ->
                        hitBoundary <- true
                    | KWhileLoop _ :: tail
                    | KForRangeLoop _ :: tail
                    | KForEachLoop _ :: tail ->
                        foundLoop <- true
                        remainingKont <- tail
                    | _ :: tail ->
                        remainingKont <- tail

                if not foundLoop then
                    fault <-
                        Some (
                            Diagnostic.runtime
                                DiagnosticCodes.InvalidControlFlow
                                "'pare' só pode ser usado dentro de um laço ('enquanto' ou 'para')."
                                breakSpan
                                (Some "Mova a instrução 'pare' para dentro de um laço na mesma função.")
                        )
                else
                    state.Kont <- remainingKont
                    state.StepCount <- state.StepCount + 1
                    state.InterpreterMetrics <- { state.InterpreterMetrics with TotalSteps = state.InterpreterMetrics.TotalSteps + 1L }
                    events.Add(StepCompleted (state.StepCount, breakSpan))
                    state.Control <- CBlock []
                    state.CurrentSpan <- nextStmtSpan state.Control state.Kont breakSpan
                    boundaryReached <- true

            let unwindContinue (contSpan: SourceSpan) =
                let mutable foundLoop: Choice<Expr * Stmt list * SourceSpan, string * int64 * int64 * int64 * Stmt list * SourceSpan, string * VectorId * int * Stmt list * SourceSpan> option = None
                let mutable hitBoundary = false
                let mutable remainingKont = state.Kont
                while foundLoop.IsNone && not hitBoundary do
                    match remainingKont with
                    | [] ->
                        hitBoundary <- true
                    | KReturnFrame _ :: _ ->
                        hitBoundary <- true
                    | KWhileLoop (condExpr, body, whileSpan) :: tail ->
                        foundLoop <- Some (Choice1Of3 (condExpr, body, whileSpan))
                        remainingKont <- tail
                    | KForRangeLoop (varName, nextVal, endVal, stepVal, body, forSpan) :: tail ->
                        foundLoop <- Some (Choice2Of3 (varName, nextVal, endVal, stepVal, body, forSpan))
                        remainingKont <- tail
                    | KForEachLoop (varName, vid, nextIdx, body, forSpan) :: tail ->
                        foundLoop <- Some (Choice3Of3 (varName, vid, nextIdx, body, forSpan))
                        remainingKont <- tail
                    | _ :: tail ->
                        remainingKont <- tail

                match foundLoop with
                | None ->
                    fault <-
                        Some (
                            Diagnostic.runtime
                                DiagnosticCodes.InvalidControlFlow
                                "'continue' só pode ser usado dentro de um laço ('enquanto' ou 'para')."
                                contSpan
                                (Some "Mova a instrução 'continue' para dentro de um laço na mesma função.")
                        )
                | Some (Choice1Of3 (condExpr, body, whileSpan)) ->
                    state.Kont <- KWhileCond (condExpr, body, whileSpan) :: remainingKont
                    state.StepCount <- state.StepCount + 1
                    state.InterpreterMetrics <- { state.InterpreterMetrics with TotalSteps = state.InterpreterMetrics.TotalSteps + 1L }
                    events.Add(StepCompleted (state.StepCount, contSpan))
                    state.Control <- CExpr condExpr
                    state.CurrentSpan <- whileSpan
                    boundaryReached <- true
                | Some (Choice2Of3 (varName, nextVal, endVal, stepVal, body, forSpan)) ->
                    state.Kont <- KForRangeLoop (varName, nextVal, endVal, stepVal, body, forSpan) :: remainingKont
                    state.StepCount <- state.StepCount + 1
                    state.InterpreterMetrics <- { state.InterpreterMetrics with TotalSteps = state.InterpreterMetrics.TotalSteps + 1L }
                    events.Add(StepCompleted (state.StepCount, contSpan))
                    state.Control <- CBlock []
                    state.CurrentSpan <- forSpan
                    boundaryReached <- true
                | Some (Choice3Of3 (varName, vid, nextIdx, body, forSpan)) ->
                    state.Kont <- KForEachLoop (varName, vid, nextIdx, body, forSpan) :: remainingKont
                    state.StepCount <- state.StepCount + 1
                    state.InterpreterMetrics <- { state.InterpreterMetrics with TotalSteps = state.InterpreterMetrics.TotalSteps + 1L }
                    events.Add(StepCompleted (state.StepCount, contSpan))
                    state.Control <- CBlock []
                    state.CurrentSpan <- forSpan
                    boundaryReached <- true

            let startLValueAddress (targetExpr: Expr) (span: SourceSpan) =
                match targetExpr with
                | EVar (name, varSpan) ->
                    match lookupVar state.CallStack name with
                    | Some cid ->
                        state.Control <- CVal (VCellPtr cid)
                    | None ->
                        fault <-
                            Some (
                                Diagnostic.runtime
                                    DiagnosticCodes.UndefinedVariable
                                    (sprintf "Variável '%s' não foi definida." name)
                                    varSpan
                                    (Some (sprintf "Atribua um valor a '%s' antes de obter seu endereço com '&'." name))
                            )
                | EFieldAccess (objExpr, fieldName, fsp) ->
                    state.Kont <- KFieldAddr (fieldName, fsp) :: state.Kont
                    state.Control <- CExpr objExpr
                | EIndex (vecExpr, idxExpr, isp) ->
                    state.Kont <- KIndexTarget (idxExpr, true, isp) :: state.Kont
                    state.Control <- CExpr vecExpr
                | EUnary (UnaryOp.Deref, innerPtr, dsp) ->
                    state.Kont <- KDerefAddr dsp :: state.Kont
                    state.Control <- CExpr innerPtr
                | _ ->
                    fault <-
                        Some (
                            Diagnostic.runtime
                                DiagnosticCodes.TypeError
                                "Não é possível obter o endereço ('&') desta expressão."
                                span
                                (Some "Use '&' apenas com variáveis, campos ('&a->campo'), índices ('&v[i]') ou desreferências ('&*p').")
                        )

            let advanceStructDefaults
                (structDef: StructDef)
                (bound: Value option array)
                (startIdx: int)
                (callSpan: SourceSpan) =
                let fields = structDef.Fields
                let fieldCount = fields.Length
                let mutable idx = startIdx
                let mutable suspended = false
                while idx < fieldCount && not suspended do
                    if bound[idx].IsNone then
                        match fields[idx].DefaultValue with
                        | Some defaultExpr ->
                            state.Kont <- KStructDefaults (structDef, bound, idx, callSpan) :: state.Kont
                            state.Control <- CExpr defaultExpr
                            suspended <- true
                        | None ->
                            bound[idx] <- Some VNull
                            idx <- idx + 1
                    else
                        idx <- idx + 1

                if not suspended then
                    let fieldPairs =
                        fields
                        |> List.mapi (fun i f -> f.Name, bound[i] |> Option.defaultValue VNull)
                    let instance, mutations = state.Memory.AllocateStruct(structDef.Name, fieldPairs)
                    for m in mutations do
                        match m with
                        | Allocated (cid, origin, v) -> events.Add(CellAllocated (cid, origin, v))
                        | Written (cid, oldV, newV) -> events.Add(CellWritten (cid, oldV, newV))
                        | Invalidated cid -> events.Add(CellInvalidated cid)
                    state.DsaMetrics <-
                        { state.DsaMetrics with
                            Allocations = state.DsaMetrics.Allocations + 1L + int64 fieldPairs.Length
                            TotalOperations = state.DsaMetrics.TotalOperations + 1L }
                    state.AllocsSinceGc <- state.AllocsSinceGc + 1
                    state.Control <- CVal (VStructPtr instance.Id)

            let invokeCallee (calleeName: string) (evalArgs: EvaluatedArg list) (callSpan: SourceSpan) =
                let builtinArgs = evalArgs |> List.map (fun a -> a.Name, a.Value, a.Span)
                match Builtins.tryEvalBuiltin calleeName builtinArgs state.Memory state.Builtins callSpan with
                | Some (Ok outcome) ->
                    for m in outcome.Mutations do
                        match m with
                        | Allocated (cid, origin, v) -> events.Add(CellAllocated (cid, origin, v))
                        | Written (cid, oldV, newV) -> events.Add(CellWritten (cid, oldV, newV))
                        | Invalidated cid -> events.Add(CellInvalidated cid)
                    outcome.OutputLine
                    |> Option.iter (fun line ->
                        state.Output.Add(line)
                        events.Add(OutputWritten (line, callSpan)))
                    state.DsaMetrics <- DsaMetrics.applyDelta state.DsaMetrics outcome.MetricsDelta
                    state.AllocsSinceGc <- state.AllocsSinceGc + int outcome.MetricsDelta.Allocations
                    state.Control <- CVal outcome.Value
                | Some (Error diag) ->
                    fault <- Some diag
                | None ->
                    match state.Structs.TryGetValue(calleeName) with
                    | true, structDef ->
                        match bindStructArgs structDef evalArgs callSpan with
                        | Error diag -> fault <- Some diag
                        | Ok bound -> advanceStructDefaults structDef bound 0 callSpan
                    | false, _ ->
                        match state.Functions.TryGetValue(calleeName) with
                        | false, _ ->
                            fault <-
                                Some (
                                    Diagnostic.runtime
                                        DiagnosticCodes.UndefinedVariable
                                        (sprintf "Função ou estrutura '%s' não foi definida." calleeName)
                                        callSpan
                                        (Some (sprintf "Declare 'func %s(...):' ou 'estrutura %s:' antes de chamá-la." calleeName calleeName))
                                )
                        | true, fnDef ->
                            match bindCallArgs calleeName fnDef.Parameters evalArgs callSpan with
                            | Error diag ->
                                fault <- Some diag
                            | Ok argVals ->
                                match state.Limits.MaxCallDepth with
                                | Some maxDepth when state.CallStack.Length - 1 >= maxDepth ->
                                    fault <-
                                        Some (
                                            Diagnostic.runtime
                                                DiagnosticCodes.MaxCallDepthExceeded
                                                (sprintf "Profundidade máxima de chamadas (%d) excedida ao chamar '%s'." maxDepth calleeName)
                                                callSpan
                                                (Some "Verifique se há recursão infinita na função ou aumente o limite de profundidade de chamadas.")
                                        )
                                | _ ->
                                    let frameId = FrameId state.NextFrameId
                                    state.NextFrameId <- state.NextFrameId + 1
                                    let locals = Dictionary<string, CellId>()
                                    List.iter2
                                        (fun paramName argVal ->
                                            let origin = LocalVar (frameId, paramName)
                                            let cell = state.Memory.Allocate(argVal, false, origin, StackFrame frameId)
                                            locals[paramName] <- cell.Id
                                            events.Add(CellAllocated (cell.Id, origin, argVal))
                                            state.DsaMetrics <- { state.DsaMetrics with Allocations = state.DsaMetrics.Allocations + 1L })
                                        fnDef.Parameters
                                        argVals
                                    let newFrame =
                                        { Id = frameId
                                          Name = calleeName
                                          Locals = locals
                                          CallSpan = callSpan }
                                    state.CallStack <- newFrame :: state.CallStack
                                    state.Kont <- KReturnFrame (calleeName, frameId, callSpan) :: state.Kont
                                    state.Control <- CBlock fnDef.Body
                                    state.StepCount <- state.StepCount + 1
                                    state.DsaMetrics <-
                                        { state.DsaMetrics with
                                            Calls = state.DsaMetrics.Calls + 1L
                                            TotalOperations = state.DsaMetrics.TotalOperations + 1L }
                                    state.InterpreterMetrics <- { state.InterpreterMetrics with TotalSteps = state.InterpreterMetrics.TotalSteps + 1L }
                                    state.CurrentSpan <- nextStmtSpan state.Control state.Kont fnDef.Span
                                    events.Add(CallEntered (calleeName, frameId, callSpan))
                                    events.Add(StepCompleted (state.StepCount, callSpan))
                                    boundaryReached <- true

            let checkMemoryLimit () =
                match state.Limits.MaxMemoryCells with
                | Some maxCells when state.Memory.LiveCellCount > maxCells ->
                    collectGarbage state |> ignore
                    if state.Memory.LiveCellCount > maxCells then
                        fault <-
                            Some (
                                Diagnostic.runtime
                                    DiagnosticCodes.MemoryLimitExceeded
                                    (sprintf "Limite máximo de %d células vivas de memória excedido (%d células vivas após coleta de lixo)." maxCells state.Memory.LiveCellCount)
                                    state.CurrentSpan
                                    (Some "Verifique se há alocação ilimitada de estruturas/vetores ou aumente o limite de células de memória.")
                            )
                | _ -> ()

            while not boundaryReached && fault.IsNone do
                checkMemoryLimit ()
                match fault, state.Limits.MaxSteps with
                | Some _, _ -> ()
                | None, Some maxSteps when state.StepCount >= maxSteps ->
                    fault <-
                        Some (
                            Diagnostic.runtime
                                DiagnosticCodes.MaxStepsExceeded
                                (sprintf "Limite máximo de %d passos de execução excedido." maxSteps)
                                state.CurrentSpan
                                (Some "Verifique se há um laço infinito ou aumente o limite de passos.")
                        )
                | None, _ ->
                    state.InterpreterMetrics <- { state.InterpreterMetrics with CekTransitions = state.InterpreterMetrics.CekTransitions + 1L }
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
                        | KWhileLoop (condExpr, body, whileSpan) :: tail ->
                            state.Kont <- KWhileCond (condExpr, body, whileSpan) :: tail
                            state.CurrentSpan <- whileSpan
                            state.Control <- CExpr condExpr
                        | KForRangeLoop (varName, nextVal, endVal, stepVal, body, forSpan) :: tail ->
                            state.Kont <- tail
                            state.CurrentSpan <- forSpan
                            enterForRangeIteration varName nextVal endVal stepVal body forSpan
                        | KForEachLoop (varName, vid, nextIdx, body, forSpan) :: tail ->
                            state.Kont <- tail
                            state.CurrentSpan <- forSpan
                            enterForEachIteration varName vid nextIdx body forSpan
                        | KReturnFrame (_, _, callSpan) :: _ ->
                            // Implicit return nulo when falling off end of function body
                            popReturnFrame VNull callSpan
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
                        | SAssign (EVar (name, varSpan), _typeAnn, op, valueExpr, assignSpan) ->
                            match compoundToBinOp op with
                            | Some binOp ->
                                let topFrame = List.head state.CallStack
                                match topFrame.Locals.TryGetValue(name) with
                                | true, cid ->
                                    state.Kont <- KAssignCompound (cid, binOp, assignSpan) :: state.Kont
                                    state.Control <- CExpr valueExpr
                                | false, _ ->
                                    fault <-
                                        Some (
                                            Diagnostic.runtime
                                                DiagnosticCodes.UndefinedVariable
                                                (sprintf "Variável '%s' não foi definida no escopo atual." name)
                                                varSpan
                                                (Some (sprintf "Inicialize '%s' no escopo local antes de usar atribuição composta." name))
                                        )
                            | None ->
                                state.Kont <- KAssign (name, assignSpan) :: state.Kont
                                state.Control <- CExpr valueExpr
                        | SAssign ((EIndex _ as target), _, op, valueExpr, assignSpan)
                        | SAssign ((EFieldAccess _ as target), _, op, valueExpr, assignSpan)
                        | SAssign ((EUnary (UnaryOp.Deref, _, _) as target), _, op, valueExpr, assignSpan) ->
                            state.Kont <- KResolveLValAssign (compoundToBinOp op, valueExpr, assignSpan) :: state.Kont
                            startLValueAddress target assignSpan
                        | SAssign (otherTarget, _, _, _, _) ->
                            fault <-
                                Some (
                                    Diagnostic.runtime
                                        DiagnosticCodes.TypeError
                                        "Alvo de atribuição inválido."
                                        (Expr.span otherTarget)
                                        (Some "O lado esquerdo de uma atribuição deve ser uma variável, índice, campo ou desreferência.")
                                )
                        | SConst (name, _typeAnn, valueExpr, constSpan) ->
                            state.Kont <- KConst (name, constSpan) :: state.Kont
                            state.Control <- CExpr valueExpr
                        | SExpr (expr, exprSpan) ->
                            state.Kont <- KDropExpr exprSpan :: state.Kont
                            state.Control <- CExpr expr
                        | SIf ((condExpr, body, _) :: restBranches, elseBranch, ifSpan) ->
                            state.Kont <- KIfCond (body, restBranches, elseBranch, ifSpan) :: state.Kont
                            state.Control <- CExpr condExpr
                        | SIf ([], Some elseBody, _) ->
                            state.Control <- CBlock elseBody
                        | SIf ([], None, ifSpan) ->
                            state.StepCount <- state.StepCount + 1
                            state.InterpreterMetrics <- { state.InterpreterMetrics with TotalSteps = state.InterpreterMetrics.TotalSteps + 1L }
                            events.Add(StepCompleted (state.StepCount, ifSpan))
                            state.Control <- CBlock []
                            state.CurrentSpan <- nextStmtSpan state.Control state.Kont ifSpan
                            boundaryReached <- true
                        | SWhile (condExpr, body, whileSpan) ->
                            state.Kont <- KWhileCond (condExpr, body, whileSpan) :: state.Kont
                            state.Control <- CExpr condExpr
                        | SForRange (varName, startExpr, endExpr, stepExprOpt, body, forSpan) ->
                            state.Kont <- KForRangeStart (varName, endExpr, stepExprOpt, body, forSpan) :: state.Kont
                            state.Control <- CExpr startExpr
                        | SForEach (varName, iterableExpr, body, forSpan) ->
                            state.Kont <- KForEachInit (varName, body, forSpan) :: state.Kont
                            state.Control <- CExpr iterableExpr
                        | SFuncDecl (name, parameters, _returnType, body, fnSpan) ->
                            state.Functions[name] <-
                                { Name = name
                                  Parameters = parameters |> List.map (fun p -> p.Name)
                                  Body = body
                                  Span = fnSpan }
                            state.StepCount <- state.StepCount + 1
                            state.InterpreterMetrics <- { state.InterpreterMetrics with TotalSteps = state.InterpreterMetrics.TotalSteps + 1L }
                            events.Add(StepCompleted (state.StepCount, fnSpan))
                            state.Control <- CBlock []
                            state.CurrentSpan <- nextStmtSpan state.Control state.Kont fnSpan
                            boundaryReached <- true
                        | SStructDecl (name, fields, structSpan) ->
                            state.Structs[name] <-
                                { Name = name
                                  Fields = fields
                                  Span = structSpan }
                            state.StepCount <- state.StepCount + 1
                            state.InterpreterMetrics <- { state.InterpreterMetrics with TotalSteps = state.InterpreterMetrics.TotalSteps + 1L }
                            events.Add(StepCompleted (state.StepCount, structSpan))
                            state.Control <- CBlock []
                            state.CurrentSpan <- nextStmtSpan state.Control state.Kont structSpan
                            boundaryReached <- true
                        | SReturn (valOpt, Some guardExpr, retSpan) ->
                            state.Kont <- KGuardReturn (valOpt, retSpan) :: state.Kont
                            state.Control <- CExpr guardExpr
                        | SReturn (None, None, retSpan) ->
                            popReturnFrame VNull retSpan
                        | SReturn (Some expr, None, retSpan) ->
                            state.Kont <- KReturnVal retSpan :: state.Kont
                            state.Control <- CExpr expr
                        | SBreak (Some guardExpr, breakSpan) ->
                            state.Kont <- KGuardBreak breakSpan :: state.Kont
                            state.Control <- CExpr guardExpr
                        | SBreak (None, breakSpan) ->
                            unwindBreak breakSpan
                        | SContinue (Some guardExpr, contSpan) ->
                            state.Kont <- KGuardContinue contSpan :: state.Kont
                            state.Control <- CExpr guardExpr
                        | SContinue (None, contSpan) ->
                            unwindContinue contSpan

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
                        | EUnary (UnaryOp.AddrOf, inner, sp) ->
                            startLValueAddress inner sp
                        | EUnary (op, inner, sp) ->
                            state.Kont <- KUnary (op, sp) :: state.Kont
                            state.Control <- CExpr inner
                        | EFieldAccess (objExpr, fieldName, sp) ->
                            state.Kont <- KFieldAccess (fieldName, sp) :: state.Kont
                            state.Control <- CExpr objExpr
                        | EIndex (vecExpr, idxExpr, sp) ->
                            state.Kont <- KIndexTarget (idxExpr, false, sp) :: state.Kont
                            state.Control <- CExpr vecExpr
                        | EVectorLiteral ([], _) ->
                            let vec, _ = state.Memory.AllocateVector([])
                            state.DsaMetrics <-
                                { state.DsaMetrics with
                                    Allocations = state.DsaMetrics.Allocations + 1L
                                    TotalOperations = state.DsaMetrics.TotalOperations + 1L }
                            state.AllocsSinceGc <- state.AllocsSinceGc + 1
                            state.Control <- CVal (VVectorRef vec.Id)
                        | EVectorLiteral (first :: rest, sp) ->
                            state.Kont <- KVectorLiteral ([], rest, sp) :: state.Kont
                            state.Control <- CExpr first
                        | EBinOp (BinOp.And, lhs, rhs, sp) ->
                            state.Kont <- KAndRhs (rhs, sp) :: state.Kont
                            state.Control <- CExpr lhs
                        | EBinOp (BinOp.Or, lhs, rhs, sp) ->
                            state.Kont <- KOrRhs (rhs, sp) :: state.Kont
                            state.Control <- CExpr lhs
                        | EBinOp (op, lhs, rhs, sp) ->
                            state.Kont <- KBinOpRight (op, rhs, sp) :: state.Kont
                            state.Control <- CExpr lhs
                        | ECall (EVar (calleeName, _), args, sp) ->
                            match args with
                            | [] ->
                                invokeCallee calleeName [] sp
                            | firstArg :: _ ->
                                let firstExpr =
                                    match firstArg with
                                    | Positional e -> e
                                    | Named (_, e, _) -> e
                                state.Kont <- KCallArgs (calleeName, [], args, sp) :: state.Kont
                                state.Control <- CExpr firstExpr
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
                        | KUnary (UnaryOp.Deref, sp) :: rest ->
                            state.Kont <- rest
                            match value with
                            | VCellPtr cid ->
                                match state.Memory.Read(cid, sp) with
                                | Ok v ->
                                    state.DsaMetrics <-
                                        { state.DsaMetrics with
                                            PointerDereferences = state.DsaMetrics.PointerDereferences + 1L
                                            TotalOperations = state.DsaMetrics.TotalOperations + 1L }
                                    state.Control <- CVal v
                                | Error diag -> fault <- Some diag
                            | VNull ->
                                fault <-
                                    Some (
                                        Diagnostic.runtime
                                            DiagnosticCodes.NullDereference
                                            "Tentativa de desreferenciar ponteiro 'nulo' com '*'."
                                            sp
                                            (Some "Verifique se o ponteiro é diferente de 'nulo' antes de usar '*'.")
                                    )
                            | other ->
                                fault <-
                                    Some (
                                        Diagnostic.runtime
                                            DiagnosticCodes.TypeError
                                            (sprintf "O operador '*' exige um ponteiro simulado (Ponteiro), mas recebeu %s." (typeName other))
                                            sp
                                            (Some "Use '*' apenas em ponteiros obtidos com '&'.")
                                    )
                        | KUnary (op, sp) :: rest ->
                            state.Kont <- rest
                            match evalUnaryOp op value sp with
                            | Ok res ->
                                state.DsaMetrics <- { state.DsaMetrics with TotalOperations = state.DsaMetrics.TotalOperations + 1L }
                                state.Control <- CVal res
                            | Error diag -> fault <- Some diag
                        | KDerefAddr sp :: rest ->
                            state.Kont <- rest
                            match value with
                            | VCellPtr cid ->
                                state.DsaMetrics <-
                                    { state.DsaMetrics with
                                        PointerDereferences = state.DsaMetrics.PointerDereferences + 1L
                                        TotalOperations = state.DsaMetrics.TotalOperations + 1L }
                                state.Control <- CVal (VCellPtr cid)
                            | VNull ->
                                fault <-
                                    Some (
                                        Diagnostic.runtime
                                            DiagnosticCodes.NullDereference
                                            "Tentativa de desreferenciar ponteiro 'nulo' com '*'."
                                            sp
                                            (Some "Verifique se o ponteiro é diferente de 'nulo' antes de usar '*'.")
                                    )
                            | other ->
                                fault <-
                                    Some (
                                        Diagnostic.runtime
                                            DiagnosticCodes.TypeError
                                            (sprintf "O operador '*' exige um ponteiro simulado (Ponteiro), mas recebeu %s." (typeName other))
                                            sp
                                            (Some "Use '*' apenas em ponteiros obtidos com '&'.")
                                    )
                        | KFieldAccess (fieldName, sp) :: rest ->
                            state.Kont <- rest
                            match value with
                            | VStructPtr sid ->
                                match state.Memory.GetStructFieldCell(sid, fieldName, sp) with
                                | Error diag -> fault <- Some diag
                                | Ok cid ->
                                    match state.Memory.Read(cid, sp) with
                                    | Ok v ->
                                        state.DsaMetrics <-
                                            { state.DsaMetrics with
                                                PointerDereferences = state.DsaMetrics.PointerDereferences + 1L
                                                TotalOperations = state.DsaMetrics.TotalOperations + 1L }
                                        state.Control <- CVal v
                                    | Error diag -> fault <- Some diag
                            | VNull ->
                                fault <-
                                    Some (
                                        Diagnostic.runtime
                                            DiagnosticCodes.NullDereference
                                            (sprintf "Tentativa de acessar o campo '%s' em um ponteiro 'nulo'." fieldName)
                                            sp
                                            (Some "Verifique se a referência para a estrutura é diferente de 'nulo' antes de usar '->'.")
                                    )
                            | VCellPtr _ ->
                                fault <-
                                    Some (
                                        Diagnostic.runtime
                                            DiagnosticCodes.TypeError
                                            (sprintf "Não é possível acessar o campo '%s' diretamente em um Ponteiro de célula." fieldName)
                                            sp
                                            (Some (sprintf "Use '(*p)->%s' para desreferenciar um ponteiro de célula antes de acessar o campo." fieldName))
                                    )
                            | other ->
                                fault <-
                                    Some (
                                        Diagnostic.runtime
                                            DiagnosticCodes.TypeError
                                            (sprintf "O operador '->' exige uma estrutura (Estrutura), mas recebeu %s." (typeName other))
                                            sp
                                            (Some "Use '->' apenas em referências criadas por construtores de 'estrutura'.")
                                    )
                        | KFieldAddr (fieldName, sp) :: rest ->
                            state.Kont <- rest
                            match value with
                            | VStructPtr sid ->
                                match state.Memory.GetStructFieldCell(sid, fieldName, sp) with
                                | Error diag -> fault <- Some diag
                                | Ok cid ->
                                    state.DsaMetrics <-
                                        { state.DsaMetrics with
                                            PointerDereferences = state.DsaMetrics.PointerDereferences + 1L
                                            TotalOperations = state.DsaMetrics.TotalOperations + 1L }
                                    state.Control <- CVal (VCellPtr cid)
                            | VNull ->
                                fault <-
                                    Some (
                                        Diagnostic.runtime
                                            DiagnosticCodes.NullDereference
                                            (sprintf "Tentativa de acessar o campo '%s' em um ponteiro 'nulo'." fieldName)
                                            sp
                                            (Some "Verifique se a referência para a estrutura é diferente de 'nulo' antes de usar '->'.")
                                    )
                            | VCellPtr _ ->
                                fault <-
                                    Some (
                                        Diagnostic.runtime
                                            DiagnosticCodes.TypeError
                                            (sprintf "Não é possível acessar o campo '%s' diretamente em um Ponteiro de célula." fieldName)
                                            sp
                                            (Some (sprintf "Use '(*p)->%s' para desreferenciar um ponteiro de célula antes de acessar o campo." fieldName))
                                    )
                            | other ->
                                fault <-
                                    Some (
                                        Diagnostic.runtime
                                            DiagnosticCodes.TypeError
                                            (sprintf "O operador '->' exige uma estrutura (Estrutura), mas recebeu %s." (typeName other))
                                            sp
                                            (Some "Use '->' apenas em referências criadas por construtores de 'estrutura'.")
                                    )
                        | KResolveLValAssign (binOpOpt, rhsExpr, assignSpan) :: rest ->
                            state.Kont <- rest
                            match value with
                            | VCellPtr targetCellId ->
                                match binOpOpt with
                                | None ->
                                    state.Kont <- KWriteCell (targetCellId, assignSpan) :: state.Kont
                                    state.Control <- CExpr rhsExpr
                                | Some binOp ->
                                    state.Kont <- KAssignCompound (targetCellId, binOp, assignSpan) :: state.Kont
                                    state.Control <- CExpr rhsExpr
                            | other ->
                                fault <-
                                    Some (
                                        Diagnostic.runtime
                                            DiagnosticCodes.TypeError
                                            (sprintf "Alvo de atribuição inválido: esperava Ponteiro de célula, recebeu %s." (typeName other))
                                            assignSpan
                                            None
                                    )
                        | KWriteCell (cid, sp) :: rest ->
                            state.Kont <- rest
                            match state.Memory.Write(cid, value, sp) with
                            | Error diag -> fault <- Some diag
                            | Ok oldVal ->
                                state.DsaMetrics <- { state.DsaMetrics with Writes = state.DsaMetrics.Writes + 1L }
                                state.InterpreterMetrics <- { state.InterpreterMetrics with TotalSteps = state.InterpreterMetrics.TotalSteps + 1L }
                                events.Add(CellWritten (cid, oldVal, value))
                                state.StepCount <- state.StepCount + 1
                                events.Add(StepCompleted (state.StepCount, sp))
                                state.Control <- CBlock []
                                state.CurrentSpan <- nextStmtSpan state.Control state.Kont sp
                                boundaryReached <- true
                        | KStructDefaults (structDef, bound, fieldIdx, callSpan) :: rest ->
                            state.Kont <- rest
                            bound[fieldIdx] <- Some value
                            advanceStructDefaults structDef bound (fieldIdx + 1) callSpan
                        | KVectorLiteral (evalRev, remaining, sp) :: rest ->
                            let nextRev = value :: evalRev
                            match remaining with
                            | nextExpr :: tail ->
                                state.Kont <- KVectorLiteral (nextRev, tail, sp) :: rest
                                state.Control <- CExpr nextExpr
                            | [] ->
                                state.Kont <- rest
                                let elems = List.rev nextRev
                                let vec, mutations = state.Memory.AllocateVector(elems)
                                for m in mutations do
                                    match m with
                                    | Allocated (cid, origin, v) -> events.Add(CellAllocated (cid, origin, v))
                                    | Written (cid, oldV, newV) -> events.Add(CellWritten (cid, oldV, newV))
                                    | Invalidated cid -> events.Add(CellInvalidated cid)
                                state.DsaMetrics <-
                                    { state.DsaMetrics with
                                        Allocations = state.DsaMetrics.Allocations + 1L + int64 elems.Length
                                        TotalOperations = state.DsaMetrics.TotalOperations + 1L }
                                state.AllocsSinceGc <- state.AllocsSinceGc + 1
                                state.Control <- CVal (VVectorRef vec.Id)
                        | KIndexTarget (idxExpr, isAddr, sp) :: rest ->
                            state.Kont <- rest
                            match value with
                            | VVectorRef vid ->
                                state.Kont <- KIndexEval (vid, isAddr, sp) :: state.Kont
                                state.Control <- CExpr idxExpr
                            | other ->
                                fault <-
                                    Some (
                                        Diagnostic.runtime
                                            DiagnosticCodes.TypeError
                                            (sprintf "Indexação '[]' exige um vetor (Vetor), mas recebeu %s." (typeName other))
                                            sp
                                            (Some "Aplique '[indice]' apenas a vetores.")
                                    )
                        | KIndexEval (vid, isAddr, sp) :: rest ->
                            state.Kont <- rest
                            match requireExactInt32 value "índice de vetor" sp with
                            | Error diag -> fault <- Some diag
                            | Ok idx ->
                                match state.Memory.GetVectorElementCell(vid, idx, sp) with
                                | Error diag -> fault <- Some diag
                                | Ok cid ->
                                    if isAddr then
                                        state.DsaMetrics <-
                                            { state.DsaMetrics with
                                                VectorIndexOps = state.DsaMetrics.VectorIndexOps + 1L
                                                TotalOperations = state.DsaMetrics.TotalOperations + 1L }
                                        state.Control <- CVal (VCellPtr cid)
                                    else
                                        match state.Memory.Read(cid, sp) with
                                        | Ok elemVal ->
                                            state.DsaMetrics <-
                                                { state.DsaMetrics with
                                                    VectorIndexOps = state.DsaMetrics.VectorIndexOps + 1L
                                                    TotalOperations = state.DsaMetrics.TotalOperations + 1L }
                                            state.Control <- CVal elemVal
                                        | Error diag -> fault <- Some diag
                        | KForEachInit (varName, body, forSpan) :: rest ->
                            state.Kont <- rest
                            match value with
                            | VVectorRef vid ->
                                enterForEachIteration varName vid 0 body forSpan
                            | other ->
                                fault <-
                                    Some (
                                        Diagnostic.runtime
                                            DiagnosticCodes.TypeError
                                            (sprintf "O laço 'para ... em ...' exige um vetor (Vetor), mas recebeu %s." (typeName other))
                                            forSpan
                                            (Some "Use um vetor (ex.: 'para x em v:') ou um intervalo ('para i em 0..n:').")
                                    )
                        | KForEachLoop (varName, vid, nextIdx, body, forSpan) :: rest ->
                            state.Kont <- rest
                            state.CurrentSpan <- forSpan
                            enterForEachIteration varName vid nextIdx body forSpan
                        | KAndRhs (rhs, sp) :: rest ->
                            match value with
                            | VBool false ->
                                state.Kont <- rest
                                state.Control <- CVal (VBool false)
                            | VBool true ->
                                state.Kont <- KBoolCheck ("e", sp) :: rest
                                state.Control <- CExpr rhs
                            | other ->
                                fault <-
                                    Some (
                                        Diagnostic.runtime
                                            DiagnosticCodes.TypeError
                                            (sprintf "O operador 'e' exige um valor lógico (Bool) à esquerda, mas recebeu %s." (typeName other))
                                            sp
                                            (Some "Use expressões booleanas ('verdadeiro'/'falso') com 'e'.")
                                    )
                        | KOrRhs (rhs, sp) :: rest ->
                            match value with
                            | VBool true ->
                                state.Kont <- rest
                                state.Control <- CVal (VBool true)
                            | VBool false ->
                                state.Kont <- KBoolCheck ("ou", sp) :: rest
                                state.Control <- CExpr rhs
                            | other ->
                                fault <-
                                    Some (
                                        Diagnostic.runtime
                                            DiagnosticCodes.TypeError
                                            (sprintf "O operador 'ou' exige um valor lógico (Bool) à esquerda, mas recebeu %s." (typeName other))
                                            sp
                                            (Some "Use expressões booleanas ('verdadeiro'/'falso') com 'ou'.")
                                    )
                        | KBoolCheck (opName, sp) :: rest ->
                            state.Kont <- rest
                            match value with
                            | VBool b ->
                                state.Control <- CVal (VBool b)
                            | other ->
                                fault <-
                                    Some (
                                        Diagnostic.runtime
                                            DiagnosticCodes.TypeError
                                            (sprintf "O operador '%s' exige um valor lógico (Bool) à direita, mas recebeu %s." opName (typeName other))
                                            sp
                                            (Some (sprintf "Use expressões booleanas ('verdadeiro'/'falso') com '%s'." opName))
                                    )
                        | KBinOpRight (op, rhs, sp) :: rest ->
                            state.Kont <- KBinOpEval (op, value, sp) :: rest
                            state.Control <- CExpr rhs
                        | KBinOpEval (BinOp.In, leftVal, sp) :: rest ->
                            state.Kont <- rest
                            match evalInOp state.Memory leftVal value sp with
                            | Ok (res, probes) ->
                                let vectorCmps =
                                    match value with
                                    | VVectorRef _ -> probes
                                    | _ -> 0L
                                state.DsaMetrics <-
                                    { state.DsaMetrics with
                                        MembershipScans = state.DsaMetrics.MembershipScans + 1L
                                        MembershipProbes = state.DsaMetrics.MembershipProbes + probes
                                        Comparisons = state.DsaMetrics.Comparisons + vectorCmps
                                        TotalOperations = state.DsaMetrics.TotalOperations + max 1L probes }
                                state.Control <- CVal res
                            | Error diag -> fault <- Some diag
                        | KBinOpEval (op, leftVal, sp) :: rest ->
                            state.Kont <- rest
                            match evalBinaryOp op leftVal value sp with
                            | Ok res ->
                                state.DsaMetrics <-
                                    if isComparisonOp op then
                                        { state.DsaMetrics with
                                            Comparisons = state.DsaMetrics.Comparisons + 1L
                                            TotalOperations = state.DsaMetrics.TotalOperations + 1L }
                                    else
                                        { state.DsaMetrics with TotalOperations = state.DsaMetrics.TotalOperations + 1L }
                                state.Control <- CVal res
                            | Error diag -> fault <- Some diag
                        | KIfCond (body, restBranches, elseBranch, sp) :: rest ->
                            state.Kont <- rest
                            match value with
                            | VBool true ->
                                state.Control <- CBlock body
                            | VBool false ->
                                match restBranches with
                                | (nextCond, nextBody, _) :: more ->
                                    state.Kont <- KIfCond (nextBody, more, elseBranch, sp) :: state.Kont
                                    state.Control <- CExpr nextCond
                                | [] ->
                                    match elseBranch with
                                    | Some elseBody ->
                                        state.Control <- CBlock elseBody
                                    | None ->
                                        state.StepCount <- state.StepCount + 1
                                        state.InterpreterMetrics <- { state.InterpreterMetrics with TotalSteps = state.InterpreterMetrics.TotalSteps + 1L }
                                        events.Add(StepCompleted (state.StepCount, sp))
                                        state.Control <- CBlock []
                                        state.CurrentSpan <- nextStmtSpan state.Control state.Kont sp
                                        boundaryReached <- true
                            | other ->
                                fault <-
                                    Some (
                                        Diagnostic.runtime
                                            DiagnosticCodes.TypeError
                                            (sprintf "A condição de 'se' exige um valor lógico (Bool), mas recebeu %s." (typeName other))
                                            sp
                                            (Some "Use uma comparação (ex.: 'x > 0') ou valor 'verdadeiro'/'falso' na condição.")
                                    )
                        | KWhileCond (condExpr, body, whileSpan) :: rest ->
                            state.Kont <- rest
                            match value with
                            | VBool true ->
                                state.Kont <- KWhileLoop (condExpr, body, whileSpan) :: state.Kont
                                state.Control <- CBlock body
                            | VBool false ->
                                state.StepCount <- state.StepCount + 1
                                state.InterpreterMetrics <- { state.InterpreterMetrics with TotalSteps = state.InterpreterMetrics.TotalSteps + 1L }
                                events.Add(StepCompleted (state.StepCount, whileSpan))
                                state.Control <- CBlock []
                                state.CurrentSpan <- nextStmtSpan state.Control state.Kont whileSpan
                                boundaryReached <- true
                            | other ->
                                fault <-
                                    Some (
                                        Diagnostic.runtime
                                            DiagnosticCodes.TypeError
                                            (sprintf "A condição de 'enquanto' exige um valor lógico (Bool), mas recebeu %s." (typeName other))
                                            whileSpan
                                            (Some "Use uma comparação (ex.: 'i <= n') ou valor 'verdadeiro'/'falso' na condição.")
                                    )
                        | KWhileLoop (condExpr, body, whileSpan) :: rest ->
                            state.Kont <- KWhileCond (condExpr, body, whileSpan) :: rest
                            state.CurrentSpan <- whileSpan
                            state.Control <- CExpr condExpr
                        | KForRangeStart (varName, endExpr, stepExprOpt, body, forSpan) :: rest ->
                            state.Kont <- rest
                            match requireExactInt64 value "limite inicial" forSpan with
                            | Error diag -> fault <- Some diag
                            | Ok startVal ->
                                state.Kont <- KForRangeEnd (varName, startVal, stepExprOpt, body, forSpan) :: state.Kont
                                state.Control <- CExpr endExpr
                        | KForRangeEnd (varName, startVal, stepExprOpt, body, forSpan) :: rest ->
                            state.Kont <- rest
                            match requireExactInt64 value "limite final" forSpan with
                            | Error diag -> fault <- Some diag
                            | Ok endVal ->
                                match stepExprOpt with
                                | Some stepExpr ->
                                    state.Kont <- KForRangeStep (varName, startVal, endVal, body, forSpan) :: state.Kont
                                    state.Control <- CExpr stepExpr
                                | None ->
                                    enterForRangeIteration varName startVal endVal 1L body forSpan
                        | KForRangeStep (varName, startVal, endVal, body, forSpan) :: rest ->
                            state.Kont <- rest
                            match requireExactInt64 value "passo" forSpan with
                            | Error diag -> fault <- Some diag
                            | Ok 0L ->
                                fault <-
                                    Some (
                                        Diagnostic.runtime
                                            DiagnosticCodes.ZeroStep
                                            "O 'passo' do laço 'para' não pode ser zero."
                                            forSpan
                                            (Some "Use um passo positivo (ex.: 'passo 1') ou negativo (ex.: 'passo -1').")
                                    )
                            | Ok stepVal ->
                                enterForRangeIteration varName startVal endVal stepVal body forSpan
                        | KForRangeLoop (varName, nextVal, endVal, stepVal, body, forSpan) :: rest ->
                            state.Kont <- rest
                            state.CurrentSpan <- forSpan
                            enterForRangeIteration varName nextVal endVal stepVal body forSpan
                        | KCallArgs (calleeName, evalRev, remaining, sp) :: rest ->
                            match remaining with
                            | [] ->
                                state.Kont <- rest
                                invokeCallee calleeName (List.rev evalRev) sp
                            | currentArg :: moreArgs ->
                                let nameOpt, argSpan =
                                    match currentArg with
                                    | Positional e -> None, Expr.span e
                                    | Named (n, _, nsp) -> Some n, nsp
                                let updatedRev = { Name = nameOpt; Value = value; Span = argSpan } :: evalRev
                                match moreArgs with
                                | [] ->
                                    state.Kont <- rest
                                    invokeCallee calleeName (List.rev updatedRev) sp
                                | nextArg :: _ ->
                                    let nextExpr =
                                        match nextArg with
                                        | Positional e -> e
                                        | Named (_, e, _) -> e
                                    state.Kont <- KCallArgs (calleeName, updatedRev, moreArgs, sp) :: rest
                                    state.Control <- CExpr nextExpr
                        | KReturnVal retSpan :: rest ->
                            state.Kont <- rest
                            popReturnFrame value retSpan
                        | KGuardReturn (valOpt, retSpan) :: rest ->
                            state.Kont <- rest
                            match value with
                            | VBool true ->
                                match valOpt with
                                | Some expr ->
                                    state.Kont <- KReturnVal retSpan :: state.Kont
                                    state.Control <- CExpr expr
                                | None ->
                                    popReturnFrame VNull retSpan
                            | VBool false ->
                                state.StepCount <- state.StepCount + 1
                                state.InterpreterMetrics <- { state.InterpreterMetrics with TotalSteps = state.InterpreterMetrics.TotalSteps + 1L }
                                events.Add(StepCompleted (state.StepCount, retSpan))
                                state.Control <- CBlock []
                                state.CurrentSpan <- nextStmtSpan state.Control state.Kont retSpan
                                boundaryReached <- true
                            | other ->
                                fault <-
                                    Some (
                                        Diagnostic.runtime
                                            DiagnosticCodes.TypeError
                                            (sprintf "A condição de guarda em 'retorna ... se' exige um valor lógico (Bool), mas recebeu %s." (typeName other))
                                            retSpan
                                            (Some "Use uma comparação (ex.: 'x == 0') ou valor 'verdadeiro'/'falso' na condição de guarda.")
                                    )
                        | KGuardBreak breakSpan :: rest ->
                            state.Kont <- rest
                            match value with
                            | VBool true ->
                                unwindBreak breakSpan
                            | VBool false ->
                                state.StepCount <- state.StepCount + 1
                                state.InterpreterMetrics <- { state.InterpreterMetrics with TotalSteps = state.InterpreterMetrics.TotalSteps + 1L }
                                events.Add(StepCompleted (state.StepCount, breakSpan))
                                state.Control <- CBlock []
                                state.CurrentSpan <- nextStmtSpan state.Control state.Kont breakSpan
                                boundaryReached <- true
                            | other ->
                                fault <-
                                    Some (
                                        Diagnostic.runtime
                                            DiagnosticCodes.TypeError
                                            (sprintf "A condição de guarda em 'pare se' exige um valor lógico (Bool), mas recebeu %s." (typeName other))
                                            breakSpan
                                            (Some "Use uma comparação (ex.: 'x == 0') ou valor 'verdadeiro'/'falso' na condição de guarda.")
                                    )
                        | KGuardContinue contSpan :: rest ->
                            state.Kont <- rest
                            match value with
                            | VBool true ->
                                unwindContinue contSpan
                            | VBool false ->
                                state.StepCount <- state.StepCount + 1
                                state.InterpreterMetrics <- { state.InterpreterMetrics with TotalSteps = state.InterpreterMetrics.TotalSteps + 1L }
                                events.Add(StepCompleted (state.StepCount, contSpan))
                                state.Control <- CBlock []
                                state.CurrentSpan <- nextStmtSpan state.Control state.Kont contSpan
                                boundaryReached <- true
                            | other ->
                                fault <-
                                    Some (
                                        Diagnostic.runtime
                                            DiagnosticCodes.TypeError
                                            (sprintf "A condição de guarda em 'continue se' exige um valor lógico (Bool), mas recebeu %s." (typeName other))
                                            contSpan
                                            (Some "Use uma comparação (ex.: 'x == 0') ou valor 'verdadeiro'/'falso' na condição de guarda.")
                                    )
                        | KConst (name, sp) :: rest ->
                            state.Kont <- rest
                            let topFrame = List.head state.CallStack
                            match topFrame.Locals.TryGetValue(name) with
                            | true, _ ->
                                fault <-
                                    Some (
                                        Diagnostic.runtime
                                            DiagnosticCodes.ConstReassignment
                                            (sprintf "Não é permitido redeclarar ou alterar a constante '%s'." name)
                                            sp
                                            (Some "Escolha outro nome ou remova 'const'.")
                                    )
                            | false, _ ->
                                let origin, lifetime =
                                    if topFrame.Id = FrameId 0 then
                                        GlobalVar name, Global
                                    else
                                        LocalVar (topFrame.Id, name), StackFrame topFrame.Id
                                let cell = state.Memory.Allocate(value, true, origin, lifetime)
                                topFrame.Locals[name] <- cell.Id
                                state.DsaMetrics <- { state.DsaMetrics with Allocations = state.DsaMetrics.Allocations + 1L }
                                state.InterpreterMetrics <- { state.InterpreterMetrics with TotalSteps = state.InterpreterMetrics.TotalSteps + 1L }
                                events.Add(CellAllocated (cell.Id, origin, value))
                                state.StepCount <- state.StepCount + 1
                                events.Add(StepCompleted (state.StepCount, sp))
                                state.Control <- CBlock []
                                state.CurrentSpan <- nextStmtSpan state.Control state.Kont sp
                                boundaryReached <- true
                        | KAssignCompound (cid, binOp, sp) :: rest ->
                            state.Kont <- rest
                            match state.Memory.Read(cid, sp) with
                            | Error diag -> fault <- Some diag
                            | Ok curVal ->
                                match evalBinaryOp binOp curVal value sp with
                                | Error diag -> fault <- Some diag
                                | Ok computed ->
                                    match state.Memory.Write(cid, computed, sp) with
                                    | Error diag -> fault <- Some diag
                                    | Ok oldVal ->
                                        state.DsaMetrics <-
                                            { state.DsaMetrics with
                                                TotalOperations = state.DsaMetrics.TotalOperations + 1L
                                                Writes = state.DsaMetrics.Writes + 1L }
                                        state.InterpreterMetrics <- { state.InterpreterMetrics with TotalSteps = state.InterpreterMetrics.TotalSteps + 1L }
                                        events.Add(CellWritten (cid, oldVal, computed))
                                        state.StepCount <- state.StepCount + 1
                                        events.Add(StepCompleted (state.StepCount, sp))
                                        state.Control <- CBlock []
                                        state.CurrentSpan <- nextStmtSpan state.Control state.Kont sp
                                        boundaryReached <- true
                        | KAssign (name, sp) :: rest ->
                            state.Kont <- rest
                            let topFrame = List.head state.CallStack
                            match topFrame.Locals.TryGetValue(name) with
                            | true, existingId ->
                                match state.Memory.Write(existingId, value, sp) with
                                | Error diag -> fault <- Some diag
                                | Ok oldVal ->
                                    state.DsaMetrics <- { state.DsaMetrics with Writes = state.DsaMetrics.Writes + 1L }
                                    state.InterpreterMetrics <- { state.InterpreterMetrics with TotalSteps = state.InterpreterMetrics.TotalSteps + 1L }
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
                                state.DsaMetrics <- { state.DsaMetrics with Allocations = state.DsaMetrics.Allocations + 1L }
                                state.InterpreterMetrics <- { state.InterpreterMetrics with TotalSteps = state.InterpreterMetrics.TotalSteps + 1L }
                                events.Add(CellAllocated (cell.Id, origin, value))
                                state.StepCount <- state.StepCount + 1
                                events.Add(StepCompleted (state.StepCount, sp))
                                state.Control <- CBlock []
                                state.CurrentSpan <- nextStmtSpan state.Control state.Kont sp
                                boundaryReached <- true
                        | KDropExpr sp :: rest ->
                            state.Kont <- rest
                            if state.CallStack.Length = 1 then
                                state.LastExprValue <- Some value
                            state.InterpreterMetrics <- { state.InterpreterMetrics with TotalSteps = state.InterpreterMetrics.TotalSteps + 1L }
                            state.StepCount <- state.StepCount + 1
                            events.Add(StepCompleted (state.StepCount, sp))
                            state.Control <- CBlock []
                            state.CurrentSpan <- nextStmtSpan state.Control state.Kont sp
                            boundaryReached <- true
                        | KSeq stmts :: rest ->
                            state.Kont <- rest
                            state.Control <- CBlock stmts
                        | KReturnFrame (_, _, callSpan) :: _ ->
                            popReturnFrame value callSpan

            if fault.IsNone then
                checkMemoryLimit ()

            match fault with
            | Some diag ->
                state.Status <- Faulted diag
                events.Add(ExecutionEvent.Faulted diag)
                Failed (diag, List.ofSeq events)
            | None ->
                if state.AllocsSinceGc >= 256 then
                    collectGarbage state |> ignore
                match state.Status with
                | Completed -> Finished (state.StepCount, List.ofSeq events)
                | _ ->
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
