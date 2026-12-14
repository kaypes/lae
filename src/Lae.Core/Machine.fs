namespace Lae.Core

open System
open System.Collections.Generic
open Lae.Core.Ast
open Lae.Core.Builtins
open Lae.Core.Bytecode
open Lae.Core.Diagnostics
open Lae.Core.Memory
open Lae.Core.Metrics

module Machine =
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

    type CallFrame =
        {
            Id: FrameId
            Name: string
            Locals: Dictionary<string, CellId>
            CallSpan: SourceSpan
        }

    type internal Iterator =
        | Range of next: int64 option * last: int64 * step: int64
        | Elements of VectorId * nextIndex: int

    type internal CursorKind =
        | Program
        | FunctionBody
        | StructDefaults of string * string array * Value option array

    type internal Cursor =
        {
            Kind: CursorKind
            Code: Instruction array
            StackBase: int
            Iterators: Dictionary<int, Iterator>
            mutable Offset: int
        }

    let private cursor kind code stackBase =
        {
            Kind = kind
            Code = code
            StackBase = stackBase
            Iterators = Dictionary()
            Offset = 0
        }

    type MachineState internal (code, builtins: BuiltinContext, limits: ExecutionLimits) =
        let root =
            {
                Id = FrameId 0
                Name = "<global>"
                Locals = Dictionary(StringComparer.Ordinal)
                CallSpan = SourceSpan.zero
            }

        member internal _.GlobalFrame = root
        member val internal Cursors = [ cursor Program code 0 ] with get, set
        member val internal Values = Stack<Value>()
        member val internal Functions = Dictionary<string, string list * Instruction array>(StringComparer.Ordinal)
        member val internal Structures = Dictionary<string, string array * Instruction array>(StringComparer.Ordinal)
        member val internal NextFrameId = 1 with get, set
        member val internal ObjectsSinceCollection = 0 with get, set
        member internal _.Builtins = builtins
        member _.Limits = limits
        member val Memory = CellStore()
        member val Output = ResizeArray<string>()
        member val Breakpoints = HashSet<int>()
        member val CallStack = [ root ] with get, set
        member val Status = Ready with get, set
        member val StepCount = 0 with get, set
        member val PauseRequested = false with get, set
        member val CurrentSpan = code[0].Span with get, set
        member val LastExprValue = (None: Value option) with get, set
        member val DsaMetrics = DsaMetrics.empty with get, set
        member val InterpreterMetrics = InterpreterMetrics.empty with get, set

    let create program builtins limits =
        MachineState(compile true program, builtins, limits)

    let metricsReport (state: MachineState) =
        {
            Dsa = state.DsaMetrics
            Interpreter = state.InterpreterMetrics
        }

    let collectGarbage (state: MachineState) =
        let cells = state.CallStack |> Seq.collect (fun frame -> frame.Locals.Values)

        let roots =
            seq {
                yield! state.Values
                yield! Option.toList state.LastExprValue

                for execution in state.Cursors do
                    match execution.Kind with
                    | StructDefaults(_, _, values) -> yield! Seq.choose id values
                    | _ -> ()

                    for iterator in execution.Iterators.Values do
                        match iterator with
                        | Elements(vector, _) -> yield VVectorRef vector
                        | _ -> ()
            }

        let swept = state.Memory.CollectUnreachable(roots, cells)
        let metrics = state.InterpreterMetrics

        state.InterpreterMetrics <-
            { metrics with
                GcCollections = metrics.GcCollections + 1L
                GcSweptObjects = metrics.GcSweptObjects + int64 swept
            }

        state.ObjectsSinceCollection <- 0
        swept

    let prepareReplEvaluation (state: MachineState) program =
        let code = compile false program
        state.Values.Clear()
        state.Cursors <- [ cursor Program code 0 ]
        state.StepCount <- 0
        state.LastExprValue <- None
        state.CurrentSpan <- code[0].Span
        state.PauseRequested <- false
        state.Status <- Ready

    let unwindToGlobalAfterFault (state: MachineState) =
        for frame in state.CallStack do
            if frame.Id <> FrameId 0 then
                state.Memory.InvalidateFrame frame.Id |> ignore

        state.CallStack <- [ state.GlobalFrame ]
        state.Cursors <- []
        state.Values.Clear()
        state.LastExprValue <- None
        collectGarbage state |> ignore

    exception private RuntimeFault of Diagnostic

    let private require =
        function
        | Ok value -> value
        | Error diagnostic -> raise (RuntimeFault diagnostic)

    let private fail code detail tip span =
        raise (RuntimeFault(Diagnostic.runtime code detail span (Some tip)))

    let private typeFault expected value span =
        typeError expected (typeName value) span |> require

    let private key (dictionary: Dictionary<_, _>) id =
        match dictionary.TryGetValue id with
        | true, found -> Some found
        | false, _ -> None

    let private lookup (state: MachineState) name localOnly span =
        let local = key state.CallStack.Head.Locals name

        let binding =
            if localOnly then
                local
            else
                local |> Option.orElseWith (fun () -> key state.GlobalFrame.Locals name)

        match binding with
        | Some id -> id
        | None ->
            fail
                DiagnosticCodes.UndefinedVariable
                $"Variável '{name}' não foi definida."
                "Crie uma variável no escopo adequado antes de usá-la."
                span

    let private argumentSlots (parameters: string array) name isStructure args span =
        let values = Array.create parameters.Length None
        let mutable positional = 0
        let mutable named = false

        for label, value, location in args do
            let argumentError detail at =
                fail DiagnosticCodes.TypeError detail "Informe cada argumento uma vez, na ordem ou pelo nome." at

            let slot =
                match label with
                | None when named -> argumentError "Argumento posicional depois de argumento nomeado." location
                | None ->
                    let slot = positional
                    positional <- positional + 1

                    if slot >= values.Length then
                        argumentError $"Argumentos demais para '{name}'." span

                    slot
                | Some label ->
                    named <- true

                    match Array.tryFindIndex ((=) label) parameters with
                    | Some found -> found
                    | None when isStructure ->
                        fail
                            DiagnosticCodes.UndefinedField
                            $"O registro '{name}' não tem o campo '{label}'."
                            "Use um dos nomes declarados no registro."
                            location
                    | None -> argumentError $"'{name}' não aceita um argumento chamado '{label}'." location

            if values[slot].IsSome then
                argumentError $"O argumento '{parameters[slot]}' já foi informado." location

            values[slot] <- Some value

        if not isStructure then
            match Array.tryFindIndex Option.isNone values with
            | Some slot ->
                fail
                    DiagnosticCodes.TypeError
                    $"Falta o argumento '{parameters[slot]}' em '{name}'."
                    "Informe todos os parâmetros da função."
                    span
            | None -> ()

        values

    type private Signal =
        | Next
        | Checkpoint of SourceSpan

    let private emitMutation (events: ResizeArray<ExecutionEvent>) =
        function
        | Allocated(id, origin, value) -> events.Add(CellAllocated(id, origin, value))
        | Written(id, previous, value) -> events.Add(CellWritten(id, previous, value))
        | Invalidated id -> events.Add(CellInvalidated id)

    let private count (state: MachineState) delta =
        state.DsaMetrics <- DsaMetrics.applyDelta state.DsaMetrics delta

    let private change (state: MachineState) events span id value =
        let previous = require (state.Memory.Write(id, value, span))
        emitMutation events (Written(id, previous, value))
        count state { DsaMetricDelta.zero with Writes = 1L }

    let private bind (state: MachineState) events span (frame: CallFrame) name constant value =
        match key frame.Locals name with
        | Some _ when constant ->
            fail
                DiagnosticCodes.ConstReassignment
                $"O nome '{name}' já existe no escopo atual."
                "Escolha outro nome para a constante."
                span
        | Some id -> change state events span id value
        | None ->
            let origin, lifetime =
                if frame.Id = FrameId 0 then
                    GlobalVar name, Global
                else
                    LocalVar(frame.Id, name), StackFrame frame.Id

            let cell = state.Memory.Allocate(value, constant, origin, lifetime)
            frame.Locals[name] <- cell.Id
            emitMutation events (Allocated(cell.Id, origin, value))

            count
                state
                { DsaMetricDelta.zero with
                    Allocations = 1L
                }

    let private enter (state: MachineState) events name args span =
        match tryEvalBuiltin name args state.Memory state.Builtins span with
        | Some result ->
            let outcome = require result
            List.iter (emitMutation events) outcome.Mutations

            outcome.OutputLine
            |> Option.iter (fun text ->
                state.Output.Add text
                events.Add(OutputWritten(text, span)))

            state.ObjectsSinceCollection <- state.ObjectsSinceCollection + int outcome.MetricsDelta.Allocations
            count state outcome.MetricsDelta
            state.Values.Push outcome.Value
            Next
        | None ->
            match key state.Structures name, key state.Functions name with
            | Some(fields, body), _ ->
                let values = argumentSlots fields name true args span
                let child = cursor (StructDefaults(name, fields, values)) body state.Values.Count
                state.Cursors <- child :: state.Cursors
                Next
            | None, Some(parameters, body) ->
                let args = argumentSlots (List.toArray parameters) name false args span

                match state.Limits.MaxCallDepth with
                | Some limit when state.CallStack.Length - 1 >= limit ->
                    fail
                        DiagnosticCodes.MaxCallDepthExceeded
                        $"Profundidade máxima de chamadas ({limit}) excedida em '{name}'."
                        "Verifique se a recursão chega a um caso base."
                        span
                | _ ->
                    let frame =
                        {
                            Id = FrameId state.NextFrameId
                            Name = name
                            Locals = Dictionary(StringComparer.Ordinal)
                            CallSpan = span
                        }

                    state.NextFrameId <- state.NextFrameId + 1

                    parameters
                    |> List.iteri (fun index parameter ->
                        bind state events span frame parameter false args[index].Value)

                    state.CallStack <- frame :: state.CallStack
                    state.Cursors <- cursor FunctionBody body state.Values.Count :: state.Cursors

                    count
                        state
                        { DsaMetricDelta.zero with
                            Calls = 1L
                            TotalOperations = 1L
                        }

                    events.Add(CallEntered(name, frame.Id, span))
                    Checkpoint span
            | None, None ->
                fail
                    DiagnosticCodes.UndefinedVariable
                    $"Função ou registro '{name}' não foi definido."
                    "Declare a função ou o registro antes de chamá-lo."
                    span

    let private leaveFunction (state: MachineState) (events: ResizeArray<ExecutionEvent>) span =
        match state.CallStack with
        | frame :: (_ :: _ as rest) ->
            let result = state.Values.Pop()
            let execution = state.Cursors.Head

            while state.Values.Count > execution.StackBase do
                state.Values.Pop() |> ignore

            state.Values.Push result
            state.CallStack <- rest
            state.Cursors <- state.Cursors.Tail

            for id in state.Memory.InvalidateFrame frame.Id do
                events.Add(CellInvalidated id)

            events.Add(CallExited(frame.Name, frame.Id, result, span))
            collectGarbage state |> ignore
            Checkpoint span
        | _ ->
            fail
                DiagnosticCodes.InvalidControlFlow
                "'retorna' só pode ser usado em uma função."
                "Coloque 'retorna' dentro de 'func'."
                span

    let private vectorId value span =
        match value with
        | VVectorRef id -> id
        | _ -> typeFault "Vetor" value span

    let private cellId value span =
        match value with
        | VCellPtr id -> id
        | VNull ->
            fail
                DiagnosticCodes.NullDereference
                "Não é possível desreferenciar 'nulo'."
                "Compare o ponteiro com 'nulo' antes de usar '*'."
                span
        | _ -> typeFault "Ponteiro para '*'" value span

    let private fieldId (memory: CellStore) value name span =
        match value with
        | VStructPtr id -> require (memory.GetStructFieldCell(id, name, span))
        | VNull ->
            fail
                DiagnosticCodes.NullDereference
                $"Não é possível acessar '{name}' em 'nulo'."
                "Compare o registro com 'nulo' antes de usar '->'."
                span
        | VCellPtr _ ->
            fail
                DiagnosticCodes.TypeError
                $"O campo '{name}' exige uma referência de Registro."
                $"Use '(*p)->{name}' para ler a célula antes de acessar o campo."
                span
        | _ -> typeFault "Registro para '->'" value span

    let private boolean value span =
        match value with
        | VBool truth -> truth
        | _ -> typeFault "Bool para a condição" value span

    let private compareOrCalculate (state: MachineState) span operation left right =
        let one =
            { DsaMetricDelta.zero with
                TotalOperations = 1L
            }

        match operation with
        | BinOp.In ->
            let value, probes = require (evalInOp state.Memory left right span)

            let comparisons =
                match right with
                | VVectorRef _ -> probes
                | _ -> 0L

            count
                state
                { one with
                    MembershipScans = 1L
                    MembershipProbes = probes
                    Comparisons = comparisons
                    TotalOperations = max 1L probes
                }

            value
        | _ ->
            let value = require (evalBinaryOp operation left right span)

            let delta =
                match operation with
                | BinOp.Eq
                | BinOp.NotEq
                | BinOp.Lt
                | BinOp.LtEq
                | BinOp.Gt
                | BinOp.GtEq -> { one with Comparisons = 1L }
                | _ -> one

            count state delta
            value

    let private nextIteration (state: MachineState) events (execution: Cursor) span slot name onEnd =
        let item, continuation =
            match execution.Iterators[slot] with
            | Range(Some current, last, step) when (step > 0L && current <= last) || (step < 0L && current >= last) ->
                let next =
                    if
                        (step > 0L && current > Int64.MaxValue - step)
                        || (step < 0L && current < Int64.MinValue - step)
                    then
                        None
                    else
                        Some(current + step)

                Some(VNum(float current)), Some(Range(next, last, step))
            | Range _ -> None, None
            | Elements(id, index) ->
                let size = require (state.Memory.VectorLength(id, span))

                if index >= size then
                    None, None
                else
                    let cell = require (state.Memory.GetVectorElementCell(id, index, span))
                    let value = require (state.Memory.Read(cell, span))

                    count
                        state
                        { DsaMetricDelta.zero with
                            VectorIndexOps = 1L
                            TotalOperations = 1L
                        }

                    Some value, Some(Elements(id, index + 1))

        match item, continuation with
        | Some value, Some iterator ->
            bind state events span state.CallStack.Head name false value
            execution.Iterators[slot] <- iterator
        | _ ->
            execution.Iterators.Remove slot |> ignore
            execution.Offset <- onEnd

    let private apply (state: MachineState) events (execution: Cursor) (instruction: Instruction) =
        let span = instruction.Span
        let stack = state.Values

        let unitCost =
            { DsaMetricDelta.zero with
                TotalOperations = 1L
            }

        let pointerCost =
            { unitCost with
                PointerDereferences = 1L
            }

        match instruction.Operation with
        | Invoke(name, metadata) ->
            let arguments =
                metadata
                |> List.rev
                |> List.map (fun (label, span) -> label, stack.Pop(), span)
                |> List.rev

            enter state events name arguments span
        | Return -> leaveFunction state events span
        | Boundary -> Checkpoint span
        | LoopTransfer(target, release) ->
            release |> Option.iter (execution.Iterators.Remove >> ignore)
            execution.Offset <- target
            Checkpoint span
        | operation ->
            match operation with
            | Push value -> stack.Push value
            | Load name ->
                let cell = lookup state name false span
                stack.Push(require (state.Memory.Read(cell, span)))
            | Address(name, localOnly) -> stack.Push(VCellPtr(lookup state name localOnly span))
            | Bind(name, constant) -> bind state events span state.CallStack.Head name constant (stack.Pop())
            | Save compound ->
                let value = stack.Pop()
                let id = cellId (stack.Pop()) span

                match compound with
                | None -> change state events span id value
                | Some op ->
                    let old = require (state.Memory.Read(id, span))
                    let updated = require (evalBinaryOp op old value span)
                    change state events span id updated
                    count state unitCost
            | ReadAddress ->
                let id = cellId (stack.Pop()) span
                stack.Push(require (state.Memory.Read(id, span)))
            | PointerAddress ->
                cellId (stack.Peek()) span |> ignore
                count state pointerCost
            | Dereference ->
                let id = cellId (stack.Pop()) span
                stack.Push(require (state.Memory.Read(id, span)))
                count state pointerCost
            | FieldAddress name ->
                let id = fieldId state.Memory (stack.Pop()) name span
                stack.Push(VCellPtr id)
                count state pointerCost
            | CheckVector -> vectorId (stack.Peek()) span |> ignore
            | IndexAddress ->
                let index = require (indexOf span (stack.Pop()))
                let id = vectorId (stack.Pop()) span
                stack.Push(VCellPtr(require (state.Memory.GetVectorElementCell(id, index, span))))
                count state { unitCost with VectorIndexOps = 1L }
            | Unary op ->
                stack.Push(require (evalUnaryOp op (stack.Pop()) span))
                count state unitCost
            | Binary op ->
                let right = stack.Pop()
                let left = stack.Pop()
                stack.Push(compareOrCalculate state span op left right)
            | LogicalChoice(shortOn, target) ->
                if boolean (stack.Peek()) span = shortOn then
                    execution.Offset <- target
                else
                    stack.Pop() |> ignore
            | CheckBoolean -> boolean (stack.Peek()) span |> ignore
            | Drop ->
                let value = stack.Pop()

                if state.CallStack.Length = 1 then
                    state.LastExprValue <- Some value
            | Vector size ->
                let values = List.init size (fun _ -> stack.Pop()) |> List.rev
                let instance, changes = state.Memory.AllocateVector values
                stack.Push(VVectorRef instance.Id)
                List.iter (emitMutation events) changes

                count
                    state
                    { unitCost with
                        Allocations = 1L + int64 size
                    }

                state.ObjectsSinceCollection <- state.ObjectsSinceCollection + 1
            | Function(name, parameters, body) -> state.Functions[name] <- parameters, body
            | Structure(name, fields, defaults) -> state.Structures[name] <- fields, defaults
            | SkipBound(index, target) ->
                match execution.Kind with
                | StructDefaults(_, _, values) when values[index].IsSome -> execution.Offset <- target
                | _ -> ()
            | SetBound index ->
                match execution.Kind with
                | StructDefaults(_, _, values) -> values[index] <- Some(stack.Pop())
                | _ -> invalidOp "Campo fora do construtor."
            | MakeStructure ->
                match execution.Kind with
                | StructDefaults(name, fields, values) ->
                    let contents =
                        Array.map2 (fun name (value: Value option) -> name, value.Value) fields values

                    let instance, changes = state.Memory.AllocateStruct(name, Array.toList contents)
                    state.Cursors <- state.Cursors.Tail
                    List.iter (emitMutation events) changes
                    stack.Push(VStructPtr instance.Id)

                    count
                        state
                        { unitCost with
                            Allocations = 1L + int64 fields.Length
                        }

                    state.ObjectsSinceCollection <- state.ObjectsSinceCollection + 1
                | _ -> invalidOp "Registro fora do construtor."
            | CheckInteger label -> integer64 label span (stack.Peek()) |> require |> ignore
            | RangeLoop slot ->
                let readNumber () =
                    integer64 "O intervalo" span (stack.Pop()) |> require

                let increment, last, first = readNumber (), readNumber (), readNumber ()

                if increment = 0L then
                    fail
                        DiagnosticCodes.ZeroStep
                        "O passo de um intervalo não pode ser zero."
                        "Use um inteiro positivo ou negativo."
                        span

                execution.Iterators[slot] <- Range(Some first, last, increment)
            | VectorLoop slot -> execution.Iterators[slot] <- Elements(vectorId (stack.Pop()) span, 0)
            | NextIteration(slot, name, onEnd) -> nextIteration state events execution span slot name onEnd
            | Jump target -> execution.Offset <- target
            | JumpIfFalse target ->
                if not (boolean (stack.Pop()) span) then
                    execution.Offset <- target
            | InvalidJump keyword ->
                fail
                    DiagnosticCodes.InvalidControlFlow
                    $"'{keyword}' só pode ser usado dentro de um laço."
                    "Mova a instrução para um laço da função atual."
                    span
            | InvalidTarget message ->
                fail
                    DiagnosticCodes.TypeError
                    message
                    "Use uma variável, campo, elemento de vetor ou desreferência."
                    span
            | Unsupported message ->
                fail DiagnosticCodes.UnsupportedOperation message "Confira a sintaxe da expressão." span
            | Stop
            | Boundary
            | Return
            | Invoke _
            | LoopTransfer _ -> invalidOp "Instrução fora do despachante."

            Next

    let private nextInstruction (state: MachineState) =
        let execution = state.Cursors.Head
        // Unconditional jumps carry no source-visible work.
        while (match execution.Code[execution.Offset].Operation with
               | Jump target ->
                   execution.Offset <- target
                   true
               | _ -> false) do
            ()

        execution, execution.Code[execution.Offset]

    let private enforceMemory (state: MachineState) span =
        match state.Limits.MaxMemoryCells with
        | Some limit when state.Memory.LiveCellCount > limit ->
            collectGarbage state |> ignore

            if state.Memory.LiveCellCount > limit then
                fail
                    DiagnosticCodes.MemoryLimitExceeded
                    $"Limite de {limit} células de memória excedido."
                    "Revise as alocações ou aumente o limite da sessão."
                    span
        | _ -> ()

    let private enforceLimits (state: MachineState) span =
        enforceMemory state span

        match state.Limits.MaxSteps with
        | Some limit when state.StepCount >= limit ->
            fail
                DiagnosticCodes.MaxStepsExceeded
                $"Limite de {limit} passos de execução excedido."
                "Verifique as condições de saída dos laços."
                span
        | _ -> ()

    let step (state: MachineState) =
        match state.Status with
        | ExecutionStatus.Completed -> Finished(state.StepCount, [])
        | ExecutionStatus.Faulted diagnostic -> Failed(diagnostic, [])
        | _ ->
            let events = ResizeArray<ExecutionEvent>()
            let mutable boundary = None
            let mutable finished = false
            state.Status <- Running

            try
                while not finished && boundary.IsNone do
                    let execution, instruction = nextInstruction state

                    match instruction.Operation with
                    | Stop -> finished <- true
                    | _ ->
                        state.CurrentSpan <- instruction.Span
                        enforceLimits state instruction.Span
                        let metrics = state.InterpreterMetrics

                        state.InterpreterMetrics <-
                            { metrics with
                                CekTransitions = metrics.CekTransitions + 1L
                            }

                        execution.Offset <- execution.Offset + 1

                        match apply state events execution instruction with
                        | Next -> ()
                        | Checkpoint span -> boundary <- Some span

                enforceMemory state state.CurrentSpan

                if state.ObjectsSinceCollection >= 256 then
                    collectGarbage state |> ignore

                match boundary with
                | Some span ->
                    state.StepCount <- state.StepCount + 1
                    let metrics = state.InterpreterMetrics

                    state.InterpreterMetrics <-
                        { metrics with
                            TotalSteps = metrics.TotalSteps + 1L
                        }

                    events.Add(StepCompleted(state.StepCount, span))
                    let _, following = nextInstruction state
                    state.CurrentSpan <- following.Span

                    finished <-
                        (match following.Operation with
                         | Stop -> true
                         | _ -> false)
                | None -> ()

                if finished then
                    state.Status <- ExecutionStatus.Completed
                    events.Add(ExecutionEvent.Completed state.StepCount)
                else
                    state.Status <- ExecutionStatus.Paused

                let captured = List.ofSeq events

                if boundary.IsSome then
                    Stepped(state.StepCount, captured)
                else
                    Finished(state.StepCount, captured)
            with RuntimeFault diagnostic ->
                state.Status <- ExecutionStatus.Faulted diagnostic
                events.Add(ExecutionEvent.Faulted diagnostic)
                Failed(diagnostic, List.ofSeq events)
