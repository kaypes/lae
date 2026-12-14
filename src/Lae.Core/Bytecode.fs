namespace Lae.Core

open Lae.Core.Ast
open Lae.Core.Diagnostics
open Lae.Core.Memory

module internal Bytecode =
    type Instruction =
        {
            Operation: Operation
            Span: SourceSpan
        }

    and Operation =
        | Push of Value
        | Load of string
        | Address of name: string * localOnly: bool
        | Bind of name: string * constant: bool
        | Save of BinOp option
        | ReadAddress
        | PointerAddress
        | Dereference
        | FieldAddress of string
        | CheckVector
        | IndexAddress
        | Unary of UnaryOp
        | Binary of BinOp
        | LogicalChoice of shortOn: bool * target: int
        | CheckBoolean
        | Drop
        | Vector of count: int
        | Invoke of name: string * (string option * SourceSpan) list
        | Function of name: string * string list * Instruction array
        | Structure of name: string * string array * Instruction array
        | SkipBound of field: int * destination: int
        | SetBound of field: int
        | MakeStructure
        | CheckInteger of string
        | RangeLoop of slot: int
        | VectorLoop of slot: int
        | NextIteration of slot: int * variable: string * onEnd: int
        | Jump of target: int
        | JumpIfFalse of target: int
        | LoopTransfer of target: int * release: int option
        | Return
        | InvalidJump of keyword: string
        | InvalidTarget of message: string
        | Unsupported of message: string
        | Boundary
        | Stop

    type private Loop =
        {
            ContinueAt: int
            Breaks: ResizeArray<int>
            IteratorSlot: int option
        }

    type private Emitter() =
        let code = ResizeArray<Instruction>()
        let mutable nextIterator = 0

        member _.Position = code.Count

        member _.Emit span operation =
            code.Add { Operation = operation; Span = span }

        member this.Placeholder span =
            let offset = this.Position
            this.Emit span Stop
            offset

        member _.Patch offset operation =
            code[offset] <-
                { code[offset] with
                    Operation = operation
                }

        member _.ToCode() = code.ToArray()

        member _.NewIterator() =
            let slot = nextIterator
            nextIterator <- nextIterator + 1
            slot

    let private compound =
        function
        | AssignOp.Assign -> None
        | AssignOp.AddAssign -> Some BinOp.Add
        | AssignOp.SubAssign -> Some BinOp.Sub
        | AssignOp.MulAssign -> Some BinOp.Mul
        | AssignOp.DivAssign -> Some BinOp.Div
        | AssignOp.FloorDivAssign -> Some BinOp.FloorDiv
        | AssignOp.ModAssign -> Some BinOp.Mod

    let rec private expression (emitter: Emitter) expr =
        let emit = emitter.Emit(Expr.span expr)
        let evaluate = expression emitter

        match expr with
        | ENum(value, _) -> emit (Push(VNum(normalizeZero value)))
        | EBool(value, _) -> emit (Push(VBool value))
        | EString(value, _) -> emit (Push(VString value))
        | ENull _ -> emit (Push VNull)
        | EVar(name, _) -> emit (Load name)
        | EUnary(UnaryOp.AddrOf, target, span) -> address emitter span target
        | EUnary(UnaryOp.Deref, pointer, _) ->
            evaluate pointer
            emit Dereference
        | EFieldAccess _
        | EIndex _ ->
            address emitter (Expr.span expr) expr
            emit ReadAddress
        | EUnary(operation, inner, _) ->
            evaluate inner
            emit (Unary operation)
        | EBinOp((BinOp.And | BinOp.Or) as operation, left, right, span) ->
            evaluate left
            let jump = emitter.Placeholder span
            evaluate right
            emit CheckBoolean
            emitter.Patch jump (LogicalChoice((operation = BinOp.Or), emitter.Position))
        | EBinOp(operation, left, right, _) ->
            evaluate left
            evaluate right
            emit (Binary operation)
        | ECall(EVar(name, _), args, _) ->
            let metadata =
                args
                |> List.map (function
                    | Positional value ->
                        evaluate value
                        None, Expr.span value
                    | Named(label, value, span) ->
                        evaluate value
                        Some label, span)

            emit (Invoke(name, metadata))
        | EVectorLiteral(elements, _) ->
            List.iter evaluate elements
            emit (Vector elements.Length)
        | ERange _ -> emit (Unsupported "Intervalos só podem ser usados no cabeçalho de 'para'.")
        | ECall _ -> emit (Unsupported "A chamada precisa do nome de uma função ou registro.")

    and private address (emitter: Emitter) invalidSpan expr =
        let emit = emitter.Emit(Expr.span expr)

        match expr with
        | EVar(name, _) -> emit (Address(name, false))
        | EUnary(UnaryOp.Deref, pointer, _) ->
            expression emitter pointer
            emit PointerAddress
        | EFieldAccess(source, field, _) ->
            expression emitter source
            emit (FieldAddress field)
        | EIndex(source, index, _) ->
            expression emitter source
            emit CheckVector
            expression emitter index
            emit IndexAddress
        | _ -> emitter.Emit invalidSpan (InvalidTarget "Não é possível obter o endereço ('&') desta expressão.")

    let private defaults (fields: StructFieldDecl list) span =
        let emitter = Emitter()

        fields
        |> List.iteri (fun index field ->
            let skip = emitter.Placeholder field.Span

            match field.DefaultValue with
            | Some expr -> expression emitter expr
            | None -> emitter.Emit field.Span (Push VNull)

            emitter.Emit field.Span (SetBound index)
            emitter.Patch skip (SkipBound(index, emitter.Position)))

        emitter.Emit span MakeStructure
        emitter.ToCode()

    let rec private statements (emitter: Emitter) loop body = List.iter (statement emitter loop) body

    and private statement (emitter: Emitter) loop stmt =
        let span = Stmt.span stmt
        let emit = emitter.Emit span
        let evaluate = expression emitter

        let guarded guard action =
            match guard with
            | None -> action ()
            | Some condition ->
                evaluate condition
                let test = emitter.Placeholder span
                action ()
                emitter.Patch test (JumpIfFalse emitter.Position)
                emit Boundary

        let assign name constant value =
            evaluate value
            emit (Bind(name, constant))
            emit Boundary

        let iterate slot name body =
            let entry = emitter.Position
            let check = emitter.Placeholder span

            let iteration =
                {
                    ContinueAt = entry
                    Breaks = ResizeArray()
                    IteratorSlot = Some slot
                }

            statements emitter (Some iteration) body
            emit (Jump entry)
            emitter.Patch check (NextIteration(slot, name, emitter.Position))
            emit Boundary

            for jump in iteration.Breaks do
                emitter.Patch jump (LoopTransfer(emitter.Position, Some slot))

        match stmt with
        | SAssign(EVar(name, _), _, AssignOp.Assign, value, _) -> assign name false value
        | SAssign(target, _, operation, value, _) ->
            match target with
            | EVar(name, location) -> emitter.Emit location (Address(name, true))
            | EIndex _
            | EFieldAccess _
            | EUnary(UnaryOp.Deref, _, _) -> address emitter (Expr.span target) target
            | _ -> emitter.Emit (Expr.span target) (InvalidTarget "Alvo de atribuição inválido.")

            evaluate value
            emit (Save(compound operation))
            emit Boundary
        | SConst(name, _, value, _) -> assign name true value
        | SExpr(expr, _) ->
            evaluate expr
            emit Drop
            emit Boundary
        | SIf(branches, otherwise, _) ->
            let exits = ResizeArray<int>()

            for condition, body, _ in branches do
                evaluate condition
                let nextBranch = emitter.Placeholder span
                statements emitter loop body
                exits.Add(emitter.Placeholder span)
                emitter.Patch nextBranch (JumpIfFalse emitter.Position)

            match otherwise with
            | Some body -> statements emitter loop body
            | None -> emit Boundary

            for jump in exits do
                emitter.Patch jump (Jump emitter.Position)
        | SWhile(condition, body, _) ->
            let entry = emitter.Position
            evaluate condition
            let check = emitter.Placeholder span

            let iteration =
                {
                    ContinueAt = entry
                    Breaks = ResizeArray()
                    IteratorSlot = None
                }

            statements emitter (Some iteration) body
            emit (Jump entry)
            emitter.Patch check (JumpIfFalse emitter.Position)
            emit Boundary

            for jump in iteration.Breaks do
                emitter.Patch jump (LoopTransfer(emitter.Position, None))
        | SForRange(name, first, last, increment, body, _) ->
            let slot = emitter.NewIterator()
            evaluate first
            emit (CheckInteger "O início do intervalo")
            evaluate last
            emit (CheckInteger "O fim do intervalo")

            match increment with
            | Some step ->
                evaluate step
                emit (CheckInteger "O passo")
            | None -> emit (Push(VNum 1.0))

            emit (RangeLoop slot)
            iterate slot name body
        | SForEach(name, collection, body, _) ->
            let slot = emitter.NewIterator()
            evaluate collection
            emit CheckVector
            emit (VectorLoop slot)
            iterate slot name body
        | SFuncDecl(name, parameters, _, body, _) ->
            let functionCode = Emitter()
            statements functionCode None body
            functionCode.Emit span (Push VNull)
            functionCode.Emit span Return

            emit (
                Function(
                    name,
                    List.map (fun (parameter: ParamDecl) -> parameter.Name) parameters,
                    functionCode.ToCode()
                )
            )

            emit Boundary
        | SStructDecl(name, fields, _) ->
            emit (Structure(name, fields |> List.map _.Name |> List.toArray, defaults fields span))
            emit Boundary
        | SReturn(value, guard, _) ->
            guarded guard (fun () ->
                match value with
                | Some expr -> evaluate expr
                | None -> emit (Push VNull)

                emit Return)
        | SBreak(guard, _) ->
            guarded guard (fun () ->
                match loop with
                | Some target -> target.Breaks.Add(emitter.Placeholder span)
                | None -> emit (InvalidJump "pare"))
        | SContinue(guard, _) ->
            guarded guard (fun () ->
                match loop with
                | Some target -> emit (LoopTransfer(target.ContinueAt, None))
                | None -> emit (InvalidJump "continue"))

    let rec private exprCallsMain =
        function
        | ECall(EVar("main", _), _, _) -> true
        | ECall(callee, args, _) ->
            exprCallsMain callee
            || args
               |> List.exists (function
                   | Positional value
                   | Named(_, value, _) -> exprCallsMain value)
        | EUnary(_, inner, _) -> exprCallsMain inner
        | EBinOp(_, left, right, _)
        | ERange(left, right, _)
        | EIndex(left, right, _) -> exprCallsMain left || exprCallsMain right
        | EFieldAccess(target, _, _) -> exprCallsMain target
        | EVectorLiteral(elements, _) -> List.exists exprCallsMain elements
        | ENum _
        | EBool _
        | EString _
        | ENull _
        | EVar _ -> false

    let rec private stmtCallsMain =
        function
        | SFuncDecl _
        | SStructDecl _ -> false
        | SAssign(target, _, _, value, _) -> exprCallsMain target || exprCallsMain value
        | SConst(_, _, value, _)
        | SExpr(value, _) -> exprCallsMain value
        | SIf(branches, elseBranch, _) ->
            (branches |> List.exists (fun (cond, body, _) -> exprCallsMain cond || List.exists stmtCallsMain body))
            || (elseBranch |> Option.exists (List.exists stmtCallsMain))
        | SWhile(cond, body, _) -> exprCallsMain cond || List.exists stmtCallsMain body
        | SForRange(_, startExpr, endExpr, stepExpr, body, _) ->
            exprCallsMain startExpr
            || exprCallsMain endExpr
            || Option.exists exprCallsMain stepExpr
            || List.exists stmtCallsMain body
        | SForEach(_, iterable, body, _) -> exprCallsMain iterable || List.exists stmtCallsMain body
        | SReturn(value, guard, _) -> Option.exists exprCallsMain value || Option.exists exprCallsMain guard
        | SBreak(guard, _)
        | SContinue(guard, _) -> Option.exists exprCallsMain guard

    let private autoMainSpan (stmts: Stmt list) =
        let mainDecl =
            stmts
            |> List.tryFindBack (function
                | SFuncDecl("main", _, _, _, _) -> true
                | _ -> false)

        match mainDecl with
        | Some(SFuncDecl(_, [], _, _, span)) when not (List.exists stmtCallsMain stmts) -> Some span
        | _ -> None

    let compile autoMain program =
        let emitter = Emitter()
        statements emitter None program.Statements

        if autoMain then
            match autoMainSpan program.Statements with
            | Some span ->
                emitter.Emit span (Invoke("main", []))
                emitter.Emit span Drop
                emitter.Emit span Boundary
            | None -> ()

        let finish =
            program.Statements
            |> List.tryLast
            |> Option.map Stmt.span
            |> Option.defaultValue SourceSpan.zero

        emitter.Emit finish Stop
        emitter.ToCode()
