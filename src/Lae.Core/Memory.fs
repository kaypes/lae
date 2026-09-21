namespace Lae.Core

open System
open System.Collections.Generic
open System.Globalization
open Lae.Core.Diagnostics
open Lae.Core.Ast

module Memory =

    type CellId = CellId of int
    type StructId = StructId of int
    type VectorId = VectorId of int
    type FrameId = FrameId of int

    type CellOrigin =
        | GlobalVar of name: string
        | LocalVar of frameId: FrameId * name: string
        | StructField of structId: StructId * fieldName: string
        | VectorElement of vectorId: VectorId

    type CellLifetime =
        | Global
        | StackFrame of FrameId
        | HeapStruct of StructId
        | HeapVector of VectorId

    type Value =
        | VNum of float
        | VBool of bool
        | VString of string
        | VNull
        | VCellPtr of CellId
        | VStructPtr of StructId
        | VVectorRef of VectorId

    type Cell =
        { Id: CellId
          mutable Value: Value
          mutable Alive: bool
          IsConst: bool
          Origin: CellOrigin
          Lifetime: CellLifetime }

    type CellMutation =
        | Allocated of cellId: CellId * origin: CellOrigin * value: Value
        | Written of cellId: CellId * oldValue: Value * newValue: Value
        | Invalidated of cellId: CellId

    /// Normalizes IEEE 754 -0.0 to +0.0 (D-01).
    let normalizeZero (x: float) : float =
        if x = 0.0 then 0.0 else x

    /// Checks whether a float64 represents an exact finite integer (D-01).
    let isExactInteger (x: float) : bool =
        Double.IsFinite(x) && x = Math.Truncate(x)

    /// Rejects IEEE 754 NaN or Infinity from propagating as valid lae numbers.
    let ensureFinite (x: float) (span: SourceSpan) : Result<float, Diagnostic> =
        if Double.IsFinite(x) then
            Ok (normalizeZero x)
        else
            Error (
                Diagnostic.runtime
                    DiagnosticCodes.TypeError
                    "A operação aritmética produziu um valor numérico não finito (NaN ou Infinito)."
                    span
                    (Some "Verifique se há overflow numérico ou divisão inválida.")
            )

    /// Human-readable PT-BR type name for didactic runtime diagnostics.
    let typeName (value: Value) : string =
        match value with
        | VNum _ -> "Num"
        | VBool _ -> "Bool"
        | VString _ -> "String"
        | VNull -> "nulo"
        | VCellPtr _ -> "Ponteiro"
        | VStructPtr _ -> "Estrutura"
        | VVectorRef _ -> "Vetor"

    /// Formats a runtime Value in PT-BR using CultureInfo.InvariantCulture (D-01).
    let formatValue (value: Value) : string =
        match value with
        | VNum x ->
            let n = normalizeZero x
            if isExactInteger n && abs n < 1e15 then
                (int64 n).ToString(CultureInfo.InvariantCulture)
            else
                n.ToString("G15", CultureInfo.InvariantCulture)
        | VBool true -> "verdadeiro"
        | VBool false -> "falso"
        | VString s -> s
        | VNull -> "nulo"
        | VCellPtr (CellId id) -> sprintf "&celula#%d" id
        | VStructPtr (StructId id) -> sprintf "@estrutura#%d" id
        | VVectorRef (VectorId id) -> sprintf "@vetor#%d" id

    /// Exact value equality: float64 numeric equality, exact ordinal string equality,
    /// nulo == nulo, and pointer/reference identity. Cross-type equality is false.
    let valuesEqual (left: Value) (right: Value) : bool =
        match left, right with
        | VNum a, VNum b -> normalizeZero a = normalizeZero b
        | VBool a, VBool b -> a = b
        | VString a, VString b -> String.Equals(a, b, StringComparison.Ordinal)
        | VNull, VNull -> true
        | VCellPtr a, VCellPtr b -> a = b
        | VStructPtr a, VStructPtr b -> a = b
        | VVectorRef a, VVectorRef b -> a = b
        | _ -> false

    /// Evaluates Phase 1 unary operators (`-` on Num, `nega` strictly on Bool per D-04).
    let evalUnaryOp (op: UnaryOp) (value: Value) (span: SourceSpan) : Result<Value, Diagnostic> =
        match op, value with
        | UnaryOp.Neg, VNum x ->
            ensureFinite (-x) span |> Result.map VNum
        | UnaryOp.Neg, other ->
            Error (
                Diagnostic.runtime
                    DiagnosticCodes.TypeError
                    (sprintf "O operador unário '-' exige um número (Num), mas recebeu %s." (typeName other))
                    span
                    (Some "Aplique '-' apenas a expressões numéricas.")
            )
        | UnaryOp.Not, VBool b ->
            Ok (VBool (not b))
        | UnaryOp.Not, other ->
            Error (
                Diagnostic.runtime
                    DiagnosticCodes.TypeError
                    (sprintf "O operador 'nega' exige um valor lógico (Bool), mas recebeu %s." (typeName other))
                    span
                    (Some "Use uma comparação (ex.: 'x == 0') ou valor 'verdadeiro'/'falso' com 'nega'.")
            )
        | UnaryOp.AddrOf, _
        | UnaryOp.Deref, _ ->
            Error (
                Diagnostic.runtime
                    DiagnosticCodes.UnsupportedOperation
                    "Operadores de ponteiro ('&' e '*') serão habilitados na fase de memória/ponteiros."
                    span
                    None
            )

    /// Evaluates Phase 1 binary operators with D-01..D-04 semantics.
    let evalBinaryOp (op: BinOp) (left: Value) (right: Value) (span: SourceSpan) : Result<Value, Diagnostic> =
        match op with
        | BinOp.Add ->
            match left, right with
            | VNum a, VNum b -> ensureFinite (a + b) span |> Result.map VNum
            | VString a, VString b -> Ok (VString (a + b))
            | a, b ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.TypeError
                        (sprintf "O operador '+' exige dois números (Num) ou duas strings (String), mas recebeu %s e %s." (typeName a) (typeName b))
                        span
                        (Some "Não há conversão implícita entre String e outros tipos; converta explicitamente antes de concatenar.")
                )
        | BinOp.Sub ->
            match left, right with
            | VNum a, VNum b -> ensureFinite (a - b) span |> Result.map VNum
            | a, b ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.TypeError
                        (sprintf "O operador '-' exige dois números (Num), mas recebeu %s e %s." (typeName a) (typeName b))
                        span
                        (Some "Verifique se ambos os operandos são numéricos.")
                )
        | BinOp.Mul ->
            match left, right with
            | VNum a, VNum b -> ensureFinite (a * b) span |> Result.map VNum
            | a, b ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.TypeError
                        (sprintf "O operador '*' exige dois números (Num), mas recebeu %s e %s." (typeName a) (typeName b))
                        span
                        (Some "Verifique se ambos os operandos são numéricos.")
                )
        | BinOp.Div ->
            match left, right with
            | VNum _, VNum b when b = 0.0 ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.DivisionByZero
                        "Divisão por zero não é permitida."
                        span
                        (Some "Verifique se o divisor é diferente de 0 antes de dividir.")
                )
            | VNum a, VNum b -> ensureFinite (a / b) span |> Result.map VNum
            | a, b ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.TypeError
                        (sprintf "O operador '/' exige dois números (Num), mas recebeu %s e %s." (typeName a) (typeName b))
                        span
                        (Some "Verifique se ambos os operandos são numéricos.")
                )
        | BinOp.FloorDiv ->
            match left, right with
            | VNum _, VNum b when b = 0.0 ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.DivisionByZero
                        "Divisão inteira ('//') por zero não é permitida."
                        span
                        (Some "Verifique se o divisor é diferente de 0 antes de usar '//'.")
                )
            | VNum a, VNum b ->
                ensureFinite (Math.Floor(a / b)) span |> Result.map VNum
            | a, b ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.TypeError
                        (sprintf "O operador '//' exige dois números (Num), mas recebeu %s e %s." (typeName a) (typeName b))
                        span
                        (Some "Verifique se ambos os operandos são numéricos.")
                )
        | BinOp.Mod ->
            match left, right with
            | VNum _, VNum b when b = 0.0 ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.DivisionByZero
                        "Módulo ('%') por zero não é permitido."
                        span
                        (Some "Verifique se o divisor é diferente de 0 antes de usar '%'.")
                )
            | VNum a, VNum b ->
                let q = Math.Floor(a / b)
                ensureFinite (a - q * b) span |> Result.map VNum
            | a, b ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.TypeError
                        (sprintf "O operador '%%' exige dois números (Num), mas recebeu %s e %s." (typeName a) (typeName b))
                        span
                        (Some "Verifique se ambos os operandos são numéricos.")
                )
        | BinOp.Eq ->
            Ok (VBool (valuesEqual left right))
        | BinOp.NotEq ->
            Ok (VBool (not (valuesEqual left right)))
        | BinOp.Lt
        | BinOp.LtEq
        | BinOp.Gt
        | BinOp.GtEq ->
            let cmpRes =
                match left, right with
                | VNum a, VNum b -> Ok (compare (normalizeZero a) (normalizeZero b))
                | VString a, VString b -> Ok (String.CompareOrdinal(a, b))
                | a, b ->
                    Error (
                        Diagnostic.runtime
                            DiagnosticCodes.TypeError
                            (sprintf "Comparação relacional não suportada entre %s e %s." (typeName a) (typeName b))
                            span
                            (Some "Compare apenas dois números (Num) ou duas strings (String).")
                    )
            cmpRes
            |> Result.map (fun c ->
                let res =
                    match op with
                    | BinOp.Lt -> c < 0
                    | BinOp.LtEq -> c <= 0
                    | BinOp.Gt -> c > 0
                    | BinOp.GtEq -> c >= 0
                    | _ -> false
                VBool res)
        | BinOp.And ->
            match left, right with
            | VBool a, VBool b -> Ok (VBool (a && b))
            | a, b ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.TypeError
                        (sprintf "O operador 'e' exige operandos lógicos (Bool), mas recebeu %s e %s." (typeName a) (typeName b))
                        span
                        (Some "Use expressões booleanas ('verdadeiro'/'falso') com 'e'.")
                )
        | BinOp.Or ->
            match left, right with
            | VBool a, VBool b -> Ok (VBool (a || b))
            | a, b ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.TypeError
                        (sprintf "O operador 'ou' exige operandos lógicos (Bool), mas recebeu %s e %s." (typeName a) (typeName b))
                        span
                        (Some "Use expressões booleanas ('verdadeiro'/'falso') com 'ou'.")
                )
        | BinOp.In ->
            Error (
                Diagnostic.runtime
                    DiagnosticCodes.UnsupportedOperation
                    "O operador 'em' será habilitado na fase de vetores e intervalos."
                    span
                    None
            )

    /// Unified cell-identity memory store backing stack variables, struct fields, and vector elements (MEM-01).
    type CellStore() =
        let cells = Dictionary<CellId, Cell>()
        let mutable nextId = 1

        member _.Allocate(value: Value, isConst: bool, origin: CellOrigin, lifetime: CellLifetime) : Cell =
            let id = CellId nextId
            nextId <- nextId + 1
            let cell =
                { Id = id
                  Value = value
                  Alive = true
                  IsConst = isConst
                  Origin = origin
                  Lifetime = lifetime }
            cells[id] <- cell
            cell

        member _.TryGet(id: CellId) : Cell option =
            match cells.TryGetValue(id) with
            | true, c -> Some c
            | false, _ -> None

        member _.Read(id: CellId, span: SourceSpan) : Result<Value, Diagnostic> =
            match cells.TryGetValue(id) with
            | true, cell when cell.Alive -> Ok cell.Value
            | _ ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.InvalidCellAccess
                        "Tentativa de leitura em uma célula de memória inválida ou já removida."
                        span
                        (Some "Verifique se a variável ou elemento referenciado ainda existe.")
                )

        member _.Write(id: CellId, newValue: Value, span: SourceSpan) : Result<Value, Diagnostic> =
            match cells.TryGetValue(id) with
            | false, _ ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.InvalidCellAccess
                        "Tentativa de escrita em uma célula de memória inexistente."
                        span
                        (Some "Verifique se o ponteiro ou variável é válido.")
                )
            | true, cell when not cell.Alive ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.InvalidCellAccess
                        "Tentativa de escrita em uma célula de memória já invalidada."
                        span
                        (Some "Não altere memória que já foi liberada ou removida.")
                )
            | true, cell when cell.IsConst ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.ConstReassignment
                        "Não é permitido alterar o valor de uma constante ('const')."
                        span
                        (Some "Remova 'const' da declaração se o valor precisar ser modificado.")
                )
            | true, cell ->
                let oldVal = cell.Value
                cell.Value <- newValue
                Ok oldVal

        member _.Invalidate(id: CellId) : bool =
            match cells.TryGetValue(id) with
            | true, cell when cell.Alive ->
                cell.Alive <- false
                true
            | _ -> false

        member _.InvalidateFrame(frameId: FrameId) : CellId list =
            let invalidated = ResizeArray<CellId>()
            for cell in cells.Values do
                if cell.Alive && cell.Lifetime = StackFrame frameId then
                    cell.Alive <- false
                    invalidated.Add(cell.Id)
            List.ofSeq invalidated

        member _.AllCells() : seq<Cell> =
            cells.Values :> seq<Cell>
