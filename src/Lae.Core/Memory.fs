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

    type StructInstance =
        { Id: StructId
          TypeName: string
          FieldOrder: string list
          Fields: Dictionary<string, CellId> }

    type VectorInstance =
        { Id: VectorId
          Elements: ResizeArray<CellId> }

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
        let structs = Dictionary<StructId, StructInstance>()
        let vectors = Dictionary<VectorId, VectorInstance>()
        let mutable nextId = 1
        let mutable nextStructId = 1
        let mutable nextVectorId = 1
        let mutable aliveCellCount = 0

        let invalidCellDiagnostic (isWrite: bool) (cell: Cell) (span: SourceSpan) : Diagnostic =
            let opLabel = if isWrite then "escrita" else "leitura"
            match cell.Origin, cell.Lifetime with
            | LocalVar (_, name), StackFrame _ ->
                Diagnostic.runtime
                    DiagnosticCodes.InvalidCellAccess
                    (sprintf "Tentativa de %s através de referência escapante: a variável local '%s' não existe mais porque sua função já retornou." opLabel name)
                    span
                    (Some "Não retorne nem armazene ponteiros ('&var') para variáveis locais de pilha; aloque uma estrutura ou vetor se precisar manter o dado vivo.")
            | VectorElement _, HeapVector _ ->
                Diagnostic.runtime
                    DiagnosticCodes.InvalidCellAccess
                    (sprintf "Tentativa de %s em uma célula de elemento de vetor que já foi removida ('remover')." opLabel)
                    span
                    (Some "Ponteiros para elementos de vetor ('&v[i]') são invalidados quando esse elemento é removido do vetor.")
            | _ ->
                if isWrite then
                    Diagnostic.runtime
                        DiagnosticCodes.InvalidCellAccess
                        "Tentativa de escrita em uma célula de memória já invalidada."
                        span
                        (Some "Não altere memória que já foi liberada ou removida.")
                else
                    Diagnostic.runtime
                        DiagnosticCodes.InvalidCellAccess
                        "Tentativa de leitura em uma célula de memória inválida ou já removida."
                        span
                        (Some "Verifique se a variável ou elemento referenciado ainda existe.")

        member _.LiveCellCount: int = aliveCellCount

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
            aliveCellCount <- aliveCellCount + 1
            cell

        member _.TryGet(id: CellId) : Cell option =
            match cells.TryGetValue(id) with
            | true, c -> Some c
            | false, _ -> None

        member _.Read(id: CellId, span: SourceSpan) : Result<Value, Diagnostic> =
            match cells.TryGetValue(id) with
            | true, cell when cell.Alive -> Ok cell.Value
            | true, cell -> Error (invalidCellDiagnostic false cell span)
            | false, _ ->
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
                Error (invalidCellDiagnostic true cell span)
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
                aliveCellCount <- aliveCellCount - 1
                true
            | _ -> false

        member _.InvalidateFrame(frameId: FrameId) : CellId list =
            let invalidated = ResizeArray<CellId>()
            for cell in cells.Values do
                if cell.Alive && cell.Lifetime = StackFrame frameId then
                    cell.Alive <- false
                    aliveCellCount <- aliveCellCount - 1
                    invalidated.Add(cell.Id)
            List.ofSeq invalidated

        member _.AllCells() : seq<Cell> =
            cells.Values :> seq<Cell>

        member this.AllocateStruct(typeName: string, fields: (string * Value) list) : StructInstance * CellMutation list =
            let sid = StructId nextStructId
            nextStructId <- nextStructId + 1
            let fieldDict = Dictionary<string, CellId>()
            let fieldOrder = ResizeArray<string>()
            let mutations = ResizeArray<CellMutation>()
            for (fieldName, initialVal) in fields do
                let cell = this.Allocate(initialVal, false, StructField (sid, fieldName), HeapStruct sid)
                fieldDict[fieldName] <- cell.Id
                fieldOrder.Add(fieldName)
                mutations.Add(Allocated (cell.Id, cell.Origin, initialVal))
            let instance =
                { Id = sid
                  TypeName = typeName
                  FieldOrder = List.ofSeq fieldOrder
                  Fields = fieldDict }
            structs[sid] <- instance
            instance, List.ofSeq mutations

        member this.AllocateVector(initialValues: Value list) : VectorInstance * CellMutation list =
            let vid = VectorId nextVectorId
            nextVectorId <- nextVectorId + 1
            let elements = ResizeArray<CellId>()
            let mutations = ResizeArray<CellMutation>()
            for initialVal in initialValues do
                let cell = this.Allocate(initialVal, false, VectorElement vid, HeapVector vid)
                elements.Add(cell.Id)
                mutations.Add(Allocated (cell.Id, cell.Origin, initialVal))
            let instance =
                { Id = vid
                  Elements = elements }
            vectors[vid] <- instance
            instance, List.ofSeq mutations

        member _.TryGetStruct(id: StructId) : StructInstance option =
            match structs.TryGetValue(id) with
            | true, s -> Some s
            | false, _ -> None

        member _.TryGetVector(id: VectorId) : VectorInstance option =
            match vectors.TryGetValue(id) with
            | true, v -> Some v
            | false, _ -> None

        member _.AllStructs() : seq<StructInstance> =
            structs.Values :> seq<StructInstance>

        member _.AllVectors() : seq<VectorInstance> =
            vectors.Values :> seq<VectorInstance>

        member _.GetStructFieldCell(sid: StructId, fieldName: string, span: SourceSpan) : Result<CellId, Diagnostic> =
            match structs.TryGetValue(sid) with
            | false, _ ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.InvalidCellAccess
                        "Tentativa de acesso a campo em uma estrutura inexistente ou já coletada."
                        span
                        (Some "Verifique se a referência para a estrutura ainda é válida.")
                )
            | true, s ->
                match s.Fields.TryGetValue(fieldName) with
                | true, cid -> Ok cid
                | false, _ ->
                    let available =
                        if s.FieldOrder.IsEmpty then
                            "Esta estrutura não possui campos."
                        else
                            sprintf "Campos disponíveis em '%s': %s." s.TypeName (String.concat ", " s.FieldOrder)
                    Error (
                        Diagnostic.runtime
                            DiagnosticCodes.UndefinedField
                            (sprintf "A estrutura '%s' não possui o campo '%s'." s.TypeName fieldName)
                            span
                            (Some available)
                    )

        member _.GetVectorElementCell(vid: VectorId, index: int, span: SourceSpan) : Result<CellId, Diagnostic> =
            match vectors.TryGetValue(vid) with
            | false, _ ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.InvalidCellAccess
                        "Tentativa de acesso a elemento em um vetor inexistente ou já coletado."
                        span
                        (Some "Verifique se a referência para o vetor ainda é válida.")
                )
            | true, v ->
                if index >= 0 && index < v.Elements.Count then
                    Ok v.Elements[index]
                else
                    let hint =
                        if v.Elements.Count = 0 then
                            "O vetor está vazio; nenhum índice é válido para acesso."
                        else
                            sprintf "Os índices válidos para este vetor vão de 0 até %d." (v.Elements.Count - 1)
                    Error (
                        Diagnostic.runtime
                            DiagnosticCodes.IndexOutOfBounds
                            (sprintf "Índice %d fora dos limites do vetor de tamanho %d." index v.Elements.Count)
                            span
                            (Some hint)
                    )

        member _.VectorLength(vid: VectorId, span: SourceSpan) : Result<int, Diagnostic> =
            match vectors.TryGetValue(vid) with
            | true, v -> Ok v.Elements.Count
            | false, _ ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.InvalidCellAccess
                        "Tentativa de consultar o tamanho de um vetor inexistente ou já coletado."
                        span
                        (Some "Verifique se a referência para o vetor ainda é válida.")
                )

        member this.VectorAppend(vid: VectorId, value: Value, span: SourceSpan) : Result<CellMutation list, Diagnostic> =
            match vectors.TryGetValue(vid) with
            | false, _ ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.InvalidCellAccess
                        "Tentativa de adicionar elemento em um vetor inexistente ou já coletado."
                        span
                        (Some "Verifique se a referência para o vetor ainda é válida.")
                )
            | true, v ->
                let cell = this.Allocate(value, false, VectorElement vid, HeapVector vid)
                v.Elements.Add(cell.Id)
                Ok [ Allocated (cell.Id, cell.Origin, value) ]

        member this.VectorInsert(vid: VectorId, index: int, value: Value, span: SourceSpan) : Result<CellMutation list * int, Diagnostic> =
            match vectors.TryGetValue(vid) with
            | false, _ ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.InvalidCellAccess
                        "Tentativa de inserir elemento em um vetor inexistente ou já coletado."
                        span
                        (Some "Verifique se a referência para o vetor ainda é válida.")
                )
            | true, v ->
                if index >= 0 && index <= v.Elements.Count then
                    let shiftCount = v.Elements.Count - index
                    let cell = this.Allocate(value, false, VectorElement vid, HeapVector vid)
                    v.Elements.Insert(index, cell.Id)
                    Ok ([ Allocated (cell.Id, cell.Origin, value) ], shiftCount)
                else
                    Error (
                        Diagnostic.runtime
                            DiagnosticCodes.IndexOutOfBounds
                            (sprintf "Índice %d fora dos limites para inserção em vetor de tamanho %d." index v.Elements.Count)
                            span
                            (Some (sprintf "Para 'inserir', os índices válidos vão de 0 até %d." v.Elements.Count))
                    )

        member this.VectorRemove(vid: VectorId, index: int, span: SourceSpan) : Result<Value * CellMutation list * int, Diagnostic> =
            match vectors.TryGetValue(vid) with
            | false, _ ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.InvalidCellAccess
                        "Tentativa de remover elemento de um vetor inexistente ou já coletado."
                        span
                        (Some "Verifique se a referência para o vetor ainda é válida.")
                )
            | true, v ->
                if index >= 0 && index < v.Elements.Count then
                    let removedCellId = v.Elements[index]
                    match this.Read(removedCellId, span) with
                    | Error diag -> Error diag
                    | Ok removedVal ->
                        let shiftCount = (v.Elements.Count - 1) - index
                        v.Elements.RemoveAt(index)
                        this.Invalidate(removedCellId) |> ignore
                        Ok (removedVal, [ Invalidated removedCellId ], shiftCount)
                else
                    let hint =
                        if v.Elements.Count = 0 then
                            "O vetor está vazio; não há elementos para remover."
                        else
                            sprintf "Para 'remover', os índices válidos vão de 0 até %d." (v.Elements.Count - 1)
                    Error (
                        Diagnostic.runtime
                            DiagnosticCodes.IndexOutOfBounds
                            (sprintf "Índice %d fora dos limites para remoção em vetor de tamanho %d." index v.Elements.Count)
                            span
                            (Some hint)
                    )

        /// Iterative BFS reachability sweep from live root values and root cells (T-03-02).
        /// Evicts unreachable structs, vectors, and dead cells so .NET CLR GC reclaims them automatically,
        /// while retaining dead cells still referenced by a live VCellPtr to preserve escaping-reference diagnostics.
        member _.CollectUnreachable(rootValues: seq<Value>, rootCells: seq<CellId>) : int =
            let cellQueue = Queue<CellId>()
            let structQueue = Queue<StructId>()
            let vectorQueue = Queue<VectorId>()
            let reachableCells = HashSet<CellId>()
            let reachableStructs = HashSet<StructId>()
            let reachableVectors = HashSet<VectorId>()

            let enqueueCell (cid: CellId) =
                if reachableCells.Add(cid) then
                    cellQueue.Enqueue(cid)

            let enqueueStruct (sid: StructId) =
                if reachableStructs.Add(sid) then
                    structQueue.Enqueue(sid)

            let enqueueVector (vid: VectorId) =
                if reachableVectors.Add(vid) then
                    vectorQueue.Enqueue(vid)

            let enqueueValue (v: Value) =
                match v with
                | VCellPtr cid -> enqueueCell cid
                | VStructPtr sid -> enqueueStruct sid
                | VVectorRef vid -> enqueueVector vid
                | VNum _
                | VBool _
                | VString _
                | VNull -> ()

            for cid in rootCells do
                enqueueCell cid

            for v in rootValues do
                enqueueValue v

            while cellQueue.Count > 0 || structQueue.Count > 0 || vectorQueue.Count > 0 do
                while cellQueue.Count > 0 do
                    let cid = cellQueue.Dequeue()
                    match cells.TryGetValue(cid) with
                    | true, cell when cell.Alive ->
                        enqueueValue cell.Value
                        match cell.Lifetime with
                        | HeapStruct sid -> enqueueStruct sid
                        | HeapVector vid -> enqueueVector vid
                        | Global
                        | StackFrame _ -> ()
                    | _ -> ()

                while structQueue.Count > 0 do
                    let sid = structQueue.Dequeue()
                    match structs.TryGetValue(sid) with
                    | true, s ->
                        for fieldCid in s.Fields.Values do
                            enqueueCell fieldCid
                    | false, _ -> ()

                while vectorQueue.Count > 0 do
                    let vid = vectorQueue.Dequeue()
                    match vectors.TryGetValue(vid) with
                    | true, v ->
                        for elemCid in v.Elements do
                            enqueueCell elemCid
                    | false, _ -> ()

            let deadStructs = ResizeArray<StructId>()
            for sid in structs.Keys do
                if not (reachableStructs.Contains(sid)) then
                    deadStructs.Add(sid)
            for sid in deadStructs do
                structs.Remove(sid) |> ignore

            let deadVectors = ResizeArray<VectorId>()
            for vid in vectors.Keys do
                if not (reachableVectors.Contains(vid)) then
                    deadVectors.Add(vid)
            for vid in deadVectors do
                vectors.Remove(vid) |> ignore

            let deadCells = ResizeArray<CellId>()
            for cid in cells.Keys do
                if not (reachableCells.Contains(cid)) then
                    deadCells.Add(cid)
            for cid in deadCells do
                match cells.TryGetValue(cid) with
                | true, cell when cell.Alive ->
                    aliveCellCount <- aliveCellCount - 1
                | _ -> ()
                cells.Remove(cid) |> ignore

            deadStructs.Count + deadVectors.Count + deadCells.Count

    /// Formats a runtime Value with full heap struct and vector expansion, protected against
    /// reference cycles and deeply nested chains (maxDepth = 64, T-03-01).
    let formatValueWithStore (store: CellStore) (value: Value) : string =
        let maxDepth = 64
        let activeStructs = HashSet<StructId>()
        let activeVectors = HashSet<VectorId>()

        let rec formatRec (depth: int) (isNested: bool) (v: Value) : string =
            if depth >= maxDepth then
                "..."
            else
                match v with
                | VString s ->
                    if isNested then sprintf "\"%s\"" s else s
                | VVectorRef vid ->
                    let (VectorId rawId) = vid
                    if activeVectors.Contains(vid) then
                        sprintf "<ciclo vetor#%d>" rawId
                    else
                        match store.TryGetVector(vid) with
                        | None -> sprintf "@vetor#%d" rawId
                        | Some vec ->
                            activeVectors.Add(vid) |> ignore
                            try
                                let parts =
                                    vec.Elements
                                    |> Seq.map (fun cid ->
                                        match store.TryGet(cid) with
                                        | Some c when c.Alive -> formatRec (depth + 1) true c.Value
                                        | _ -> "<invalido>")
                                    |> String.concat ", "
                                sprintf "[%s]" parts
                            finally
                                activeVectors.Remove(vid) |> ignore
                | VStructPtr sid ->
                    let (StructId rawId) = sid
                    match store.TryGetStruct(sid) with
                    | None -> sprintf "@estrutura#%d" rawId
                    | Some s ->
                        if activeStructs.Contains(sid) then
                            sprintf "<ciclo %s#%d>" s.TypeName rawId
                        else
                            activeStructs.Add(sid) |> ignore
                            try
                                let parts =
                                    s.FieldOrder
                                    |> List.map (fun fname ->
                                        match s.Fields.TryGetValue(fname) with
                                        | true, cid ->
                                            match store.TryGet(cid) with
                                            | Some c when c.Alive ->
                                                sprintf "%s: %s" fname (formatRec (depth + 1) true c.Value)
                                            | _ -> sprintf "%s: <invalido>" fname
                                        | false, _ -> sprintf "%s: <invalido>" fname)
                                    |> String.concat ", "
                                sprintf "%s(%s)" s.TypeName parts
                            finally
                                activeStructs.Remove(sid) |> ignore
                | VNum _
                | VBool _
                | VNull
                | VCellPtr _ -> formatValue v

        formatRec 0 false value

    /// Evaluates the membership operator `'em'` against vectors (element scan with comparison count)
    /// and strings (ordinal substring check).
    let evalInOp (store: CellStore) (needle: Value) (container: Value) (span: SourceSpan) : Result<Value * int64, Diagnostic> =
        match container with
        | VVectorRef vid ->
            match store.TryGetVector(vid) with
            | None ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.InvalidCellAccess
                        "Tentativa de busca ('em') em um vetor inexistente ou já coletado."
                        span
                        (Some "Verifique se a referência para o vetor ainda é válida.")
                )
            | Some vec ->
                let mutable idx = 0
                let mutable comparisons = 0L
                let mutable found = false
                let mutable errorDiag: Diagnostic option = None
                while idx < vec.Elements.Count && not found && errorDiag.IsNone do
                    match store.Read(vec.Elements[idx], span) with
                    | Error diag -> errorDiag <- Some diag
                    | Ok elemVal ->
                        comparisons <- comparisons + 1L
                        if valuesEqual needle elemVal then
                            found <- true
                    idx <- idx + 1
                match errorDiag with
                | Some diag -> Error diag
                | None -> Ok (VBool found, comparisons)
        | VString haystack ->
            match needle with
            | VString sub -> Ok (VBool (haystack.Contains(sub, StringComparison.Ordinal)), 1L)
            | other ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.TypeError
                        (sprintf "O operador 'em' com String exige uma String à esquerda, mas recebeu %s." (typeName other))
                        span
                        (Some "Verifique se ambos os operandos de 'em' são strings.")
                )
        | other ->
            Error (
                Diagnostic.runtime
                    DiagnosticCodes.TypeError
                    (sprintf "O operador 'em' exige um vetor (Vetor) ou texto (String) à direita, mas recebeu %s." (typeName other))
                    span
                    (Some "Use 'x em vetor' ou '\"sub\" em texto'.")
            )
