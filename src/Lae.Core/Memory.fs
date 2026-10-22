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
        {
            Id: CellId
            mutable Value: Value
            mutable Alive: bool
            IsConst: bool
            Origin: CellOrigin
            Lifetime: CellLifetime
        }

    type CellMutation =
        | Allocated of cellId: CellId * origin: CellOrigin * value: Value
        | Written of cellId: CellId * oldValue: Value * newValue: Value
        | Invalidated of cellId: CellId

    type StructInstance =
        {
            Id: StructId
            TypeName: string
            FieldOrder: string list
            Fields: Dictionary<string, CellId>
        }

    type VectorInstance =
        {
            Id: VectorId
            Elements: ResizeArray<CellId>
        }

    let normalizeZero x = if x = 0.0 then 0.0 else x

    let isExactInteger x =
        Double.IsFinite x && x = Math.Truncate x

    let internal problem code message hint span =
        Diagnostic.runtime code message span (Some hint) |> Error

    let internal typeError expected actual span =
        problem
            DiagnosticCodes.TypeError
            $"Esperado {expected}; recebido {actual}."
            "Verifique os tipos dos valores usados nesta operação."
            span

    let ensureFinite x span =
        if Double.IsFinite x then
            Ok(normalizeZero x)
        else
            problem
                DiagnosticCodes.TypeError
                "A operação produziu um número não finito."
                "Verifique se o cálculo ultrapassa o limite numérico."
                span

    let typeName =
        function
        | VNum _ -> "Num"
        | VBool _ -> "Bool"
        | VString _ -> "String"
        | VNull -> "nulo"
        | VCellPtr _ -> "Ponteiro"
        | VStructPtr _ -> "Estrutura"
        | VVectorRef _ -> "Vetor"

    let formatValue =
        function
        | VNum x -> (normalizeZero x).ToString("G15", CultureInfo.InvariantCulture)
        | VBool true -> "verdadeiro"
        | VBool false -> "falso"
        | VString x -> x
        | VNull -> "nulo"
        | VCellPtr(CellId id) -> $"&celula#{id}"
        | VStructPtr(StructId id) -> $"@estrutura#{id}"
        | VVectorRef(VectorId id) -> $"@vetor#{id}"

    let valuesEqual (left: Value) (right: Value) = left = right

    let evalUnaryOp operation value span =
        match operation, value with
        | UnaryOp.Neg, VNum x -> ensureFinite (-x) span |> Result.map VNum
        | UnaryOp.Not, VBool x -> Ok(VBool(not x))
        | UnaryOp.Neg, _ -> typeError "Num para '-'" (typeName value) span
        | UnaryOp.Not, _ -> typeError "Bool para 'nega'" (typeName value) span
        | _ ->
            problem
                DiagnosticCodes.UnsupportedOperation
                "A operação exige uma célula de memória."
                "Use um alvo de ponteiro válido."
                span

    let evalBinaryOp operation left right span =
        let numeric f =
            match left, right with
            | VNum a, VNum b -> ensureFinite (f a b) span |> Result.map VNum
            | _ -> typeError "dois valores Num" $"{typeName left} e {typeName right}" span

        let division f =
            match left, right with
            | VNum _, VNum 0.0 ->
                problem
                    DiagnosticCodes.DivisionByZero
                    "Divisão por zero."
                    "Garanta que o divisor seja diferente de zero."
                    span
            | _ -> numeric f

        let ordered test =
            match left, right with
            | VNum a, VNum b -> Ok(VBool(test (compare a b)))
            | VString a, VString b -> Ok(VBool(test (String.CompareOrdinal(a, b))))
            | _ -> typeError "dois valores Num ou dois valores String" $"{typeName left} e {typeName right}" span

        match operation, left, right with
        | BinOp.Add, VString a, VString b -> Ok(VString(a + b))
        | BinOp.Add, VNum _, VNum _ -> numeric (+)
        | BinOp.Add, _, _ ->
            typeError "dois valores Num ou dois valores String" $"{typeName left} e {typeName right}" span
        | BinOp.Sub, _, _ -> numeric (-)
        | BinOp.Mul, _, _ -> numeric (fun a b -> a * b)
        | BinOp.Div, _, _ -> division (/)
        | BinOp.FloorDiv, _, _ -> division (fun a b -> floor (a / b))
        | BinOp.Mod, _, _ -> division (fun a b -> a - b * floor (a / b))
        | BinOp.Eq, _, _ -> Ok(VBool(valuesEqual left right))
        | BinOp.NotEq, _, _ -> Ok(VBool(not (valuesEqual left right)))
        | BinOp.Lt, _, _ -> ordered (fun order -> order < 0)
        | BinOp.LtEq, _, _ -> ordered (fun order -> order <= 0)
        | BinOp.Gt, _, _ -> ordered (fun order -> order > 0)
        | BinOp.GtEq, _, _ -> ordered (fun order -> order >= 0)
        | BinOp.And, VBool a, VBool b -> Ok(VBool(a && b))
        | BinOp.Or, VBool a, VBool b -> Ok(VBool(a || b))
        | (BinOp.And | BinOp.Or), _, _ -> typeError "dois valores Bool" $"{typeName left} e {typeName right}" span
        | BinOp.In, _, _ ->
            problem
                DiagnosticCodes.UnsupportedOperation
                "A busca 'em' exige acesso à memória."
                "Avalie 'em' no contexto de uma sessão da linguagem."
                span

    let internal integer64 label span value =
        match value with
        | VNum n when isExactInteger n && n >= -9223372036854775808.0 && n < 9223372036854775808.0 -> Ok(int64 n)
        | VNum _ ->
            problem
                DiagnosticCodes.IntegerRequired
                $"{label} precisa ser um inteiro válido."
                "Use um número inteiro dentro dos limites suportados."
                span
        | value -> typeError $"Num para {label}" (typeName value) span

    let internal indexOf span value =
        integer64 "O índice" span value
        |> Result.bind (fun index ->
            if index < int64 Int32.MinValue || index > int64 Int32.MaxValue then
                problem
                    DiagnosticCodes.IntegerRequired
                    "Índice fora do intervalo dos inteiros suportados."
                    "Use um índice que caiba em 32 bits."
                    span
            else
                Ok(int index))

    let private tryGet (entries: Dictionary<'k, 'v>) key =
        match entries.TryGetValue key with
        | true, value -> Some value
        | false, _ -> None

    let private missing span =
        problem
            DiagnosticCodes.InvalidCellAccess
            "O endereço não existe ou foi coletado."
            "Confira se a referência continua válida."
            span

    let private invalidCell span cell =
        let message =
            match cell.Origin with
            | LocalVar(_, name) -> $"Uso de referência escapante: a variável local '{name}' já saiu de escopo."
            | VectorElement _ -> "A célula do vetor foi removida pela função 'remover'."
            | _ -> "A célula já foi invalidada."

        problem DiagnosticCodes.InvalidCellAccess message "Acesse apenas células vivas." span

    let private bounds index maximum span =
        problem
            DiagnosticCodes.IndexOutOfBounds
            $"Índice {index} fora dos limites do vetor."
            (if maximum < 0 then
                 "O vetor está vazio."
             else
                 $"Use um índice entre 0 e {maximum}.")
            span

    let private sweep (entries: Dictionary<'k, 'v>) (keep: HashSet<'k>) discard =
        let ids = entries.Keys |> Seq.filter (keep.Contains >> not) |> Seq.toArray

        for id in ids do
            discard entries[id]
            entries.Remove id |> ignore

        ids.Length

    type CellStore() =
        let cells = Dictionary<CellId, Cell>()
        let structures = Dictionary<StructId, StructInstance>()
        let vectors = Dictionary<VectorId, VectorInstance>()
        let frames = Dictionary<FrameId, ResizeArray<CellId>>()
        let mutable nextCell = 0
        let mutable nextStructure = 0
        let mutable nextVector = 0
        let mutable alive = 0

        member _.LiveCellCount = alive

        member _.Allocate(value, isConst, origin, lifetime) =
            nextCell <- nextCell + 1

            let cell =
                {
                    Id = CellId nextCell
                    Value = value
                    Alive = true
                    IsConst = isConst
                    Origin = origin
                    Lifetime = lifetime
                }

            cells.Add(cell.Id, cell)
            alive <- alive + 1

            match lifetime with
            | StackFrame frame ->
                match tryGet frames frame with
                | Some ids -> ids.Add cell.Id
                | None -> frames.Add(frame, ResizeArray([ cell.Id ]))
            | _ -> ()

            cell

        member _.TryGet(id) = tryGet cells id

        member this.Read(id, span) =
            match this.TryGet id with
            | Some cell when cell.Alive -> Ok cell.Value
            | Some cell -> invalidCell span cell
            | None -> missing span

        member this.Write(id, value, span) =
            match this.TryGet id with
            | Some cell when not cell.Alive -> invalidCell span cell
            | Some cell when cell.IsConst ->
                problem
                    DiagnosticCodes.ConstReassignment
                    "Não é possível alterar uma constante."
                    "Crie uma variável se precisar alterar o valor."
                    span
            | Some cell ->
                let previous = cell.Value
                cell.Value <- value
                Ok previous
            | None -> missing span

        member this.Invalidate(id) =
            match this.TryGet id with
            | Some cell when cell.Alive ->
                cell.Alive <- false
                alive <- alive - 1
                true
            | _ -> false

        member this.InvalidateFrame(frame) =
            match tryGet frames frame with
            | Some ids ->
                frames.Remove frame |> ignore
                ids |> Seq.filter this.Invalidate |> List.ofSeq
            | None -> []

        member _.AllCells() = cells.Values :> seq<Cell>

        member _.AllStructs() =
            structures.Values :> seq<StructInstance>

        member _.AllVectors() = vectors.Values :> seq<VectorInstance>
        member _.TryGetStruct(id) = tryGet structures id
        member _.TryGetVector(id) = tryGet vectors id

        member this.AllocateStruct(name, fields: (string * Value) list) =
            nextStructure <- nextStructure + 1
            let id = StructId nextStructure
            let fieldCells = Dictionary<string, CellId>(StringComparer.Ordinal)

            let mutations =
                [
                    for field, value in fields do
                        let origin = StructField(id, field)
                        let cell = this.Allocate(value, false, origin, HeapStruct id)
                        fieldCells[field] <- cell.Id
                        yield Allocated(cell.Id, origin, value)
                ]

            let instance =
                {
                    Id = id
                    TypeName = name
                    FieldOrder = List.map fst fields
                    Fields = fieldCells
                }

            structures.Add(id, instance)
            instance, mutations

        member private this.AllocateElement(id, value) =
            let origin = VectorElement id
            let cell = this.Allocate(value, false, origin, HeapVector id)
            cell.Id, Allocated(cell.Id, origin, value)

        member this.AllocateVector(values) =
            nextVector <- nextVector + 1
            let id = VectorId nextVector
            let allocated = List.map (fun value -> this.AllocateElement(id, value)) values

            let instance =
                {
                    Id = id
                    Elements = ResizeArray(List.map fst allocated)
                }

            vectors.Add(id, instance)
            instance, List.map snd allocated

        member this.GetStructFieldCell(id, field, span) =
            match this.TryGetStruct id with
            | None -> missing span
            | Some instance ->
                match tryGet instance.Fields field with
                | Some cell -> Ok cell
                | None ->
                    let fields = String.concat ", " instance.FieldOrder

                    problem
                        DiagnosticCodes.UndefinedField
                        $"A estrutura '{instance.TypeName}' não tem o campo '{field}'."
                        $"Campos disponíveis: {fields}."
                        span

        member private this.WithVector(id, span, action) =
            match this.TryGetVector id with
            | Some vector -> action vector.Elements
            | None -> missing span

        member this.GetVectorElementCell(id, index, span) =
            this.WithVector(
                id,
                span,
                fun elements ->
                    if index >= 0 && index < elements.Count then
                        Ok elements[index]
                    else
                        bounds index (elements.Count - 1) span
            )

        member this.VectorLength(id, span) =
            this.WithVector(id, span, fun elements -> Ok elements.Count)

        member this.VectorAppend(id, value, span) =
            this.WithVector(
                id,
                span,
                fun elements ->
                    let element, mutation = this.AllocateElement(id, value)
                    elements.Add element
                    Ok [ mutation ]
            )

        member this.VectorInsert(id, index, value, span) =
            this.WithVector(
                id,
                span,
                fun elements ->
                    if index < 0 || index > elements.Count then
                        bounds index elements.Count span
                    else
                        let shifted = elements.Count - index
                        let element, mutation = this.AllocateElement(id, value)
                        elements.Insert(index, element)
                        Ok([ mutation ], shifted)
            )

        member this.VectorRemove(id, index, span) =
            this.WithVector(
                id,
                span,
                fun elements ->
                    if index < 0 || index >= elements.Count then
                        bounds index (elements.Count - 1) span
                    else
                        let element = elements[index]

                        this.Read(element, span)
                        |> Result.map (fun value ->
                            elements.RemoveAt index
                            this.Invalidate element |> ignore
                            value, [ Invalidated element ], elements.Count - index)
            )

        member this.CollectUnreachable(rootValues: seq<Value>, rootCells: seq<CellId>) =
            let pending = Stack<Value>(rootValues)

            for id in rootCells do
                pending.Push(VCellPtr id)

            let keptCells = HashSet<CellId>()
            let keptStructures = HashSet<StructId>()
            let keptVectors = HashSet<VectorId>()

            while pending.Count > 0 do
                match pending.Pop() with
                | VCellPtr id when keptCells.Add id ->
                    match this.TryGet id with
                    | Some cell when cell.Alive ->
                        pending.Push cell.Value

                        match cell.Lifetime with
                        | HeapVector owner -> pending.Push(VVectorRef owner)
                        | HeapStruct owner -> pending.Push(VStructPtr owner)
                        | _ -> ()
                    | _ -> ()
                | VStructPtr id when keptStructures.Add id ->
                    this.TryGetStruct id
                    |> Option.iter (fun instance ->
                        for cell in instance.Fields.Values do
                            pending.Push(VCellPtr cell))
                | VVectorRef id when keptVectors.Add id ->
                    this.TryGetVector id
                    |> Option.iter (fun instance ->
                        for cell in instance.Elements do
                            pending.Push(VCellPtr cell))
                | _ -> ()

            let removedCells =
                sweep cells keptCells (fun cell ->
                    if cell.Alive then
                        alive <- alive - 1)

            removedCells
            + sweep structures keptStructures ignore
            + sweep vectors keptVectors ignore

    let formatValueWithStore (store: CellStore) value =
        let path = HashSet<Value>()

        let rec render depth value =
            let renderCell cell =
                match store.TryGet cell with
                | Some stored when stored.Alive -> render (depth + 1) stored.Value
                | _ -> "<invalido>"

            let withPath cycle body =
                if path.Add value then
                    try
                        body ()
                    finally
                        path.Remove value |> ignore
                else
                    cycle

            if depth >= 64 then
                "..."
            else
                match value with
                | VString text when depth > 0 -> $"\"{text}\""
                | VStructPtr(StructId raw as id) ->
                    match store.TryGetStruct id with
                    | Some instance ->
                        withPath $"<ciclo {instance.TypeName}#{raw}>" (fun () ->
                            let fields =
                                instance.FieldOrder
                                |> Seq.map (fun name -> $"{name}: {renderCell instance.Fields[name]}")
                                |> String.concat ", "

                            $"{instance.TypeName}({fields})")
                    | None -> formatValue value
                | VVectorRef(VectorId raw as id) ->
                    match store.TryGetVector id with
                    | Some instance ->
                        withPath $"<ciclo vetor#{raw}>" (fun () ->
                            let contents = instance.Elements |> Seq.map renderCell |> String.concat ", "
                            $"[{contents}]")
                    | None -> formatValue value
                | _ -> formatValue value

        render 0 value

    let evalInOp (store: CellStore) needle container span =
        match container, needle with
        | VString text, VString part -> Ok(VBool(text.Contains(part, StringComparison.Ordinal)), 1L)
        | VString _, _ -> typeError "String para a busca em texto" (typeName needle) span
        | VVectorRef id, _ ->
            match store.TryGetVector id with
            | None -> missing span
            | Some vector ->
                let rec search index =
                    if index = vector.Elements.Count then
                        Ok(VBool false, int64 index)
                    else
                        match store.Read(vector.Elements[index], span) with
                        | Error diagnostic -> Error diagnostic
                        | Ok value when valuesEqual needle value -> Ok(VBool true, int64 index + 1L)
                        | Ok _ -> search (index + 1)

                search 0
        | _ -> typeError "Vetor ou String para 'em'" (typeName container) span
