namespace Lae.Core

open System
open System.Collections.Generic
open System.Globalization
open Lae.Core.Diagnostics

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

    /// Normalizes IEEE 754 -0.0 to +0.0 (D-01).
    let normalizeZero (x: float) : float =
        if x = 0.0 then 0.0 else x

    /// Checks whether a float64 represents an exact finite integer (D-01).
    let isExactInteger (x: float) : bool =
        Double.IsFinite(x) && x = Math.Truncate(x)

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

        member _.AllCells() : seq<Cell> =
            cells.Values :> seq<Cell>
