namespace Lae.Core

open System
open System.Globalization
open Lae.Core.Diagnostics
open Lae.Core.Memory
open Lae.Core.Metrics

module Builtins =
    type BuiltinOutputSink = string -> unit

    type BuiltinContext =
        { OutputSink: BuiltinOutputSink option }

    module BuiltinContext =
        let empty = { OutputSink = None }

    type BuiltinOutcome =
        {
            Value: Value
            Mutations: CellMutation list
            OutputLine: string option
            MetricsDelta: DsaMetricDelta
        }

    let private send (context: BuiltinContext) text =
        context.OutputSink |> Option.iter (fun sink -> sink text)
        text

    let evalImprima args context =
        args |> List.map formatValue |> String.concat " " |> send context

    let tryEvalBuiltin
        name
        (arguments: (string option * Value * SourceSpan) list)
        (memory: CellStore)
        context
        callSpan
        =
        let one =
            { DsaMetricDelta.zero with
                TotalOperations = 1L
            }

        let outcome value effects delta =
            {
                Value = value
                Mutations = effects
                OutputLine = None
                MetricsDelta = delta
            }

        let result value = outcome value [] one |> Ok

        let arity expected =
            problem
                DiagnosticCodes.TypeError
                $"A função '{name}' espera {expected}."
                $"Confira os argumentos de '{name}'."
                callSpan

        let vector value location action =
            match value with
            | VVectorRef id -> action id
            | other -> typeError "Vetor" (typeName other) location

        let length count =
            outcome (VNum(float count)) [] { one with VectorLengthOps = 1L }

        let numeric value =
            match value with
            | VNum n -> Some n
            | VString text ->
                match Double.TryParse(text, NumberStyles.Float, CultureInfo.InvariantCulture) with
                | true, number -> Some number
                | false, _ -> None
            | _ -> None

        let evaluate positional =
            match name, positional with
            | "imprima", args ->
                let line =
                    args
                    |> List.map (fst >> formatValueWithStore memory)
                    |> String.concat " "
                    |> send context

                Ok
                    { outcome VNull [] one with
                        OutputLine = Some line
                    }
            | "afirme", (condition, location) :: tail when tail.Length <= 1 ->
                match condition with
                | VBool true -> result VNull
                | VBool false ->
                    let message =
                        match tail with
                        | (value, _) :: _ -> formatValueWithStore memory value
                        | [] -> "Asserção falhou."

                    problem
                        DiagnosticCodes.AssertionFailed
                        message
                        "Verifique a condição passada para 'afirme'."
                        callSpan
                | other -> typeError "Bool para 'afirme'" (typeName other) location
            | "tamanho", [ VString value, _ ] -> Ok(length value.Length)
            | "tamanho", [ value, location ] ->
                vector value location (fun id -> memory.VectorLength(id, location) |> Result.map length)
            | "adicionar", [ target, location; value, _ ] ->
                vector target location (fun id ->
                    memory.VectorAppend(id, value, callSpan)
                    |> Result.map (fun mutations ->
                        outcome
                            VNull
                            mutations
                            { one with
                                VectorAppendOps = 1L
                                Allocations = 1L
                            }))
            | "inserir", [ target, location; index, indexSpan; value, _ ] ->
                vector target location (fun id ->
                    indexOf indexSpan index
                    |> Result.bind (fun position -> memory.VectorInsert(id, position, value, callSpan))
                    |> Result.map (fun (mutations, shifts) ->
                        let cost = int64 shifts

                        outcome
                            VNull
                            mutations
                            { one with
                                VectorInsertOps = 1L
                                Allocations = 1L
                                VectorShifts = cost
                                TotalOperations = cost + 1L
                            }))
            | "remover", [ target, location; index, indexSpan ] ->
                vector target location (fun id ->
                    indexOf indexSpan index
                    |> Result.bind (fun position -> memory.VectorRemove(id, position, callSpan))
                    |> Result.map (fun (value, mutations, shifts) ->
                        let cost = int64 shifts

                        outcome
                            value
                            mutations
                            { one with
                                VectorRemoveOps = 1L
                                VectorShifts = cost
                                TotalOperations = cost + 1L
                            }))
            | "Num", [ value, location ] ->
                match numeric value with
                | Some x when Double.IsFinite x -> result (VNum(normalizeZero x))
                | _ ->
                    problem
                        DiagnosticCodes.InvalidConversion
                        $"Não foi possível converter '{formatValue value}' para Num."
                        "Informe um número finito ou texto numérico com ponto decimal."
                        location
            | "afirme", _ -> arity "uma condição e, opcionalmente, uma mensagem"
            | "inserir", _ -> arity "um vetor, um índice e um valor"
            | ("adicionar" | "remover"), _ -> arity "um vetor e mais um argumento"
            | _ -> arity "um argumento"

        match name with
        | "imprima"
        | "afirme"
        | "tamanho"
        | "adicionar"
        | "inserir"
        | "remover"
        | "Num" ->
            match List.tryFind (fun (label, _, _) -> Option.isSome label) arguments with
            | Some(Some label, _, span) ->
                problem
                    DiagnosticCodes.TypeError
                    $"A função nativa '{name}' não aceita o argumento nomeado '{label}'."
                    "Passe os argumentos pela ordem da função."
                    span
                |> Some
            | _ ->
                arguments
                |> List.map (fun (_, value, location) -> value, location)
                |> evaluate
                |> Some
        | _ -> None
