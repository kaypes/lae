namespace Lae.Core

open System
open System.Globalization
open System.Security.Cryptography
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

    let private nextUInt64 () =
        let bytes = Array.zeroCreate<byte> 8
        RandomNumberGenerator.Fill bytes
        BitConverter.ToUInt64(bytes, 0)

    let private nextRandomInt (low: int64) (high: int64) =
        if low = high then
            float low
        else
            let span = uint64 (high - low)

            if span = UInt64.MaxValue then
                float (low + int64 (nextUInt64 ()))
            else
                let bound = span + 1UL
                let limit = UInt64.MaxValue - (UInt64.MaxValue % bound)
                let mutable sample = nextUInt64 ()

                while sample >= limit do
                    sample <- nextUInt64 ()

                float (low + int64 (sample % bound))

    let private nextRandomFloat (minValue: float) (maxValue: float) =
        if minValue = maxValue then
            normalizeZero minValue
        else
            let unit = float (nextUInt64 () >>> 11) * (1.0 / 9007199254740992.0)
            normalizeZero (minValue + unit * (maxValue - minValue))

    type private RandomMode =
        | Integers
        | Floats
        | Mixed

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
            | "aleatorio", [ countValue, countSpan; minValue, minSpan; maxValue, maxSpan ]
            | "aleatorio", [ countValue, countSpan; minValue, minSpan; maxValue, maxSpan; _, _ ] ->
                let modeResult =
                    match positional with
                    | [ _; _; _; VString rawMode, modeSpan ] ->
                        match rawMode.Trim().ToUpperInvariant() with
                        | "I" -> Ok Integers
                        | "F" -> Ok Floats
                        | _ ->
                            problem
                                DiagnosticCodes.TypeError
                                $"Modo inválido '{rawMode}' em 'aleatorio'."
                                "Use \"I\" para inteiros, \"F\" para decimais ou omita o quarto argumento para misturar ambos."
                                modeSpan
                    | [ _; _; _; other, modeSpan ] ->
                        typeError "String (\"I\" ou \"F\")" (typeName other) modeSpan
                    | _ -> Ok Mixed

                let countResult =
                    match countValue with
                    | VNum n when Double.IsFinite n && Math.Truncate n = n && n >= 0.0 && n <= float Int32.MaxValue ->
                        Ok(int n)
                    | VNum _ ->
                        problem
                            DiagnosticCodes.IntegerRequired
                            "A quantidade em 'aleatorio' deve ser um inteiro maior ou igual a zero."
                            "Informe um inteiro não negativo como primeiro argumento."
                            countSpan
                    | other -> typeError "Num" (typeName other) countSpan

                let boundResult label value span =
                    match value with
                    | VNum n when Double.IsFinite n -> Ok n
                    | VNum _ ->
                        problem
                            DiagnosticCodes.TypeError
                            $"O limite {label} em 'aleatorio' deve ser um número finito."
                            "Informe limites finitos para o intervalo."
                            span
                    | other -> typeError "Num" (typeName other) span

                countResult
                |> Result.bind (fun count ->
                    boundResult "mínimo" minValue minSpan
                    |> Result.bind (fun low ->
                        boundResult "máximo" maxValue maxSpan
                        |> Result.bind (fun high ->
                            modeResult
                            |> Result.bind (fun mode ->
                                if low > high then
                                    problem
                                        DiagnosticCodes.TypeError
                                        $"O limite mínimo ({formatValue minValue}) não pode ser maior que o máximo ({formatValue maxValue}) em 'aleatorio'."
                                        "Informe o menor valor antes do maior."
                                        callSpan
                                else
                                    let intLow = Math.Ceiling low
                                    let intHigh = Math.Floor high
                                    let hasIntegers = intLow <= intHigh

                                    if mode = Integers && not hasIntegers then
                                        problem
                                            DiagnosticCodes.IntegerRequired
                                            $"Não há nenhum inteiro no intervalo [{formatValue minValue}, {formatValue maxValue}]."
                                            "Amplie o intervalo ou use o modo \"F\" para gerar decimais."
                                            callSpan
                                    else
                                        let intMin = if hasIntegers then int64 intLow else 0L
                                        let intMax = if hasIntegers then int64 intHigh else 0L

                                        let generateOne () =
                                            match mode with
                                            | Integers -> VNum(nextRandomInt intMin intMax)
                                            | Floats -> VNum(nextRandomFloat low high)
                                            | Mixed ->
                                                if hasIntegers && (nextUInt64 () &&& 1UL) = 0UL then
                                                    VNum(nextRandomInt intMin intMax)
                                                else
                                                    VNum(nextRandomFloat low high)

                                        let values = List.init count (fun _ -> generateOne ())
                                        let instance, mutations = memory.AllocateVector values
                                        let cost = int64 count + 1L

                                        Ok(
                                            outcome
                                                (VVectorRef instance.Id)
                                                mutations
                                                { one with
                                                    TotalOperations = cost
                                                    Allocations = cost
                                                }
                                        )))))
            | "aleatorio", _ ->
                arity "quantidade, mínimo, máximo e, opcionalmente, o modo (\"I\" ou \"F\")"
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
        | "Num"
        | "aleatorio" ->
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
