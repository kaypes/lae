namespace Lae.Core

open System
open System.Globalization
open Lae.Core.Diagnostics
open Lae.Core.Memory
open Lae.Core.Metrics

module Builtins =

    /// Injectable output sink so Lae.Core never performs direct console I/O (T-01-01).
    type BuiltinOutputSink = string -> unit

    type BuiltinContext =
        { OutputSink: BuiltinOutputSink option }

    [<RequireQualifiedAccess>]
    module BuiltinContext =
        let empty: BuiltinContext = { OutputSink = None }

    type BuiltinOutcome =
        { Value: Value
          Mutations: CellMutation list
          OutputLine: string option
          MetricsDelta: DsaMetricDelta }

    /// Formats arguments for `imprima(...)` using CultureInfo.InvariantCulture and dispatches to the injected sink.
    let evalImprima (args: Value list) (ctx: BuiltinContext) : string =
        let line = args |> List.map formatValue |> String.concat " "
        ctx.OutputSink |> Option.iter (fun sink -> sink line)
        line

    let private rejectNamedArgs (builtinName: string) (args: (string option * Value * SourceSpan) list) : Result<(Value * SourceSpan) list, Diagnostic> =
        let rec loop acc remaining =
            match remaining with
            | [] -> Ok (List.rev acc)
            | (Some argName, _, argSpan) :: _ ->
                Error (
                    Diagnostic.runtime
                        DiagnosticCodes.TypeError
                        (sprintf "A função nativa '%s' não aceita argumentos nomeados ('%s:')." builtinName argName)
                        argSpan
                        (Some (sprintf "Passe os argumentos para '%s' apenas por posição." builtinName))
                )
            | (None, v, s) :: rest -> loop ((v, s) :: acc) rest
        loop [] args

    let private requireExactInt (value: Value) (label: string) (span: SourceSpan) : Result<int, Diagnostic> =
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

    let private arityError (builtinName: string) (expectedDesc: string) (actual: int) (span: SourceSpan) : Diagnostic =
        Diagnostic.runtime
            DiagnosticCodes.TypeError
            (sprintf "A função nativa '%s' espera %s, mas recebeu %d." builtinName expectedDesc actual)
            span
            (Some (sprintf "Verifique a quantidade de argumentos passados para '%s'." builtinName))

    /// Evaluates one of the 7 native `lae` built-ins without depending on Machine.fs or ambient I/O.
    /// Returns None if `name` is not a native built-in.
    let tryEvalBuiltin
        (name: string)
        (args: (string option * Value * SourceSpan) list)
        (store: CellStore)
        (ctx: BuiltinContext)
        (callSpan: SourceSpan)
        : Result<BuiltinOutcome, Diagnostic> option =
        match name with
        | "imprima" ->
            let res =
                rejectNamedArgs name args
                |> Result.map (fun posArgs ->
                    let line =
                        posArgs
                        |> List.map (fun (v, _) -> formatValueWithStore store v)
                        |> String.concat " "
                    ctx.OutputSink |> Option.iter (fun sink -> sink line)
                    { Value = VNull
                      Mutations = []
                      OutputLine = Some line
                      MetricsDelta = { DsaMetricDelta.zero with TotalOperations = 1L } })
            Some res

        | "afirme" ->
            let res =
                rejectNamedArgs name args
                |> Result.bind (fun posArgs ->
                    match posArgs with
                    | [ (VBool true, _) ]
                    | [ (VBool true, _); _ ] ->
                        Ok
                            { Value = VNull
                              Mutations = []
                              OutputLine = None
                              MetricsDelta = { DsaMetricDelta.zero with TotalOperations = 1L } }
                    | [ (VBool false, _) ] ->
                        Error (
                            Diagnostic.runtime
                                DiagnosticCodes.AssertionFailed
                                "Asserção falhou."
                                callSpan
                                (Some "Verifique a condição passada para 'afirme'.")
                        )
                    | [ (VBool false, _); (msgVal, _) ] ->
                        let msg = formatValueWithStore store msgVal
                        Error (
                            Diagnostic.runtime
                                DiagnosticCodes.AssertionFailed
                                msg
                                callSpan
                                (Some "Verifique a condição passada para 'afirme'.")
                        )
                    | (other, condSpan) :: _ when posArgs.Length = 1 || posArgs.Length = 2 ->
                        Error (
                            Diagnostic.runtime
                                DiagnosticCodes.TypeError
                                (sprintf "A função 'afirme' exige uma condição booleana (Bool), mas recebeu %s." (typeName other))
                                condSpan
                                (Some "Passe uma expressão lógica ('verdadeiro'/'falso' ou comparação) como primeiro argumento de 'afirme'.")
                        )
                    | _ ->
                        Error (arityError name "1 ou 2 argumentos" posArgs.Length callSpan))
            Some res

        | "tamanho" ->
            let res =
                rejectNamedArgs name args
                |> Result.bind (fun posArgs ->
                    match posArgs with
                    | [ (VVectorRef vid, argSpan) ] ->
                        store.VectorLength(vid, argSpan)
                        |> Result.map (fun len ->
                            { Value = VNum (float len)
                              Mutations = []
                              OutputLine = None
                              MetricsDelta = { DsaMetricDelta.zero with VectorLengthOps = 1L; TotalOperations = 1L } })
                    | [ (VString s, _) ] ->
                        Ok
                            { Value = VNum (float s.Length)
                              Mutations = []
                              OutputLine = None
                              MetricsDelta = { DsaMetricDelta.zero with VectorLengthOps = 1L; TotalOperations = 1L } }
                    | [ (other, argSpan) ] ->
                        Error (
                            Diagnostic.runtime
                                DiagnosticCodes.TypeError
                                (sprintf "A função 'tamanho' exige um vetor (Vetor) ou texto (String), mas recebeu %s." (typeName other))
                                argSpan
                                (Some "Passe um vetor ou uma string para 'tamanho(...)'.")
                        )
                    | _ ->
                        Error (arityError name "1 argumento" posArgs.Length callSpan))
            Some res

        | "adicionar" ->
            let res =
                rejectNamedArgs name args
                |> Result.bind (fun posArgs ->
                    match posArgs with
                    | [ (VVectorRef vid, _); (elemVal, _) ] ->
                        store.VectorAppend(vid, elemVal, callSpan)
                        |> Result.map (fun muts ->
                            { Value = VNull
                              Mutations = muts
                              OutputLine = None
                              MetricsDelta = { DsaMetricDelta.zero with VectorAppendOps = 1L; Allocations = 1L; TotalOperations = 1L } })
                    | [ (other, vecSpan); _ ] ->
                        Error (
                            Diagnostic.runtime
                                DiagnosticCodes.TypeError
                                (sprintf "A função 'adicionar' exige um vetor (Vetor) como primeiro argumento, mas recebeu %s." (typeName other))
                                vecSpan
                                (Some "Use 'adicionar(vetor, valor)'.")
                        )
                    | _ ->
                        Error (arityError name "2 argumentos" posArgs.Length callSpan))
            Some res

        | "inserir" ->
            let res =
                rejectNamedArgs name args
                |> Result.bind (fun posArgs ->
                    match posArgs with
                    | [ (VVectorRef vid, _); (idxVal, idxSpan); (elemVal, _) ] ->
                        requireExactInt idxVal "índice de 'inserir'" idxSpan
                        |> Result.bind (fun idx -> store.VectorInsert(vid, idx, elemVal, callSpan))
                        |> Result.map (fun (muts, shifts) ->
                            { Value = VNull
                              Mutations = muts
                              OutputLine = None
                              MetricsDelta =
                                  { DsaMetricDelta.zero with
                                      VectorInsertOps = 1L
                                      VectorShifts = int64 shifts
                                      Allocations = 1L
                                      TotalOperations = int64 shifts + 1L } })
                    | [ (other, vecSpan); _; _ ] ->
                        Error (
                            Diagnostic.runtime
                                DiagnosticCodes.TypeError
                                (sprintf "A função 'inserir' exige um vetor (Vetor) como primeiro argumento, mas recebeu %s." (typeName other))
                                vecSpan
                                (Some "Use 'inserir(vetor, indice, valor)'.")
                        )
                    | _ ->
                        Error (arityError name "3 argumentos" posArgs.Length callSpan))
            Some res

        | "remover" ->
            let res =
                rejectNamedArgs name args
                |> Result.bind (fun posArgs ->
                    match posArgs with
                    | [ (VVectorRef vid, _); (idxVal, idxSpan) ] ->
                        requireExactInt idxVal "índice de 'remover'" idxSpan
                        |> Result.bind (fun idx -> store.VectorRemove(vid, idx, callSpan))
                        |> Result.map (fun (removedVal, muts, shifts) ->
                            { Value = removedVal
                              Mutations = muts
                              OutputLine = None
                              MetricsDelta =
                                  { DsaMetricDelta.zero with
                                      VectorRemoveOps = 1L
                                      VectorShifts = int64 shifts
                                      TotalOperations = int64 shifts + 1L } })
                    | [ (other, vecSpan); _ ] ->
                        Error (
                            Diagnostic.runtime
                                DiagnosticCodes.TypeError
                                (sprintf "A função 'remover' exige um vetor (Vetor) como primeiro argumento, mas recebeu %s." (typeName other))
                                vecSpan
                                (Some "Use 'remover(vetor, indice)'.")
                        )
                    | _ ->
                        Error (arityError name "2 argumentos" posArgs.Length callSpan))
            Some res

        | "Num" ->
            let res =
                rejectNamedArgs name args
                |> Result.bind (fun posArgs ->
                    match posArgs with
                    | [ (VNum n, argSpan) ] ->
                        if Double.IsFinite(n) then
                            Ok
                                { Value = VNum (normalizeZero n)
                                  Mutations = []
                                  OutputLine = None
                                  MetricsDelta = { DsaMetricDelta.zero with TotalOperations = 1L } }
                        else
                            Error (
                                Diagnostic.runtime
                                    DiagnosticCodes.InvalidConversion
                                    "Não é possível converter um valor numérico não finito (NaN ou Infinito) com 'Num'."
                                    argSpan
                                    (Some "Passe um número finito ou texto numérico válido para 'Num(...)'.")
                            )
                    | [ (VString s, argSpan) ] ->
                        let trimmed = s.Trim()
                        let mutable parsed = 0.0
                        if
                            not (String.IsNullOrEmpty(trimmed))
                            && Double.TryParse(trimmed, NumberStyles.Float, CultureInfo.InvariantCulture, &parsed)
                            && Double.IsFinite(parsed)
                        then
                            Ok
                                { Value = VNum (normalizeZero parsed)
                                  Mutations = []
                                  OutputLine = None
                                  MetricsDelta = { DsaMetricDelta.zero with TotalOperations = 1L } }
                        else
                            Error (
                                Diagnostic.runtime
                                    DiagnosticCodes.InvalidConversion
                                    (sprintf "Não foi possível converter o texto \"%s\" para número (Num)." s)
                                    argSpan
                                    (Some "Use uma representação numérica finita com ponto decimal, como \"42\" ou \"-3.5\".")
                            )
                    | [ (other, argSpan) ] ->
                        Error (
                            Diagnostic.runtime
                                DiagnosticCodes.InvalidConversion
                                (sprintf "Não é possível converter %s para número (Num)." (typeName other))
                                argSpan
                                (Some "A função 'Num' aceita apenas valores numéricos ou textos representando números finitos.")
                        )
                    | _ ->
                        Error (arityError name "1 argumento" posArgs.Length callSpan))
            Some res

        | _ -> None
