module Lae.Tests.BuiltinsTests

open System
open Expecto
open Lae.Core.Diagnostics
open Lae.Core.Memory
open Lae.Core.Builtins

let private sp = SourceSpan.zero

let private pos (v: Value) : string option * Value * SourceSpan = (None, v, sp)
let private named (name: string) (v: Value) : string option * Value * SourceSpan = (Some name, v, sp)

let private evalSome
    (name: string)
    (args: (string option * Value * SourceSpan) list)
    (store: CellStore)
    (ctx: BuiltinContext)
    =
    match tryEvalBuiltin name args store ctx sp with
    | Some res -> res
    | None -> failtestf "Esperava que '%s' fosse reconhecido como built-in" name

let private expectError (expectedCode: string) (res: Result<BuiltinOutcome, Diagnostic>) =
    match res with
    | Ok o -> failtestf "Esperava erro %s, mas obteve Ok %A" expectedCode o
    | Error diag ->
        Expect.equal diag.Code expectedCode (sprintf "Código esperado %s" expectedCode)
        Expect.equal diag.Category DiagnosticCategory.Runtime "Categoria deve ser Runtime"

[<Tests>]
let builtinsTests =
    testList
        "Builtins"
        [
            testCase "tryEvalBuiltin returns None for unknown function names"
            <| fun () ->
                let store = CellStore()

                Expect.isNone
                    (tryEvalBuiltin "nao_existe" [] store BuiltinContext.empty sp)
                    "Função desconhecida deve retornar None"

            testCase "imprima formats 0, 1, or many args with cycle-safe formatValueWithStore and dispatches to sink"
            <| fun () ->
                let store = CellStore()
                let captured = ResizeArray<string>()
                let ctx = { OutputSink = Some captured.Add }

                // 0 args
                match evalSome "imprima" [] store ctx with
                | Ok o ->
                    Expect.equal o.Value VNull "imprima retorna nulo"
                    Expect.equal o.OutputLine (Some "") "0 args produz linha vazia"
                | Error d -> failtestf "Erro inesperado: %A" d

                // Many args including cyclic struct
                let node, _ = store.AllocateStruct("No", [ ("valor", VNum 7.0); ("prox", VNull) ])

                let proxCid =
                    store.GetStructFieldCell(node.Id, "prox", sp)
                    |> Result.defaultWith (fun _ -> failwith "err")

                store.Write(proxCid, VStructPtr node.Id, sp) |> ignore

                match
                    evalSome "imprima" [ pos (VString "No:"); pos (VStructPtr node.Id); pos (VBool true) ] store ctx
                with
                | Ok o ->
                    Expect.equal o.Value VNull "imprima retorna nulo"

                    Expect.equal
                        o.OutputLine
                        (Some "No: No(valor: 7, prox: <ciclo No#1>) verdadeiro")
                        "Formatação cycle-safe esperada"

                    Expect.equal captured.Count 2 "Sink chamado duas vezes"
                | Error d -> failtestf "Erro inesperado: %A" d

                // Named arg rejected
                expectError DiagnosticCodes.TypeError (evalSome "imprima" [ named "x" (VNum 1.0) ] store ctx)

            testCase
                "afirme succeeds on true, fails with LAE3014 on false (default and custom message), and rejects non-Bool with LAE3002"
            <| fun () ->
                let store = CellStore()

                match evalSome "afirme" [ pos (VBool true) ] store BuiltinContext.empty with
                | Ok o -> Expect.equal o.Value VNull "afirme(verdadeiro) retorna nulo"
                | Error d -> failtestf "Erro inesperado: %A" d

                match evalSome "afirme" [ pos (VBool false) ] store BuiltinContext.empty with
                | Error diag ->
                    Expect.equal diag.Code DiagnosticCodes.AssertionFailed "afirme(falso) emite LAE3014"
                    Expect.isNonEmpty diag.Message "Mensagem padrão não vazia"
                | Ok o -> failtestf "Esperava LAE3014, obteve %A" o

                match
                    evalSome "afirme" [ pos (VBool false); pos (VString "pilha vazia") ] store BuiltinContext.empty
                with
                | Error diag ->
                    Expect.equal diag.Code DiagnosticCodes.AssertionFailed "afirme com mensagem emite LAE3014"
                    Expect.stringContains diag.Message "pilha vazia" "Mensagem customizada preservada"
                | Ok o -> failtestf "Esperava LAE3014, obteve %A" o

                expectError DiagnosticCodes.TypeError (evalSome "afirme" [ pos (VNum 1.0) ] store BuiltinContext.empty)
                expectError DiagnosticCodes.TypeError (evalSome "afirme" [] store BuiltinContext.empty)

                expectError
                    DiagnosticCodes.TypeError
                    (evalSome
                        "afirme"
                        [ pos (VBool true); pos (VString "a"); pos (VString "b") ]
                        store
                        BuiltinContext.empty)

                expectError
                    DiagnosticCodes.TypeError
                    (evalSome "afirme" [ named "cond" (VBool true) ] store BuiltinContext.empty)

            testCase "tamanho works on vectors and strings and rejects other types or wrong arity with LAE3002"
            <| fun () ->
                let store = CellStore()
                let vec, _ = store.AllocateVector([ VNum 1.0; VNum 2.0; VNum 3.0 ])

                match evalSome "tamanho" [ pos (VVectorRef vec.Id) ] store BuiltinContext.empty with
                | Ok o ->
                    Expect.equal o.Value (VNum 3.0) "tamanho de vetor com 3 elementos"
                    Expect.equal o.MetricsDelta.VectorLengthOps 1L "VectorLengthOps = 1"
                    Expect.equal o.MetricsDelta.TotalOperations 1L "Operações = 1"
                | Error d -> failtestf "Erro inesperado: %A" d

                match evalSome "tamanho" [ pos (VString "algoritmo") ] store BuiltinContext.empty with
                | Ok o -> Expect.equal o.Value (VNum 9.0) "tamanho de string"
                | Error d -> failtestf "Erro inesperado: %A" d

                expectError
                    DiagnosticCodes.TypeError
                    (evalSome "tamanho" [ pos (VNum 10.0) ] store BuiltinContext.empty)

                expectError DiagnosticCodes.TypeError (evalSome "tamanho" [] store BuiltinContext.empty)

                expectError
                    DiagnosticCodes.TypeError
                    (evalSome "tamanho" [ named "v" (VVectorRef vec.Id) ] store BuiltinContext.empty)

            testCase "adicionar, inserir, and remover mutate vectors, report metrics, and enforce validation errors"
            <| fun () ->
                let store = CellStore()
                let vec, _ = store.AllocateVector([ VNum 10.0; VNum 30.0 ])

                // adicionar
                match evalSome "adicionar" [ pos (VVectorRef vec.Id); pos (VNum 40.0) ] store BuiltinContext.empty with
                | Ok o ->
                    Expect.equal o.Value VNull "adicionar retorna nulo"
                    Expect.equal o.MetricsDelta.VectorAppendOps 1L "VectorAppendOps = 1"
                    Expect.equal o.MetricsDelta.Allocations 1L "Aloca 1 célula"
                    Expect.equal o.MetricsDelta.TotalOperations 1L "Operações = 1"
                    Expect.equal o.Mutations.Length 1 "1 mutação de alocação"
                | Error d -> failtestf "Erro inesperado: %A" d

                // inserir at index 1 (shifts 2 elements -> ops = 3)
                match
                    evalSome
                        "inserir"
                        [ pos (VVectorRef vec.Id); pos (VNum 1.0); pos (VNum 20.0) ]
                        store
                        BuiltinContext.empty
                with
                | Ok o ->
                    Expect.equal o.Value VNull "inserir retorna nulo"
                    Expect.equal o.MetricsDelta.VectorInsertOps 1L "VectorInsertOps = 1"
                    Expect.equal o.MetricsDelta.VectorShifts 2L "2 deslocamentos"
                    Expect.equal o.MetricsDelta.Allocations 1L "Aloca 1 célula"
                    Expect.equal o.MetricsDelta.TotalOperations 3L "2 deslocamentos + 1 = 3 operações"
                | Error d -> failtestf "Erro inesperado: %A" d

                // remover at index 1 (shifts 2 elements -> ops = 3)
                match evalSome "remover" [ pos (VVectorRef vec.Id); pos (VNum 1.0) ] store BuiltinContext.empty with
                | Ok o ->
                    Expect.equal o.Value (VNum 20.0) "remover retorna elemento removido"
                    Expect.equal o.MetricsDelta.VectorRemoveOps 1L "VectorRemoveOps = 1"
                    Expect.equal o.MetricsDelta.VectorShifts 2L "2 deslocamentos"
                    Expect.equal o.MetricsDelta.Allocations 0L "Não aloca célula"
                    Expect.equal o.MetricsDelta.TotalOperations 3L "2 deslocamentos + 1 = 3 operações"
                    Expect.equal o.Mutations.Length 1 "1 mutação de invalidação"
                | Error d -> failtestf "Erro inesperado: %A" d

                // Validation errors: non-integer index (LAE3006), non-Num index (LAE3002), out of bounds (LAE3012), named arg (LAE3002), non-vector (LAE3002)
                expectError
                    DiagnosticCodes.IntegerRequired
                    (evalSome
                        "inserir"
                        [ pos (VVectorRef vec.Id); pos (VNum 1.5); pos (VNum 0.0) ]
                        store
                        BuiltinContext.empty)

                expectError
                    DiagnosticCodes.IntegerRequired
                    (evalSome "remover" [ pos (VVectorRef vec.Id); pos (VNum 0.5) ] store BuiltinContext.empty)

                expectError
                    DiagnosticCodes.TypeError
                    (evalSome
                        "inserir"
                        [ pos (VVectorRef vec.Id); pos (VString "0"); pos (VNum 0.0) ]
                        store
                        BuiltinContext.empty)

                expectError
                    DiagnosticCodes.TypeError
                    (evalSome "remover" [ pos (VVectorRef vec.Id); pos (VBool true) ] store BuiltinContext.empty)

                expectError
                    DiagnosticCodes.IndexOutOfBounds
                    (evalSome
                        "inserir"
                        [ pos (VVectorRef vec.Id); pos (VNum 99.0); pos (VNum 0.0) ]
                        store
                        BuiltinContext.empty)

                expectError
                    DiagnosticCodes.IndexOutOfBounds
                    (evalSome "remover" [ pos (VVectorRef vec.Id); pos (VNum -1.0) ] store BuiltinContext.empty)

                expectError
                    DiagnosticCodes.TypeError
                    (evalSome "adicionar" [ pos (VNum 1.0); pos (VNum 2.0) ] store BuiltinContext.empty)

                expectError
                    DiagnosticCodes.TypeError
                    (evalSome "adicionar" [ named "v" (VVectorRef vec.Id); pos (VNum 2.0) ] store BuiltinContext.empty)

            testCase
                "Num converts numbers and strict finite InvariantCulture strings and rejects invalid inputs with LAE3015"
            <| fun () ->
                let store = CellStore()

                let okNum input expected =
                    match evalSome "Num" [ pos input ] store BuiltinContext.empty with
                    | Ok o -> Expect.equal o.Value (VNum expected) (sprintf "Num(%A) = %f" input expected)
                    | Error d -> failtestf "Erro inesperado para %A: %A" input d

                okNum (VNum 42.0) 42.0
                okNum (VNum -0.0) 0.0
                okNum (VString "42") 42.0
                okNum (VString "-3.5") -3.5
                okNum (VString " 1e2 ") 100.0

                let vec, _ = store.AllocateVector([])
                let s, _ = store.AllocateStruct("P", [])

                for bad in
                    [
                        VString "NaN"
                        VString "Infinity"
                        VString "-Infinity"
                        VString ""
                        VString "   "
                        VString "abc"
                        VBool true
                        VNull
                        VVectorRef vec.Id
                        VStructPtr s.Id
                    ] do
                    expectError
                        DiagnosticCodes.InvalidConversion
                        (evalSome "Num" [ pos bad ] store BuiltinContext.empty)

                expectError DiagnosticCodes.TypeError (evalSome "Num" [] store BuiltinContext.empty)

                expectError
                    DiagnosticCodes.TypeError
                    (evalSome "Num" [ named "x" (VString "1") ] store BuiltinContext.empty)

            testCase "aleatorio gera inteiros, floats, mistura e valida argumentos"
            <| fun () ->
                let store = CellStore()

                let readNumbers args =
                    match evalSome "aleatorio" args store BuiltinContext.empty with
                    | Ok o ->
                        match o.Value with
                        | VVectorRef id ->
                            match store.TryGetVector id with
                            | Some vec ->
                                [
                                    for cellId in vec.Elements do
                                        match store.TryGet cellId with
                                        | Some cell ->
                                            match cell.Value with
                                            | VNum n -> yield n
                                            | other -> failtestf "Esperava Num no vetor, recebeu %A" other
                                        | None -> failtest "Célula do vetor ausente"
                                ]
                            | None -> failtest "Vetor ausente no CellStore"
                        | other -> failtestf "Esperava Vetor, recebeu %A" other
                    | Error d -> failtestf "Erro inesperado em aleatorio: %A" d

                let ints = readNumbers [ pos (VNum 30.0); pos (VNum -5.0); pos (VNum 5.0); pos (VString "I") ]
                Expect.equal ints.Length 30 "Deve gerar 30 inteiros"

                for n in ints do
                    Expect.equal (System.Math.Truncate n) n "Modo I deve gerar apenas inteiros"
                    Expect.isGreaterThanOrEqual n -5.0 "Deve respeitar limite mínimo"
                    Expect.isLessThanOrEqual n 5.0 "Deve respeitar limite máximo"

                let floats = readNumbers [ pos (VNum 30.0); pos (VNum 0.0); pos (VNum 10.0); pos (VString "F") ]
                Expect.equal floats.Length 30 "Deve gerar 30 floats"

                for n in floats do
                    Expect.isGreaterThanOrEqual n 0.0 "Float >= min"
                    Expect.isLessThanOrEqual n 10.0 "Float <= max"

                Expect.isTrue
                    (floats |> List.exists (fun n -> System.Math.Truncate n <> n))
                    "Modo F deve gerar valores fracionários"

                let mixed = readNumbers [ pos (VNum 64.0); pos (VNum 0.0); pos (VNum 100.0) ]
                Expect.equal mixed.Length 64 "Deve gerar 64 números no modo misto"

                for n in mixed do
                    Expect.isGreaterThanOrEqual n 0.0 "Misto >= min"
                    Expect.isLessThanOrEqual n 100.0 "Misto <= max"

                Expect.isTrue
                    (mixed |> List.exists (fun n -> System.Math.Truncate n = n))
                    "Modo misto deve incluir inteiros"

                Expect.isTrue
                    (mixed |> List.exists (fun n -> System.Math.Truncate n <> n))
                    "Modo misto deve incluir floats"

                let empty = readNumbers [ pos (VNum 0.0); pos (VNum 1.0); pos (VNum 10.0); pos (VString "I") ]
                Expect.isEmpty empty "Quantidade zero retorna vetor vazio"

                expectError
                    DiagnosticCodes.IntegerRequired
                    (evalSome "aleatorio" [ pos (VNum -1.0); pos (VNum 0.0); pos (VNum 10.0) ] store BuiltinContext.empty)

                expectError
                    DiagnosticCodes.IntegerRequired
                    (evalSome "aleatorio" [ pos (VNum 2.5); pos (VNum 0.0); pos (VNum 10.0) ] store BuiltinContext.empty)

                expectError
                    DiagnosticCodes.TypeError
                    (evalSome "aleatorio" [ pos (VNum 5.0); pos (VNum 10.0); pos (VNum 1.0) ] store BuiltinContext.empty)

                expectError
                    DiagnosticCodes.TypeError
                    (evalSome "aleatorio" [ pos (VNum 5.0); pos (VNum 1.0); pos (VNum 10.0); pos (VString "X") ] store BuiltinContext.empty)

                expectError
                    DiagnosticCodes.IntegerRequired
                    (evalSome "aleatorio" [ pos (VNum 5.0); pos (VNum 1.2); pos (VNum 1.8); pos (VString "I") ] store BuiltinContext.empty)

                expectError
                    DiagnosticCodes.TypeError
                    (evalSome "aleatorio" [ pos (VNum 5.0); pos (VNum 1.0) ] store BuiltinContext.empty)
        ]
