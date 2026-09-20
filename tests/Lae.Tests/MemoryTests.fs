module Lae.Tests.MemoryTests

open System
open System.Runtime.CompilerServices
open Expecto
open Lae.Core.Diagnostics
open Lae.Core.Ast
open Lae.Core.Memory

let private sp = SourceSpan.zero

[<MethodImpl(MethodImplOptions.NoInlining)>]
let private allocateAndDropCyclicGraph
    (store: CellStore)
    : WeakReference<StructInstance> * WeakReference<VectorInstance> =
    let s1, _ = store.AllocateStruct("No", [ ("valor", VNum 1.0); ("prox", VNull) ])

    let s2, _ =
        store.AllocateStruct("No", [ ("valor", VNum 2.0); ("prox", VStructPtr s1.Id) ])

    let s1Prox =
        store.GetStructFieldCell(s1.Id, "prox", sp)
        |> Result.defaultWith (fun _ -> failwith "err")

    store.Write(s1Prox, VStructPtr s2.Id, sp) |> ignore

    let v, _ = store.AllocateVector([ VNum 10.0 ])

    let v0 =
        store.GetVectorElementCell(v.Id, 0, sp)
        |> Result.defaultWith (fun _ -> failwith "err")

    store.Write(v0, VVectorRef v.Id, sp) |> ignore

    WeakReference<StructInstance>(s1), WeakReference<VectorInstance>(v)

let private expectRuntimeError (expectedCode: string) (res: Result<_, Diagnostic>) =
    match res with
    | Ok v -> failtestf "Esperava erro %s, mas obteve Ok %A" expectedCode v
    | Error diag ->
        Expect.equal diag.Code expectedCode (sprintf "Código esperado %s" expectedCode)
        Expect.equal diag.Category DiagnosticCategory.Runtime "Categoria deve ser Runtime"

[<Tests>]
let memoryTests =
    testList
        "Memory"
        [
            testCase "CellStore allocates monotonic unique CellIds, guards IsConst (LAE3004) and Alive (LAE3005)"
            <| fun () ->
                let store = CellStore()
                let c1 = store.Allocate(VNum 10.0, false, GlobalVar "a", Global)
                let c2 = store.Allocate(VNum 20.0, true, GlobalVar "PI", Global)

                let c3 =
                    store.Allocate(VNum 30.0, false, LocalVar(FrameId 1, "x"), StackFrame(FrameId 1))

                Expect.equal c1.Id (CellId 1) "Primeiro CellId deve ser 1"
                Expect.equal c2.Id (CellId 2) "Segundo CellId deve ser 2"
                Expect.equal c3.Id (CellId 3) "Terceiro CellId deve ser 3"
                Expect.isTrue c1.Alive "Célula recém-alocada deve estar viva"

                Expect.equal (store.Read(c1.Id, sp)) (Ok(VNum 10.0)) "Leitura deve retornar valor atual"
                Expect.equal (store.Write(c1.Id, VNum 99.0, sp)) (Ok(VNum 10.0)) "Escrita retorna valor anterior"
                Expect.equal (store.Read(c1.Id, sp)) (Ok(VNum 99.0)) "Leitura pós-escrita retorna novo valor"

                expectRuntimeError DiagnosticCodes.ConstReassignment (store.Write(c2.Id, VNum 3.14, sp))

                let invalidated = store.InvalidateFrame(FrameId 1)
                Expect.equal invalidated [ c3.Id ] "InvalidateFrame deve invalidar apenas células do frame"
                Expect.isFalse c3.Alive "Célula invalidada deve ter Alive = false"
                expectRuntimeError DiagnosticCodes.InvalidCellAccess (store.Read(c3.Id, sp))
                expectRuntimeError DiagnosticCodes.InvalidCellAccess (store.Write(c3.Id, VNum 1.0, sp))

            testCase "VNum float64 formatting, -0.0 normalization, isExactInteger, and 2 == 2.0 (D-01)"
            <| fun () ->
                Expect.equal (formatValue (VNum 3.0)) "3" "Inteiro exato não deve exibir .0"
                Expect.equal (formatValue (VNum 3.5)) "3.5" "Decimal deve usar ponto (InvariantCulture)"
                Expect.equal (formatValue (VNum -0.0)) "0" "-0.0 deve normalizar para 0"
                Expect.equal (formatValue (VBool true)) "verdadeiro" "Bool true formata como verdadeiro"
                Expect.equal (formatValue (VBool false)) "falso" "Bool false formata como falso"
                Expect.equal (formatValue VNull) "nulo" "VNull formata como nulo"

                Expect.isTrue (isExactInteger 3.0) "3.0 é inteiro exato"
                Expect.isTrue (isExactInteger -5.0) "-5.0 é inteiro exato"
                Expect.isTrue (isExactInteger 0.0) "0.0 é inteiro exato"
                Expect.isFalse (isExactInteger 3.5) "3.5 não é inteiro exato"
                Expect.isFalse (isExactInteger Double.NaN) "NaN não é inteiro exato"
                Expect.isFalse (isExactInteger Double.PositiveInfinity) "Infinity não é inteiro exato"

                Expect.equal (evalBinaryOp BinOp.Eq (VNum 2.0) (VNum 2.0) sp) (Ok(VBool true)) "2 == 2.0 é verdadeiro"

                Expect.equal
                    (evalBinaryOp BinOp.Eq (VNum -0.0) (VNum 0.0) sp)
                    (Ok(VBool true))
                    "-0.0 == 0.0 é verdadeiro"

            testCase "Python-style floor division // and modulo % plus division by zero LAE3001 (D-02)"
            <| fun () ->
                Expect.equal (evalBinaryOp BinOp.FloorDiv (VNum -7.0) (VNum 2.0) sp) (Ok(VNum -4.0)) "-7 // 2 == -4"
                Expect.equal (evalBinaryOp BinOp.Mod (VNum -7.0) (VNum 2.0) sp) (Ok(VNum 1.0)) "-7 % 2 == 1"
                Expect.equal (evalBinaryOp BinOp.FloorDiv (VNum 7.0) (VNum -2.0) sp) (Ok(VNum -4.0)) "7 // -2 == -4"
                Expect.equal (evalBinaryOp BinOp.Mod (VNum 7.0) (VNum -2.0) sp) (Ok(VNum -1.0)) "7 % -2 == -1"

                expectRuntimeError DiagnosticCodes.DivisionByZero (evalBinaryOp BinOp.Div (VNum 1.0) (VNum 0.0) sp)
                expectRuntimeError DiagnosticCodes.DivisionByZero (evalBinaryOp BinOp.FloorDiv (VNum 1.0) (VNum 0.0) sp)
                expectRuntimeError DiagnosticCodes.DivisionByZero (evalBinaryOp BinOp.Mod (VNum 1.0) (VNum 0.0) sp)

            testCase "Strict String + String concatenation and mixed-type LAE3002 rejection (D-03)"
            <| fun () ->
                Expect.equal
                    (evalBinaryOp BinOp.Add (VString "ola ") (VString "lae") sp)
                    (Ok(VString "ola lae"))
                    "String + String"

                Expect.equal (evalBinaryOp BinOp.Add (VString "") (VString "a") sp) (Ok(VString "a")) "String vazia + a"

                Expect.equal
                    (evalBinaryOp BinOp.Add (VString "") (VString "") sp)
                    (Ok(VString ""))
                    "String vazia + vazia"

                expectRuntimeError DiagnosticCodes.TypeError (evalBinaryOp BinOp.Add (VString "a") (VNum 1.0) sp)
                expectRuntimeError DiagnosticCodes.TypeError (evalBinaryOp BinOp.Add (VNum 1.0) (VString "a") sp)
                expectRuntimeError DiagnosticCodes.TypeError (evalBinaryOp BinOp.Add (VString "a") (VBool true) sp)
                expectRuntimeError DiagnosticCodes.TypeError (evalBinaryOp BinOp.Add (VString "a") VNull sp)

            testCase "Strict Bool nega, nulo equality, and ordinal relational operators (D-04)"
            <| fun () ->
                Expect.equal (evalUnaryOp UnaryOp.Not (VBool true) sp) (Ok(VBool false)) "nega verdadeiro"
                Expect.equal (evalUnaryOp UnaryOp.Not (VBool false) sp) (Ok(VBool true)) "nega falso"
                expectRuntimeError DiagnosticCodes.TypeError (evalUnaryOp UnaryOp.Not (VNum 1.0) sp)
                expectRuntimeError DiagnosticCodes.TypeError (evalUnaryOp UnaryOp.Not (VString "") sp)
                expectRuntimeError DiagnosticCodes.TypeError (evalUnaryOp UnaryOp.Not VNull sp)

                Expect.equal (evalBinaryOp BinOp.Eq VNull VNull sp) (Ok(VBool true)) "nulo == nulo"
                Expect.equal (evalBinaryOp BinOp.Eq VNull (VNum 0.0) sp) (Ok(VBool false)) "nulo == 0"
                Expect.equal (evalBinaryOp BinOp.NotEq VNull (VNum 0.0) sp) (Ok(VBool true)) "nulo != 0"

                Expect.equal
                    (evalBinaryOp BinOp.Lt (VString "abc") (VString "abd") sp)
                    (Ok(VBool true))
                    "Comparação ordinal de strings"

                expectRuntimeError DiagnosticCodes.TypeError (evalBinaryOp BinOp.Lt (VNum 1.0) (VString "1") sp)

            testCase "Non-finite arithmetic results (Infinity/NaN) fail with LAE3002"
            <| fun () ->
                expectRuntimeError DiagnosticCodes.TypeError (evalBinaryOp BinOp.Mul (VNum 1e308) (VNum 10.0) sp)

            testProperty "Floor division and modulo satisfy a == (a // b) * b + (a % b) for non-zero integers"
            <| fun (aInt: int) (bInt: int) ->
                if bInt = 0 then
                    true
                else
                    let a = float (aInt % 10000)
                    let b = float (bInt % 1000)

                    if b = 0.0 then
                        true
                    else
                        match
                            evalBinaryOp BinOp.FloorDiv (VNum a) (VNum b) sp,
                            evalBinaryOp BinOp.Mod (VNum a) (VNum b) sp
                        with
                        | Ok(VNum q), Ok(VNum r) -> a = q * b + r
                        | _ -> false

            testCase
                "AllocateStruct preserves field order, GetStructFieldCell resolves fields and rejects unknown field with LAE3013"
            <| fun () ->
                let store = CellStore()

                let inst, muts =
                    store.AllocateStruct("No", [ ("valor", VNum 10.0); ("prox", VNull) ])

                Expect.equal inst.Id (StructId 1) "Primeiro StructId deve ser 1"
                Expect.equal inst.TypeName "No" "TypeName preservado"
                Expect.equal inst.FieldOrder [ "valor"; "prox" ] "FieldOrder preserva ordem de declaração"
                Expect.equal muts.Length 2 "Duas mutações de alocação emitidas"

                match store.GetStructFieldCell(inst.Id, "valor", sp) with
                | Ok cid ->
                    Expect.equal (store.Read(cid, sp)) (Ok(VNum 10.0)) "Leitura do campo valor"
                    Expect.equal (store.Write(cid, VNum 42.0, sp)) (Ok(VNum 10.0)) "Escrita no campo valor"
                    Expect.equal (store.Read(cid, sp)) (Ok(VNum 42.0)) "Novo valor após escrita"
                | Error d -> failtestf "Erro inesperado: %A" d

                match store.GetStructFieldCell(inst.Id, "inexistente", sp) with
                | Error diag ->
                    Expect.equal diag.Code DiagnosticCodes.UndefinedField "Campo indefinido deve emitir LAE3013"
                    Expect.stringContains diag.Message "No" "Mensagem deve citar o nome da estrutura"
                    Expect.stringContains diag.Message "inexistente" "Mensagem deve citar o campo"
                | Ok cid -> failtestf "Esperava LAE3013, obteve %A" cid

            testCase "Dynamic vectors support Append, Insert (0..count), Remove (0..count-1) and enforce bounds LAE3012"
            <| fun () ->
                let store = CellStore()
                let vec, initMuts = store.AllocateVector([ VNum 10.0; VNum 30.0 ])
                Expect.equal vec.Id (VectorId 1) "Primeiro VectorId deve ser 1"
                Expect.equal initMuts.Length 2 "Duas células iniciais alocadas"
                Expect.equal (store.VectorLength(vec.Id, sp)) (Ok 2) "Tamanho inicial 2"

                // Append
                match store.VectorAppend(vec.Id, VNum 40.0, sp) with
                | Ok muts -> Expect.equal muts.Length 1 "Append aloca 1 célula"
                | Error d -> failtestf "Erro inesperado em Append: %A" d

                Expect.equal (store.VectorLength(vec.Id, sp)) (Ok 3) "Tamanho após Append é 3"

                // Insert at middle (index 1), start (0), and end (count)
                match store.VectorInsert(vec.Id, 1, VNum 20.0, sp) with
                | Ok(_, shifts) -> Expect.equal shifts 2 "Inserir no índice 1 de tamanho 3 desloca 2 elementos"
                | Error d -> failtestf "Erro inesperado em Insert meio: %A" d

                match store.VectorInsert(vec.Id, 0, VNum 5.0, sp) with
                | Ok(_, shifts) -> Expect.equal shifts 4 "Inserir no início desloca 4 elementos"
                | Error d -> failtestf "Erro inesperado em Insert início: %A" d

                match store.VectorInsert(vec.Id, 5, VNum 50.0, sp) with
                | Ok(_, shifts) -> Expect.equal shifts 0 "Inserir no índice == count desloca 0 elementos"
                | Error d -> failtestf "Erro inesperado em Insert fim: %A" d

                // Bounds checks for read, insert, remove
                expectRuntimeError DiagnosticCodes.IndexOutOfBounds (store.GetVectorElementCell(vec.Id, -1, sp))
                expectRuntimeError DiagnosticCodes.IndexOutOfBounds (store.GetVectorElementCell(vec.Id, 6, sp))
                expectRuntimeError DiagnosticCodes.IndexOutOfBounds (store.VectorInsert(vec.Id, -1, VNum 0.0, sp))
                expectRuntimeError DiagnosticCodes.IndexOutOfBounds (store.VectorInsert(vec.Id, 7, VNum 0.0, sp))
                expectRuntimeError DiagnosticCodes.IndexOutOfBounds (store.VectorRemove(vec.Id, -1, sp))
                expectRuntimeError DiagnosticCodes.IndexOutOfBounds (store.VectorRemove(vec.Id, 6, sp))

                // Remove start, middle, end
                match store.VectorRemove(vec.Id, 0, sp) with
                | Ok(removedVal, _, shifts) ->
                    Expect.equal removedVal (VNum 5.0) "Remove índice 0 retorna 5"
                    Expect.equal shifts 5 "Remover índice 0 de 6 elementos desloca 5"
                | Error d -> failtestf "Erro inesperado em Remove início: %A" d

                match store.VectorRemove(vec.Id, 2, sp) with
                | Ok(removedVal, _, shifts) ->
                    Expect.equal removedVal (VNum 30.0) "Remove índice 2 retorna 30"
                    Expect.equal shifts 2 "Remover índice 2 de 5 elementos desloca 2"
                | Error d -> failtestf "Erro inesperado em Remove meio: %A" d

                match store.VectorRemove(vec.Id, 3, sp) with
                | Ok(removedVal, _, shifts) ->
                    Expect.equal removedVal (VNum 50.0) "Remove último índice retorna 50"
                    Expect.equal shifts 0 "Remover último elemento desloca 0"
                | Error d -> failtestf "Erro inesperado em Remove fim: %A" d

            testCase "Specialized LAE3005 messages distinguish escaping stack references and removed vector cells"
            <| fun () ->
                let store = CellStore()

                let localCell =
                    store.Allocate(VNum 7.0, false, LocalVar(FrameId 2, "x"), StackFrame(FrameId 2))

                store.InvalidateFrame(FrameId 2) |> ignore

                match store.Read(localCell.Id, sp) with
                | Error diag ->
                    Expect.equal diag.Code DiagnosticCodes.InvalidCellAccess "Código deve permanecer LAE3005"

                    Expect.stringContains
                        diag.Message
                        "referência escapante"
                        "Leitura de célula de pilha invalidada deve mencionar referência escapante"

                    Expect.stringContains diag.Message "x" "Mensagem deve mencionar nome da variável local"
                | Ok v -> failtestf "Esperava LAE3005, obteve %A" v

                match store.Write(localCell.Id, VNum 8.0, sp) with
                | Error diag ->
                    Expect.equal diag.Code DiagnosticCodes.InvalidCellAccess "Código deve permanecer LAE3005"

                    Expect.stringContains
                        diag.Message
                        "referência escapante"
                        "Escrita em célula de pilha invalidada deve mencionar referência escapante"
                | Ok v -> failtestf "Esperava LAE3005, obteve %A" v

                let vec, _ = store.AllocateVector([ VNum 100.0; VNum 200.0 ])

                let trackedCid =
                    match store.GetVectorElementCell(vec.Id, 0, sp) with
                    | Ok cid -> cid
                    | Error d -> failtestf "Erro inesperado: %A" d

                store.VectorRemove(vec.Id, 0, sp) |> ignore

                match store.Read(trackedCid, sp) with
                | Error diag ->
                    Expect.equal diag.Code DiagnosticCodes.InvalidCellAccess "Código deve permanecer LAE3005"
                    Expect.stringContains diag.Message "remover" "Mensagem deve mencionar remoção de elemento de vetor"
                | Ok v -> failtestf "Esperava LAE3005, obteve %A" v

            testProperty
                "Vector CellId identity stays stable across random append/insert/remove until its own element is removed"
            <| fun (ops: (int * int) list) ->
                let store = CellStore()
                let vec, _ = store.AllocateVector([ VNum 1.0; VNum 999.0; VNum 3.0 ])

                let trackedCid =
                    match store.GetVectorElementCell(vec.Id, 1, sp) with
                    | Ok cid -> cid
                    | Error _ -> failwith "unreachable"

                let mutable trackedIdx = 1
                let mutable ok = true

                for (kindRaw, posRaw) in ops |> List.truncate 25 do
                    if ok then
                        let len =
                            match store.VectorLength(vec.Id, sp) with
                            | Ok n -> n
                            | Error _ -> 0

                        let kind = abs kindRaw % 3

                        match kind with
                        | 0 -> // append
                            match store.VectorAppend(vec.Id, VNum 42.0, sp) with
                            | Ok _ -> ()
                            | Error _ -> ok <- false
                        | 1 -> // insert
                            let idx = abs posRaw % (len + 1)

                            match store.VectorInsert(vec.Id, idx, VNum 77.0, sp) with
                            | Ok _ ->
                                if idx <= trackedIdx then
                                    trackedIdx <- trackedIdx + 1
                            | Error _ -> ok <- false
                        | _ -> // remove an index other than trackedIdx
                            if len > 1 then
                                let candidate = abs posRaw % len

                                let idx =
                                    if candidate = trackedIdx then
                                        (candidate + 1) % len
                                    else
                                        candidate

                                match store.VectorRemove(vec.Id, idx, sp) with
                                | Ok _ ->
                                    if idx < trackedIdx then
                                        trackedIdx <- trackedIdx - 1
                                | Error _ -> ok <- false

                        // Verify tracked cell is still readable with value 999 and sits at trackedIdx
                        let stillSameVal = store.Read(trackedCid, sp) = Ok(VNum 999.0)

                        let stillSameCid =
                            store.GetVectorElementCell(vec.Id, trackedIdx, sp) = Ok trackedCid

                        if not (stillSameVal && stillSameCid) then
                            ok <- false

                // Finally remove trackedIdx itself and verify LAE3005 with removed-vector message
                if ok then
                    match store.VectorRemove(vec.Id, trackedIdx, sp) with
                    | Ok(VNum 999.0, _, _) ->
                        match store.Read(trackedCid, sp) with
                        | Error diag ->
                            diag.Code = DiagnosticCodes.InvalidCellAccess
                            && diag.Message.Contains("remover")
                        | Ok _ -> false
                    | _ -> false
                else
                    false

            testCase
                "formatValueWithStore handles self-cycles, mutual cycles, cyclic vectors, and shared DAGs without hanging"
            <| fun () ->
                let store = CellStore()
                // Top-level string vs nested string
                Expect.equal (formatValueWithStore store (VString "ola")) "ola" "String top-level sem aspas"

                // Self-referential struct
                let a, _ = store.AllocateStruct("No", [ ("valor", VNum 1.0); ("prox", VNull) ])

                let aProx =
                    store.GetStructFieldCell(a.Id, "prox", sp)
                    |> Result.defaultWith (fun _ -> failwith "err")

                store.Write(aProx, VStructPtr a.Id, sp) |> ignore
                let selfFmt = formatValueWithStore store (VStructPtr a.Id)
                Expect.equal selfFmt "No(valor: 1, prox: <ciclo No#1>)" "Auto-ciclo de estrutura formatado com marcador"

                // Mutual cycle
                let n1, _ = store.AllocateStruct("No", [ ("valor", VNum 10.0); ("prox", VNull) ])

                let n2, _ =
                    store.AllocateStruct("No", [ ("valor", VNum 20.0); ("prox", VStructPtr n1.Id) ])

                let n1Prox =
                    store.GetStructFieldCell(n1.Id, "prox", sp)
                    |> Result.defaultWith (fun _ -> failwith "err")

                store.Write(n1Prox, VStructPtr n2.Id, sp) |> ignore
                let mutualFmt = formatValueWithStore store (VStructPtr n1.Id)

                Expect.equal
                    mutualFmt
                    "No(valor: 10, prox: No(valor: 20, prox: <ciclo No#2>))"
                    "Ciclo mútuo formatado com segurança"

                // Self-referential vector
                let v, _ = store.AllocateVector([ VNum 1.0; VString "oi" ])

                let v0 =
                    store.GetVectorElementCell(v.Id, 0, sp)
                    |> Result.defaultWith (fun _ -> failwith "err")

                store.Write(v0, VVectorRef v.Id, sp) |> ignore
                let vecFmt = formatValueWithStore store (VVectorRef v.Id)

                Expect.equal
                    vecFmt
                    "[<ciclo vetor#1>, \"oi\"]"
                    "Vetor auto-referencial formatado com segurança e string aninhada entre aspas"

                // Shared DAG (non-cyclic) should expand both references completely
                let leaf, _ = store.AllocateStruct("Par", [ ("x", VNum 5.0) ])
                let dagVec, _ = store.AllocateVector([ VStructPtr leaf.Id; VStructPtr leaf.Id ])
                let dagFmt = formatValueWithStore store (VVectorRef dagVec.Id)

                Expect.equal
                    dagFmt
                    "[Par(x: 5), Par(x: 5)]"
                    "Referência compartilhada em DAG não deve ser marcada como ciclo"

            testCase "evalInOp evaluates membership on vectors and strings and rejects invalid containers with LAE3002"
            <| fun () ->
                let store = CellStore()
                let vec, _ = store.AllocateVector([ VNum 1.0; VNum 2.0; VNum 3.0 ])
                let emptyVec, _ = store.AllocateVector([])

                Expect.equal
                    (evalInOp store (VNum 2.0) (VVectorRef vec.Id) sp)
                    (Ok(VBool true, 2L))
                    "2.0 encontrado em [1, 2, 3] em 2 comparações"

                Expect.equal
                    (evalInOp store (VNum 9.0) (VVectorRef vec.Id) sp)
                    (Ok(VBool false, 3L))
                    "9 não encontrado em [1, 2, 3] em 3 comparações"

                Expect.equal
                    (evalInOp store (VNum 1.0) (VVectorRef emptyVec.Id) sp)
                    (Ok(VBool false, 0L))
                    "Vetor vazio faz 0 comparações"

                Expect.equal
                    (evalInOp store (VString "lae") (VString "ola lae!") sp)
                    (Ok(VBool true, 1L))
                    "Substring encontrada"

                Expect.equal
                    (evalInOp store (VString "xyz") (VString "ola lae!") sp)
                    (Ok(VBool false, 1L))
                    "Substring não encontrada"

                expectRuntimeError DiagnosticCodes.TypeError (evalInOp store (VNum 1.0) (VString "123") sp)
                expectRuntimeError DiagnosticCodes.TypeError (evalInOp store (VNum 1.0) (VNum 1.0) sp)

            testCase
                "CollectUnreachable retains reachable graphs and owning containers of VCellPtr while evicting unreachable cycles"
            <| fun () ->
                let store = CellStore()
                // Reachable via VCellPtr to a struct field (even without direct VStructPtr root)
                let keptStruct, _ =
                    store.AllocateStruct("No", [ ("valor", VNum 10.0); ("prox", VNull) ])

                let keptFieldCid =
                    store.GetStructFieldCell(keptStruct.Id, "valor", sp)
                    |> Result.defaultWith (fun _ -> failwith "err")

                let keptVec, _ = store.AllocateVector([ VNum 1.0; VNum 2.0 ])

                // Unreachable mutual cycle
                let deadA, _ = store.AllocateStruct("No", [ ("prox", VNull) ])
                let deadB, _ = store.AllocateStruct("No", [ ("prox", VStructPtr deadA.Id) ])

                let deadAProx =
                    store.GetStructFieldCell(deadA.Id, "prox", sp)
                    |> Result.defaultWith (fun _ -> failwith "err")

                store.Write(deadAProx, VStructPtr deadB.Id, sp) |> ignore

                let deadVec, _ = store.AllocateVector([ VNum 99.0 ])

                let removed =
                    store.CollectUnreachable([ VCellPtr keptFieldCid; VVectorRef keptVec.Id ], [])

                Expect.isGreaterThan removed 0 "Deve coletar objetos inalcançáveis"
                Expect.isSome (store.TryGetStruct(keptStruct.Id)) "Estrutura dona de VCellPtr vivo deve permanecer viva"
                Expect.isSome (store.TryGetVector(keptVec.Id)) "Vetor raiz deve permanecer vivo"
                Expect.isNone (store.TryGetStruct(deadA.Id)) "Ciclo inalcançável deadA deve ser coletado"
                Expect.isNone (store.TryGetStruct(deadB.Id)) "Ciclo inalcançável deadB deve ser coletado"
                Expect.isNone (store.TryGetVector(deadVec.Id)) "Vetor inalcançável deve ser coletado"

            testCase
                "CollectUnreachable retains dead cell referenced by live VCellPtr for LAE3005 metadata until VCellPtr is dropped"
            <| fun () ->
                let store = CellStore()

                let localCell =
                    store.Allocate(VNum 42.0, false, LocalVar(FrameId 9, "tmp"), StackFrame(FrameId 9))

                store.InvalidateFrame(FrameId 9) |> ignore

                // Still referenced by a live VCellPtr root: must stay in store to preserve Origin/Lifetime
                let _ = store.CollectUnreachable([ VCellPtr localCell.Id ], [])

                Expect.isSome
                    (store.TryGet(localCell.Id))
                    "Célula morta referenciada por VCellPtr vivo deve permanecer para diagnóstico"

                match store.Read(localCell.Id, sp) with
                | Error diag ->
                    Expect.equal diag.Code DiagnosticCodes.InvalidCellAccess "LAE3005 preservado"
                    Expect.stringContains diag.Message "referência escapante" "Metadados de origem preservados"
                | Ok v -> failtestf "Esperava LAE3005, obteve %A" v

                // Drop VCellPtr from roots: now dead cell is evicted
                let removed = store.CollectUnreachable([], [])
                Expect.equal removed 1 "Célula morta sem raízes deve ser removida"
                Expect.isNone (store.TryGet(localCell.Id)) "Célula morta deve ter sido evacuada"

            testCase "CollectUnreachable releases unreachable cyclic StructInstance and VectorInstance to .NET CLR GC"
            <| fun () ->
                let store = CellStore()
                let weakStruct, weakVec = allocateAndDropCyclicGraph store

                let evicted = store.CollectUnreachable([], [])
                Expect.isGreaterThan evicted 0 "CollectUnreachable deve remover ciclo do CellStore"

                GC.Collect()
                GC.WaitForPendingFinalizers()
                GC.Collect()

                let mutable targetStruct = Unchecked.defaultof<StructInstance>
                let mutable targetVec = Unchecked.defaultof<VectorInstance>

                Expect.isFalse
                    (weakStruct.TryGetTarget(&targetStruct))
                    "StructInstance cíclica inalcançável deve ser coletada pelo GC do .NET"

                Expect.isFalse
                    (weakVec.TryGetTarget(&targetVec))
                    "VectorInstance cíclico inalcançável deve ser coletado pelo GC do .NET"
        ]
