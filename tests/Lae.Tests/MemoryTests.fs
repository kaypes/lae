module Lae.Tests.MemoryTests

open System
open Expecto
open Lae.Core.Diagnostics
open Lae.Core.Ast
open Lae.Core.Memory

let private sp = SourceSpan.zero

let private expectRuntimeError (expectedCode: string) (res: Result<_, Diagnostic>) =
    match res with
    | Ok v -> failtestf "Esperava erro %s, mas obteve Ok %A" expectedCode v
    | Error diag ->
        Expect.equal diag.Code expectedCode (sprintf "Código esperado %s" expectedCode)
        Expect.equal diag.Category DiagnosticCategory.Runtime "Categoria deve ser Runtime"

[<Tests>]
let memoryTests =
    testList "Memory" [
        testCase "CellStore allocates monotonic unique CellIds, guards IsConst (LAE3004) and Alive (LAE3005)" <| fun () ->
            let store = CellStore()
            let c1 = store.Allocate(VNum 10.0, false, GlobalVar "a", Global)
            let c2 = store.Allocate(VNum 20.0, true, GlobalVar "PI", Global)
            let c3 = store.Allocate(VNum 30.0, false, LocalVar (FrameId 1, "x"), StackFrame (FrameId 1))

            Expect.equal c1.Id (CellId 1) "Primeiro CellId deve ser 1"
            Expect.equal c2.Id (CellId 2) "Segundo CellId deve ser 2"
            Expect.equal c3.Id (CellId 3) "Terceiro CellId deve ser 3"
            Expect.isTrue c1.Alive "Célula recém-alocada deve estar viva"

            Expect.equal (store.Read(c1.Id, sp)) (Ok (VNum 10.0)) "Leitura deve retornar valor atual"
            Expect.equal (store.Write(c1.Id, VNum 99.0, sp)) (Ok (VNum 10.0)) "Escrita retorna valor anterior"
            Expect.equal (store.Read(c1.Id, sp)) (Ok (VNum 99.0)) "Leitura pós-escrita retorna novo valor"

            expectRuntimeError DiagnosticCodes.ConstReassignment (store.Write(c2.Id, VNum 3.14, sp))

            let invalidated = store.InvalidateFrame(FrameId 1)
            Expect.equal invalidated [ c3.Id ] "InvalidateFrame deve invalidar apenas células do frame"
            Expect.isFalse c3.Alive "Célula invalidada deve ter Alive = false"
            expectRuntimeError DiagnosticCodes.InvalidCellAccess (store.Read(c3.Id, sp))
            expectRuntimeError DiagnosticCodes.InvalidCellAccess (store.Write(c3.Id, VNum 1.0, sp))

        testCase "VNum float64 formatting, -0.0 normalization, isExactInteger, and 2 == 2.0 (D-01)" <| fun () ->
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

            Expect.equal (evalBinaryOp BinOp.Eq (VNum 2.0) (VNum 2.0) sp) (Ok (VBool true)) "2 == 2.0 é verdadeiro"
            Expect.equal (evalBinaryOp BinOp.Eq (VNum -0.0) (VNum 0.0) sp) (Ok (VBool true)) "-0.0 == 0.0 é verdadeiro"

        testCase "Python-style floor division // and modulo % plus division by zero LAE3001 (D-02)" <| fun () ->
            Expect.equal (evalBinaryOp BinOp.FloorDiv (VNum -7.0) (VNum 2.0) sp) (Ok (VNum -4.0)) "-7 // 2 == -4"
            Expect.equal (evalBinaryOp BinOp.Mod (VNum -7.0) (VNum 2.0) sp) (Ok (VNum 1.0)) "-7 % 2 == 1"
            Expect.equal (evalBinaryOp BinOp.FloorDiv (VNum 7.0) (VNum -2.0) sp) (Ok (VNum -4.0)) "7 // -2 == -4"
            Expect.equal (evalBinaryOp BinOp.Mod (VNum 7.0) (VNum -2.0) sp) (Ok (VNum -1.0)) "7 % -2 == -1"

            expectRuntimeError DiagnosticCodes.DivisionByZero (evalBinaryOp BinOp.Div (VNum 1.0) (VNum 0.0) sp)
            expectRuntimeError DiagnosticCodes.DivisionByZero (evalBinaryOp BinOp.FloorDiv (VNum 1.0) (VNum 0.0) sp)
            expectRuntimeError DiagnosticCodes.DivisionByZero (evalBinaryOp BinOp.Mod (VNum 1.0) (VNum 0.0) sp)

        testCase "Strict String + String concatenation and mixed-type LAE3002 rejection (D-03)" <| fun () ->
            Expect.equal (evalBinaryOp BinOp.Add (VString "ola ") (VString "lae") sp) (Ok (VString "ola lae")) "String + String"
            Expect.equal (evalBinaryOp BinOp.Add (VString "") (VString "a") sp) (Ok (VString "a")) "String vazia + a"
            Expect.equal (evalBinaryOp BinOp.Add (VString "") (VString "") sp) (Ok (VString "")) "String vazia + vazia"

            expectRuntimeError DiagnosticCodes.TypeError (evalBinaryOp BinOp.Add (VString "a") (VNum 1.0) sp)
            expectRuntimeError DiagnosticCodes.TypeError (evalBinaryOp BinOp.Add (VNum 1.0) (VString "a") sp)
            expectRuntimeError DiagnosticCodes.TypeError (evalBinaryOp BinOp.Add (VString "a") (VBool true) sp)
            expectRuntimeError DiagnosticCodes.TypeError (evalBinaryOp BinOp.Add (VString "a") VNull sp)

        testCase "Strict Bool nega, nulo equality, and ordinal relational operators (D-04)" <| fun () ->
            Expect.equal (evalUnaryOp UnaryOp.Not (VBool true) sp) (Ok (VBool false)) "nega verdadeiro"
            Expect.equal (evalUnaryOp UnaryOp.Not (VBool false) sp) (Ok (VBool true)) "nega falso"
            expectRuntimeError DiagnosticCodes.TypeError (evalUnaryOp UnaryOp.Not (VNum 1.0) sp)
            expectRuntimeError DiagnosticCodes.TypeError (evalUnaryOp UnaryOp.Not (VString "") sp)
            expectRuntimeError DiagnosticCodes.TypeError (evalUnaryOp UnaryOp.Not VNull sp)

            Expect.equal (evalBinaryOp BinOp.Eq VNull VNull sp) (Ok (VBool true)) "nulo == nulo"
            Expect.equal (evalBinaryOp BinOp.Eq VNull (VNum 0.0) sp) (Ok (VBool false)) "nulo == 0"
            Expect.equal (evalBinaryOp BinOp.NotEq VNull (VNum 0.0) sp) (Ok (VBool true)) "nulo != 0"

            Expect.equal (evalBinaryOp BinOp.Lt (VString "abc") (VString "abd") sp) (Ok (VBool true)) "Comparação ordinal de strings"
            expectRuntimeError DiagnosticCodes.TypeError (evalBinaryOp BinOp.Lt (VNum 1.0) (VString "1") sp)

        testCase "Non-finite arithmetic results (Infinity/NaN) fail with LAE3002" <| fun () ->
            expectRuntimeError DiagnosticCodes.TypeError (evalBinaryOp BinOp.Mul (VNum 1e308) (VNum 10.0) sp)

        testProperty "Floor division and modulo satisfy a == (a // b) * b + (a % b) for non-zero integers" <| fun (aInt: int) (bInt: int) ->
            if bInt = 0 then
                true
            else
                let a = float (aInt % 10000)
                let b = float (bInt % 1000)
                if b = 0.0 then
                    true
                else
                    match evalBinaryOp BinOp.FloorDiv (VNum a) (VNum b) sp, evalBinaryOp BinOp.Mod (VNum a) (VNum b) sp with
                    | Ok (VNum q), Ok (VNum r) -> a = q * b + r
                    | _ -> false
    ]
