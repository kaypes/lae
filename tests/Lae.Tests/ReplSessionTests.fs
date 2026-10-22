module Lae.Tests.ReplSessionTests

open System.Collections.Generic
open Expecto
open Lae.Core
open Lae.Core.Diagnostics
open Lae.Core.Metrics
open Lae.Core.Api
open Lae.CSharpTests

let private expectOk (label: string) (res: Result<'a, Diagnostic>) : 'a =
    match res with
    | Ok v -> v
    | Error diag -> failtestf "%s falhou inesperadamente com [%s]: %s" label diag.Code diag.Message

let private expectErr (label: string) (res: Result<'a, Diagnostic>) : Diagnostic =
    match res with
    | Error diag -> diag
    | Ok _ -> failtestf "%s deveria retornar erro, mas concluiu com sucesso" label

[<Tests>]
let replSessionTests =
    testList
        "ReplSession & C# Interop"
        [
            testCase "F# ReplSession: multi-command state persistence (vars, funcs, structs, vectors)" (fun () ->
                let repl = LaeEngine.createRepl None

                let r1 = expectOk "x = 10" (repl.Evaluate("x = 10\n"))
                Expect.isFalse r1.HasValue "assignment should not capture expression value"

                let _ = expectOk "func dobro" (repl.Evaluate("func dobro(n):\n    retorna n * 2\n"))
                let _ = expectOk "estrutura No" (repl.Evaluate("estrutura No:\n    val\n"))
                let _ = expectOk "v = [1, 2]" (repl.Evaluate("v = [1, 2]\n"))
                let _ = expectOk "no = No(dobro(x))" (repl.Evaluate("no = No(dobro(x))\n"))
                let _ = expectOk "adicionar(v, no->val)" (repl.Evaluate("adicionar(v, no->val)\n"))

                let rLast = expectOk "v[2]" (repl.Evaluate("v[2]\n"))
                Expect.isTrue rLast.HasValue "top-level expression should capture value"
                Expect.equal rLast.FormattedValue "20" "vector element should reflect persisted func + struct + vector")

            testCase "F# ReplSession: expression result capture and injectable OutputSink" (fun () ->
                let sinkLines = ResizeArray<string>()
                let repl = LaeEngine.createRepl (Some(fun line -> sinkLines.Add(line)))

                let _ = expectOk "x = 10" (repl.Evaluate("x = 10\n"))
                let _ = expectOk "func dobro" (repl.Evaluate("func dobro(n):\n    retorna n * 2\n"))

                let exprRes = expectOk "dobro(x) + 5" (repl.Evaluate("dobro(x) + 5\n"))
                Expect.isTrue exprRes.HasValue "expected expression result"
                Expect.equal exprRes.FormattedValue "25" "dobro(10) + 5 should be 25"
                Expect.equal exprRes.Output.Count 0 "pure expression should produce no output"

                let printRes = expectOk "imprima(x)" (repl.Evaluate("imprima(x)\n"))
                Expect.equal (List.ofSeq printRes.Output) [ "10" ] "result.Output should capture imprima line"
                Expect.equal (List.ofSeq sinkLines) [ "10" ] "injected OutputSink should receive imprima line"
                Expect.equal (List.ofSeq repl.Output) [ "10" ] "cumulative repl.Output should retain line")

            testCase "F# ReplSession: syntax error does not mutate existing global state" (fun () ->
                let repl = LaeEngine.createRepl None
                let _ = expectOk "x = 42" (repl.Evaluate("x = 42\n"))
                let _ = expectOk "func inc" (repl.Evaluate("func inc(a):\n    retorna a + 1\n"))

                let diag = expectErr "invalid syntax" (repl.Evaluate("se x == 42\n"))

                Expect.isTrue
                    (diag.Code.StartsWith("LAE2"))
                    (sprintf "expected LAE2xxx syntax diagnostic, got %s" diag.Code)

                let after = expectOk "inc(x)" (repl.Evaluate("inc(x)\n"))
                Expect.isTrue after.HasValue "subsequent valid command should succeed"
                Expect.equal after.FormattedValue "43" "global x and inc() must remain intact after syntax error")

            testCase "F# ReplSession: mid-recursion runtime fault unwinds non-global frames cleanly" (fun () ->
                let repl = LaeEngine.createRepl None
                let _ = expectOk "guard = 99" (repl.Evaluate("guard = 99\n"))

                let _ =
                    expectOk
                        "func boom"
                        (repl.Evaluate(
                            "func boom(n):\n    se n == 0:\n        retorna 1 / 0\n    retorna boom(n - 1)\n"
                        ))

                let diag = expectErr "boom(3)" (repl.Evaluate("boom(3)\n"))
                Expect.equal diag.Code DiagnosticCodes.DivisionByZero "expected LAE3001 division by zero"

                Expect.equal
                    repl.CurrentSnapshot.Frames.Length
                    1
                    "all non-global stack frames must be unwound after fault"

                let after = expectOk "guard + 1" (repl.Evaluate("guard + 1\n"))
                Expect.isTrue after.HasValue "REPL should remain usable after mid-recursion fault"
                Expect.equal after.FormattedValue "100" "global variable 'guard' must be preserved")

            testCase "F# ReplSession: per-evaluation MaxSteps budget resets while TotalSteps is cumulative" (fun () ->
                let opts =
                    { ExecutionOptions.defaults with
                        Limits =
                            { ExecutionLimits.defaultLimits with
                                MaxSteps = Some 50
                            }
                    }

                let repl = LaeEngine.createReplWithOptions opts
                let _ = expectOk "acc = 0" (repl.Evaluate("acc = 0\n"))

                // 5 commands each running 21 steps (loop of 20 iterations + exit)
                for _ in 1..5 do
                    let _ = expectOk "bounded loop" (repl.Evaluate("para i em 1..20:\n    acc += 1\n"))
                    ()

                Expect.isGreaterThanOrEqual
                    repl.InterpreterMetrics.TotalSteps
                    100L
                    "cumulative TotalSteps should exceed single-eval MaxSteps"

                let loopDiag =
                    expectErr "infinite loop" (repl.Evaluate("enquanto verdadeiro:\n    acc += 1\n"))

                Expect.equal loopDiag.Code DiagnosticCodes.MaxStepsExceeded "infinite loop must stop with LAE3008"

                let after = expectOk "acc" (repl.Evaluate("acc\n"))
                Expect.isTrue after.HasValue "REPL must remain usable after MaxStepsExceeded")

            testCase "F# ReplSession: GetVariables returns sorted ReplVariableInfo and Reset clears state" (fun () ->
                let repl = LaeEngine.createRepl None
                let _ = expectOk "zeta = \"oi\"" (repl.Evaluate("zeta = \"oi\"\n"))
                let _ = expectOk "const PI = 3.14" (repl.Evaluate("const PI = 3.14\n"))
                let _ = expectOk "alpha = 7" (repl.Evaluate("alpha = 7\n"))
                let _ = expectOk "imprima(alpha)" (repl.Evaluate("imprima(alpha)\n"))

                let vars = repl.GetVariables()
                Expect.equal vars.Count 3 "expected 3 global variables"

                Expect.equal
                    [ for v in vars -> v.Name ]
                    [ "PI"; "alpha"; "zeta" ]
                    "variables should be sorted ordinally"

                let pi = vars[0]
                Expect.isTrue pi.IsConst "PI should be marked IsConst = true"
                Expect.equal pi.TypeName "Num" "PI TypeName should be Num"
                Expect.equal pi.FormattedValue "3.14" "PI FormattedValue should be 3.14"

                let alpha = vars[1]
                Expect.isFalse alpha.IsConst "alpha should be mutable"
                Expect.equal alpha.FormattedValue "7" "alpha FormattedValue should be 7"

                let zeta = vars[2]
                Expect.equal zeta.TypeName "String" "zeta TypeName should be String"
                Expect.equal zeta.FormattedValue "oi" "zeta FormattedValue should be oi"

                repl.Reset()
                Expect.equal (repl.GetVariables().Count) 0 "Reset should clear all global variables"
                Expect.equal repl.Output.Count 0 "Reset should clear accumulated output"

                let afterReset = expectErr "alpha after reset" (repl.Evaluate("alpha\n"))
                Expect.equal afterReset.Code DiagnosticCodes.UndefinedVariable "alpha should be undefined after Reset")

            testCase "C# consumer: basic ExecutionSession with Action<string> and ReplSession" (fun () ->
                LaeCSharpConsumerTests.VerifyBasicSessionAndRepl())

            testCase "C# consumer: TryCreateSession, stepping, StepBack/Seek, metrics and versioned JSON" (fun () ->
                LaeCSharpConsumerTests.VerifyTryCreateSessionSteppingMetricsAndJson())

            testCase
                "C# consumer: CreateSession LaeDiagnosticException, FormatDiagnostic and zero-exception TryCreateSession"
                (fun () -> LaeCSharpConsumerTests.VerifyDiagnosticExceptionAndZeroExceptionTryCreate())

            testCase "C# consumer: ReplSession persistence, fault recovery, GetVariables and Reset" (fun () ->
                LaeCSharpConsumerTests.VerifyReplPersistenceFaultRecoveryVariablesAndReset())

            testCase "C# consumer: TraceOptions.disabled and StopExecution policy (LAE3017)" (fun () ->
                LaeCSharpConsumerTests.VerifyTraceOptionsDisabledAndStopExecutionPolicy())
        ]
