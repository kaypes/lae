module Lae.Tests.ReplSessionTests

open Expecto
open Lae.CSharpTests

[<Tests>]
let replSessionTests =
    testList "ReplSession & C# Interop (Phase 4 Plan 03)" [
        testCase "C# consumer: basic ExecutionSession with Action<string> and ReplSession" (fun () ->
            LaeCSharpConsumerTests.VerifyBasicSessionAndRepl()
        )
    ]
