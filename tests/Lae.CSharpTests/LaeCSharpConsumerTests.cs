using System;
using System.Collections.Generic;
using System.Diagnostics.CodeAnalysis;
using System.Text.Json;
using Microsoft.FSharp.Core;
using Lae.Core;

namespace Lae.CSharpTests;

public static class LaeCSharpConsumerTests
{
    private static void Assert([DoesNotReturnIf(false)] bool condition, string message)
    {
        if (!condition)
        {
            throw new InvalidOperationException($"C# consumer assertion failed: {message}");
        }
    }

    public static void VerifyBasicSessionAndRepl()
    {
        var captured = new List<string>();
        var session = LaeEngine.CreateSession(
            "x = 20\ny = 22\nimprima(x + y)\n",
            onOutput: line => captured.Add(line));

        session.RunToEnd();

        Assert(session.IsCompleted, "Expected session to complete.");
        Assert(!session.IsFaulted, "Expected session not to fault.");
        Assert(captured.Count == 1 && captured[0] == "42", $"Expected captured output ['42'], got count={captured.Count}.");
        Assert(session.Output.Count == 1 && session.Output[0] == "42", "Expected session.Output ['42'].");

        var replOutput = new List<string>();
        var repl = LaeEngine.CreateRepl(line => replOutput.Add(line));

        Assert(repl.TryEvaluate("a = 7", out var r1, out _), "Expected 'a = 7' to succeed.");
        Assert(!r1.HasValue, "Assignment should not produce a top-level expression value.");

        Assert(repl.TryEvaluate("a * 6", out var r2, out _), "Expected 'a * 6' to succeed.");
        Assert(r2.HasValue && r2.FormattedValue == "42", $"Expected '42', got HasValue={r2.HasValue}, FormattedValue='{r2.FormattedValue}'.");
    }

    public static void VerifyTryCreateSessionSteppingMetricsAndJson()
    {
        var source = "v = [3, 1, 2]\nx = v[0] + v[2]\nimprima(x)\n";
        var captured = new List<string>();

        var created = LaeEngine.TryCreateSession(
            source,
            line => captured.Add(line),
            Metrics.ExecutionLimitsModule.defaultLimits,
            Snapshot.TraceOptionsModule.defaults,
            out var session,
            out var createDiag);

        Assert(created, $"Expected TryCreateSession to succeed, got error: {createDiag?.Message}");
        Assert(session is not null, "Expected non-null session.");

        session!.RunToEnd();

        Assert(session.IsCompleted, "Expected session to complete.");
        Assert(!session.IsFaulted, "Expected session not to fault.");
        Assert(!session.TryGetFault(out _), "TryGetFault should return false on completed session.");
        Assert(captured.Count == 1 && captured[0] == "5", $"Expected captured output ['5'], got count={captured.Count}.");
        Assert(session.Output.Count == 1 && session.Output[0] == "5", "Expected session.Output ['5'].");

        Assert(session.DsaMetrics.VectorIndexOps >= 2, $"Expected VectorIndexOps >= 2, got {session.DsaMetrics.VectorIndexOps}.");
        Assert(session.DsaMetrics.Allocations >= 1, $"Expected Allocations >= 1, got {session.DsaMetrics.Allocations}.");
        Assert(session.InterpreterMetrics.TotalSteps >= 3, $"Expected TotalSteps >= 3, got {session.InterpreterMetrics.TotalSteps}.");

        var finalStep = session.CurrentSnapshot.StepIndex;
        var prevSnap = session.StepBack();
        Assert(prevSnap.StepIndex < finalStep, $"Expected StepBack to move earlier than {finalStep}, got {prevSnap.StepIndex}.");

        var snap0 = session.Seek(0);
        Assert(snap0.StepIndex == 0, $"Expected Seek(0) to return StepIndex 0, got {snap0.StepIndex}.");

        var snapshotJson = session.ExportSnapshotJson();
        using (var doc = JsonDocument.Parse(snapshotJson))
        {
            var ver = doc.RootElement.GetProperty("schemaVersion").GetString();
            Assert(ver == "1.0", $"Expected snapshot schemaVersion '1.0', got '{ver}'.");
        }

        var traceJson = session.ExportTraceJson(indented: true);
        using (var doc = JsonDocument.Parse(traceJson))
        {
            var ver = doc.RootElement.GetProperty("schemaVersion").GetString();
            Assert(ver == "1.0", $"Expected trace schemaVersion '1.0', got '{ver}'.");
            var snapsLen = doc.RootElement.GetProperty("snapshots").GetArrayLength();
            Assert(snapsLen >= 3, $"Expected at least 3 trace snapshots, got {snapsLen}.");
        }
    }

    public static void VerifyDiagnosticExceptionAndZeroExceptionTryCreate()
    {
        var invalidSource = "se x == 1\n    imprima(x)\n";

        LaeDiagnosticException? caught = null;
        try
        {
            LaeEngine.CreateSession(invalidSource);
        }
        catch (LaeDiagnosticException ex)
        {
            caught = ex;
        }

        Assert(caught is not null, "Expected CreateSession on invalid syntax to throw LaeDiagnosticException.");
        Assert(caught!.Diagnostic is not null, "Expected non-null Diagnostic on LaeDiagnosticException.");
        Assert(caught.Diagnostic.Code.StartsWith("LAE", StringComparison.Ordinal), $"Expected LAE code, got '{caught.Diagnostic.Code}'.");

        var formatted = LaeEngine.FormatDiagnostic(invalidSource, caught.Diagnostic);
        Assert(formatted.Contains("Erro [LAE", StringComparison.Ordinal), $"Expected PT-BR formatted snippet, got '{formatted}'.");
        Assert(formatted.Contains("^", StringComparison.Ordinal), "Expected caret underline in formatted diagnostic.");

        var ok = LaeEngine.TryCreateSession(invalidSource, out var session, out var diag);
        Assert(!ok, "Expected TryCreateSession to return false on invalid syntax.");
        Assert(session is null, "Expected null session on TryCreateSession failure.");
        Assert(diag is not null && diag.Code.StartsWith("LAE", StringComparison.Ordinal), "Expected structured Diagnostic from TryCreateSession.");
    }

    public static void VerifyReplPersistenceFaultRecoveryVariablesAndReset()
    {
        var captured = new List<string>();
        var repl = LaeEngine.CreateRepl(line => captured.Add(line), Metrics.ExecutionLimitsModule.defaultLimits);

        Assert(repl.TryEvaluate("x = 10", out _, out _), "Expected 'x = 10' to succeed.");
        Assert(repl.TryEvaluate("const K = 5", out _, out _), "Expected 'const K = 5' to succeed.");
        Assert(repl.TryEvaluate("imprima(x + K)", out var printRes, out _), "Expected 'imprima(x + K)' to succeed.");
        Assert(printRes.Output.Count == 1 && printRes.Output[0] == "15", "Expected output ['15'].");
        Assert(captured.Count == 1 && captured[0] == "15", "Expected Action<string> sink to capture '15'.");

        var faultOk = repl.TryEvaluate("1 / 0", out _, out var faultDiag);
        Assert(!faultOk, "Expected '1 / 0' to fail.");
        Assert(faultDiag is not null && faultDiag.Code == Diagnostics.DiagnosticCodes.DivisionByZero,
            $"Expected LAE3001, got '{faultDiag?.Code}'.");

        Assert(repl.TryEvaluate("x + 1", out var recovered, out _), "Expected 'x + 1' to succeed after fault recovery.");
        Assert(recovered.HasValue && recovered.FormattedValue == "11",
            $"Expected '11', got HasValue={recovered.HasValue}, FormattedValue='{recovered.FormattedValue}'.");

        var vars = repl.GetVariables();
        Assert(vars.Count == 2, $"Expected 2 variables (K, x), got {vars.Count}.");
        Assert(vars[0].Name == "K" && vars[0].IsConst && vars[0].FormattedValue == "5", "Expected sorted const K = 5.");
        Assert(vars[1].Name == "x" && !vars[1].IsConst && vars[1].FormattedValue == "10", "Expected sorted mutable x = 10.");

        repl.Reset();
        Assert(repl.GetVariables().Count == 0, "Expected 0 variables after Reset().");
        Assert(!repl.TryEvaluate("x", out _, out var afterResetDiag), "Expected 'x' to fail after Reset().");
        Assert(afterResetDiag.Code == Diagnostics.DiagnosticCodes.UndefinedVariable,
            $"Expected LAE3003 after Reset(), got '{afterResetDiag.Code}'.");
    }

    public static void VerifyTraceOptionsDisabledAndStopExecutionPolicy()
    {
        var source = "a = 1\nb = 2\nc = 3\nd = a + b + c\n";

        var disabledOk = LaeEngine.TryCreateSession(
            source,
            null!,
            Metrics.ExecutionLimitsModule.defaultLimits,
            Snapshot.TraceOptionsModule.disabled,
            out var disabledSession,
            out _);

        Assert(disabledOk && disabledSession is not null, "Expected disabled-trace session to be created.");
        disabledSession!.RunToEnd();
        Assert(disabledSession.IsCompleted, "Expected disabled-trace session to complete.");
        Assert(disabledSession.TraceStatus.IsDisabled, "Expected TraceStatus.Disabled.");
        Assert(disabledSession.History.Count == 1, $"Expected History.Count == 1 when disabled, got {disabledSession.History.Count}.");

        var stopPolicyTrace = new Snapshot.TraceOptions(
            enabled: true,
            maxTraceSnapshots: FSharpOption<int>.Some(2),
            limitPolicy: Snapshot.TraceLimitPolicy.StopExecution,
            recordEvents: true);

        var stopOk = LaeEngine.TryCreateSession(
            source,
            null!,
            Metrics.ExecutionLimitsModule.defaultLimits,
            stopPolicyTrace,
            out var stopSession,
            out _);

        Assert(stopOk && stopSession is not null, "Expected StopExecution trace session to be created.");
        stopSession!.RunToEnd();
        Assert(stopSession.IsFaulted, "Expected StopExecution trace session to fault at snapshot limit.");
        Assert(stopSession.TryGetFault(out var diag), "Expected TryGetFault to return true.");
        Assert(diag.Code == Diagnostics.DiagnosticCodes.TraceLimitExceeded && diag.Code == "LAE3017",
            $"Expected LAE3017, got '{diag.Code}'.");
    }
}
