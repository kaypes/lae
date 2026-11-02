using System;
using System.Collections.Generic;
using Lae.Core;

namespace Lae.CSharpTests;

public static class LaeCSharpConsumerTests
{
    private static void Assert(bool condition, string message)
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
}
