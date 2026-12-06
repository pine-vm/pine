using Pine.Core.Addressing;
using Pine.Core.CLI;
using Pine.Core.Encodings;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;
using System.Text;

namespace Pine.Core.Runtime.IntermediateVM;

/// <summary>
/// Identifies a configured evaluation quota.
/// </summary>
public enum EvaluationQuotaKind
{
    /// <summary>
    /// The number of invocations.
    /// </summary>
    InvocationCount,

    /// <summary>
    /// The number of loop iterations, counted as backward jumps.
    /// </summary>
    LoopIterationCount,

    /// <summary>
    /// The number of live stack frames.
    /// </summary>
    StackDepth,
}

/// <summary>
/// Describes why an evaluation stopped without producing a value.
/// </summary>
public abstract record EvaluationErrorReason
{
    /// <summary>
    /// A configured evaluation quota was exhausted.
    /// </summary>
    public sealed record QuotaExhausted(EvaluationQuotaKind QuotaKind, int Limit) : EvaluationErrorReason;

    /// <summary>
    /// The caller requested cancellation.
    /// </summary>
    public sealed record CancellationRequested : EvaluationErrorReason;

    /// <summary>
    /// A demanded <c>Eval</c> node is malformed. The encoded node and its environment are
    /// reported when available without forcing otherwise undemanded computations.
    /// </summary>
    public sealed record ParseExpressionFailed(
        string ParseError,
        PineValue? ExpressionValue,
        PineValueInProcess? EnvironmentValue)
        : EvaluationErrorReason;

    /// <summary>
    /// Execution reached the end of a frame without an explicit return instruction.
    /// </summary>
    public sealed record InstructionPointerOutOfBounds : EvaluationErrorReason;
}

/// <summary>
/// A cheap snapshot of a live evaluation frame. Values and instructions are retained
/// by reference so callers can perform deeper analysis only when needed.
/// </summary>
/// <remarks>
/// Live-query delegates must be consumed during the evaluation callback. A locals snapshot
/// can contain null for slots that have not been initialized.
/// </remarks>
public sealed record EvaluationStackTraceFrame(
    ExpressionIdentity Identity,
    StackFrameInput? Input,
    StackFrameInstructions? Instructions,
    int InstructionPointer,
    Func<IReadOnlyList<PineValueInProcess?>>? LoadLocals = null,
    long FrameInstructionCount = 0,
    long FrameLoopIterationCount = 0,
    long? FrameIndex = null)
{
    /// <summary>Materializes canonical syntax only when a diagnostic consumer requests it.</summary>
    public Expression Expression => Identity.CanonicalExpression;
}

/// <summary>
/// Structured information returned when intermediate-VM evaluation stops without a value.
/// The stack is ordered from the innermost frame to the outermost frame.
/// </summary>
public sealed record EvaluationError(
    EvaluationErrorReason Reason,
    IReadOnlyList<EvaluationStackTraceFrame> StackTrace,
    EvalWorkCounters Counters)
{
    /// <summary>Disjoint work totals accumulated before evaluation stopped.</summary>
    public EvalWorkCountersByOrigin CountersByOrigin { get; init; }

    /// <summary>Cache-derivation work performed before stopping, excluded from <see cref="Counters"/>.</summary>
    public CachedWorkCounters CachedWorkCounters => CountersByOrigin.CachedWorkCounters;

    /// <summary>
    /// Renders an evaluation error for human-readable output. Expression hashing and
    /// Pine-value descriptions are intentionally deferred until this function is called.
    /// </summary>
    public static string RenderDisplayString(EvaluationError error)
    {
        var reasonText =
            error.Reason switch
            {
                EvaluationErrorReason.QuotaExhausted quotaExhausted =>
                RenderQuotaExhausted(quotaExhausted),

                EvaluationErrorReason.CancellationRequested =>
                "Evaluation cancellation requested.",

                EvaluationErrorReason.ParseExpressionFailed parseExpressionFailed =>
                RenderParseFailure(parseExpressionFailed),

                EvaluationErrorReason.InstructionPointerOutOfBounds =>
                "Instruction pointer out of bounds. Missing explicit return instruction.",

                _ =>
                throw new NotImplementedException(
                    nameof(RenderDisplayString) +
                    " does not handle evaluation error reason variant: " +
                    error.Reason.GetType().Name),
            };

        var text = new StringBuilder(reasonText);

        if (error.StackTrace.Count > 0)
        {
            text.AppendLine();
            text.AppendLine("Last stack frames (innermost first):");

            foreach (var frame in error.StackTrace)
            {
                var expressionValue = ExpressionEncoding.EncodeExpressionAsValue(frame.Expression);
                var expressionHash = PineValueHashTree.ComputeHash(expressionValue);

                text.Append("  ");
                text.Append(Convert.ToHexStringLower(expressionHash.Span)[..8]);
                text.Append(" at instruction ");
                text.Append(CommandLineInterface.FormatIntegerForDisplay(frame.InstructionPointer));
                text.AppendLine();
            }
        }

        text.Append("Stack frames: ");
        text.Append(CommandLineInterface.FormatIntegerForDisplay(error.StackTrace.Count));
        text.Append(" - invocations: ");
        text.Append(CommandLineInterface.FormatIntegerForDisplay(error.Counters.InvocationCount));
        text.Append(" - loop iterations: ");
        text.Append(CommandLineInterface.FormatIntegerForDisplay(error.Counters.LoopIterationCount));
        text.Append(" - instructions: ");
        text.Append(CommandLineInterface.FormatIntegerForDisplay(error.Counters.InstructionCount));
        text.Append(" - build lists: ");
        text.Append(CommandLineInterface.FormatIntegerForDisplay(error.Counters.BuildListCount));

        return text.ToString();
    }

    internal static string RenderParseFailure(EvaluationErrorReason.ParseExpressionFailed reason) =>
        "Failed to parse expression from value: " + reason.ParseError +
        (reason.ExpressionValue is { } code ? " - expressionValue is " + PineVM.DescribeValueForErrorMessage(code) : "") +
        (reason.EnvironmentValue?.EvaluatedOrNull is { } environment
        ?
        " - environmentValue is " + PineVM.DescribeValueForErrorMessage(environment)
        :
        "");

    private static string RenderQuotaExhausted(EvaluationErrorReason.QuotaExhausted quotaExhausted)
    {
        var quotaDescription =
            quotaExhausted.QuotaKind switch
            {
                EvaluationQuotaKind.InvocationCount => "Invocation count",
                EvaluationQuotaKind.LoopIterationCount => "Loop iteration count",
                EvaluationQuotaKind.StackDepth => "Stack depth",

                _ =>
                throw new NotImplementedException(
                    nameof(RenderQuotaExhausted) +
                    " does not handle evaluation quota kind: " +
                    quotaExhausted.QuotaKind),
            };

        return
            quotaDescription + " limit exceeded: " +
            CommandLineInterface.FormatIntegerForDisplay(quotaExhausted.Limit);
    }

    /// <inheritdoc/>
    public override string ToString() => RenderDisplayString(this);
}
