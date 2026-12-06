using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;

namespace Pine.Core.Runtime.IntermediateVM;

/// <summary>Observes evaluation boundaries and backward jumps, not every instruction.</summary>
public delegate void ReportEvaluationEvent(in EvaluationEvent evaluationEvent);

/// <summary>Evaluation boundaries observable without a callback on every instruction.</summary>
public enum EvaluationEventKind
{
    /// <summary>A new frame was pushed, including a tail-call replacement.</summary>
    FrameEntered,
    /// <summary>A frame is returning or about to be replaced by a tail call.</summary>
    FrameExited,
    /// <summary>A backward jump incremented the current frame's loop counter.</summary>
    BackwardJump,
    /// <summary>Evaluation is stopping without a return value.</summary>
    EvaluationStopped,
    /// <summary>An eager attempt was abandoned; the request continues by demand.</summary>
    SpeculationStopped,
}

/// <summary>
/// Cheap live evaluation information. Queries must be consumed during the callback.
/// Stack frames are yielded lazily, starting at the current frame; locals are copied only on request.
/// </summary>
/// <param name="Kind">The observed evaluation boundary.</param>
/// <param name="FrameIndex">Evaluation-local identity of the current frame.</param>
/// <param name="Identity">Runtime expression identity; canonical views are demand-driven.</param>
/// <param name="InstructionPointer">Current instruction offset.</param>
/// <param name="StackDepth">Number of currently active frames.</param>
/// <param name="FrameInstructionCount">Instructions executed by this frame, excluding child frames.</param>
/// <param name="FrameLoopIterationCount">Backward jumps executed by this frame.</param>
/// <param name="LoadCounters">Queries evaluation work only, excluding cached metadata derivations, during the callback.</param>
/// <param name="LoadStackTrace">Queries live frames lazily, current frame first, during the callback.</param>
/// <param name="StopReason">Reason for an evaluation-stop event; null for other events.</param>
/// <param name="Instructions">Compiled body containing the reported instruction pointer.</param>
/// <param name="LoadCountersByOrigin">Queries evaluation origins and separate cached-derivation work during the callback.</param>
/// <param name="IsSpeculative">Whether the reported work belongs to an eager attempt that may be discarded.</param>
public readonly record struct EvaluationEvent(
    EvaluationEventKind Kind,
    long FrameIndex,
    ExpressionIdentity Identity,
    int InstructionPointer,
    int StackDepth,
    long FrameInstructionCount,
    long FrameLoopIterationCount,
    Func<EvalWorkCounters> LoadCounters,
    Func<IEnumerable<EvaluationStackTraceFrame>> LoadStackTrace,
    EvaluationErrorReason? StopReason = null,
    StackFrameInstructions? Instructions = null,
    Func<EvalWorkCountersByOrigin>? LoadCountersByOrigin = null,
    bool IsSpeculative = false)
{
    /// <summary>Materializes the frame's canonical expression only when read.</summary>
    public Expression Expression => Identity.CanonicalExpression;
}
