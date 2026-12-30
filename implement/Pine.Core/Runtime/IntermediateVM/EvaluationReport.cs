using Pine.Core.PineLanguage;
using System.Collections.Generic;
using System.Linq;
using System.Text.Json.Serialization;

namespace Pine.Core.Runtime.IntermediateVM;

/// <summary>
/// Aggregated evaluation work counters collected during expression evaluation.
/// </summary>
/// <param name="InvocationCount">The total number of runtime invocations performed, including parse-and-eval and direct stack-frame invocations.</param>
/// <param name="BuildListCount">The total number of VM list-building instructions and expression-interpreter list expression evaluations.</param>
/// <param name="LoopIterationCount">The total number of loop iterations reported by the active stack frames.</param>
/// <param name="InstructionCount">Logical instruction work including direct evaluation and fused operations.</param>
/// <param name="DeferredTemplateValueAllocationCount">The number of compact intermediate template values allocated.</param>
/// <param name="TemplateDirectInvocationCount">The number of direct terminal plan invocations, including terminal Eval wrapper elision when present.</param>
/// <param name="DeferredTemplateValueMaterializationCount">The number of deferred template values reconstructed as concrete Pine values.</param>
/// <param name="BuildListItemCount">The number of immediate item slots allocated by VM list builds and direct list evaluation, including literal prefixes and attempted builds.</param>
/// <param name="ExpressionInterpreterInvocationCount">The number of external entries into a expression interpreter, excluding recursive evaluation.</param>
/// <param name="ExpressionInterpreterExpressionCount">The number of expression evaluations performed by expression interpreters, including recursive evaluations.</param>
/// <param name="ExpressionInterpreterLiteralCount">The number of literal expression evaluations in expression interpreters.</param>
/// <param name="ExpressionInterpreterListCount">The number of list expression evaluations in expression interpreters.</param>
/// <param name="ExpressionInterpreterEvalCount">The number of parse-and-eval expression evaluations in expression interpreters, including cache hits.</param>
/// <param name="ExpressionInterpreterBuiltinCount">The number of builtin expression evaluations in expression interpreters.</param>
/// <param name="ExpressionInterpreterConditionalCount">The number of conditional expression evaluations in expression interpreters.</param>
/// <param name="ExpressionInterpreterEnvironmentCount">The number of environment expression evaluations in expression interpreters.</param>
/// <param name="TemplateConsolidatedEvalCount">The number of logical Eval invocations bypassed by a structural template plan, including nonterminal application stages and elided terminal Eval wrappers.</param>
/// <param name="PhysicalDispatchCount">Interpreter opcodes entered, excluding synthetic continuations.</param>
/// <param name="SlotCopyCount">Explicit slot transfers, including saves to break parallel copy cycles.</param>
/// <param name="FrameCount">Ordinary instruction frames entered, including tail replacements.</param>
/// <param name="FrameSlotCount">Total physical slots allocated for those frames, not peak live storage.</param>
/// <param name="LogicalFrameSlotCount">Slots required by the equivalent logical instruction listings.</param>
/// <param name="ArgumentSlotCount">Frame slots initialized from input arguments.</param>
/// <param name="PhysicalListBuildCount">Actual VM list constructions, excluding reuse hits and direct evaluation.</param>
/// <param name="ReifiedListBuildCount">Physical list builds replacing a fixed-length concatenation tree.</param>
/// <param name="MergeCheckCount">Explicit comparisons of existing values for reuse.</param>
/// <param name="MergeReuseCount">Distinct references replaced by equal candidates.</param>
/// <param name="ListReuseCheckCount">Candidate checks before list construction.</param>
/// <param name="ListReuseCount">List constructions avoided by reusing an equal candidate.</param>
public readonly record struct EvalWorkCounters(
    [property: JsonPropertyOrder(0)] long InvocationCount,
    [property: JsonPropertyOrder(3)] long BuildListCount,
    [property: JsonPropertyOrder(1)] long LoopIterationCount,
    [property: JsonPropertyOrder(2)] long InstructionCount,
    [property: JsonPropertyOrder(6)] long DeferredTemplateValueAllocationCount = 0,
    [property: JsonPropertyOrder(7)] long TemplateDirectInvocationCount = 0,
    [property: JsonPropertyOrder(8)] long DeferredTemplateValueMaterializationCount = 0,
    [property: JsonPropertyOrder(4)] long BuildListItemCount = 0,
    [property: JsonPropertyOrder(9)] long ExpressionInterpreterInvocationCount = 0,
    [property: JsonPropertyOrder(10)] long ExpressionInterpreterExpressionCount = 0,
    [property: JsonPropertyOrder(11)] long ExpressionInterpreterLiteralCount = 0,
    [property: JsonPropertyOrder(12)] long ExpressionInterpreterListCount = 0,
    [property: JsonPropertyOrder(13)] long ExpressionInterpreterEvalCount = 0,
    [property: JsonPropertyOrder(14)] long ExpressionInterpreterBuiltinCount = 0,
    [property: JsonPropertyOrder(15)] long ExpressionInterpreterConditionalCount = 0,
    [property: JsonPropertyOrder(16)] long ExpressionInterpreterEnvironmentCount = 0,
    [property: JsonPropertyOrder(17)] long TemplateConsolidatedEvalCount = 0,
    [property: JsonPropertyOrder(18)] long PhysicalDispatchCount = 0,
    [property: JsonPropertyOrder(19)] long SlotCopyCount = 0,
    [property: JsonPropertyOrder(20)] long FrameCount = 0,
    [property: JsonPropertyOrder(21)] long FrameSlotCount = 0,
    [property: JsonPropertyOrder(22)] long LogicalFrameSlotCount = 0,
    [property: JsonPropertyOrder(23)] long ArgumentSlotCount = 0,
    [property: JsonPropertyOrder(24)] long PhysicalListBuildCount = 0,
    [property: JsonPropertyOrder(25)] long ReifiedListBuildCount = 0,
    [property: JsonPropertyOrder(26)] long MergeCheckCount = 0,
    [property: JsonPropertyOrder(27)] long MergeReuseCount = 0,
    [property: JsonPropertyOrder(28)] long ListReuseCheckCount = 0,
    [property: JsonPropertyOrder(29)] long ListReuseCount = 0)
{
    /// <summary>
    /// Returns the element-wise sum of two <see cref="EvalWorkCounters"/> instances.
    /// </summary>
    public static EvalWorkCounters Add(EvalWorkCounters a, EvalWorkCounters b) =>
        new(
            InvocationCount: a.InvocationCount + b.InvocationCount,
            BuildListCount: a.BuildListCount + b.BuildListCount,
            LoopIterationCount: a.LoopIterationCount + b.LoopIterationCount,
            InstructionCount: a.InstructionCount + b.InstructionCount,
            DeferredTemplateValueAllocationCount:
            a.DeferredTemplateValueAllocationCount + b.DeferredTemplateValueAllocationCount,
            TemplateDirectInvocationCount: a.TemplateDirectInvocationCount + b.TemplateDirectInvocationCount,
            DeferredTemplateValueMaterializationCount:
            a.DeferredTemplateValueMaterializationCount + b.DeferredTemplateValueMaterializationCount,
            BuildListItemCount: a.BuildListItemCount + b.BuildListItemCount,
            ExpressionInterpreterInvocationCount:
            a.ExpressionInterpreterInvocationCount + b.ExpressionInterpreterInvocationCount,
            ExpressionInterpreterExpressionCount:
            a.ExpressionInterpreterExpressionCount + b.ExpressionInterpreterExpressionCount,
            ExpressionInterpreterLiteralCount: a.ExpressionInterpreterLiteralCount + b.ExpressionInterpreterLiteralCount,
            ExpressionInterpreterListCount: a.ExpressionInterpreterListCount + b.ExpressionInterpreterListCount,
            ExpressionInterpreterEvalCount: a.ExpressionInterpreterEvalCount + b.ExpressionInterpreterEvalCount,
            ExpressionInterpreterBuiltinCount: a.ExpressionInterpreterBuiltinCount + b.ExpressionInterpreterBuiltinCount,
            ExpressionInterpreterConditionalCount:
            a.ExpressionInterpreterConditionalCount + b.ExpressionInterpreterConditionalCount,
            ExpressionInterpreterEnvironmentCount:
            a.ExpressionInterpreterEnvironmentCount + b.ExpressionInterpreterEnvironmentCount,
            TemplateConsolidatedEvalCount: a.TemplateConsolidatedEvalCount + b.TemplateConsolidatedEvalCount,
            PhysicalDispatchCount: a.PhysicalDispatchCount + b.PhysicalDispatchCount,
            SlotCopyCount: a.SlotCopyCount + b.SlotCopyCount,
            FrameCount: a.FrameCount + b.FrameCount,
            FrameSlotCount: a.FrameSlotCount + b.FrameSlotCount,
            LogicalFrameSlotCount: a.LogicalFrameSlotCount + b.LogicalFrameSlotCount,
            ArgumentSlotCount: a.ArgumentSlotCount + b.ArgumentSlotCount,
            PhysicalListBuildCount: a.PhysicalListBuildCount + b.PhysicalListBuildCount,
            ReifiedListBuildCount: a.ReifiedListBuildCount + b.ReifiedListBuildCount,
            MergeCheckCount: a.MergeCheckCount + b.MergeCheckCount,
            MergeReuseCount: a.MergeReuseCount + b.MergeReuseCount,
            ListReuseCheckCount: a.ListReuseCheckCount + b.ListReuseCheckCount,
            ListReuseCount: a.ListReuseCount + b.ListReuseCount);

    /// <summary>Returns counter deltas between two snapshots of the same evaluation.</summary>
    public static EvalWorkCounters Subtract(EvalWorkCounters a, EvalWorkCounters b) =>
        new(
            InvocationCount: a.InvocationCount - b.InvocationCount,
            BuildListCount: a.BuildListCount - b.BuildListCount,
            LoopIterationCount: a.LoopIterationCount - b.LoopIterationCount,
            InstructionCount: a.InstructionCount - b.InstructionCount,
            DeferredTemplateValueAllocationCount:
            a.DeferredTemplateValueAllocationCount - b.DeferredTemplateValueAllocationCount,
            TemplateDirectInvocationCount: a.TemplateDirectInvocationCount - b.TemplateDirectInvocationCount,
            DeferredTemplateValueMaterializationCount:
            a.DeferredTemplateValueMaterializationCount - b.DeferredTemplateValueMaterializationCount,
            BuildListItemCount: a.BuildListItemCount - b.BuildListItemCount,
            ExpressionInterpreterInvocationCount:
            a.ExpressionInterpreterInvocationCount - b.ExpressionInterpreterInvocationCount,
            ExpressionInterpreterExpressionCount:
            a.ExpressionInterpreterExpressionCount - b.ExpressionInterpreterExpressionCount,
            ExpressionInterpreterLiteralCount: a.ExpressionInterpreterLiteralCount - b.ExpressionInterpreterLiteralCount,
            ExpressionInterpreterListCount: a.ExpressionInterpreterListCount - b.ExpressionInterpreterListCount,
            ExpressionInterpreterEvalCount: a.ExpressionInterpreterEvalCount - b.ExpressionInterpreterEvalCount,
            ExpressionInterpreterBuiltinCount: a.ExpressionInterpreterBuiltinCount - b.ExpressionInterpreterBuiltinCount,
            ExpressionInterpreterConditionalCount:
            a.ExpressionInterpreterConditionalCount - b.ExpressionInterpreterConditionalCount,
            ExpressionInterpreterEnvironmentCount:
            a.ExpressionInterpreterEnvironmentCount - b.ExpressionInterpreterEnvironmentCount,
            TemplateConsolidatedEvalCount: a.TemplateConsolidatedEvalCount - b.TemplateConsolidatedEvalCount,
            PhysicalDispatchCount: a.PhysicalDispatchCount - b.PhysicalDispatchCount,
            SlotCopyCount: a.SlotCopyCount - b.SlotCopyCount,
            FrameCount: a.FrameCount - b.FrameCount,
            FrameSlotCount: a.FrameSlotCount - b.FrameSlotCount,
            LogicalFrameSlotCount: a.LogicalFrameSlotCount - b.LogicalFrameSlotCount,
            ArgumentSlotCount: a.ArgumentSlotCount - b.ArgumentSlotCount,
            PhysicalListBuildCount: a.PhysicalListBuildCount - b.PhysicalListBuildCount,
            ReifiedListBuildCount: a.ReifiedListBuildCount - b.ReifiedListBuildCount,
            MergeCheckCount: a.MergeCheckCount - b.MergeCheckCount,
            MergeReuseCount: a.MergeReuseCount - b.MergeReuseCount,
            ListReuseCheckCount: a.ListReuseCheckCount - b.ListReuseCheckCount,
            ListReuseCount: a.ListReuseCount - b.ListReuseCount);

    /// <summary>Sums the counters in a sequence; an empty sequence has zero counters.</summary>
    public static EvalWorkCounters Aggregate(IEnumerable<EvalWorkCounters> counters)
    {
        var total = default(EvalWorkCounters);

        foreach (var counter in counters)
            total = Add(total, counter);

        return total;
    }
}

/// <summary>
/// Profiling information and result value produced from evaluating an expression in the intermediate VM.
/// </summary>
/// <param name="Identity">Runtime expression with demand-driven canonical syntax, value encoding and hash.</param>
/// <param name="Input">The input values supplied to the expression.</param>
/// <param name="Counters">The aggregated evaluation work counters for this evaluation.</param>
/// <param name="ReturnValue">The returned value in the in-process representation.</param>
/// <param name="ExpressionStackTrace">Runtime identities captured at reporting, without canonical conversion.</param>
public record EvaluationReport(
    ExpressionIdentity Identity,
    StackFrameInput Input,
    EvalWorkCounters Counters,
    Internal.PineValueInProcess ReturnValue,
    IReadOnlyList<ExpressionIdentity> ExpressionStackTrace)
{
    /// <summary>Obtains the canonical expression value only when requested.</summary>
    public PineValue ExpressionValue => Identity.EncodedValue;

    /// <summary>Materializes canonical syntax only when requested.</summary>
    public Expression Expression => Identity.CanonicalExpression;

    /// <summary>Materializes the captured canonical stack only when requested.</summary>
    public IReadOnlyList<Expression> StackTrace =>
        [.. ExpressionStackTrace.Select(identity => identity.CanonicalExpression)];

    /// <summary>Disjoint work totals for this evaluation, including work performed by expression interpreters.</summary>
    public EvalWorkCountersByOrigin CountersByOrigin { get; init; }

    /// <summary>Cache-derivation work performed by this evaluation, excluded from <see cref="Counters"/>.</summary>
    public CachedWorkCounters CachedWorkCounters => CountersByOrigin.CachedWorkCounters;

    /// <summary>
    /// Logical instruction work including direct evaluation and fused operations.
    /// </summary>
    public long InstructionCount => Counters.InstructionCount;

    /// <summary>Physical VM opcode dispatches.</summary>
    public long PhysicalDispatchCount => Counters.PhysicalDispatchCount;

    /// <summary>Explicit slot transfers performed by the interpreter.</summary>
    public long SlotCopyCount => Counters.SlotCopyCount;

    /// <summary>Ordinary instruction frames entered, including tail replacements.</summary>
    public long FrameCount => Counters.FrameCount;

    /// <summary>Cumulative physical frame slots allocated.</summary>
    public long FrameSlotCount => Counters.FrameSlotCount;

    /// <summary>Cumulative slots required by the logical listings.</summary>
    public long LogicalFrameSlotCount => Counters.LogicalFrameSlotCount;

    /// <summary>Slots initialized from frame arguments.</summary>
    public long ArgumentSlotCount => Counters.ArgumentSlotCount;

    /// <summary>Actual VM list constructions, excluding reuse hits.</summary>
    public long PhysicalListBuildCount => Counters.PhysicalListBuildCount;

    /// <summary>Fixed-length list trees constructed in one operation.</summary>
    public long ReifiedListBuildCount => Counters.ReifiedListBuildCount;

    /// <summary>Explicit comparisons of existing values for reuse.</summary>
    public long MergeCheckCount => Counters.MergeCheckCount;

    /// <summary>Distinct references replaced by equal candidates.</summary>
    public long MergeReuseCount => Counters.MergeReuseCount;

    /// <summary>Candidate checks before list construction.</summary>
    public long ListReuseCheckCount => Counters.ListReuseCheckCount;

    /// <summary>List constructions avoided by reusing an equal candidate.</summary>
    public long ListReuseCount => Counters.ListReuseCount;

    /// <summary>
    /// The total number of runtime invocations performed.
    /// </summary>
    public long InvocationCount => Counters.InvocationCount;

    /// <summary>
    /// The total number of VM list builds and expression-interpreter list evaluations.
    /// </summary>
    public long BuildListCount => Counters.BuildListCount;

    /// <summary>
    /// The total number of loop iterations.
    /// </summary>
    public long LoopIterationCount => Counters.LoopIterationCount;

    /// <summary>
    /// The number of compact intermediate template values allocated.
    /// </summary>
    public long DeferredTemplateValueAllocationCount => Counters.DeferredTemplateValueAllocationCount;

    /// <summary>
    /// The number of direct terminal plan invocations, including terminal Eval wrapper elision when present.
    /// </summary>
    public long TemplateDirectInvocationCount => Counters.TemplateDirectInvocationCount;

    /// <summary>
    /// The number of deferred template values reconstructed as concrete Pine values.
    /// </summary>
    public long DeferredTemplateValueMaterializationCount => Counters.DeferredTemplateValueMaterializationCount;

    /// <summary>
    /// The number of bypassed logical Eval invocations, including elided terminal Eval wrappers.
    /// </summary>
    public long TemplateConsolidatedEvalCount => Counters.TemplateConsolidatedEvalCount;

    /// <summary>The number of immediate item slots populated by VM list builds and direct list evaluation, including literal prefixes.</summary>
    public long BuildListItemCount => Counters.BuildListItemCount;

    /// <summary>The number of external entries into a expression interpreter, excluding recursive evaluation.</summary>
    public long ExpressionInterpreterInvocationCount => Counters.ExpressionInterpreterInvocationCount;

    /// <summary>The number of expression evaluations performed by expression interpreters, including recursive evaluations.</summary>
    public long ExpressionInterpreterExpressionCount => Counters.ExpressionInterpreterExpressionCount;

    /// <summary>The number of literal expression evaluations in expression interpreters.</summary>
    public long ExpressionInterpreterLiteralCount => Counters.ExpressionInterpreterLiteralCount;

    /// <summary>The number of list expression evaluations in expression interpreters.</summary>
    public long ExpressionInterpreterListCount => Counters.ExpressionInterpreterListCount;

    /// <summary>The number of parse-and-eval expression evaluations in expression interpreters, including cache hits.</summary>
    public long ExpressionInterpreterEvalCount => Counters.ExpressionInterpreterEvalCount;

    /// <summary>The number of builtin expression evaluations in expression interpreters.</summary>
    public long ExpressionInterpreterBuiltinCount => Counters.ExpressionInterpreterBuiltinCount;

    /// <summary>The number of conditional expression evaluations in expression interpreters.</summary>
    public long ExpressionInterpreterConditionalCount => Counters.ExpressionInterpreterConditionalCount;

    /// <summary>The number of environment expression evaluations in expression interpreters.</summary>
    public long ExpressionInterpreterEnvironmentCount => Counters.ExpressionInterpreterEnvironmentCount;
}
