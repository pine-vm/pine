using Pine.Core.Runtime.IntermediateVM;

namespace Pine.Core.Runtime;

/// <summary>Evaluation-local counters shared by expression interpreters performing the same kind of work.</summary>
internal sealed class ExpressionInterpreterCounters
{
    public long InvocationCount;

    public long ExpressionCount;

    public long LiteralCount;

    public long ListCount;

    public long EvalCount;

    public long BuiltinCount;

    public long ConditionalCount;

    public long EnvironmentCount;

    public long BuildListItemCount;

    public EvalWorkCounters Snapshot() =>
        new(
            InvocationCount: 0,
            BuildListCount: ListCount,
            LoopIterationCount: 0,
            InstructionCount: 0,
            BuildListItemCount: BuildListItemCount,
            ExpressionInterpreterInvocationCount: InvocationCount,
            ExpressionInterpreterExpressionCount: ExpressionCount,
            ExpressionInterpreterLiteralCount: LiteralCount,
            ExpressionInterpreterListCount: ListCount,
            ExpressionInterpreterEvalCount: EvalCount,
            ExpressionInterpreterBuiltinCount: BuiltinCount,
            ExpressionInterpreterConditionalCount: ConditionalCount,
            ExpressionInterpreterEnvironmentCount: EnvironmentCount);
}
