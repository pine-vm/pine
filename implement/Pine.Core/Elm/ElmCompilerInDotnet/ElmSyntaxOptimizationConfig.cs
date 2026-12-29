namespace Pine.Core.Elm.ElmCompilerInDotnet;

/// <summary>
/// Configures the Elm syntax optimization stage of the compiler pipeline.
/// </summary>
public abstract record ElmSyntaxOptimizationConfig
{
    private ElmSyntaxOptimizationConfig()
    {
    }

    /// <summary>
    /// The optimization pipeline (specialization, inlining, operator lowering) is
    /// skipped entirely. The compiled environment is produced directly from the
    /// lambda-lifted output.
    /// </summary>
    public sealed record SyntaxOptimizationDisabled
        : ElmSyntaxOptimizationConfig;

    /// <summary>
    /// The optimization pipeline runs.
    /// </summary>
    public sealed record SyntaxOptimizationEnabled
        : ElmSyntaxOptimizationConfig
    {
        /// <summary>
        /// Removes fully applied <c>Debug.log</c> calls while preserving their value arguments.
        /// </summary>
        public bool RemoveDebugLogApplications { get; init; } = true;

        /// <summary>Configures membership lowering. Null disables it.</summary>
        public ListMembershipOptimization? ListMembership { get; init; } = new();
    }

    /// <summary>Bounds the work and emitted code size of membership specialization.</summary>
    public sealed record ListMembershipOptimization
    {
        /// <summary>Maximum number of items to collect into a literal membership list.</summary>
        public int MaxExpandedListLength { get; init; } = 16;

        /// <summary>Work budget for trying to evaluate a closed list. Zero skips evaluation.</summary>
        public int MaxClosedEvaluationWork { get; init; } = 20_000;

        /// <summary>Maximum size (list nodes plus blob bytes) of a substituted closed value.</summary>
        public int MaxSubstitutedValueSize { get; init; } = 1_024;
    }
}
