using Pine.Core.CodeAnalysis;
using Pine.Core.Runtime.InternalExpression;
using System.Collections.Concurrent;
using System.Collections.Generic;

namespace Pine.Core.Runtime.IntermediateVM;

/// <summary>
/// Thread-safe caches that can be retained while creating short-lived PineVM instances.
/// Compiled bodies are partitioned by compilation configuration.
/// </summary>
public sealed class PineVMSharedCaches
{
    /// <summary>
    /// Root compilations, static callee contracts/bodies and template entry points,
    /// shared by VMs with compatible compilation configurations.
    /// </summary>
    public ConcurrentExpressionCompilationCache ExpressionCompilations { get; } = new();

    /// <summary>
    /// Parsed expression values.
    /// </summary>
    public PineVMParseCache ParsedExpressions { get; } = new();

    /// <summary>
    /// Retained expression identities with demand-driven canonical values and hashes.
    /// </summary>
    public PineVMExpressionEncodingCache EncodedExpressions { get; } = new();

    /// <summary>Structural expression-template plans, including negative recognition results.</summary>
    public PineVMExpressionTemplatePlanCache ExpressionTemplatePlans { get; } = new();

    /// <summary>
    /// Reduced expressions keyed by expression and reduction configuration.
    /// </summary>
    public IDictionary<(Expression, ReductionConfig), Expression> ReducedExpressions { get; } =
        new ConcurrentDictionary<(Expression, ReductionConfig), Expression>();
}
