using Pine.Core.Internal;
using System.Threading;

namespace Pine.Core.Runtime;

/// <summary>
/// Computes a precompiled Pine leaf from its in-process environment.
/// </summary>
public delegate PineValueInProcess? PrecompiledLeaf(PineValueInProcess environment);

/// <summary>Computes a precompiled Pine leaf with the current evaluation's cancellation token.</summary>
public delegate PineValueInProcess? CancellablePrecompiledLeaf(
    PineValueInProcess environment,
    CancellationToken cancellationToken);
