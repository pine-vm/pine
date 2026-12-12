using Pine.Core.Internal;
using System;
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

/// <summary>A nested value falls outside the native leaf's domain. Evaluate its Pine body instead.</summary>
internal sealed class UnsupportedLeafInputException(string message) : Exception(message);
