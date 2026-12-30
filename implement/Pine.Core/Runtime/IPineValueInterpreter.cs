using Pine.Core.Internal;
using System.Threading;

namespace Pine.Core.Runtime;

/// <summary>Evaluates canonical Pine code directly from its value representation.</summary>
public interface IPineValueInterpreter
{
    /// <summary>
    /// Interpret the supplied code in the given environment. A malformed node denotes the
    /// empty list. Host cancellation throws <see cref="System.OperationCanceledException"/>.
    /// </summary>
    PineValueInProcess Evaluate(
        PineValueInProcess encodedExpression,
        PineValueInProcess environment,
        CancellationToken cancellationToken = default);
}
