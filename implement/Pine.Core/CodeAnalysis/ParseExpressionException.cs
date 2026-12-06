using System;

namespace Pine.Core.CodeAnalysis;

/// <summary>
/// Exception thrown when parsing a Pine expression fails.
/// </summary>
public class ParseExpressionException : Exception
{
    /// <summary>Creates an exception with the parse error message.</summary>
    public ParseExpressionException(string message) : base(message) { }

    internal ParseExpressionException(string message, ParseExpressionException eagerFailure)
        : base(message, eagerFailure) { }
}
