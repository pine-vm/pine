using Pine.Core.PineLanguage;
using System;

namespace Pine.Core.Runtime.IntermediateVM;

/// <summary>Observes entry to a branch containing one or more malformed nodes, without replacing its result.</summary>
public delegate void ReportMalformedExpression(in MalformedExpression context);

/// <summary>Deferred expression encodings and input, usable after the evaluation returns.</summary>
/// <param name="LoadBranchExpression">The original encoded arm, or the encoded frame body outside conditional arms.</param>
/// <param name="LoadEvalExpression">The value supplied to the enclosing Eval, or the encoded evaluation root.</param>
/// <param name="LoadEnvironment">The environment in which that body runs.</param>
public readonly record struct MalformedExpression(
    Func<PineValue> LoadBranchExpression,
    Func<PineValue> LoadEvalExpression,
    Func<PineValue> LoadEnvironment);
