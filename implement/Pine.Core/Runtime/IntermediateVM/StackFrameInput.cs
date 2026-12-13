using Pine.Core.CodeAnalysis;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;
using System.Linq;

namespace Pine.Core.Runtime.IntermediateVM;

/// <summary>
/// Represents the input to a stack frame, consisting of a parameter layout and the corresponding argument values.
/// Equality and hashing include the evaluated arguments, parameter layout, and omitted fixed inputs.
/// </summary>
public record StackFrameInput
{
    /// <summary>
    /// The parameter layout describing which paths in the environment are used as parameters.
    /// </summary>
    public StaticFunctionInterface Parameters { get; }

    /// <summary>
    /// The argument values supplied to this stack frame, before evaluation.
    /// </summary>
    public IReadOnlyList<PineValueInProcess> Arguments { get; }

    /// <summary>Fixed inputs omitted from the runtime parameter layout.</summary>
    public PineValueClass? EnvironmentConstraint { get; }

    private PineValue[]? _evaluatedArguments;

    /// <summary>
    /// The argument values after evaluation, corresponding to <see cref="Arguments"/>.
    /// </summary>
    public IReadOnlyList<PineValue> EvaluatedArguments => GetEvaluatedArguments();

    private int? _hashCode;

    private Func<StackFrameInput>? _diagnosticLoader;

    // Reuse the loader without capturing a VM frame or materializing its arguments.
    internal Func<StackFrameInput> DiagnosticLoader => _diagnosticLoader ??= LoadForDiagnostics;

    private StackFrameInput LoadForDiagnostics() => this;

    /// <summary>
    /// Copies the input without copying a diagnostic delegate bound to the original instance.
    /// </summary>
    protected StackFrameInput(StackFrameInput original)
    {
        Parameters = original.Parameters;
        Arguments = original.Arguments;
        EnvironmentConstraint = original.EnvironmentConstraint;
        _evaluatedArguments = original._evaluatedArguments;
        _hashCode = original._hashCode;
    }

    private StackFrameInput(
        StaticFunctionInterface parameters,
        IReadOnlyList<PineValueInProcess> arguments,
        PineValueClass? environmentConstraint = null)
    {
        Parameters = parameters;
        Arguments = arguments;

        EnvironmentConstraint =
            environmentConstraint?.ParsedItems.Count > 0 ? environmentConstraint : null;
    }

    private PineValue[] GetEvaluatedArguments()
    {
        if (_evaluatedArguments is { } evaluatedArguments)
            return evaluatedArguments;

        evaluatedArguments = Arguments.Count is 0 ? [] : new PineValue[Arguments.Count];

        for (var i = 0; i < Arguments.Count; i++)
        {
            evaluatedArguments[i] = Arguments[i].Evaluate();
        }

        _evaluatedArguments = evaluatedArguments;

        return evaluatedArguments;
    }

    private int ComputeHashCode()
    {
        var hashCode = new HashCode();

        hashCode.Add(Parameters);
        hashCode.Add(EnvironmentConstraint);

        if (_evaluatedArguments is { } evaluated)
        {
            foreach (var argument in evaluated)
                hashCode.Add(argument);
        }
        else
        {
            for (var i = 0; i < Arguments.Count; i++)
                hashCode.Add(Arguments[i].InvocationArgumentHash());
        }

        return hashCode.ToHashCode();
    }

    /// <summary>
    /// Eagerly evaluates the arguments and computes the hash code so this input can be
    /// published to another thread without exposing lazy mutable state.
    /// </summary>
    public StackFrameInput Materialize()
    {
        GetEvaluatedArguments();
        GetHashCode();

        return this;
    }

    /// <summary>
    /// Creates a <see cref="StackFrameInput"/> by extracting argument values from the given environment value
    /// according to the paths defined in the parameter layout.
    /// </summary>
    public static StackFrameInput FromEnvironmentValue(
        PineValue environmentValue,
        StaticFunctionInterface parameters,
        PineValueClass? environmentConstraint = null)
    {
        var arguments =
            parameters.ParamsPaths.Count is 0
            ?
            []
            :
            new PineValueInProcess[parameters.ParamsPaths.Count];

        for (var i = 0; i < parameters.ParamsPaths.Count; i++)
        {
            var envPath = parameters.ParamsPaths[i];

            var valueAtPath =
                PineValueExtension.ValueFromPathOrEmptyList(
                    environmentValue,
                    envPath);

            arguments[i] = PineValueInProcess.Create(valueAtPath);
        }

        return
            new StackFrameInput(
                parameters,
                arguments,
                environmentConstraint);
    }

    /// <summary>
    /// Creates a <see cref="StackFrameInput"/> by extracting argument values from the given
    /// <see cref="PineValueInProcess"/> environment according to the paths defined in the parameter layout.
    /// </summary>
    public static StackFrameInput FromEnvironmentValue(
        PineValueInProcess environmentValue,
        StaticFunctionInterface parameters,
        PineValueClass? environmentConstraint = null)
    {
        var arguments =
            parameters.ParamsPaths.Count is 0
            ?
            []
            :
            new PineValueInProcess[parameters.ParamsPaths.Count];

        for (var i = 0; i < parameters.ParamsPaths.Count; i++)
        {
            var envPath = parameters.ParamsPaths[i];

            var valueAtPath =
                PineValueInProcess.ValueFromPathOrNull(
                    environmentValue,
                    envPath)
                ?? PineValueInProcess.EmptyList;

            arguments[i] = valueAtPath;
        }

        return
            new StackFrameInput(
                parameters,
                arguments,
                environmentConstraint);
    }

    /// <summary>
    /// Creates a <see cref="StackFrameInput"/> using the generic parameter layout,
    /// which treats the entire environment value as a single argument.
    /// </summary>
    public static StackFrameInput GenericFromEnvironmentValue(
        PineValue environmentValue)
    {
        return
            FromEnvironmentValue(
                environmentValue,
                StaticFunctionInterface.Generic);
    }

    /// <summary>
    /// Creates a <see cref="StackFrameInput"/> from arguments that are forwarded directly to a stack frame.
    /// </summary>
    /// <param name="parameters">The parameter layout describing the forwarded arguments.</param>
    /// <param name="arguments">The argument values to expose to the stack frame.</param>
    /// <param name="environmentConstraint">Fixed inputs not supplied as runtime arguments.</param>
    /// <exception cref="ArgumentException">Thrown when the number of arguments does not match the number of parameters.</exception>
    public static StackFrameInput FromArguments(
        StaticFunctionInterface parameters,
        IReadOnlyList<PineValueInProcess> arguments,
        PineValueClass? environmentConstraint = null)
    {
        if (parameters.ParamsPaths.Count != arguments.Count)
        {
            throw new ArgumentException(
                "Arguments count does not match parameters count.",
                nameof(arguments));
        }

        return
            new StackFrameInput(
                parameters,
                arguments,
                environmentConstraint);
    }

    internal StackFrameInput ForInstructions(StackFrameInstructions instructions)
    {
        if (Parameters.Equals(instructions.Parameters) &&
            PineValueClass.Equal(EnvironmentConstraint, instructions.TrackEnvConstraint))
        {
            return this;
        }

        if (Parameters.Equals(instructions.Parameters))
            return FromArguments(Parameters, Arguments, instructions.TrackEnvConstraint);

        var arguments = new PineValueInProcess[instructions.Parameters.ParamsPaths.Count];

        for (var index = 0; index < arguments.Length; index++)
        {
            var path = instructions.Parameters.ParamsPaths[index];
            PineValueInProcess? value = null;

            for (var source = 0; source < Parameters.ParamsPaths.Count; source++)
            {
                var sourcePath = Parameters.ParamsPaths[source];

                if (path.Count >= sourcePath.Count && path.Take(sourcePath.Count).SequenceEqual(sourcePath))
                {
                    value =
                        PineValueInProcess.ValueInProcessFromPathOrNull(
                            Arguments[source],
                            path.Skip(sourcePath.Count).ToArray()) ??
                        PineValueInProcess.EmptyList;

                    break;
                }
            }

            arguments[index] =
                value ??
                throw new InvalidOperationException("The selected callee interface requires an unavailable argument.");
        }

        return FromArguments(instructions.Parameters, arguments, instructions.TrackEnvConstraint);
    }

    /// <inheritdoc/>
    public override int GetHashCode()
    {
        return _hashCode ??= ComputeHashCode();
    }

    /// <inheritdoc/>
    public virtual bool Equals(StackFrameInput? obj)
    {
        if (obj is not StackFrameInput other)
            return false;

        if (ReferenceEquals(this, other))
            return true;

        if (GetHashCode() != other.GetHashCode())
            return false;

        if (!Parameters.Equals(other.Parameters) ||
            !PineValueClass.Equal(EnvironmentConstraint, other.EnvironmentConstraint))
        {
            return false;
        }

        var count = _evaluatedArguments?.Length ?? Arguments.Count;

        if (count != (other._evaluatedArguments?.Length ?? other.Arguments.Count))
            return false;

        for (var i = 0; i < count; i++)
        {
            var equal =
                _evaluatedArguments is { } left
                ?
                other._evaluatedArguments is { } right
                ?
                left[i].Equals(right[i])
                :
                PineValueInProcess.AreEqual(other.Arguments[i], left[i])
                :
                other._evaluatedArguments is { } materialized
                ?
                PineValueInProcess.AreEqual(Arguments[i], materialized[i])
                :
                PineValueInProcess.AreEqual(Arguments[i], other.Arguments[i]);

            if (!equal)
                return false;
        }

        return true;
    }

    /// <inheritdoc/>
    override public string ToString()
    {
        return
            "InvocationInput(" +
            Parameters +
            ", Args[" +
            string.Join(
                ", ",
                GetEvaluatedArguments().Select(a => a.ToString())) +
            "])";
    }

    /// <summary>
    /// Converts this input to a <see cref="PineValueClass"/> by pairing each parameter path
    /// with its corresponding evaluated argument value.
    /// </summary>
    public PineValueClass ToValueClass()
    {
        var evaluatedArguments = GetEvaluatedArguments();

        IReadOnlyList<KeyValuePair<IReadOnlyList<int>, PineValue>> parsedItems =
            [
            ..Parameters.ParamsPaths
            .Select(
                (envPath, index) =>
                new KeyValuePair<IReadOnlyList<int>, PineValue>(
                    envPath,
                    evaluatedArguments[index]))
            ];

        if (EnvironmentConstraint is null)
            return PineValueClass.Create(parsedItems);

        var combined =
            new SortedDictionary<IReadOnlyList<int>, PineValue>(IntPathComparer.Instance);

        foreach (var item in EnvironmentConstraint.ParsedItems)
            combined[item.Key] = item.Value;

        foreach (var item in parsedItems)
            combined[item.Key] = item.Value;

        return PineValueClass.Create([.. combined]);
    }

    /// <summary>
    /// Creates a minimal <see cref="PineValue"/> representation of this input,
    /// containing only the data needed to reconstruct the argument values at their parameter paths.
    /// </summary>
    public PineValue CreateMinimalValue()
    {
        var asClass = ToValueClass();

        return PineValueClassExtensions.CreateMinimalValue(asClass);
    }
}
