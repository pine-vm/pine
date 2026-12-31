using Pine.Core.PineLanguage;
using System;
using System.Buffers;
using System.Threading;

using Builtin = Pine.Core.Runtime.InternalExpression.BuiltinFunction;
using Encoding = Pine.Core.Runtime.InternalExpression.ExpressionValueEncoding;
using Kind = Pine.Core.Runtime.InternalExpression.ExpressionValueEncoding.Kind;
using Value = Pine.Core.Internal.PineValueInProcess;

namespace Pine.Core.Runtime;

/// <summary>Physical work for one evaluation, independent of the lifetime of the interpreter.</summary>
/// <param name="Nodes">Expression headers visited, including malformed nodes.</param>
/// <param name="EvalCalls">Nested Eval calls entered after evaluating both operands.</param>
/// <param name="Builtins">Builtin applications dispatched.</param>
/// <param name="MaxStackDepth">Maximum number of pending operations.</param>
/// <param name="Substitutions">Calls completed by a substitute, including a substituted root.</param>
/// <param name="LocalFusions">Applications evaluated directly from their component expressions.</param>
public readonly record struct ValueInterpreterCounters(
    long Nodes,
    long EvalCalls,
    long Builtins,
    int MaxStackDepth,
    long Substitutions,
    long LocalFusions);

/// <summary>
/// Interprets programs as values. Only the current node is inspected. The machine
/// retains no parse cache, execution plans or results between evaluations.
/// </summary>
public sealed partial class ValueInterpreter : IPineValueInterpreter
{
    private readonly TrySubstituteEval? _substituteEval;

    private readonly bool _enableLocalFusions;

    /// <summary>Use the catalog of optimized recursive calls and local fusions.</summary>
    public ValueInterpreter()
        : this(SubstituteKnownCalls)
    {
    }

    /// <summary>Use the catalog with optional local fusions.</summary>
    public ValueInterpreter(bool enableLocalFusions)
        : this(SubstituteKnownCalls, enableLocalFusions)
    {
    }

    /// <summary>
    /// Set the complete call substitution policy. Pass null to disable it.
    /// A custom policy may explicitly fall back to <see cref="SubstituteKnownCalls"/>.
    /// </summary>
    public ValueInterpreter(TrySubstituteEval? substituteEval, bool enableLocalFusions = true)
    {
        _substituteEval = substituteEval;
        _enableLocalFusions = enableLocalFusions;
    }

    /// <summary>Ordinary Pine evaluation with all optional optimizations disabled.</summary>
    public static ValueInterpreter Reference { get; } = new(substituteEval: null, enableLocalFusions: false);

    /// <inheritdoc/>
    public Value Evaluate(Value encodedExpression, Value environment, CancellationToken cancellationToken = default) =>
        Evaluate(encodedExpression, environment, out _, cancellationToken);

    /// <summary>Execute a program and report the actual work of this invocation.</summary>
    public Value Evaluate(
        Value encodedExpression,
        Value environment,
        out ValueInterpreterCounters counters,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(encodedExpression);
        ArgumentNullException.ThrowIfNull(environment);

        cancellationToken.ThrowIfCancellationRequested();

        if (_substituteEval?.Invoke(encodedExpression, environment, cancellationToken) is { } root)
        {
            counters = new(0, 0, 0, 0, 1, 0);
            return root;
        }

        var machine = new Machine();

        try
        {
            var result = machine.Run(encodedExpression, environment, this, cancellationToken, out _);
            counters = machine.Counters;
            return result;
        }
        finally
        {
            machine.Dispose();
        }
    }

    // One machine owns the pending operations, including partially built lists.
    // A standalone interpreter follows calls in this loop. A VM host can instead
    // suspend at each Eval, then enter the callee or supply its computed result.
    internal struct Machine : IDisposable
    {
        private FrameStack _stack;

        private long _calls;

        private long _builtins;

        private long _substitutions;

        private long _fusions;

        internal long Nodes { readonly get; private set; }

        internal readonly ValueInterpreterCounters Counters =>
            new(Nodes, _calls, _builtins, _stack.Maximum, _substitutions, _fusions);

        internal readonly bool HasPendingOperations => _stack.HasPendingOperations;

        internal long ListsBuilt { get; private set; }

        internal long ListItemsBuilt { get; private set; }

        // A non-null environment enters code. A null environment resumes with
        // a value. On suspension the return value is code and the out parameter
        // is the argument, both already evaluated in the caller's environment.
        internal Value Run(
            Value codeOrResult,
            Value? initialEnvironment,
            ValueInterpreter? interpreter,
            CancellationToken cancellationToken,
            out Value? callEnvironment)
        {
            callEnvironment = null;
            var environment = initialEnvironment!;
            var code = new ValueView(codeOrResult);
            var resume = initialEnvironment is null;

            while (true)
            {
                cancellationToken.ThrowIfCancellationRequested();

                Value result;

                if (resume)
                {
                    result = codeOrResult;
                    resume = false;
                }
                else
                {
                    ++Nodes;
                    var length = code.ListLength;

                    switch (ReadKind(code, length))
                    {
                        case Kind.Literal:
                            result = code.Item(1).ToInProcess();
                            break;

                        case Kind.Environment:
                            result = environment;
                            break;

                        case Kind.Label:
                            code = code.Item(2);
                            continue;

                        case Kind.Conditional:
                            _stack.Push(new(Operation.Select, code, environment));
                            code = code.Item(1);
                            continue;

                        case Kind.List:
                            if (length == 1)
                            {
                                result = Value.EmptyList;
                                break;
                            }

                            _stack.Push(
                                new(Operation.List, code, environment)
                                {
                                    Index = 1,
                                    Items = length > 3 ? new Value[length - 1] : null
                                });

                            code = code.Item(1);
                            continue;

                        case Kind.Eval:

                            // Both operands use the caller's environment. Match ExpressionInterpreter's order.
                            _stack.Push(new(Operation.EnvironmentReady, code.Item(1), environment));
                            code = code.Item(2);
                            continue;

                        case Kind.Builtin:
                            if (code.Item(1).NameBlob() is { } name &&
                                Encoding.TryParseBuiltinName(name, out var function))
                            {
                                ++_builtins;
                                var input = code.Item(2);

                                if ((interpreter is null || interpreter._enableLocalFusions) &&
                                    TryFuse(function, input, out var first, out var second, out var fusion))
                                {
                                    ++_fusions;

                                    _stack.Push(
                                        new(Operation.SecondOperand, second, environment)
                                        {
                                            Function =
                                            function,
                                            Fusion =
                                            fusion
                                        });

                                    code = first;
                                    continue;
                                }

                                _stack.Push(new(Operation.Apply) { Function = function });
                                code = input;
                                continue;
                            }

                            // An unknown builtin does not evaluate its input.
                            result = Value.EmptyList;
                            break;

                        default:
                            result = Value.EmptyList;
                            break;
                    }
                }

                // Return through as many completed frames as possible. Branches, labels and
                // the body of an Eval enter the main loop without pushing a return frame.
                while (true)
                {
                    if (!_stack.TryPop(out var frame))
                        return result;

                    cancellationToken.ThrowIfCancellationRequested();

                    switch (frame.Operation)
                    {
                        case Operation.Select:
                            code = frame.Code.Item(Value.AreEqual(result, PineKernelValues.TrueValue) ? 3 : 2);
                            environment = frame.Environment!;
                            break;

                        case Operation.EnvironmentReady:
                            _stack.Push(new(Operation.CodeReady) { First = result });
                            code = frame.Code;
                            environment = frame.Environment!;
                            break;

                        case Operation.CodeReady:
                            ++_calls;
                            environment = frame.First!;

                            if (interpreter is null)
                            {
                                callEnvironment = environment;
                                return result;
                            }

                            if (interpreter._substituteEval?.Invoke(result, environment, cancellationToken) is
                                { } replacement)
                            {
                                ++_substitutions;
                                result = replacement;
                                continue;
                            }

                            code = new ValueView(result);
                            break;

                        case Operation.SecondOperand:
                            if (frame.Fusion is Fusion.LiteralPrefix)
                            {
                                // TryPrefix already checked the literal. Borrow its payload directly.
                                var prefix = frame.Code.Item(1).Concrete!;
                                result = Value.CreateBool(result.SliceSkipVarEqualConst(0, prefix));
                                continue;
                            }

                            _stack.Push(
                                new(Operation.Combine)
                                {
                                    First =
                                    result,
                                    Function =
                                    frame.Function,
                                    Fusion =
                                    frame.Fusion
                                });

                            code = frame.Code;
                            environment = frame.Environment!;
                            break;

                        case Operation.Combine:
                            result = ApplyFusion(frame.Fusion, frame.Function, frame.First!, result);
                            continue;

                        case Operation.Apply:
                            result = Apply(frame.Function, result);
                            continue;

                        case Operation.List:
                            if (frame.Items is { } items)
                                items[frame.Index - 1] = result;

                            if (++frame.Index == frame.Code.ListLength)
                            {
                                ++ListsBuilt;
                                ListItemsBuilt += frame.Index - 1;

                                result =
                                    frame.Items is { } complete
                                    ?
                                    Value.CreateList(complete)
                                    :
                                    frame.First is null
                                    ?
                                    Value.CreateList1(result)
                                    :
                                    Value.CreateList2(frame.First, result);

                                continue;
                            }

                            if (frame.Items is null)
                                frame.First = result;

                            code = frame.Code.Item(frame.Index);
                            environment = frame.Environment!;
                            _stack.Push(frame);
                            break;

                        default:
                            throw new InvalidOperationException("Unknown value interpreter operation.");
                    }

                    break;
                }
            }
        }

        public void Dispose() => _stack.Dispose();
    }

    private static Kind? ReadKind(ValueView code, int length)
    {
        if (length < 1 || code.Item(0).NameBlob() is not { } tag)
            return null;

        var header = Encoding.ReadHeader(tag, length - 1, describeUnknown: false);
        return header.IsErr ? null : header.Value;
    }

    private static Value Apply(Builtin function, Value input) =>
        function switch
        {
            Builtin.Length => Value.CreateInteger(input.GetLength()),
            Builtin.Head => Value.Head(input),
            Builtin.Reverse => Value.Reverse(input),
            Builtin.Concat => Value.Concat(input),

            _ =>
            Value.Create(
                BuiltinFunction.ApplyFunctionGeneric(
                    InternalExpression.BuiltinFunctions.ToName(function),
                    input.Evaluate()))
        };

    private enum Operation : byte
    {
        Select,
        EnvironmentReady,
        CodeReady,
        SecondOperand,
        Combine,
        Apply,
        List
    }

    private struct Frame(Operation operation, ValueView code = default, Value? environment = null)
    {
        internal readonly Operation Operation = operation;

        internal readonly ValueView Code = code;

        internal readonly Value? Environment = environment;

        internal Value? First;

        internal Value[]? Items;

        internal int Index;

        internal Builtin Function;

        internal Fusion Fusion;
    }

    // No heap object per operation. Clear popped slots immediately, including the
    // caller environment of a tail call. Never let pooled buffers retain programs.
    private struct FrameStack
    {
        private Frame[]? _frames;

        private int _count;

        internal readonly bool HasPendingOperations => _count > 0;

        internal int Maximum { readonly get; private set; }

        internal void Push(Frame frame)
        {
            if (_frames is null)
                _frames = ArrayPool<Frame>.Shared.Rent(16);

            if (_count == _frames.Length)
            {
                var larger = ArrayPool<Frame>.Shared.Rent(checked(_count * 2));
                _frames.CopyTo(larger, 0);
                ArrayPool<Frame>.Shared.Return(_frames, clearArray: true);
                _frames = larger;
            }

            _frames[_count++] = frame;
            Maximum = Math.Max(Maximum, _count);
        }

        internal bool TryPop(out Frame frame)
        {
            if (_count == 0)
            {
                frame = default;
                return false;
            }

            frame = _frames![--_count];
            _frames[_count] = default;
            return true;
        }

        internal void Dispose()
        {
            if (_frames is { } frames)
                ArrayPool<Frame>.Shared.Return(frames, clearArray: _count > 0);
        }
    }
}
