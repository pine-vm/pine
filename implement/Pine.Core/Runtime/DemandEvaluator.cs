using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using Pine.Core.Runtime.InternalExpression;
using System;
using System.Collections.Generic;
using System.Numerics;
using System.Threading;

using Expression = Pine.Core.PineLanguage.Expression;
using Kernel = Pine.Core.PineLanguage.BuiltinFunction;
using Builtin = Pine.Core.Runtime.InternalExpression.BuiltinFunction;
using VM = Pine.Core.Runtime.IntermediateVM.PineVM;

namespace Pine.Core.Runtime;

/// <summary>Evaluates canonical Pine with a stack-safe driver and local failed values.</summary>
internal sealed class DemandEvaluator(
    VM.EvaluationConfig config,
    CancellationToken cancellationToken,
    DirectInterpreterCounters? counters = null,
    IDictionary<DirectInterpreter.EvalCacheEntryKey, PineValue>? cache = null,
    bool eager = false,
    IInvocationCacheAccess? invocationCache = null,
    InvocationCacheConfiguration? invocationCacheConfiguration = null)
{
    private readonly DirectInterpreterCounters _counters = counters ?? new();

    private readonly InvocationCacheConfiguration _cacheConfiguration =
        invocationCacheConfiguration ?? InvocationCacheConfiguration.Default;

    private long _invocations;

    private long _tailInvocations;

    private long _lastCacheEntryExpressionCount;

    private long _lastCacheEntryEvalCount;

    public EvalWorkCounters Counters =>
        _counters.Snapshot() with { InvocationCount = _invocations, LoopIterationCount = _tailInvocations };

    // A reduced cell holds either a concrete value or a list spine. List items remain suspended.
    private sealed class Cell
    {
        public PineValue? Value;

        public PineValueInProcess? FailedValue;

        public ListSpine? Items;

        public Cell? Forward;

        public Func<Cell, IEnumerable<Cell>>? Reduce;

        public Dictionary<DirectInterpreter.EvalCacheEntryKey, (long ExpressionCount, long InvocationCount)>? CacheKeys;

        public static Cell Of(PineValue value) => new() { Value = value };

        public static Cell Delay(Func<Cell, IEnumerable<Cell>> reduce) => new() { Reduce = reduce };

        public Cell Resolve()
        {
            var result = this;

            while (result.Forward is { } next)
                result = next;

            if (result != this)
                Forward = result;

            return result;
        }

        public Cell Observe()
        {
            var reduced = Resolve();

            if (reduced.FailedValue is { } failure)
                throw new Failed(failure);

            return reduced;
        }

        // A negative count denotes a blob, not an empty list.
        public int ListCount => Items?.Count ?? (Value is PineValue.ListValue list ? list.Items.Length : -1);

        public ListSpine Spine => Items ?? new ListSpine(((PineValue.ListValue)Value!).Items, default);

        public Cell Item(int index) => Spine.Item(index);
    }

    private readonly record struct ListSpine(ReadOnlyMemory<PineValue> Concrete, ReadOnlyMemory<Cell> Suspended)
    {
        public ListSpine(Cell[] items) : this(default, items) { }

        public int Count => Concrete.Length + Suspended.Length;

        public Cell Item(int index) => Concrete.IsEmpty ? Suspended.Span[index] : Cell.Of(Concrete.Span[index]);

        public ListSpine Slice(int start, int count) =>
            Concrete.IsEmpty
            ?
            new(default, Suspended.Slice(start, count))
            :
            new(Concrete.Slice(start, count), default);
    }

    private readonly record struct Code(Expression? Syntax, Cell? Encoded)
    {
        public Code(Expression syntax) : this(syntax, null) { }

        public Code(Cell encoded) : this(null, encoded) { }
    }

    private sealed class Stopped(EvaluationErrorReason reason) : Exception
    {
        public EvaluationErrorReason Reason { get; } = reason;
    }

    private sealed class Failed(PineValueInProcess value) : Exception
    {
        public PineValueInProcess Value { get; } = value;
    }

    public Result<EvaluationErrorReason, PineValue> Evaluate(Expression expression, PineValue environment)
    {
        try
        {
            CheckCancellation();
            _counters.InvocationCount++;
            var root = Materialized(Suspend(new Code(expression), Cell.Of(environment)));
            Force(root);
            var result = root.Resolve();
            return result.FailedValue?.Failure is { } failure ? failure : result.Value!;
        }
        catch (Stopped stop)
        {
            return stop.Reason;
        }
    }

    private void CheckCancellation()
    {
        if (cancellationToken.IsCancellationRequested)
            throw new Stopped(new EvaluationErrorReason.CancellationRequested());
    }

    private static void CheckQuota(long count, int? limit, EvaluationQuotaKind kind)
    {
        if (limit is { } maximum && count > maximum)
            throw new Stopped(new EvaluationErrorReason.QuotaExhausted(kind, maximum));
    }

    private void CountInvocation(bool tail)
    {
        CheckQuota(++_invocations, config.InvocationCountLimit, EvaluationQuotaKind.InvocationCount);

        if (tail)
            CheckQuota(++_tailInvocations, config.LoopIterationCountLimit, EvaluationQuotaKind.LoopIterationCount);
    }

    // Iterator frames yield their dependencies to a single explicit driver, rather than recursing
    // on the CLR stack. Tail steps in Eval do not retain iterator frames.
    private void Force(Cell root)
    {
        var pending = new Stack<(Cell Target, IEnumerator<Cell> Work)>();
        var next = root;

        try
        {
            while (true)
            {
                CheckCancellation();
                next = next.Resolve();

                if (next.Reduce is { } reduce)
                {
                    CheckQuota(pending.Count + 1, config.StackDepthLimit, EvaluationQuotaKind.StackDepth);
                    pending.Push((next, reduce(next).GetEnumerator()));
                }

                while (pending.TryPeek(out var frame))
                {
                    try
                    {
                        if (frame.Work.MoveNext())
                        {
                            next = frame.Work.Current;
                            break;
                        }
                    }
                    catch (Failed failed)
                    {
                        frame.Target.Value = null;
                        frame.Target.FailedValue = failed.Value;
                    }

                    pending.Pop().Work.Dispose();
                    frame.Target.Reduce = null;
                    var reduced = frame.Target.Resolve();
                    CacheResult(frame.Target, reduced.Value);

                    if (reduced.Reduce is not null)
                    {
                        next = reduced;
                        break;
                    }

                    if (pending.Count is 0)
                        return;
                }

                if (pending.Count is 0 && next.Reduce is null)
                    return;
            }
        }
        finally
        {
            while (pending.TryPop(out var frame))
                frame.Work.Dispose();
        }
    }

    private Cell Suspend(Code code, Cell environment) =>
        Cell.Delay(target => Eval(target, code, environment));

    private IEnumerable<Cell> Eval(Cell target, Code code, Cell environment)
    {
        var tail = false;

        while (true)
        {
            CheckCancellation();
            _counters.ExpressionCount++;

            Code Child(int index) => new(code.Encoded!.Resolve().Item(index));

            Code condition;
            Code trueBranch;
            Code falseBranch;
            Code encoded;
            Code innerEnvironment;

            if (code.Syntax is { } syntax)
            {
                switch (syntax)
                {
                    case Expression.Litral literal:
                        _counters.LiteralCount++;
                        target.Value = literal.Value;
                        yield break;

                    case Expression.Environment:
                        _counters.EnvironmentCount++;
                        target.Forward = environment;
                        yield break;

                    case Expression.List list:
                        _counters.ListCount++;
                        _counters.BuildListItemCount += list.Items.Count;
                        var items = new Cell[list.Items.Count];

                        for (var index = 0; index < list.Items.Count; index++)
                        {
                            items[index] = Suspend(new Code(list.Items[index]), environment);

                            if (eager)
                                yield return items[index];
                        }

                        target.Items = new ListSpine(items);
                        yield break;

                    case Expression.Label label:
                        code = new Code(label.Tagged);
                        continue;

                    case Expression.Builtin builtin:
                        target.Forward =
                            BuiltinApplication(
                                BuiltinFunctions.FromName(builtin.Function),
                                Suspend(new Code(builtin.Input), environment));

                        yield break;

                    case Expression.Conditional conditional:
                        condition = new Code(conditional.Condition);
                        trueBranch = new Code(conditional.TrueBranch);
                        falseBranch = new Code(conditional.FalseBranch);
                        goto Conditional;

                    case Expression.Eval eval:
                        encoded = new Code(eval.Encoded);
                        innerEnvironment = new Code(eval.Environment);
                        goto Invoke;

                    default:
                        throw new NotImplementedException(
                            nameof(Eval) + " does not handle expression variant: " + syntax.GetType().Name);
                }
            }

            var node = code.Encoded!;
            yield return node;
            node = node.Observe();

            if (node.ListCount < 1)
                throw Malformed("Expected a nonempty expression list.", node);

            var tag = node.Item(0);
            yield return tag;

            var header =
                ExpressionValueEncoding.ReadHeader(tag.Observe().Value ?? PineValue.EmptyList, node.ListCount - 1);

            if (header.IsErr)
                throw Malformed(header.Error, node);

            switch (header.Value)
            {
                case ExpressionValueEncoding.Kind.Literal:
                    _counters.LiteralCount++;
                    target.Forward = node.Item(1);
                    yield break;

                case ExpressionValueEncoding.Kind.Environment:
                    _counters.EnvironmentCount++;
                    target.Forward = environment;
                    yield break;

                case ExpressionValueEncoding.Kind.List:
                    _counters.ListCount++;
                    _counters.BuildListItemCount += node.ListCount - 1;
                    var children = new Cell[node.ListCount - 1];

                    for (var index = 0; index < children.Length; index++)
                    {
                        children[index] = Suspend(Child(index + 1), environment);

                        if (eager)
                            yield return children[index];
                    }

                    target.Items = new ListSpine(children);
                    yield break;

                case ExpressionValueEncoding.Kind.Label:
                    code = Child(2);
                    continue;

                case ExpressionValueEncoding.Kind.Builtin:
                    var name = node.Item(1);
                    yield return name;

                    if (name.Observe().Value is not { } nameValue ||
                        !ExpressionValueEncoding.TryParseBuiltinName(nameValue, out var function))
                    {
                        throw Malformed("Unknown Pine builtin function or noncanonical name.", node);
                    }

                    target.Forward = BuiltinApplication(function, Suspend(Child(2), environment));
                    yield break;

                case ExpressionValueEncoding.Kind.Conditional:
                    condition = Child(1);
                    falseBranch = Child(2);
                    trueBranch = Child(3);
                    goto Conditional;

                case ExpressionValueEncoding.Kind.Eval:
                    encoded = Child(1);
                    innerEnvironment = Child(2);
                    goto Invoke;

                default:
                    throw new NotImplementedException(nameof(Eval) + " does not handle encoded node: " + header.Value);
            }

Conditional:
            _counters.ConditionalCount++;

            var predicate = Suspend(condition, environment);
            yield return predicate;
            code = PineKernelValues.TrueValue.Equals(predicate.Observe().Value) ? trueBranch : falseBranch;
            continue;

Invoke:
            _counters.EvalCount++;

            var encodedValue = Suspend(encoded, environment);
            yield return encodedValue;
            CountInvocation(tail);
            tail = true;

            var previousEnvironment = environment;

            environment =
                innerEnvironment.Syntax is Expression.Environment ||
                innerEnvironment.Encoded?.Resolve().Value is { } encodedEnv &&
                ExpressionValueEncoding.IsEncodedEnvironment(encodedEnv)
                ?
                environment
                :
                Suspend(innerEnvironment, environment);

            if (eager)
                yield return environment;

            if (cache is not null || invocationCache is not null)
            {
                var knownEnvironment =
                    innerEnvironment.Syntax switch
                    {
                        Expression.Litral literal => literal.Value,
                        Expression.List list when list.Items.Count is 0 => PineValue.EmptyList,
                        Expression.Environment => previousEnvironment.Resolve().Value,

                        Expression.List or Expression.Builtin or Expression.Conditional or Expression.Eval or Expression.Label or null =>
                        environment.Resolve().Value,

                        _ =>
                        throw new NotImplementedException(
                            nameof(Eval) + " does not handle expression variant: " +
                            innerEnvironment.Syntax.GetType().Name)
                    };

                if (encodedValue.Resolve().Value is { } knownCode && knownEnvironment is { } concreteEnvironment)
                {
                    var key = new DirectInterpreter.EvalCacheEntryKey(knownCode, concreteEnvironment);

                    if (cache?.TryGetValue(key, out var cached) is true ||
                        invocationCache?.MayContainExpression(knownCode) is true &&
                        invocationCache.TryGet(InvocationKey(key), out cached))
                    {
                        target.Value = cached;
                        yield break;
                    }

                    if (cache is not null || invocationCache?.ShouldAdmitExpression(knownCode) is true)
                        (target.CacheKeys ??= []).TryAdd(key, (_counters.ExpressionCount, _invocations));
                }
            }

            code = new Code(encodedValue);
        }
    }

    private void CacheResult(Cell cell, PineValue? value)
    {
        if (value is null || cell.CacheKeys is not { } keys)
            return;

        foreach (var (key, begin) in keys)
        {
            if (cache is not null)
                cache[key] = value;

            else if (invocationCache is not null &&
                (_cacheConfiguration.AlwaysCacheExpressions.Contains(key.ExprValue) ||
                _cacheConfiguration.ShouldOfferEntry(
                    _counters.ExpressionCount - begin.ExpressionCount,
                    _invocations - begin.InvocationCount,
                    _counters.ExpressionCount - _lastCacheEntryExpressionCount,
                    _counters.EvalCount - _lastCacheEntryEvalCount)) &&
                invocationCache.TryAdd(InvocationKey(key), value))
            {
                _lastCacheEntryExpressionCount = _counters.ExpressionCount;
                _lastCacheEntryEvalCount = _counters.EvalCount;
            }
        }

        cell.CacheKeys = null;
    }

    private static EvalCacheEntryKey InvocationKey(DirectInterpreter.EvalCacheEntryKey key) =>
        new(key.ExprValue, StackFrameInput.GenericFromEnvironmentValue(key.EnvValue));

    private static Failed Malformed(string description, Cell node) =>
        new(PineValueInProcess.CreateFailure(new(description, node.Value, EnvironmentValue: null)));

    private Cell BuiltinApplication(Builtin function, Cell input) =>
        Cell.Delay(target => ApplyBuiltin(target, function, input));

    private IEnumerable<Cell> ApplyBuiltin(Cell target, Builtin function, Cell input)
    {
        _counters.BuiltinCount++;
        yield return input;
        input = input.Observe();

        if (input.Value is { } concrete)
        {
            target.Value = Kernel.ApplyFunctionGeneric(BuiltinFunctions.ToName(function), concrete);
            yield break;
        }

        var count = input.ListCount;
        target.Value = PineValue.EmptyList;

        switch (function)
        {
            case Builtin.Head:
                if (count > 0)
                    target.Forward = input.Item(0);

                yield break;

            case Builtin.Length:
                target.Value = IntegerEncoding.EncodeSignedInteger(count);
                yield break;

            case Builtin.Reverse:
                var reversed = new Cell[count];
                target.Value = null;

                for (var index = 0; index < count; index++)
                    reversed[index] = input.Item(count - 1 - index);

                target.Items = new ListSpine(reversed);
                yield break;

            case Builtin.Take:
            case Builtin.Skip:
            case Builtin.BitShiftLeft:
            case Builtin.BitShiftRight:
                if (count is not 2)
                    yield break;

                var amount = input.Item(0);
                yield return amount;

                if (amount.Observe().Value is not PineValue.BlobValue amountValue ||
                    Kernel.SignedIntegerFromValueRelaxed(amountValue) is not { } integer)
                {
                    yield break;
                }

                var sequence = input.Item(1);
                yield return sequence;
                sequence = sequence.Observe();

                if (function is Builtin.Take or Builtin.Skip && sequence.ListCount >= 0)
                {
                    var limit = (int)BigInteger.Clamp(integer, 0, sequence.ListCount);
                    var start = function is Builtin.Skip ? limit : 0;
                    var end = function is Builtin.Take ? limit : sequence.ListCount;
                    target.Value = null;
                    target.Items = sequence.Spine.Slice(start, end - start);
                }
                else if (sequence.Value is { } sequenceValue)
                {
                    target.Value =
                        Kernel.ApplyFunctionGeneric(
                            BuiltinFunctions.ToName(function),
                            PineValue.List([amountValue, sequenceValue]));
                }

                yield break;

            case Builtin.Equal:
                for (var index = 1; index < count; index++)
                {
                    var equal = Cell.Delay(output => Compare(output, input.Item(0), input.Item(index)));
                    yield return equal;

                    if (PineKernelValues.FalseValue.Equals(equal.Observe().Value))
                    {
                        target.Value = PineKernelValues.FalseValue;
                        yield break;
                    }
                }

                target.Value = PineKernelValues.TrueValue;
                yield break;

            case Builtin.Concat:
                var list = new List<Cell>();
                var blobs = new List<PineValue>();

                for (var index = 0; index < count; index++)
                {
                    var part = input.Item(index);
                    yield return part;
                    part = part.Observe();

                    if (part.ListCount is 0)
                        continue;

                    if (part.ListCount > 0)
                    {
                        if (blobs.Count > 0)
                            yield break;

                        for (var item = 0; item < part.ListCount; item++)
                            list.Add(part.Item(item));
                    }
                    else
                    {
                        if (list.Count > 0)
                            yield break;

                        blobs.Add(part.Value!);
                    }
                }

                if (blobs.Count > 0)
                    target.Value = Kernel.concat(PineValue.List([.. blobs]));

                else
                {
                    target.Value = null;
                    target.Items = new ListSpine([.. list]);
                }

                yield break;

            case Builtin.Negate:
            case Builtin.BitNot:
                yield break;

            case Builtin.IntAdd:
            case Builtin.IntMul:
            case Builtin.IntIsSortedAsc:
            case Builtin.BitAnd:
            case Builtin.BitOr:
            case Builtin.BitXor:
                var values = new PineValue[count];
                BigInteger? previous = null;

                for (var index = 0; index < count; index++)
                {
                    var item = input.Item(index);
                    yield return item;

                    if (item.Observe().Value is not PineValue.BlobValue blob)
                        yield break;

                    if (function is Builtin.IntAdd or Builtin.IntMul or Builtin.IntIsSortedAsc)
                    {
                        if (Kernel.SignedIntegerFromValueRelaxed(blob) is not { } number)
                            yield break;

                        if (function is Builtin.IntIsSortedAsc && number < previous)
                        {
                            target.Value = PineKernelValues.FalseValue;
                            yield break;
                        }

                        previous = number;
                    }

                    values[index] = blob;
                }

                target.Value = Kernel.ApplyFunctionGeneric(BuiltinFunctions.ToName(function), PineValue.List(values));
                yield break;

            default:
                throw new NotImplementedException(nameof(ApplyBuiltin) + " does not handle builtin: " + function);
        }
    }

    private static IEnumerable<Cell> Compare(Cell target, Cell left, Cell right)
    {
        yield return left;
        yield return right;
        left = left.Observe();
        right = right.Observe();
        target.Value = PineKernelValues.FalseValue;

        if (left.Value is { } leftValue && right.Value is { } rightValue)
        {
            target.Value = Kernel.ValueFromBool(leftValue.Equals(rightValue));
            yield break;
        }

        if (left.ListCount != right.ListCount)
            yield break;

        for (var index = 0; index < left.ListCount; index++)
        {
            var children = Cell.Delay(output => Compare(output, left.Item(index), right.Item(index)));
            yield return children;

            if (PineKernelValues.FalseValue.Equals(children.Observe().Value))
                yield break;
        }

        target.Value = PineKernelValues.TrueValue;
    }

    private Cell Materialized(Cell cell) => Cell.Delay(target => Materialize(target, cell));

    private IEnumerable<Cell> Materialize(Cell target, Cell original)
    {
        yield return original;
        var cell = original.Observe();

        if (cell.Value is null)
        {
            var items = new PineValue[cell.ListCount];

            for (var index = 0; index < items.Length; index++)
            {
                var item = Materialized(cell.Item(index));
                yield return item;
                items[index] = item.Observe().Value!;
            }

            cell.Value = PineValue.List(items);
            cell.Items = null;
        }

        CacheResult(original, cell.Value);
        target.Value = cell.Value;
    }
}
