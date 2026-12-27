using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Immutable;

using BuiltinFunctions = Pine.Core.Runtime.InternalExpression.BuiltinFunctions;

namespace Pine.Core.Internal;

public partial class PineValueInProcess
{
    internal sealed class ListFindPlan
    {
        internal StackInstruction.ListFindOptions Options { get; }

        private readonly ImmutableArray<int> _inputs;

        private readonly EvaluatePredicate? _predicate;

        private readonly int _keyCapture;

        private readonly int _itemField;

        internal ListFindPlan(StackInstruction.ListFindOptions options, ImmutableArray<int> inputs)
        {
            Options = options;
            _inputs = inputs;

            if (options.Predicate.EvalCount is not 0)
                throw new FormatException("List_Find predicates must be free of Eval nodes.");

            if (options.Predicate is
                Expression.Builtin
                { Function: nameof(BuiltinFunction.equal), Input: Expression.List { Items.Count: 2 } pair } &&
                (TryProjectedEquality(pair.Items[0], pair.Items[1], inputs.Length, out _itemField, out _keyCapture) ||
                TryProjectedEquality(pair.Items[1], pair.Items[0], inputs.Length, out _itemField, out _keyCapture)))
            {
                return;
            }

            _predicate = Prepare(options.Predicate);
        }

        // Stop at the first hit without wrapping inspected concrete items.
        internal PineValueInProcess? Find(
            ListTraversalSource source,
            int start,
            int step,
            int count,
            PineValueInProcess[] slots,
            out int tested)
        {
            var key = _predicate is null ? ReadCapture(slots, _inputs[_keyCapture]) : null;
            var evaluatedKey = key?._evaluated;
            tested = 0;

            if (source.DeferredItems is { } deferred)
            {
                for (var index = start; tested < count; index += step)
                {
                    var item = deferred[index];
                    ++tested;

                    var matches =
                        key is null
                        ?
                        Test(item, slots)
                        :
                        item._evaluated is { } concrete
                        ?
                        EqualProjected(concrete, key, evaluatedKey)
                        :
                        EqualForMembership(Project(item, _itemField), key);

                    if (matches)
                    {
                        return item;
                    }
                }

                return null;
            }

            while (tested < count)
            {
                var segment = source.Segment(start + tested * step, out var offset).Span;
                var length = Math.Min(count - tested, step > 0 ? segment.Length - offset : offset + 1);
                var index = offset;

                if (key is not null)
                {
                    for (var scanned = 0; scanned < length; ++scanned, index += step)
                    {
                        if (EqualProjected(segment[index], key, evaluatedKey))
                        {
                            tested += scanned + 1;
                            return Create(segment[index]);
                        }
                    }
                }
                else
                {
                    for (var scanned = 0; scanned < length; ++scanned, index += step)
                    {
                        var item = Create(segment[index]);

                        if (Test(item, slots))
                        {
                            tested += scanned + 1;
                            return item;
                        }
                    }
                }

                tested += length;
            }

            return null;
        }

        private bool EqualProjected(PineValue item, PineValueInProcess key, PineValue? evaluatedKey)
        {
            var projected = Project(item, _itemField);

            return
                evaluatedKey is null
                ?
                key.MatchesConstantWindow(0, projected, whole: true)
                :
                evaluatedKey.Equals(projected);
        }

        private bool Test(PineValueInProcess item, PineValueInProcess[] slots) =>
            AreEqual(_predicate!(new PredicateArguments(item, slots, _inputs)), PineKernelValues.TrueValue);

        private static bool TryProjectedEquality(
            Expression projected,
            Expression capture,
            int inputCount,
            out int field,
            out int key)
        {
            field = 0;

            return
                TryProjection(capture, out key, out var environment) &&
                environment is Expression.Environment &&
                0 < key && key < inputCount &&
                TryProjection(projected, out field, out var item) &&
                TryProjection(item, out var itemIndex, out environment) &&
                itemIndex is 0 && environment is Expression.Environment;
        }

        private static bool TryProjection(Expression expression, out int index, out Expression source)
        {
            index = 0;
            source = expression;

            if (expression is not Expression.Builtin { Function: nameof(BuiltinFunction.head) } head)
                return false;

            if (head.Input is not Expression.Builtin { Function: nameof(BuiltinFunction.skip) } skip)
            {
                source = head.Input;
                return true;
            }

            if (skip.Input is not Expression.List { Items.Count: 2 } arguments ||
                arguments.Items[0] is not Expression.Litral count ||
                BuiltinFunction.SignedIntegerFromValueRelaxed(count.Value) is not { } parsed || int.MaxValue < parsed)
            {
                return false;
            }

            source = arguments.Items[1];
            index = parsed.Sign < 0 ? 0 : (int)parsed;
            return true;
        }

        private readonly record struct PredicateArguments(
            PineValueInProcess Item,
            PineValueInProcess[] Slots,
            ImmutableArray<int> Inputs)
        {
            internal PineValueInProcess Read(int index) =>
                index is 0 ? Item : index < Inputs.Length ? ReadCapture(Slots, Inputs[index]) : EmptyList;

            internal PineValueInProcess Environment() =>
                Inputs.Length switch
                {
                    1 => CreateList1(Item),
                    2 => CreateList2(Item, Read(1)),

                    _ =>
                    CreateList(CollectItems())
                };

            private PineValueInProcess[] CollectItems()
            {
                var items = new PineValueInProcess[Inputs.Length];

                for (var index = 0; index < items.Length; ++index)
                    items[index] = Read(index);

                return items;
            }
        }

        private static PineValueInProcess ReadCapture(PineValueInProcess[] slots, int index) =>
            slots[index] ?? throw new InvalidOperationException($"Uninitialized List_Find capture slot {index}.");

        private delegate PineValueInProcess EvaluatePredicate(in PredicateArguments arguments);

        private static EvaluatePredicate Prepare(Expression expression)
        {
            if (TryProjection(expression, out var index, out var source))
            {
                if (source is Expression.Environment)
                    return (in args) => args.Read(index);

                var subject = Prepare(source);
                return (in args) => Project(subject(in args), index);
            }

            switch (expression)
            {
                case Expression.Eval:
                case Expression.Malformed:
                    throw new FormatException("List_Find predicates cannot contain Eval or malformed nodes.");

                case Expression.Environment:
                    return (in args) => args.Environment();

                case Expression.Litral literal:
                    var value = Create(literal.Value);
                    return (in _) => value;

                case Expression.Label label:
                    return Prepare(label.Tagged);

                case Expression.List list:
                    var items = new EvaluatePredicate[list.Items.Count];

                    for (var item = 0; item < items.Length; ++item)
                        items[item] = Prepare(list.Items[item]);

                    return (in args) => EvaluateList(items, in args);

                case Expression.Conditional conditional:
                    var condition = Prepare(conditional.Condition);
                    var ifTrue = Prepare(conditional.TrueBranch);
                    var ifFalse = Prepare(conditional.FalseBranch);

                    return
                        (in args) =>
                        AreEqual(condition(in args), PineKernelValues.TrueValue) ? ifTrue(in args) : ifFalse(in args);

                case Expression.Builtin builtin:
                    if (!BuiltinFunctions.TryFromName(builtin.Function, out _))
                        throw new FormatException($"Unknown Pine builtin in List_Find predicate: {builtin.Function}.");

                    if (builtin is
                        { Function: nameof(BuiltinFunction.equal), Input: Expression.List { Items.Count: 2 } pair })
                    {
                        var left = Prepare(pair.Items[0]);
                        var right = Prepare(pair.Items[1]);
                        return (in args) => CreateBool(EqualForMembership(left(in args), right(in args)));
                    }

                    var input = Prepare(builtin.Input);

                    return
                        (in args) =>
                        Create(BuiltinFunction.ApplyFunctionGeneric(builtin.Function, input(in args).Evaluate()));

                default:
                    throw new NotImplementedException(
                        nameof(Prepare) + " does not handle expression: " + expression.GetType().Name);
            }
        }

        private static PineValueInProcess EvaluateList(EvaluatePredicate[] items, in PredicateArguments args)
        {
            if (items.Length is 0)
                return EmptyList;

            if (items.Length is 1)
                return CreateList1(items[0](in args));

            if (items.Length is 2)
                return CreateList2(items[0](in args), items[1](in args));

            var values = new PineValueInProcess[items.Length];

            for (var index = 0; index < values.Length; ++index)
                values[index] = items[index](in args);

            return CreateList(values);
        }
    }
}
