using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using System.Collections.Generic;

using ScanSliceBody = Pine.Core.Runtime.InternalExpression.Expression.ScanSliceBody;
using PineExpression = Pine.Core.PineLanguage.Expression;

using static Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel.ResolvedExpressionFacts;

namespace Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel;

internal static class ScanLoops
{
    private const int MaxScanKeys = 128;

    internal abstract record Plan;

    internal sealed record OffsetScan(
        PineValue.ListValue Keys,
        int Step,
        bool WhileMatching,
        SequenceKind Kind,
        ResultKind Result = ResultKind.Offset) : Plan;

    internal enum SequenceKind
    {
        List,
        String,
        BoundedString,
        StringWithEndArgument
    }

    internal enum ResultKind
    {
        Offset,
        ReplayExit,
        Matched,
        Exhausted
    }

    internal static Plan? Recognize(
        FunctionId id,
        Function function,
        IReadOnlyDictionary<FunctionId, Function> functions)
    {
        if (function.Parameters.Count is 4)
            return LocationScanLoops.Recognize(id, function, functions);

        if (function.Parameters is [Pattern.VarPattern input, Pattern.VarPattern index, Pattern.VarPattern end])
        {
            return RecognizeString(id, function.Body, input.Binding, index.Binding, functions, end.Binding);
        }

        if (function.Parameters is not [Pattern.VarPattern source, Pattern.VarPattern offset])
            return null;

        if (function.Body is Expression.Conditional loop &&
            IsLocal(loop.Else, offset.Binding) &&
            loop.Condition is Expression.Conditional conjunction &&
            IsBool(conjunction.Else, false) &&
            Bounds(conjunction.Condition, source.Binding, offset.Binding, functions) is SequenceKind.List &&
            Step(loop.Then, id, source.Binding, offset.Binding) is { } listStep)
        {
            var inverted = NativeArguments(conjunction.Then, "Basics", "not");
            var whileMatching = inverted is not [_];
            var predicate = inverted is [var positive] ? positive : conjunction.Then;

            if (ListKeys(predicate, source.Binding, offset.Binding, functions) is { } keys)
                return new OffsetScan(keys, listStep, whileMatching, SequenceKind.List);
        }

        return RecognizeString(id, function.Body, source.Binding, offset.Binding, functions);
    }

    private static OffsetScan? RecognizeString(
        FunctionId id,
        Expression body,
        BindingId source,
        BindingId offset,
        IReadOnlyDictionary<FunctionId, Function> functions,
        BindingId? end = null)
    {
        var kind = SequenceKind.String;

        if (end is not null)
        {
            if (body is not Expression.Conditional range ||
                !IsLocal(range.Then, offset) ||
                !IsAtOrAfter(range.Condition, offset, end))
            {
                return null;
            }

            kind = SequenceKind.StringWithEndArgument;
            body = range.Else;
        }
        else if (body is Expression.Conditional bounded &&
            IsLocal(bounded.Else, offset) &&
            Bounds(bounded.Condition, source, offset, functions) is SequenceKind.BoundedString)
        {
            kind = SequenceKind.BoundedString;
            body = bounded.Then;
        }

        int? Advance(Expression expression) =>
            Step(expression, id, source, offset, end) is > 0 and <= int.MaxValue / 4 and var step
            ?
            step * 4
            :
            null;

        int? Width(Expression expression) => StringWindowWidth(expression, source, offset, functions);

        if (end is null &&
            body is Expression.Match { Branches.Count: > 1 and <= MaxScanKeys + 1 } direct &&
            direct.Branches[^1] is { Pattern: Pattern.AllPattern, Body: var stop } &&
            IsLocal(stop, offset) &&
            Width(direct.Value) is { } width &&
            Advance(direct.Branches[0].Body) is { } directStep)
        {
            var keys = new List<PineValue>();

            for (var index = 0; index < direct.Branches.Count - 1; index++)
            {
                if (direct.Branches[index] is not { Pattern: Pattern.StringPattern key, Body: var recur } ||
                    Advance(recur) != directStep ||
                    StringKey(key.Value, width) is not { } literal)
                {
                    return null;
                }

                keys.Add(literal);
            }

            return new(PineValue.List([.. keys]), directStep, WhileMatching: true, kind);
        }

        if (body is Expression.Conditional test &&
            IsLocal(test.Else, offset) &&
            Advance(test.Then) is { } predicateStep &&
            Call(test.Condition, functions) is
            {
                Args: [var argument],
                Function: { Parameters: [Pattern.VarPattern parameter], Body: Expression.Match membership }
            } &&
            Width(argument) is { } predicateWidth &&
            IsLocal(membership.Value, parameter.Binding) &&
            membership.Branches.Count is > 1 and <= MaxScanKeys + 1 &&
            membership.Branches[^1] is { Pattern: Pattern.AllPattern, Body: var miss } &&
            IsBool(miss, false) &&
            (end is null || predicateStep == 4 && predicateWidth == 4))
        {
            var keys = new List<PineValue>();

            for (var index = 0; index < membership.Branches.Count - 1; index++)
            {
                if (membership.Branches[index] is not { Pattern: Pattern.StringPattern key, Body: var hit } ||
                    !IsBool(hit, true) ||
                    StringKey(key.Value, predicateWidth) is not { } literal)
                {
                    return null;
                }

                keys.Add(literal);
            }

            return new(PineValue.List([.. keys]), predicateStep, WhileMatching: true, kind);
        }

        if (end is not null)
            return null;

        var stopKeys = new List<PineValue>();
        var stopsAtEnd = kind is SequenceKind.BoundedString;
        var replayExit = false;
        var uniformBooleanHit = true;
        bool? hitBoolean = null;
        bool? endBoolean = null;
        var next = body;

        // Follow just the continuing edge. The stopping edges are evaluated once at the offset found by the scan.
        for (var decisions = 0; decisions < MaxScanKeys; decisions++)
        {
            if (next is Expression.Match { Branches.Count: > 1 and <= MaxScanKeys + 1 } match &&
                Width(match.Value) is { } matchWidth &&
                match.Branches[^1] is { Pattern: Pattern.AllPattern, Body: var fallback })
            {
                for (var index = 0; index < match.Branches.Count - 1; index++)
                {
                    if (match.Branches[index] is not { Pattern: Pattern.StringPattern key, Body: var exit } ||
                        !AddStop(StringEncoding.BlobValueFromString(key.Value), matchWidth, exit))
                    {
                        return null;
                    }
                }

                next = fallback;
            }
            else if (next is Expression.Conditional conditional &&
                (BuiltinArguments(conditional.Condition, "equal") ??
                NativeArguments(conditional.Condition, "Basics", "eq")) is
                [var left, var right] &&
                (ConstantWindow(left, right) ?? ConstantWindow(right, left)) is { } equality &&
                AddStop(equality.Key, equality.Width, conditional.Then))
            {
                next = conditional.Else;
            }
            else
            {
                break;
            }
        }

        var resultKind =
            !replayExit
            ?
            ResultKind.Offset
            :
            uniformBooleanHit && hitBoolean is { } valueOnHit && endBoolean == !valueOnHit
            ?
            (valueOnHit ? ResultKind.Matched : ResultKind.Exhausted)
            :
            ResultKind.ReplayExit;

        return
            stopsAtEnd && stopKeys.Count > 0 && Advance(next) is { } untilStep
            ?
            new(PineValue.List([.. stopKeys]), untilStep, WhileMatching: false, kind, resultKind)
            :
            null;

        bool AddStop(PineValue.BlobValue key, int keyWidth, Expression exit)
        {
            if (Advance(exit) is not null)
                return false;

            replayExit |= !IsLocal(exit, offset);

            bool? boolean = IsBool(exit, true) ? true : IsBool(exit, false) ? false : null;

            if (key.Bytes.Length is 0)
            {
                if (!stopsAtEnd)
                    endBoolean = boolean;

                stopsAtEnd = true;
                return true;
            }

            if (stopKeys.Count >= MaxScanKeys || key.Bytes.Length != keyWidth)
                return false;

            stopKeys.Add(key);
            hitBoolean ??= boolean;
            uniformBooleanHit &= boolean is not null && hitBoolean == boolean;
            return true;
        }

        (PineValue.BlobValue Key, int Width)? ConstantWindow(Expression expression, Expression literal) =>
            Width(expression) is { } count &&
            literal is Expression.Literal { Value: PineValue.ListValue value } &&
            value.Items.Span is [var marker, var tag, PineValue.BlobValue text] &&
            marker == ElmValue.ElmChoiceTypeTagNameAsValue &&
            tag == ElmValue.ElmStringTypeTagNameAsValue
            ?
            (text, count)
            :
            null;
    }

    private static PineValue.BlobValue? StringKey(string value, int width)
    {
        var blob = StringEncoding.BlobValueFromString(value);
        return blob.Bytes.Length == width ? blob : null;
    }

    private static bool IsAtOrAfter(Expression expression, BindingId offset, BindingId end) =>
        BuiltinArguments(expression, "int_is_sorted_asc") is [var limit, var index] &&
        IsLocal(limit, end) && IsLocal(index, offset) ||
        NativeArguments(expression, "Basics", "ge") is [var current, var bound] &&
        IsLocal(current, offset) && IsLocal(bound, end);

    internal static int? StringWindowWidth(
        Expression expression, BindingId source, BindingId offset, IReadOnlyDictionary<FunctionId, Function> functions) =>
        Call(expression, functions) is { Args: [var width, var suffix] } take &&
        WindowWidth(width) is { } keyWidth &&
        IsStringWindow(take.Function, "take") &&
        Call(suffix, functions) is { Args: [var start, var text] } drop &&
        IsLocal(start, offset) && IsLocal(text, source) &&
        IsStringWindow(drop.Function, "skip")
        ?
        keyWidth
        :
        null;

    internal static PineExpression Emit(Plan plan, PineExpression fallback) =>
        plan switch
        {
            OffsetScan offset => EmitOffsetScan(offset, fallback),
            LocationScanLoops.LocationScan location => LocationScanLoops.Emit(location),

            _ =>
            throw new System.NotImplementedException(
                nameof(Emit) + " does not handle scan plan variant: " + plan.GetType().Name)
        };

    private static PineExpression EmitOffsetScan(OffsetScan plan, PineExpression fallback)
    {
        var source = BuiltinHelpers.BuildPathToParameter(0);
        var offset = BuiltinHelpers.BuildPathToParameter(1);
        var zero = Integer(0);
        var sequence = source;
        var start = offset;
        var isString = plan.Kind is not SequenceKind.List;

        if (isString)
        {
            sequence = BuiltinHelpers.ApplyBuiltinHead(BuiltinHelpers.ApplyBuiltinSkip(2, source));
            start = Kernel("int_mul", offset, Integer(4));
        }

        var end = plan.Kind is SequenceKind.StringWithEndArgument ? BuiltinHelpers.BuildPathToParameter(2) : null;
        var scanSequence = end is null ? sequence : Kernel("take", Kernel("int_mul", end, Integer(4)), sequence);
        var scanBody = plan.WhileMatching ? ScanSliceBody.While : ScanSliceBody.Until;
        var scan = scanBody.CallWith(scanSequence, start, Integer(plan.Step), PineExpression.LitralInst(plan.Keys));
        var nonnegative = Kernel("int_is_sorted_asc", zero, offset);
        var length = Unary("length", sequence);

        var result =
            plan.Result switch
            {
                ResultKind.Matched =>
                Kernel("int_is_sorted_asc", Kernel("int_add", scan, Integer(1)), length),

                ResultKind.Exhausted =>
                Kernel("int_is_sorted_asc", length, scan),

                ResultKind.Offset or ResultKind.ReplayExit =>
                isString ? CanonicalCodePointOffset(scan) : scan,

                _ =>
                throw new System.ArgumentOutOfRangeException(nameof(plan))
            };

        var kind =
            Kernel(
                "equal",
                Kernel("take", zero, sequence),
                PineExpression.LitralInst(isString ? PineValue.EmptyBlob : PineValue.EmptyList));

        var valid =
            plan.Kind is SequenceKind.BoundedString
            ?
            PineExpression.ConditionalInst(
                kind,
                falseBranch: PineExpression.LitralInst(PineKernelValues.FalseValue),
                trueBranch: Kernel("equal", length, Kernel("int_mul", BytesToCodePoints(length), Integer(4))))
            :
            kind;

        if (end is not null)
        {
            valid =
                PineExpression.ConditionalInst(
                    valid,
                    falseBranch: PineExpression.LitralInst(PineKernelValues.FalseValue),
                    trueBranch: Kernel("int_is_sorted_asc", end, end));
        }

        var check =
            PineExpression.ConditionalInst(
                nonnegative,
                falseBranch: PineExpression.LitralInst(PineKernelValues.FalseValue),
                trueBranch: valid);

        if (plan.Result is not ResultKind.ReplayExit)
            return PineExpression.ConditionalInst(check, falseBranch: fallback, trueBranch: result);

        return
            new PineExpression.Eval(
                PineExpression.LitralInst(ExpressionEncoding.EncodeExpressionAsValue(fallback)),
                PineExpression.ListInst(
                    [
                    BuiltinHelpers.ApplyBuiltinHead(PineExpression.EnvironmentInstance),
                    source,
                    PineExpression.ConditionalInst(check, falseBranch: offset, trueBranch: result)
                    ]));
    }

    private static SequenceKind? Bounds(
        Expression condition,
        BindingId source,
        BindingId offset,
        IReadOnlyDictionary<FunctionId, Function> functions)
    {
        Expression limit;

        if (BuiltinArguments(condition, "int_is_sorted_asc") is [var next, var sortedLimit] &&
            Addition(next, offset) == 1)
        {
            limit = sortedLimit;
        }
        else if (NativeArguments(condition, "Basics", "lt") is [var current, var comparedLimit] && IsLocal(current, offset))
            limit = comparedLimit;

        else
            return null;

        if (BuiltinInput(limit, "length") is { } input && IsLocal(input, source))
            return SequenceKind.List;

        if (Call(limit, functions) is not { Args: [var argument] } call || !IsLocal(argument, source))
            return null;

        var function = call.Function;

        if (function.Parameters is [Pattern.VarPattern list] &&
            BuiltinInput(function.Body, "length") is { } counted && IsLocal(counted, list.Binding))
        {
            return SequenceKind.List;
        }

        if (function.Parameters is
            [Pattern.NamedPattern { Name.DeclName: "String", Arguments: [Pattern.VarPattern characters] }] &&
            BuiltinArguments(function.Body, "concat") is [var sign, var magnitude] &&
            BuiltinArguments(sign, "take") is [var signWidth, var positive] &&
            IsInteger(signWidth, 1) && IsInteger(positive, 0) &&
            BuiltinArguments(magnitude, "bit_shift_right") is [var shift, var bytes] && IsInteger(shift, 2) &&
            BuiltinArguments(bytes, "skip") is [var skip, var fullLength] && IsInteger(skip, 1) &&
            BuiltinInput(fullLength, "length") is { } chars && IsLocal(chars, characters.Binding))
        {
            return SequenceKind.BoundedString;
        }

        return null;
    }

    private static bool IsStringWindow(Function function, string builtin) =>
        function.Parameters is
        [
            Pattern.VarPattern count,
            Pattern.NamedPattern { Name.DeclName: "String", Arguments: [Pattern.VarPattern chars] } input
        ] &&
        function.Body is
        Expression.Application
        {
            Function: Expression.ReferenceExpression { Reference: Reference.Constructor constructor },
            Arguments: [var output]
        } &&
        constructor.Name.Equals(input.Name) &&
        BuiltinArguments(output, builtin) is [var width, var source] &&
        IsLocal(source, chars.Binding) &&
        BuiltinArguments(width, "int_mul") is [var a, var b] &&
        (IsLocal(a, count.Binding) && IsInteger(b, 4) || IsLocal(b, count.Binding) && IsInteger(a, 4));

    private static PineValue.ListValue? ListKeys(
        Expression predicate,
        BindingId source,
        BindingId offset,
        IReadOnlyDictionary<FunctionId, Function> functions)
    {
        if (Call(predicate, functions) is not { Args: [var items, var start] } call ||
            !IsLocal(items, source) || !IsLocal(start, offset) ||
            call.Function.Parameters is not [Pattern.VarPattern list, Pattern.VarPattern index] ||
            call.Function.Body is not Expression.Match { Branches.Count: > 1 } match ||
            !IsListSuffix(match.Value, index.Binding, list.Binding, functions) ||
            match.Branches[^1] is not { Pattern: Pattern.AllPattern, Body: var miss } || !IsBool(miss, false))
        {
            return null;
        }

        var keys = new List<PineValue>();

        for (var i = 0; i < match.Branches.Count - 1; i++)
        {
            var branch = match.Branches[i];

            if (!IsBool(branch.Body, true))
                return null;

            var pattern = branch.Pattern;
            var prefix = new List<PineValue>();

            while (pattern is Pattern.UnConsPattern cons)
            {
                if (cons.Head is not Pattern.IntPattern integer)
                    return null;

                prefix.Add(integer.ValueAsPineValue);
                pattern = cons.Tail;
            }

            if (prefix.Count is 0 || pattern is not Pattern.AllPattern)
                return null;

            keys.Add(PineValue.List([.. prefix]));
        }

        return PineValue.List([.. keys]);
    }

    private static bool IsListSuffix(
        Expression expression,
        BindingId index,
        BindingId list,
        IReadOnlyDictionary<FunctionId, Function> functions) =>
        BuiltinArguments(expression, "skip") is [var offset, var items] && IsLocal(offset, index) &&
        IsLocal(items, list) ||
        Call(expression, functions) is { Args: [var start, var sequence] } call &&
        IsLocal(start, index) && IsLocal(sequence, list) &&
        call.Function.Parameters is [Pattern.VarPattern count, Pattern.VarPattern source] &&
        BuiltinArguments(call.Function.Body, "skip") is [var skipped, var input] &&
        IsLocal(skipped, count.Binding) && IsLocal(input, source.Binding);

    private static int? Step(
        Expression expression,
        FunctionId id,
        BindingId source,
        BindingId offset,
        BindingId? end = null)
    {
        if (expression is
            not Expression.Application
            {
                Function: Expression.ReferenceExpression { Reference: Reference.Function function },
                Arguments: var arguments
            } ||
            function.Id != id ||
            arguments.Count != (end is null ? 2 : 3) ||
            !IsLocal(arguments[0], source) ||
            end is not null && !IsLocal(arguments[2], end))
        {
            return null;
        }

        return Addition(arguments[1], offset);
    }

    private static int? Addition(Expression expression, BindingId offset) =>
        (BuiltinArguments(expression, "int_add") ?? NativeArguments(expression, "Basics", "add")) is [var a, var b]
        ?
        IsLocal(a, offset) ? PositiveInt(b) : IsLocal(b, offset) ? PositiveInt(a) : null
        :
        null;

    private static int? WindowWidth(Expression expression) =>
        PositiveInt(expression) is { } count && count <= int.MaxValue / 4 ? count * 4 : null;

    internal static int? PositiveInt(Expression expression) =>
        expression is Expression.Literal literal &&
        IntegerEncoding.ParseSignedIntegerStrict(literal.Value).IsOkOrNullable() is { } value &&
        value > 0 && value <= int.MaxValue
        ?
        (int)value
        :
        null;

    private static (Function Function, ValueList<Expression> Args)? Call(
        Expression expression, IReadOnlyDictionary<FunctionId, Function> functions) =>
        expression is
        Expression.Application { Function: Expression.ReferenceExpression { Reference: Reference.Function call } } application &&
        functions.TryGetValue(call.Id, out var function) && function.Parameters.Count == application.Arguments.Count
        ?
        (function, application.Arguments)
        :
        null;

    internal static PineExpression CanonicalCodePointOffset(PineExpression bytes) =>
        // Shifting a magnitude preserves its byte width; arithmetic strips the leading zeroes.
        Kernel("int_add", BytesToCodePoints(bytes), Integer(0));

    private static PineExpression BytesToCodePoints(PineExpression bytes) =>
        Kernel(
            "concat",
            Kernel("take", Integer(1), Integer(0)),
            Kernel("bit_shift_right", Integer(2), Kernel("skip", Integer(1), bytes)));

    internal static PineExpression Integer(int value) =>
        PineExpression.LitralInst(IntegerEncoding.EncodeSignedInteger(value));

    private static PineExpression Unary(string name, PineExpression argument) =>
        PineExpression.BuiltinInst(name, argument);

    internal static PineExpression Kernel(string name, params PineExpression[] arguments) =>
        Unary(name, PineExpression.ListInst(arguments));
}
