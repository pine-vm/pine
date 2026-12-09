using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.ElmCompilerInDotnet.PrecompiledLeaves;
using Pine.Core.Internal;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;
using System.Numerics;

namespace Pine.Core.Elm.Syntax.Interpreter;

public partial class ElmSyntaxInterpreter
{
    private static readonly PineValueInProcess s_emptyListPair =
        PineValueInProcess.CreateList([PineValueInProcess.EmptyList, PineValueInProcess.EmptyList]);

    private static void RegisterListBuiltins(
        ImmutableDictionary<
            DeclQualifiedName,
            Func<IReadOnlyList<PineValueInProcess>, PineValueInProcess?>>.Builder builder)
    {
        builder.Add(DeclQualifiedName.Create(["List"], "singleton"), ResolveListSingleton);
        builder.Add(DeclQualifiedName.Create(["List"], "repeat"), ResolveListRepeat);
        builder.Add(DeclQualifiedName.Create(["List"], "range"), ResolveListRange);
        builder.Add(DeclQualifiedName.Create(["List"], "cons"), ResolveListCons);
        builder.Add(DeclQualifiedName.Create(["List"], "append"), ResolveListAppend);
        builder.Add(DeclQualifiedName.Create(["List"], "concat"), ResolveListConcat);
        builder.Add(DeclQualifiedName.Create(["List"], "intersperse"), ResolveListIntersperse);
        builder.Add(DeclQualifiedName.Create(["List"], "reverse"), ResolveListReverse);
        builder.Add(DeclQualifiedName.Create(["List"], "length"), ResolveListLength);
        builder.Add(DeclQualifiedName.Create(["List"], "isEmpty"), ResolveListIsEmpty);
        builder.Add(DeclQualifiedName.Create(["List"], "head"), ResolveListHead);
        builder.Add(DeclQualifiedName.Create(["List"], "tail"), ResolveListTail);
        builder.Add(DeclQualifiedName.Create(["List"], "take"), ResolveListTake);
        builder.Add(DeclQualifiedName.Create(["List"], "drop"), ResolveListDrop);
        builder.Add(DeclQualifiedName.Create(["List"], "member"), ResolveListMember);
        builder.Add(DeclQualifiedName.Create(["List"], "unzip"), ResolveListUnzip);
        builder.Add(DeclQualifiedName.Create(["List"], "sum"), ResolveListSum);
        builder.Add(DeclQualifiedName.Create(["List"], "product"), ResolveListProduct);
        builder.Add(DeclQualifiedName.Create(["List"], "minimum"), ResolveListMinimum);
        builder.Add(DeclQualifiedName.Create(["List"], "maximum"), ResolveListMaximum);
        builder.Add(DeclQualifiedName.Create(["List"], "sort"), ResolveListSort);
    }

    internal static PineValueInProcess? ResolveListSingleton(IReadOnlyList<PineValueInProcess> arguments) =>
        arguments.Count is 1
        ?
        PineValueInProcess.CreateList1(arguments[0])
        :
        null;

    internal static PineValueInProcess? ResolveListRepeat(IReadOnlyList<PineValueInProcess> arguments)
    {
        if (arguments.Count is not 2 || AsPlainInteger(arguments[0]) is not { } count)
            return null;

        if (count <= 0)
            return PineValueInProcess.EmptyList;

        if (count > int.MaxValue)
            return null;

        var len = (int)count;
        var item = arguments[1];
        var result = new PineValueInProcess[len];
        Array.Fill(result, item);
        return PineValueInProcess.CreateList(result);
    }

    internal static PineValueInProcess? ResolveListRange(IReadOnlyList<PineValueInProcess> arguments)
    {
        if (arguments.Count is not 2 ||
            AsPlainInteger(arguments[0]) is not { } lo ||
            AsPlainInteger(arguments[1]) is not { } hi)
        {
            return null;
        }

        if (lo > hi)
            return PineValueInProcess.EmptyList;

        var count = hi - lo + BigInteger.One;

        if (count > int.MaxValue)
            return null;

        var len = (int)count;
        var result = new PineValueInProcess[len];

        for (var i = 0; i < len; i++)
            result[i] = PineValueInProcess.CreateInteger(lo + i);

        return PineValueInProcess.CreateList(result);
    }

    internal static PineValueInProcess? ResolveListCons(IReadOnlyList<PineValueInProcess> arguments)
    {
        if (arguments.Count is not 2 || !arguments[1].IsList())
            return null;

        return PineValueInProcess.PrependListItem(arguments[0], arguments[1]);
    }

    internal static PineValueInProcess? ResolveListAppend(IReadOnlyList<PineValueInProcess> arguments)
    {
        if (arguments.Count is not 2 || !arguments[0].IsList() || !arguments[1].IsList())
            return null;

        return PineValueInProcess.AppendLists(arguments[0], arguments[1]);
    }

    internal static PineValueInProcess? ResolveListConcat(IReadOnlyList<PineValueInProcess> arguments) =>
        arguments.Count is 1 && arguments[0].IsList()
        ?
        PineValueInProcess.Concat(arguments[0])
        :
        null;

    internal static PineValueInProcess? ResolveListIntersperse(IReadOnlyList<PineValueInProcess> arguments)
    {
        if (arguments.Count is not 2 || !arguments[1].IsList())
            return null;

        var sep = arguments[0];
        var list = arguments[1];
        var len = list.GetLength();

        if (len <= 1)
            return list;

        var result = new PineValueInProcess[len * 2 - 1];
        result[0] = list.GetElementAt(0);

        for (var i = 1; i < len; i++)
        {
            result[i * 2 - 1] = sep;
            result[i * 2] = list.GetElementAt(i);
        }

        return PineValueInProcess.CreateList(result);
    }

    internal static PineValueInProcess? ResolveListReverse(IReadOnlyList<PineValueInProcess> arguments) =>
        arguments.Count is 1 && arguments[0].IsList()
        ?
        PineValueInProcess.Reverse(arguments[0])
        :
        null;

    internal static PineValueInProcess? ResolveListLength(IReadOnlyList<PineValueInProcess> arguments) =>
        arguments.Count is 1 && arguments[0].IsList()
        ?
        PineValueInProcess.CreateInteger(arguments[0].GetLength())
        :
        null;

    internal static PineValueInProcess? ResolveListIsEmpty(IReadOnlyList<PineValueInProcess> arguments) =>
        arguments.Count is 1 && arguments[0].IsList()
        ?
        PineValueInProcess.CreateBool(arguments[0].GetLength() is 0)
        :
        null;

    internal static PineValueInProcess? ResolveListHead(IReadOnlyList<PineValueInProcess> arguments)
    {
        if (arguments.Count is not 1 || !arguments[0].IsList())
            return null;

        var list = arguments[0];

        return
            list.GetLength() is 0
            ?
            s_maybeNothingValue
            :
            ElmValueInProcess.CreateChoice(s_maybeJustTagNameValue, [list.GetElementAt(0)]);
    }

    internal static PineValueInProcess? ResolveListTail(IReadOnlyList<PineValueInProcess> arguments)
    {
        if (arguments.Count is not 1 || !arguments[0].IsList())
            return null;

        var list = arguments[0];

        return
            list.GetLength() is 0
            ?
            s_maybeNothingValue
            :
            ElmValueInProcess.CreateChoice(s_maybeJustTagNameValue, [PineValueInProcess.Skip(1, list)]);
    }

    internal static PineValueInProcess? ResolveListTake(IReadOnlyList<PineValueInProcess> arguments)
    {
        if (arguments.Count is not 2 ||
            AsPlainInteger(arguments[0]) is not { } count ||
            !arguments[1].IsList())
        {
            return null;
        }

        if (count <= 0)
            return PineValueInProcess.EmptyList;

        var list = arguments[1];
        var len = list.GetLength();

        if (count >= len)
            return list;

        return PineValueInProcess.Take((int)count, list);
    }

    internal static PineValueInProcess? ResolveListDrop(IReadOnlyList<PineValueInProcess> arguments)
    {
        if (arguments.Count is not 2 ||
            AsPlainInteger(arguments[0]) is not { } count ||
            !arguments[1].IsList())
        {
            return null;
        }

        var list = arguments[1];

        if (count <= 0)
            return list;

        var len = list.GetLength();

        if (count >= len)
            return PineValueInProcess.EmptyList;

        return PineValueInProcess.Skip((int)count, list);
    }

    internal static PineValueInProcess? ResolveListMember(IReadOnlyList<PineValueInProcess> arguments)
    {
        if (arguments.Count is not 2 || !arguments[1].IsList())
            return null;

        var target = arguments[0];
        var list = arguments[1];
        var len = list.GetLength();

        for (var i = 0; i < len; i++)
        {
            if (ElmValuesEqualInProcess(target, list.GetElementAt(i)))
                return PineValueInProcess.KernelTrueValue;
        }

        return PineValueInProcess.KernelFalseValue;
    }

    internal static PineValueInProcess? ResolveListUnzip(IReadOnlyList<PineValueInProcess> arguments)
    {
        if (arguments.Count is not 1 || !arguments[0].IsList())
            return null;

        var pairs = arguments[0];
        var len = pairs.GetLength();

        if (len is 0)
            return s_emptyListPair;

        var lefts = new PineValueInProcess[len];
        var rights = new PineValueInProcess[len];

        for (var i = 0; i < len; i++)
        {
            var pair = pairs.GetElementAt(i);

            if (!pair.IsList() || pair.GetLength() < 2)
                return null;

            lefts[i] = pair.GetElementAt(0);
            rights[i] = pair.GetElementAt(1);
        }

        return
            PineValueInProcess.CreateList2(
                PineValueInProcess.CreateList(lefts),
                PineValueInProcess.CreateList(rights));
    }

    internal static PineValueInProcess? ResolveListSum(IReadOnlyList<PineValueInProcess> arguments)
    {
        if (arguments.Count is not 1 || !arguments[0].IsList())
            return null;

        var list = arguments[0];
        var len = list.GetLength();

        if (len is 0)
            return PineValueInProcess.CreateInteger(0);

        var intSum = BigInteger.Zero;

        for (var i = 0; i < len; i++)
        {
            var item = list.GetElementAt(i);

            if (AsPlainInteger(item) is { } integer)
            {
                intSum += integer;
                continue;
            }

            if (IsOpaque(item) || !IsElmFloat(item.Evaluate(), out _, out _))
                return null;

            var num = intSum;
            var den = BigInteger.One;

            for (var j = i; j < len; j++)
            {
                var next = list.GetElementAt(j);

                if (IsOpaque(next))
                    return null;

                var (n, d) = NumberParts(next);
                num = num * d + n * den;
                den *= d;
            }

            return RationalResult(num, den);
        }

        return PineValueInProcess.CreateInteger(intSum);
    }

    internal static PineValueInProcess? ResolveListProduct(IReadOnlyList<PineValueInProcess> arguments)
    {
        if (arguments.Count is not 1 || !arguments[0].IsList())
            return null;

        var list = arguments[0];
        var len = list.GetLength();

        if (len is 0)
            return PineValueInProcess.CreateInteger(1);

        var intProd = BigInteger.One;

        for (var i = 0; i < len; i++)
        {
            var item = list.GetElementAt(i);

            if (AsPlainInteger(item) is { } integer)
            {
                intProd *= integer;
                continue;
            }

            if (IsOpaque(item) || !IsElmFloat(item.Evaluate(), out _, out _))
                return null;

            var num = intProd;
            var den = BigInteger.One;

            for (var j = i; j < len; j++)
            {
                var next = list.GetElementAt(j);

                if (IsOpaque(next))
                    return null;

                var (n, d) = NumberParts(next);
                num *= n;
                den *= d;
            }

            return RationalResult(num, den);
        }

        return PineValueInProcess.CreateInteger(intProd);
    }

    internal static PineValueInProcess? ResolveListMinimum(IReadOnlyList<PineValueInProcess> arguments)
    {
        if (arguments.Count is not 1 || !arguments[0].IsList())
            return null;

        var list = arguments[0];
        var len = list.GetLength();

        if (len is 0)
            return s_maybeNothingValue;

        var best = list.GetElementAt(0);

        for (var i = 1; i < len; i++)
        {
            var candidate = list.GetElementAt(i);

            if (CoreBasicsPrecompiledLeaves.BasicsCompareOrder(candidate, best) < 0)
                best = candidate;
        }

        return ElmValueInProcess.CreateChoice(s_maybeJustTagNameValue, [best]);
    }

    internal static PineValueInProcess? ResolveListMaximum(IReadOnlyList<PineValueInProcess> arguments)
    {
        if (arguments.Count is not 1 || !arguments[0].IsList())
            return null;

        var list = arguments[0];
        var len = list.GetLength();

        if (len is 0)
            return s_maybeNothingValue;

        var best = list.GetElementAt(0);

        for (var i = 1; i < len; i++)
        {
            var candidate = list.GetElementAt(i);

            if (CoreBasicsPrecompiledLeaves.BasicsCompareOrder(candidate, best) > 0)
                best = candidate;
        }

        return ElmValueInProcess.CreateChoice(s_maybeJustTagNameValue, [best]);
    }

    internal static PineValueInProcess? ResolveListSort(IReadOnlyList<PineValueInProcess> arguments)
    {
        if (arguments.Count is not 1 || !arguments[0].IsList())
            return null;

        var list = arguments[0];
        var len = list.GetLength();

        if (len <= 1)
            return list;

        var items = new PineValueInProcess[len];

        for (var i = 0; i < len; i++)
            items[i] = list.GetElementAt(i);

        var buffer = new PineValueInProcess[len];
        MergeSortStable(items, buffer, 0, len);
        return PineValueInProcess.CreateList(items);
    }

    private static void MergeSortStable(
        PineValueInProcess[] items,
        PineValueInProcess[] buffer,
        int left,
        int right)
    {
        var count = right - left;

        if (count <= 1)
            return;

        var mid = left + (count >> 1);
        MergeSortStable(items, buffer, left, mid);
        MergeSortStable(items, buffer, mid, right);

        var i = left;
        var j = mid;
        var dst = left;

        while (i < mid && j < right)
        {
            // Mirror List.elm's sortWithMerge: take right only when left > right (GT), preserving stability.
            if (CoreBasicsPrecompiledLeaves.BasicsCompareOrder(items[i], items[j]) > 0)
                buffer[dst++] = items[j++];

            else
                buffer[dst++] = items[i++];
        }

        while (i < mid)
            buffer[dst++] = items[i++];

        while (j < right)
            buffer[dst++] = items[j++];

        Array.Copy(buffer, left, items, left, count);
    }

    // ========== Trampoline-native higher-order List.* builtins ==========

    internal enum ListHigherOrderOp
    {
        Map,
        IndexedMap,
        Foldl,
        Foldr,
        Filter,
        FilterMap,
        ConcatMap,
        Any,
        All,
        Partition,
        Map2
    }

    internal sealed class ListHigherOrderState(
        ListHigherOrderOp op,
        PineValueInProcess function,
        PineValueInProcess source,
        int length,
        ApplicationContext env,
        PineValueInProcess? source2 = null,
        PineValueInProcess? accumulator = null,
        PineValueInProcess[]? resultArray = null,
        List<PineValueInProcess>? resultList = null,
        List<PineValueInProcess>? secondaryList = null,
        int initialIndex = 0)
    {
        public ListHigherOrderOp Op { get; } = op;

        public PineValueInProcess Function { get; } = function;

        public PineValueInProcess Source { get; } = source;

        public PineValueInProcess? Source2 { get; } = source2;

        public int Length { get; } = length;

        public ApplicationContext Env { get; } = env;

        public int Index { get; set; } = initialIndex;

        public PineValueInProcess? Accumulator { get; set; } = accumulator;

        public PineValueInProcess[]? ResultArray { get; } = resultArray;

        public List<PineValueInProcess>? ResultList { get; } = resultList;

        public List<PineValueInProcess>? SecondaryList { get; } = secondaryList;
    }

    private static bool TryApplyHigherOrderListBuiltin(
        string declName,
        IReadOnlyList<PineValueInProcess> arguments,
        ApplicationContext env,
        Stack<Kont> kstack,
        IInvocationLogger invocationLogger,
        ApplicationCacheExecution? applicationCache,
        IExpressionObserver? expressionObserver,
        out ApplyCallOutcome outcome)
    {
        ListHigherOrderState state;

        switch (declName)
        {
            case "map":
                if (arguments.Count is not 2 || !arguments[1].IsList())
                {
                    outcome = default;
                    return false;
                }

                var mapLen = arguments[1].GetLength();

                if (mapLen is 0)
                {
                    outcome = ApplyCallOutcome.ResolvedValue(PineValueInProcess.EmptyList);
                    return true;
                }

                state =
                    new(
                        ListHigherOrderOp.Map,
                        arguments[0],
                        arguments[1],
                        mapLen,
                        env,
                        resultArray: new PineValueInProcess[mapLen]);

                break;

            case "indexedMap":
                if (arguments.Count is not 2 || !arguments[1].IsList())
                {
                    outcome = default;
                    return false;
                }

                var indexedLen = arguments[1].GetLength();

                if (indexedLen is 0)
                {
                    outcome = ApplyCallOutcome.ResolvedValue(PineValueInProcess.EmptyList);
                    return true;
                }

                state =
                    new(
                        ListHigherOrderOp.IndexedMap,
                        arguments[0],
                        arguments[1],
                        indexedLen,
                        env,
                        resultArray: new PineValueInProcess[indexedLen]);

                break;

            case "foldl":
                if (arguments.Count is not 3 || !arguments[2].IsList())
                {
                    outcome = default;
                    return false;
                }

                var foldlLen = arguments[2].GetLength();

                if (foldlLen is 0)
                {
                    outcome = ApplyCallOutcome.ResolvedValue(arguments[1]);
                    return true;
                }

                state =
                    new(
                        ListHigherOrderOp.Foldl,
                        arguments[0],
                        arguments[2],
                        foldlLen,
                        env,
                        accumulator: arguments[1]);

                break;

            case "foldr":
                if (arguments.Count is not 3 || !arguments[2].IsList())
                {
                    outcome = default;
                    return false;
                }

                var foldrLen = arguments[2].GetLength();

                if (foldrLen is 0)
                {
                    outcome = ApplyCallOutcome.ResolvedValue(arguments[1]);
                    return true;
                }

                state =
                    new(
                        ListHigherOrderOp.Foldr,
                        arguments[0],
                        arguments[2],
                        foldrLen,
                        env,
                        accumulator: arguments[1],
                        initialIndex: foldrLen - 1);

                break;

            case "filter":
                if (arguments.Count is not 2 || !arguments[1].IsList())
                {
                    outcome = default;
                    return false;
                }

                var filterLen = arguments[1].GetLength();

                if (filterLen is 0)
                {
                    outcome = ApplyCallOutcome.ResolvedValue(PineValueInProcess.EmptyList);
                    return true;
                }

                state =
                    new(
                        ListHigherOrderOp.Filter,
                        arguments[0],
                        arguments[1],
                        filterLen,
                        env,
                        resultList: []);

                break;

            case "filterMap":
                if (arguments.Count is not 2 || !arguments[1].IsList())
                {
                    outcome = default;
                    return false;
                }

                var filterMapLen = arguments[1].GetLength();

                if (filterMapLen is 0)
                {
                    outcome = ApplyCallOutcome.ResolvedValue(PineValueInProcess.EmptyList);
                    return true;
                }

                state =
                    new(
                        ListHigherOrderOp.FilterMap,
                        arguments[0],
                        arguments[1],
                        filterMapLen,
                        env,
                        resultList: []);

                break;

            case "concatMap":
                if (arguments.Count is not 2 || !arguments[1].IsList())
                {
                    outcome = default;
                    return false;
                }

                var concatMapLen = arguments[1].GetLength();

                if (concatMapLen is 0)
                {
                    outcome = ApplyCallOutcome.ResolvedValue(PineValueInProcess.EmptyList);
                    return true;
                }

                state =
                    new(
                        ListHigherOrderOp.ConcatMap,
                        arguments[0],
                        arguments[1],
                        concatMapLen,
                        env,
                        resultList: []);

                break;

            case "any":
                if (arguments.Count is not 2 || !arguments[1].IsList())
                {
                    outcome = default;
                    return false;
                }

                var anyLen = arguments[1].GetLength();

                if (anyLen is 0)
                {
                    outcome = ApplyCallOutcome.ResolvedValue(PineValueInProcess.KernelFalseValue);
                    return true;
                }

                state = new(ListHigherOrderOp.Any, arguments[0], arguments[1], anyLen, env);
                break;

            case "all":
                if (arguments.Count is not 2 || !arguments[1].IsList())
                {
                    outcome = default;
                    return false;
                }

                var allLen = arguments[1].GetLength();

                if (allLen is 0)
                {
                    outcome = ApplyCallOutcome.ResolvedValue(PineValueInProcess.KernelTrueValue);
                    return true;
                }

                state = new(ListHigherOrderOp.All, arguments[0], arguments[1], allLen, env);
                break;

            case "partition":
                if (arguments.Count is not 2 || !arguments[1].IsList())
                {
                    outcome = default;
                    return false;
                }

                var partLen = arguments[1].GetLength();

                if (partLen is 0)
                {
                    outcome = ApplyCallOutcome.ResolvedValue(s_emptyListPair);
                    return true;
                }

                state =
                    new(
                        ListHigherOrderOp.Partition,
                        arguments[0],
                        arguments[1],
                        partLen,
                        env,
                        resultList: [],
                        secondaryList: [],
                        initialIndex: partLen - 1);

                break;

            case "map2":
                if (arguments.Count is not 3 || !arguments[1].IsList() || !arguments[2].IsList())
                {
                    outcome = default;
                    return false;
                }

                var map2Len = Math.Min(arguments[1].GetLength(), arguments[2].GetLength());

                if (map2Len is 0)
                {
                    outcome = ApplyCallOutcome.ResolvedValue(PineValueInProcess.EmptyList);
                    return true;
                }

                state =
                    new(
                        ListHigherOrderOp.Map2,
                        arguments[0],
                        arguments[1],
                        map2Len,
                        env,
                        source2: arguments[2],
                        resultArray: new PineValueInProcess[map2Len]);

                break;

            default:
                outcome = default;
                return false;
        }

        outcome =
            DriveListHigherOrder(
                state,
                hasCompletedResult: false,
                completedResult: null,
                kstack,
                invocationLogger,
                applicationCache,
                expressionObserver);

        return true;
    }

    private static ApplyCallOutcome DriveListHigherOrder(
        ListHigherOrderState state,
        bool hasCompletedResult,
        PineValueInProcess? completedResult,
        Stack<Kont> kstack,
        IInvocationLogger invocationLogger,
        ApplicationCacheExecution? applicationCache,
        IExpressionObserver? expressionObserver)
    {
        while (true)
        {
            if (hasCompletedResult)
            {
                if (ProcessListStepResult(state, completedResult!, kstack, out var finalOutcome))
                    return finalOutcome;

                hasCompletedResult = false;
                completedResult = null;
            }

            IReadOnlyList<PineValueInProcess> callArgs =
                state.Op switch
                {
                    ListHigherOrderOp.Map or
                    ListHigherOrderOp.Filter or
                    ListHigherOrderOp.FilterMap or
                    ListHigherOrderOp.ConcatMap or
                    ListHigherOrderOp.Any or
                    ListHigherOrderOp.All or
                    ListHigherOrderOp.Partition =>
                    [state.Source.GetElementAt(state.Index)],

                    ListHigherOrderOp.IndexedMap =>
                    [PineValueInProcess.CreateInteger(state.Index), state.Source.GetElementAt(state.Index)],

                    ListHigherOrderOp.Foldl or ListHigherOrderOp.Foldr =>
                    [state.Source.GetElementAt(state.Index), state.Accumulator!],

                    ListHigherOrderOp.Map2 =>
                    [state.Source.GetElementAt(state.Index), state.Source2!.GetElementAt(state.Index)],

                    _ =>
                    throw new NotImplementedException("Unhandled ListHigherOrderOp: " + state.Op)
                };

            var stackDepthBefore = kstack.Count;
            kstack.Push(new Kont.ListStep(state));

            var callOutcome =
                ApplyFunctionValue(
                    functionValue: state.Function,
                    functionRenderForError: null,
                    newArguments: callArgs,
                    callerEnv: state.Env,
                    kstack: kstack,
                    invocationLogger: invocationLogger,
                    applicationCache: applicationCache,
                    expressionObserver: expressionObserver);

            if (callOutcome.TryGetResolvedValue(out var syncValue) && kstack.Count == stackDepthBefore + 1)
            {
                kstack.Pop();
                hasCompletedResult = true;
                completedResult = syncValue;
                continue;
            }

            return callOutcome;
        }
    }

    private static bool ProcessListStepResult(
        ListHigherOrderState state,
        PineValueInProcess result,
        Stack<Kont> kstack,
        out ApplyCallOutcome finalOutcome)
    {
        switch (state.Op)
        {
            case ListHigherOrderOp.Map:
            case ListHigherOrderOp.IndexedMap:
            case ListHigherOrderOp.Map2:
                {
                    state.ResultArray![state.Index] = result;
                    var nextIndex = state.Index + 1;

                    if (nextIndex >= state.Length)
                    {
                        finalOutcome = ApplyCallOutcome.ResolvedValue(PineValueInProcess.CreateList(state.ResultArray));
                        return true;
                    }

                    state.Index = nextIndex;
                    finalOutcome = default;
                    return false;
                }

            case ListHigherOrderOp.Foldl:
                {
                    state.Accumulator = result;
                    var nextIndex = state.Index + 1;

                    if (nextIndex >= state.Length)
                    {
                        finalOutcome = ApplyCallOutcome.ResolvedValue(result);
                        return true;
                    }

                    state.Index = nextIndex;
                    finalOutcome = default;
                    return false;
                }

            case ListHigherOrderOp.Foldr:
                {
                    state.Accumulator = result;
                    var nextIndex = state.Index - 1;

                    if (nextIndex < 0)
                    {
                        finalOutcome = ApplyCallOutcome.ResolvedValue(result);
                        return true;
                    }

                    state.Index = nextIndex;
                    finalOutcome = default;
                    return false;
                }

            case ListHigherOrderOp.Filter:
                {
                    if (!TryAsBool(result, kstack, out var keep, out var boolErr))
                    {
                        finalOutcome = boolErr;
                        return true;
                    }

                    if (keep)
                        state.ResultList!.Add(state.Source.GetElementAt(state.Index));

                    var nextIndex = state.Index + 1;

                    if (nextIndex >= state.Length)
                    {
                        finalOutcome =
                            ApplyCallOutcome.ResolvedValue(
                                state.ResultList!.Count is 0
                                ?
                                PineValueInProcess.EmptyList
                                :
                                PineValueInProcess.CreateList(state.ResultList));

                        return true;
                    }

                    state.Index = nextIndex;
                    finalOutcome = default;
                    return false;
                }

            case ListHigherOrderOp.FilterMap:
                {
                    if (TryExtractJust(result, out var unwrapped))
                        state.ResultList!.Add(unwrapped);

                    var nextIndex = state.Index + 1;

                    if (nextIndex >= state.Length)
                    {
                        finalOutcome =
                            ApplyCallOutcome.ResolvedValue(
                                state.ResultList!.Count is 0
                                ?
                                PineValueInProcess.EmptyList
                                :
                                PineValueInProcess.CreateList(state.ResultList));

                        return true;
                    }

                    state.Index = nextIndex;
                    finalOutcome = default;
                    return false;
                }

            case ListHigherOrderOp.ConcatMap:
                {
                    if (!result.IsList())
                    {
                        finalOutcome = ApplyCallOutcome.ResolvedValue(PineValueInProcess.EmptyList);
                        return true;
                    }

                    PineValueInProcess.CopyListItemsTo(result, state.ResultList!);
                    var nextIndex = state.Index + 1;

                    if (nextIndex >= state.Length)
                    {
                        finalOutcome =
                            ApplyCallOutcome.ResolvedValue(
                                state.ResultList!.Count is 0
                                ?
                                PineValueInProcess.EmptyList
                                :
                                PineValueInProcess.CreateList(state.ResultList));

                        return true;
                    }

                    state.Index = nextIndex;
                    finalOutcome = default;
                    return false;
                }

            case ListHigherOrderOp.Any:
                {
                    if (!TryAsBool(result, kstack, out var matched, out var boolErr))
                    {
                        finalOutcome = boolErr;
                        return true;
                    }

                    if (matched)
                    {
                        finalOutcome = ApplyCallOutcome.ResolvedValue(PineValueInProcess.KernelTrueValue);
                        return true;
                    }

                    var nextIndex = state.Index + 1;

                    if (nextIndex >= state.Length)
                    {
                        finalOutcome = ApplyCallOutcome.ResolvedValue(PineValueInProcess.KernelFalseValue);
                        return true;
                    }

                    state.Index = nextIndex;
                    finalOutcome = default;
                    return false;
                }

            case ListHigherOrderOp.All:
                {
                    if (!TryAsBool(result, kstack, out var matched, out var boolErr))
                    {
                        finalOutcome = boolErr;
                        return true;
                    }

                    if (!matched)
                    {
                        finalOutcome = ApplyCallOutcome.ResolvedValue(PineValueInProcess.KernelFalseValue);
                        return true;
                    }

                    var nextIndex = state.Index + 1;

                    if (nextIndex >= state.Length)
                    {
                        finalOutcome = ApplyCallOutcome.ResolvedValue(PineValueInProcess.KernelTrueValue);
                        return true;
                    }

                    state.Index = nextIndex;
                    finalOutcome = default;
                    return false;
                }

            case ListHigherOrderOp.Partition:
                {
                    if (!TryAsBool(result, kstack, out var isTrue, out var boolErr))
                    {
                        finalOutcome = boolErr;
                        return true;
                    }

                    var item = state.Source.GetElementAt(state.Index);

                    if (isTrue)
                        state.ResultList!.Add(item);

                    else
                        state.SecondaryList!.Add(item);

                    var nextIndex = state.Index - 1;

                    if (nextIndex < 0)
                    {
                        state.ResultList!.Reverse();
                        state.SecondaryList!.Reverse();

                        var trues =
                            state.ResultList.Count is 0
                            ?
                            PineValueInProcess.EmptyList
                            :
                            PineValueInProcess.CreateList(state.ResultList);

                        var falses =
                            state.SecondaryList.Count is 0
                            ?
                            PineValueInProcess.EmptyList
                            :
                            PineValueInProcess.CreateList(state.SecondaryList);

                        finalOutcome = ApplyCallOutcome.ResolvedValue(PineValueInProcess.CreateList2(trues, falses));
                        return true;
                    }

                    state.Index = nextIndex;
                    finalOutcome = default;
                    return false;
                }

            default:
                throw new NotImplementedException("Unhandled ListHigherOrderOp: " + state.Op);
        }
    }

    private static bool TryAsBool(
        PineValueInProcess value,
        Stack<Kont> kstack,
        out bool result,
        out ApplyCallOutcome errorOutcome)
    {
        if (PineValueInProcess.AreEqual(value, PineValueInProcess.KernelTrueValue))
        {
            result = true;
            errorOutcome = default;
            return true;
        }

        if (PineValueInProcess.AreEqual(value, PineValueInProcess.KernelFalseValue))
        {
            result = false;
            errorOutcome = default;
            return true;
        }

        result = false;

        errorOutcome =
            MakeRuntimeError(
                "List predicate expected Bool, got: " + RenderArgumentForError(value).rendered,
                kstack);

        return false;
    }

    private static bool TryExtractJust(
        PineValueInProcess value,
        [MaybeNullWhen(false)] out PineValueInProcess unwrapped)
    {
        if (value.IsList() &&
            value.GetLength() >= 3 &&
            PineValueInProcess.AreEqual(value.GetElementAt(1), s_maybeJustTagNameValue))
        {
            unwrapped = value.GetElementAt(2);
            return true;
        }

        unwrapped = null;
        return false;
    }
}
