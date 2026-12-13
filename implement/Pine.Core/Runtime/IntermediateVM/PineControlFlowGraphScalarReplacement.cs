using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

namespace Pine.Core.Runtime.IntermediateVM;

public sealed partial record PineControlFlowGraph
{
    private sealed record ListCandidate(
        PineBlockId Block,
        int OperationIndex,
        ImmutableArray<PineValue> Prefix,
        int ItemCount,
        bool IsBuilder)
    {
        public int Length => Prefix.Length + ItemCount;
    }

    private sealed record ListSlotLayout(
        ImmutableArray<PineValue> CommonPrefix,
        Dictionary<int, int> ElementLocals,
        int MaxLength,
        int? LengthLocal);

    private readonly record struct ListOrigin(
        ImmutableHashSet<int> Candidates,
        bool MayBeOther)
    {
        public static ListOrigin Other => new([], true);

        public static ListOrigin FromCandidate(int index) =>
            new([index], false);

        public ListOrigin Union(ListOrigin other) =>
            new(Candidates.Union(other.Candidates), MayBeOther || other.MayBeOther);

    }

    private sealed record ListFlowState(
        ImmutableArray<ListOrigin> Parameters,
        Dictionary<int, ListOrigin> Locals);

    /// <summary>
    /// Replaces lists used only for element or length projections with independent local slots.
    /// An unobserved empty-list placeholder keeps the evaluation stack and block edges unchanged.
    /// </summary>
    public PineControlFlowGraph ReplaceNonEscapingLists(int parameterCount)
        => ReplaceNonEscapingLists(parameterCount, null);

    internal PineControlFlowGraph ReplaceNonEscapingListsWithinBudget(int parameterCount, int analysisBudget)
    {
        ArgumentOutOfRangeException.ThrowIfNegative(analysisBudget);

        try
        {
            return ReplaceNonEscapingLists(parameterCount, context: null, analysisBudget);
        }
        catch (ListAnalysisBudgetExhaustedException)
        {
            return this;
        }
    }

    private sealed class ListAnalysisBudgetExhaustedException : Exception;

    private PineControlFlowGraph ReplaceNonEscapingLists(
        int parameterCount,
        OptimizationContext? context,
        long? remainingWork = null)
    {
        Validate(context);

        void Spend(long work)
        {
            if (remainingWork is not { } available)
                return;

            if (work > available)
                throw new ListAnalysisBudgetExhaustedException();

            remainingWork = available - work;
        }

        var candidates = new List<ListCandidate>();
        var candidateByResult = new Dictionary<PineVirtualValueId, int>();

        foreach (var block in Blocks)
        {
            Spend(1L + block.Operations.Length);

            for (var index = 0; index < block.Operations.Length; index++)
            {
                var operation = block.Operations[index];
                var instruction = operation.Instruction;

                if (operation.Results.Length is not 1)
                {
                    continue;
                }

                ImmutableArray<PineValue> prefix = [];

                var isBuilder =
                    instruction.Kind is
                    StackInstructionKind.Build_List or StackInstructionKind.Build_List_With_Prefix;

                var count = 0;

                if (isBuilder)
                {
                    if (instruction.TakeCount is not { } takeCount || takeCount < 0)
                    {
                        continue;
                    }

                    count = takeCount;
                }

                if (instruction.Kind is
                    StackInstructionKind.Build_List_With_Prefix or StackInstructionKind.Push_Literal)
                {
                    if (instruction.Literal?.Evaluate() is not PineValue.ListValue literal)
                    {
                        continue;
                    }

                    Spend(literal.Items.Length);
                    prefix = [.. literal.Items.ToArray()];
                }
                else if (!isBuilder)
                {
                    continue;
                }

                candidateByResult.Add(operation.Results[0], candidates.Count);
                candidates.Add(new ListCandidate(block.Id, index, prefix, count, isBuilder));
            }
        }

        if (!candidates.Any(candidate => candidate.IsBuilder))
        {
            return this;
        }

        // Linked callees leave different locals behind on each path. Carrying dead origins around
        // the region's backedges makes the fixed point much larger without improving any proof.
        var liveness = context?.GetLiveness(this) ?? AnalyzeLocalLiveness(null, Spend);
        var states = new ListFlowState?[Blocks.Length];

        states[Entry.Value] =
            new ListFlowState(
                [.. Enumerable.Repeat(ListOrigin.Other, Blocks[Entry.Value].Parameters.Length)],
                []);

        var pending = new Queue<PineBlockId>();
        var queued = new bool[Blocks.Length];

        void Enqueue(PineBlockId block)
        {
            if (!queued[block.Value])
            {
                queued[block.Value] = true;
                pending.Enqueue(block);
            }
        }

        Enqueue(Entry);

        ListOrigin MergeOrigins(ListOrigin left, ListOrigin right)
        {
            Spend(1L + left.Candidates.Count + right.Candidates.Count);
            return left.Union(right);
        }

        void MergeInto(PineBlockId target, ImmutableArray<ListOrigin> arguments, Dictionary<int, ListOrigin> locals)
        {
            Spend(1L + arguments.Length + locals.Count);
            var live = liveness.LiveIn[target.Value];

            if (states[target.Value] is not { } previous)
            {
                states[target.Value] =
                    new ListFlowState(
                        arguments,
                        locals.Where(pair => live.Contains(pair.Key)).ToDictionary());

                Enqueue(target);
                return;
            }

            var mergedParameters =
                previous.Parameters.Zip(arguments, MergeOrigins).ToImmutableArray();

            var mergedLocals = new Dictionary<int, ListOrigin>();

            foreach (var key in previous.Locals.Keys.Union(locals.Keys))
            {
                if (!live.Contains(key))
                    continue;

                var left = previous.Locals.GetValueOrDefault(key, ListOrigin.Other);
                var right = locals.GetValueOrDefault(key, ListOrigin.Other);
                var merged = MergeOrigins(left, right);

                if (merged.Candidates.Count is not 0)
                {
                    mergedLocals.Add(key, merged);
                }
            }

            if (!previous.Parameters.Zip(mergedParameters, SameOrigin).All(equal => equal) ||
                previous.Locals.Count != mergedLocals.Count ||
                mergedLocals.Any(
                    pair =>
                    !previous.Locals.TryGetValue(pair.Key, out var old) || !SameOrigin(old, pair.Value)))
            {
                states[target.Value] = new ListFlowState(mergedParameters, mergedLocals);
                Enqueue(target);
            }
        }

        (Dictionary<PineVirtualValueId, ListOrigin> Values, Dictionary<int, ListOrigin> Locals) Trace(
            PineBasicBlock block,
            ListFlowState state,
            Action<int, PineControlFlowOperation, ImmutableArray<ListOrigin>, Dictionary<int, ListOrigin>>? onOperation)
        {
            Spend(1L + block.Operations.Length + state.Parameters.Length + state.Locals.Count);
            return TraceListOrigins(block, state, candidateByResult, onOperation);
        }

        while (pending.TryDequeue(out var blockId))
        {
            queued[blockId.Value] = false;
            var block = Blocks[blockId.Value];
            var state = states[blockId.Value]!;

            var (values, locals) =
                Trace(
                    block,
                    state,
                    onOperation: null);

            foreach (var (target, arguments) in Successors(block.Terminator))
            {
                MergeInto(
                    target,
                    [.. arguments.Select(argument => values.GetValueOrDefault(argument, ListOrigin.Other))],
                    locals);
            }
        }

        var escapes = new bool[candidates.Count];
        // A batched projection can read different records (or an unknown value)
        // for each result. Demand and escape decisions are per result, not per op.
        var projections = new Dictionary<(PineBlockId Block, int Operation, int Result), ListOrigin>();
        var returnedBuilders = new Dictionary<PineBlockId, int>();

        for (var index = 0; index < candidates.Count; index++)
        {
            if (states[candidates[index].Block.Value] is null)
            {
                escapes[index] = true;
            }
        }

        void RecordProjection(PineBlockId block, int index, ListOrigin origin, int result = 0)
        {
            if (origin.MayBeOther)
            {
                Escape(origin);
            }
            else if (origin.Candidates.Count > 0)
            {
                projections.Add((block, index, result), origin);
            }
        }

        void Escape(ListOrigin origin)
        {
            Spend(origin.Candidates.Count);

            foreach (var candidate in origin.Candidates)
            {
                escapes[candidate] = true;
            }
        }

        for (var blockIndex = 0; blockIndex < Blocks.Length; blockIndex++)
        {
            if (states[blockIndex] is not { } state)
            {
                continue;
            }

            var block = Blocks[blockIndex];

            var (values, _) =
                Trace(
                    block,
                    state,
                    (index, operation, inputs, locals) =>
                    {
                        var kind = operation.Instruction.Kind;

                        var isProjection =
                            kind is
                            StackInstructionKind.Skip_Head_Const or
                            StackInstructionKind.Head_Generic or
                            StackInstructionKind.Length or
                            StackInstructionKind.Length_Equal_Const;

                        if (kind is StackInstructionKind.Local_Get_Skip_Head_Const)
                        {
                            var sources = operation.Instruction.LocalIndices;

                            for (var result = 0; result < sources.Length; ++result)
                            {
                                RecordProjection(
                                    block.Id,
                                    index,
                                    locals.GetValueOrDefault(sources[result], ListOrigin.Other),
                                    result);
                            }
                        }

                        if (isProjection && inputs.Length is 1)
                        {
                            RecordProjection(block.Id, index, inputs[0]);

                            return;
                        }

                        if (kind is StackInstructionKind.Local_Set or
                        StackInstructionKind.Local_Set_Literal or
                        StackInstructionKind.Local_Get or
                        StackInstructionKind.Local_Get_Skip_Head_Const or
                        StackInstructionKind.Pop)
                        {
                            return;
                        }

                        foreach (var input in inputs)
                        {
                            Escape(input);
                        }
                    });

            switch (block.Terminator)
            {
                case PineControlFlowTerminator.Return returned:
                    for (var depth = 1; depth <= returned.ValueCount; depth++)
                    {
                        var origin = TerminatorInput(block, values, depth);

                        if (returned.ValueCount == 1 && !origin.MayBeOther && origin.Candidates.Count == 1 &&
                            origin.Candidates.First() is var builder && candidates[builder].IsBuilder &&
                            candidates[builder].Block != block.Id)
                        {
                            returnedBuilders.Add(block.Id, builder);
                        }
                        else
                            Escape(origin);
                    }

                    break;

                case PineControlFlowTerminator.ConditionalJump:
                case PineControlFlowTerminator.ValueMap:
                    Escape(TerminatorInput(block, values, 1));
                    break;

                case PineControlFlowTerminator.Switch switchTerminator:
                    for (var depth = 0; depth < switchTerminator.PopCount; depth++)
                    {
                        Escape(TerminatorInput(block, values, depth + 1));
                    }

                    break;

                case PineControlFlowTerminator.Invoke invoke:
                    foreach (var input in invoke.Inputs)
                    {
                        Escape(values.GetValueOrDefault(input, ListOrigin.Other));
                    }

                    break;

                case PineControlFlowTerminator.TailInvoke tailInvoke:
                    if (!IsInvocation(tailInvoke.InvokeInstruction.Kind))
                    {
                        Array.Fill(escapes, true);
                        break;
                    }

                    var operandCount = StackInstruction.GetArity(tailInvoke.InvokeInstruction).InputCount;

                    for (var depth = 1; depth <= operandCount; depth++)
                    {
                        Escape(TerminatorInput(block, values, depth));
                    }

                    break;

                case PineControlFlowTerminator.Jump:
                    break;

                default:
                    throw new NotImplementedException(
                        "ReplaceNonEscapingLists does not handle terminator variant: " +
                        block.Terminator.GetType().Name);
            }
        }

        // Alternatives can share a layout only when they cannot coexist before the
        // next loop backedge, and no old alias remains live when the layout is overwritten.
        var groupByCandidate = Enumerable.Range(0, candidates.Count).ToArray();

        foreach (var origin in projections.Values)
        {
            Spend(1L + origin.Candidates.Count);

            if (origin.Candidates.Count == 1)
                continue;

            var roots = origin.Candidates.Select(index => groupByCandidate[index]).ToHashSet();

            if (roots.Count == 1)
                continue;

            var first = groupByCandidate[origin.Candidates.First()];

            Spend(groupByCandidate.Length);

            for (var index = 0; index < groupByCandidate.Length; index++)
            {
                if (roots.Contains(groupByCandidate[index]))
                {
                    groupByCandidate[index] = first;
                }
            }
        }

        var projected = new HashSet<int>();
        var fields = new Dictionary<int, HashSet<int>>();
        var lengths = new HashSet<int>();

        foreach (var ((block, index, _), origin) in projections)
        {
            var group = groupByCandidate[origin.Candidates.First()];
            projected.Add(group);
            var instruction = Blocks[block.Value].Operations[index].Instruction;

            if (instruction.Kind is StackInstructionKind.Length or StackInstructionKind.Length_Equal_Const)
                lengths.Add(group);

            else
            {
                if (!fields.TryGetValue(group, out var demanded))
                    fields.Add(group, demanded = []);

                demanded.Add(Math.Max(0, instruction.SkipCount ?? 0));
            }
        }

        var materialize = new HashSet<int>(returnedBuilders.Values);
        PineControlFlowLoopAnalysis? dominance = null;
        int[]? visited = null;
        var search = 0;
        var pendingBlocks = new Stack<PineBlockId>();
        var producerBlocks = new HashSet<PineBlockId>();

        bool ProducersCanExecuteInOneIteration(int[] group)
        {
            if (group.Length < 2)
                return false;

            producerBlocks.Clear();

            foreach (var member in group)
            {
                if (!producerBlocks.Add(candidates[member].Block))
                    return true;
            }

            // Only reachable candidates reach this proof. A natural backedge's
            // target dominates its source; irreducible edges stay in the search.
            if (dominance is null)
            {
                Spend(Blocks.Length);
                dominance = context?.GetLoops(this) ?? AnalyzeLoops();
                visited = new int[Blocks.Length];
            }

            // Search once per producer, not once for every pair of producers.
            foreach (var source in producerBlocks)
            {
                ++search;
                pendingBlocks.Clear();
                pendingBlocks.Push(source);

                while (pendingBlocks.TryPop(out var block))
                {
                    Spend(1);

                    if (visited![block.Value] == search)
                        continue;

                    visited[block.Value] = search;

                    if (block != source && producerBlocks.Contains(block))
                        return true;

                    foreach (var (successor, _) in Successors(Blocks[block.Value].Terminator))
                    {
                        if (!dominance.Dominates(successor, block))
                        {
                            pendingBlocks.Push(successor);
                        }
                    }
                }
            }

            return false;
        }

        bool LocalMayBeReadAfter(PineBlockId block, int operationIndex, int local)
        {
            var operations = Blocks[block.Value].Operations;

            for (var index = operationIndex + 1; index < operations.Length; index++)
            {
                var instruction = operations[index].Instruction;
                Spend(1L + instruction.LocalIndices.AsSpan().Length);

                if (ReadLocals(instruction).Contains(local))
                    return true;

                if (WrittenLocals(instruction).Contains(local))
                    return false;
            }

            return liveness.LiveOut[block.Value].Contains(local);
        }

        var groups =
            Enumerable.Range(0, candidates.Count)
            .GroupBy(index => groupByCandidate[index])
            .Select(group => group.ToArray())
            .ToArray();

        foreach (var group in groups)
        {
            var groupMembers = group.ToHashSet();

            bool OldAliasMaySurviveReplacement(ListCandidate candidate)
            {
                var block = Blocks[candidate.Block.Value];
                var state = states[candidate.Block.Value]!;

                // A group with two producers in one block is rejected before alias analysis.
                // An older value from this group can therefore only enter via the block state.
                Spend(1L + state.Parameters.Length + state.Locals.Count);

                if (!state.Parameters.Any(origin => origin.Candidates.Overlaps(groupMembers)) &&
                    !state.Locals.Values.Any(origin => origin.Candidates.Overlaps(groupMembers)))
                {
                    return false;
                }

                var oldLocals = new HashSet<int>();

                var (values, _) =
                    Trace(
                        block,
                        state,
                        (index, _, _, locals) =>
                        {
                            if (index == candidate.OperationIndex)
                            {
                                foreach (var (local, origin) in locals)
                                {
                                    if (origin.Candidates.Overlaps(groupMembers))
                                    {
                                        oldLocals.Add(local);
                                    }
                                }
                            }
                        });

                var stack = block.Parameters.ToList();

                for (var index = 0; index < candidate.OperationIndex; index++)
                {
                    var operation = block.Operations[index];
                    var popCount = StackInstruction.GetArity(operation.Instruction).InputCount;
                    stack.RemoveRange(stack.Count - popCount, popCount);
                    stack.AddRange(operation.Results);
                }

                if (stack.Any(
                    value =>
                    values.GetValueOrDefault(value, ListOrigin.Other).Candidates.Overlaps(groupMembers)))
                {
                    return true;
                }

                return
                    oldLocals.Any(
                        local =>
                        LocalMayBeReadAfter(candidate.Block, candidate.OperationIndex, local));
            }

            // Sink a builder to a return path only if another consumer benefits
            // and there is a single, unambiguous recipe for reconstruction.
            var canShare =
                (!group.Any(materialize.Contains) ||
                group.Length == 1 && projected.Contains(groupByCandidate[group[0]])) &&
                !group.Any(index => escapes[index]) &&
                !ProducersCanExecuteInOneIteration(group) &&
                !group.Any(index => OldAliasMaySurviveReplacement(candidates[index]));

            if (!canShare)
            {
                foreach (var index in group)
                {
                    escapes[index] = true;
                }
            }
        }

        if (escapes.All(escape => escape))
        {
            return this;
        }

        var nextLocal =
            Math.Max(
                parameterCount,
                Blocks.SelectMany(block => block.Operations)
                .Where(operation => IsLocalInstruction(operation.Instruction.Kind))
                .SelectMany(operation => operation.Instruction.LocalIndices)
                .Select(index => index + 1)
                .DefaultIfEmpty(0).Max());

        var layouts = new ListSlotLayout?[candidates.Count];

        foreach (var group in groups)
        {
            Spend(group.Length);

            if (escapes[group[0]] || !group.Any(index => candidates[index].IsBuilder))
            {
                continue;
            }

            var firstPrefix = candidates[group[0]].Prefix;
            var commonLength = firstPrefix.Length;

            foreach (var index in group.Skip(1))
            {
                var prefix = candidates[index].Prefix;
                commonLength = Math.Min(commonLength, prefix.Length);
                Spend(commonLength);

                for (var item = 0; item < commonLength; item++)
                {
                    if (!firstPrefix[item].Equals(prefix[item]))
                    {
                        commonLength = item;
                        break;
                    }
                }
            }

            var maxLength = group.Max(index => candidates[index].Length);
            Spend((long)maxLength * group.Length);

            var hasDifferentLengths = group.Any(index => candidates[index].Length != candidates[group[0]].Length);

            var root = groupByCandidate[group[0]];
            var needsLength = hasDifferentLengths && lengths.Contains(root);
            var allFields = materialize.Contains(group[0]);
            var requiredFields = fields.GetValueOrDefault(root);
            var slots = new Dictionary<int, int>();

            for (var item = commonLength; item < maxLength; item++)
            {
                if (allFields || requiredFields?.Contains(item) is true)
                    slots.Add(item, nextLocal++);
            }

            var layout =
                new ListSlotLayout(
                    [.. firstPrefix.Take(commonLength)],
                    slots,
                    maxLength,
                    needsLength ? nextLocal++ : null);

            foreach (var index in group)
            {
                layouts[index] = layout;
            }
        }

        var nextValue =
            Blocks.SelectMany(
                block =>
                block.Parameters.Concat(block.Operations.SelectMany(operation => operation.Results)))
            .Select(value => value.Value + 1)
            .DefaultIfEmpty(0)
            .Max();

        var rewritten =
            RewriteBlocks(
                block =>
                {
                    var operations = new OperationBuilder(block.Operations);

                    for (var index = 0; index < block.Operations.Length; index++)
                    {
                        var operation = block.Operations[index];

                        if (operation.Results.Length is 1 &&
                            candidateByResult.TryGetValue(operation.Results[0], out var buildIndex) &&
                            layouts[buildIndex] is { } buildLayout)
                        {
                            var candidate = candidates[buildIndex];
                            var count = candidate.ItemCount;

                            // Pop contiguous runs, retaining only the components
                            // demanded by projections or an escaping return.
                            for (var end = count; end > 0;)
                            {
                                var start = end - 1;
                                var field = candidate.Prefix.Length + start;
                                var used = buildLayout.ElementLocals.TryGetValue(field, out var last);

                                while (start > 0 &&
                                    buildLayout.ElementLocals.ContainsKey(candidate.Prefix.Length + start - 1) == used)
                                {
                                    --start;
                                }

                                var size = end - start;

                                if (used)
                                    operations.Add(new(StackInstruction.Local_Set_Descending(last, size), [], []));

                                operations.Add(
                                    new(StackInstruction.PopMultiple(size), operation.Inputs[start..end], []));

                                end = start;
                            }

                            void StoreLiteral(int local, PineValue value)
                            {
                                var temporary = new PineVirtualValueId(nextValue++);
                                operations.Add(new(StackInstruction.Push_Literal(value), [], [temporary]));
                                operations.Add(new(StackInstruction.Local_Set([local]), [], []));
                                operations.Add(new(StackInstruction.Pop, [temporary], []));
                            }

                            for (var item = buildLayout.CommonPrefix.Length; item < candidate.Prefix.Length; item++)
                            {
                                if (buildLayout.ElementLocals.TryGetValue(item, out var slot))
                                    StoreLiteral(slot, candidate.Prefix[item]);
                            }

                            for (var item = candidate.Length; item < buildLayout.MaxLength; item++)
                            {
                                if (buildLayout.ElementLocals.TryGetValue(item, out var slot))
                                    StoreLiteral(slot, PineValue.EmptyList);
                            }

                            if (buildLayout.LengthLocal is { } lengthLocal)
                            {
                                StoreLiteral(
                                    lengthLocal,
                                    PineValueInProcess.CreateInteger(candidate.Length).Evaluate());
                            }

                            operations.Add(
                                new(
                                    StackInstruction.Push_Literal(PineValue.EmptyList),
                                    [],
                                    operation.Results));

                            continue;
                        }

                        if (operation.Instruction.Kind == StackInstructionKind.Local_Get_Skip_Head_Const &&
                            operation.Results.Length > 1)
                        {
                            var sources = operation.Instruction.LocalIndices;
                            var skip = operation.Instruction.SkipCount!.Value;

                            for (var result = 0; result < sources.Length; ++result)
                            {
                                var read =
                                    projections.TryGetValue((block.Id, index, result), out var origin) &&
                                    layouts[origin.Candidates.First()] is { } layoutForResult
                                    ?
                                    ProjectElement(layoutForResult, skip)
                                    :
                                    StackInstruction.Local_Get_Skip_Head_Const(sources[result], skip);

                                operations.Add(new(read, [], [operation.Results[result]]));
                            }

                            continue;
                        }

                        if (projections.TryGetValue((block.Id, index, 0), out var projected) &&
                            layouts[projected.Candidates.First()] is { } projectionLayout)
                        {
                            var instruction = operation.Instruction;

                            if (operation.Inputs.Length is 1)
                            {
                                operations.Add(new(StackInstruction.Pop, operation.Inputs, []));
                            }

                            var projectedLength = candidates[projected.Candidates.First()].Length;

                            if (instruction.Kind is StackInstructionKind.Length_Equal_Const &&
                                projectionLayout.LengthLocal is { } lengthLocal)
                            {
                                var lengthValue = new PineVirtualValueId(nextValue++);
                                operations.Add(new(StackInstruction.Local_Get(lengthLocal), [], [lengthValue]));

                                operations.Add(
                                    new(
                                        StackInstruction.Equal_Binary_Const(
                                            PineValueInProcess.CreateInteger(instruction.IntegerLiteral!.Value)
                                            .Evaluate()),
                                        [lengthValue],
                                        operation.Results));

                                continue;
                            }

                            var projection =
                                instruction.Kind switch
                                {
                                    StackInstructionKind.Skip_Head_Const or
                                    StackInstructionKind.Local_Get_Skip_Head_Const =>
                                    ProjectElement(projectionLayout, instruction.SkipCount!.Value),

                                    StackInstructionKind.Head_Generic =>
                                    ProjectElement(projectionLayout, 0),

                                    StackInstructionKind.Length when projectionLayout.LengthLocal is { } projectedLengthLocal =>
                                    StackInstruction.Local_Get(projectedLengthLocal),

                                    StackInstructionKind.Length =>
                                    StackInstruction.Push_Literal(
                                        PineValueInProcess.CreateInteger(projectedLength).Evaluate()),

                                    StackInstructionKind.Length_Equal_Const =>
                                    StackInstruction.Push_Literal(
                                        PineValueInProcess.CreateBool(projectedLength == instruction.IntegerLiteral)
                                        .Evaluate()),

                                    _ =>
                                    throw new InvalidOperationException("Unexpected list projection.")
                                };

                            operations.Add(new(projection, [], operation.Results));
                            continue;
                        }

                        operations.Add(operation);
                    }

                    if (returnedBuilders.TryGetValue(block.Id, out var builder) && layouts[builder] is { } layout)
                    {
                        var candidate = candidates[builder];
                        var original = Blocks[candidate.Block.Value].Operations[candidate.OperationIndex].Instruction;
                        var placeholder = TerminatorValue(block, 1);
                        operations.Add(new(StackInstruction.Pop, [placeholder], []));
                        var inputs = ImmutableArray.CreateBuilder<PineVirtualValueId>(candidate.ItemCount);

                        for (var item = candidate.Prefix.Length; item < candidate.Length; item++)
                        {
                            var value = new PineVirtualValueId(nextValue++);
                            operations.Add(new(StackInstruction.Local_Get(layout.ElementLocals[item]), [], [value]));
                            inputs.Add(value);
                        }

                        operations.Add(new(original, inputs.MoveToImmutable(), [new(nextValue++)]));
                    }

                    return operations.Build(block);
                });

        var result = rewritten == Blocks ? this : this with { Blocks = rewritten };
        result.Validate(context);
        return result;
    }

    private static StackInstruction ProjectElement(ListSlotLayout layout, int index) =>
        ProjectElementClamped(layout, Math.Max(0, index));

    private static StackInstruction ProjectElementClamped(ListSlotLayout layout, int index) =>
        index < layout.CommonPrefix.Length
        ?
        StackInstruction.Push_Literal(layout.CommonPrefix[index])
        :
        index < layout.MaxLength
        ?
        StackInstruction.Local_Get(layout.ElementLocals[index])
        :
        StackInstruction.Push_Literal(PineValue.EmptyList);

    private static bool SameOrigin(ListOrigin left, ListOrigin right) =>
        left.MayBeOther == right.MayBeOther &&
        left.Candidates.SetEquals(right.Candidates);

    private static ListOrigin TerminatorInput(
        PineBasicBlock block,
        Dictionary<PineVirtualValueId, ListOrigin> values,
        int depth) =>
        values.GetValueOrDefault(TerminatorValue(block, depth), ListOrigin.Other);

    private static PineVirtualValueId TerminatorValue(PineBasicBlock block, int depth)
    {
        var stack = block.Parameters.ToList();

        foreach (var operation in block.Operations)
        {
            var count = StackInstruction.GetArity(operation.Instruction).InputCount;
            stack.RemoveRange(stack.Count - count, count);
            stack.AddRange(operation.Results);
        }

        return stack[^depth];
    }

    private static (Dictionary<PineVirtualValueId, ListOrigin> Values, Dictionary<int, ListOrigin> Locals)
        TraceListOrigins(
        PineBasicBlock block,
        ListFlowState state,
        Dictionary<PineVirtualValueId, int> candidateByResult,
        Action<int, PineControlFlowOperation, ImmutableArray<ListOrigin>, Dictionary<int, ListOrigin>>? onOperation)
    {
        var values = new Dictionary<PineVirtualValueId, ListOrigin>();
        var locals = new Dictionary<int, ListOrigin>(state.Locals);
        var stack = block.Parameters.ToList();

        for (var index = 0; index < stack.Count; index++)
        {
            values.Add(stack[index], state.Parameters[index]);
        }

        for (var index = 0; index < block.Operations.Length; index++)
        {
            var operation = block.Operations[index];
            var instruction = operation.Instruction;

            onOperation?.Invoke(
                index,
                operation,
                [.. operation.Inputs.Select(input => values.GetValueOrDefault(input, ListOrigin.Other))],
                locals);

            if (instruction.Kind is StackInstructionKind.Local_Set)
            {
                for (var depth = 0; depth < instruction.LocalIndices.Length; depth++)
                {
                    var target = instruction.LocalIndices[depth];
                    var origin = values.GetValueOrDefault(stack[^(depth + 1)], ListOrigin.Other);

                    if (origin.Candidates.Count == 0)
                        locals.Remove(target);

                    else
                        locals[target] = origin;
                }
            }
            else if (instruction.Kind is StackInstructionKind.Local_Set_Literal &&
                instruction.SingleLocalIndex is { } literalLocal)
            {
                locals.Remove(literalLocal);
            }
            else if (instruction.Kind is StackInstructionKind.Local_Int_Add_Const)
            {
                foreach (var local in instruction.LocalIndices)
                    locals.Remove(local);
            }

            for (var resultIndex = 0; resultIndex < operation.Results.Length; resultIndex++)
            {
                var result = operation.Results[resultIndex];

                var origin =
                    candidateByResult.TryGetValue(result, out var candidate)
                    ?
                    ListOrigin.FromCandidate(candidate)
                    :
                    instruction.Kind is StackInstructionKind.Local_Get
                    ?
                    locals.GetValueOrDefault(instruction.LocalIndices[resultIndex], ListOrigin.Other)
                    :
                    ListOrigin.Other;

                values.Add(result, origin);
            }

            var popCount = StackInstruction.GetArity(instruction).InputCount;
            stack.RemoveRange(stack.Count - popCount, popCount);
            stack.AddRange(operation.Results);
        }

        return (values, locals);
    }
}
