using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Numerics;

namespace Pine.Core.Runtime.IntermediateVM;

public sealed partial record PineControlFlowGraph
{
    /// <summary>
    /// Eliminates a local-to-local copy when all reads of the destination stay in the
    /// same block and the source retains its value until the last read.
    /// </summary>
    public PineControlFlowGraph EliminateLocalCopies()
        => EliminateLocalCopies(null);

    private PineControlFlowGraph EliminateLocalCopies(OptimizationContext? context)
    {
        var blocks = Blocks;
        Dictionary<int, PineBlockId?>? owners = null;

        // This pass only removes intra-block copies. Replacing a use by its source
        // in that same block cannot introduce a new cross-block dependency.
        Dictionary<int, PineBlockId?> IndexOwners()
        {
            var result = new Dictionary<int, PineBlockId?>();

            foreach (var candidate in Blocks)
            {
                foreach (var operation in candidate.Operations)
                {
                    foreach (var slot in operation.Instruction.LocalIndices.AsSpan())
                    {
                        if (!result.TryAdd(slot, candidate.Id) && result[slot] != candidate.Id)
                            result[slot] = null;
                    }
                }
            }

            return result;
        }

        foreach (var originalBlock in Blocks)
        {
            var block = originalBlock;

            for (var index = 0; index + 2 < block.Operations.Length; index++)
            {
                var get = block.Operations[index];
                var set = block.Operations[index + 1];
                var pop = block.Operations[index + 2];

                if (get.Instruction.Kind is not StackInstructionKind.Local_Get ||
                    get.Instruction.LocalIndices is not [var source] ||
                    get.Results.Length is not 1 ||
                    set.Instruction.Kind is not StackInstructionKind.Local_Set ||
                    !IsDescendingLocalStore(set.Instruction) ||
                    set.Instruction.LocalIndices is not [var destination] ||
                    !set.Inputs.IsEmpty ||
                    !set.Results.IsEmpty ||
                    source == destination ||
                    pop.Instruction.Kind is not StackInstructionKind.Pop ||
                    pop.Instruction.PopCount is not 1 ||
                    pop.Inputs.Length is not 1 ||
                    pop.Inputs[0] != get.Results[0] ||
                    !pop.Results.IsEmpty)
                {
                    continue;
                }

                owners ??= IndexOwners();

                if (owners[destination] != block.Id)
                    continue;

                var lastRead = -1;
                var safe = true;

                for (var otherIndex = 0; otherIndex < block.Operations.Length; otherIndex++)
                {
                    var instruction = block.Operations[otherIndex].Instruction;

                    if (WritesLocal(instruction, destination) && otherIndex != index + 1)
                    {
                        safe = false;
                        break;
                    }

                    if (!ReadLocals(instruction).Contains(destination))
                        continue;

                    if (otherIndex <= index + 2)
                    {
                        safe = false;
                        break;
                    }

                    lastRead = otherIndex;
                }

                if (!safe || lastRead < 0 ||
                    block.Operations.Skip(index + 3).Take(lastRead - index - 2)
                    .Any(operation => WritesLocal(operation.Instruction, source)))
                {
                    continue;
                }

                var operations = ImmutableArray.CreateBuilder<PineControlFlowOperation>();

                for (var operationIndex = 0; operationIndex < block.Operations.Length; operationIndex++)
                {
                    if (operationIndex >= index && operationIndex <= index + 2)
                    {
                        continue;
                    }

                    var operation = block.Operations[operationIndex];

                    if (operationIndex > index + 2 &&
                        operationIndex <= lastRead &&
                        operation.Instruction.Kind is
                        (StackInstructionKind.Local_Get or
                        StackInstructionKind.Local_Get_Skip_Head_Const) &&
                        operation.Instruction.LocalIndices.Contains(destination))
                    {
                        operation =
                            operation with
                            {
                                Instruction =
                                operation.Instruction with
                                {
                                    LocalIndices =
                                    [
                                    .. operation.Instruction.LocalIndices.Select(
                                        local => local == destination ? source : local)
                                    ]
                                }
                            };
                    }

                    operations.Add(operation);
                }

                block = block with { Operations = operations.ToImmutable() };
                blocks = blocks.SetItem(block.Id.Value, block);
                index = -1;
            }
        }

        var result = blocks == Blocks ? this : this with { Blocks = blocks };
        result.Validate(context);
        return result;
    }

    private static bool WritesLocal(StackInstruction instruction, int index) =>
        instruction.Kind is
        StackInstructionKind.Local_Set or StackInstructionKind.Local_Set_Literal or
        StackInstructionKind.Local_Int_Add_Const &&
        instruction.LocalIndices.Contains(index);

    /// <summary>
    /// Fuses local reads followed by a constant list projection before assigning jump offsets.
    /// </summary>
    public PineControlFlowGraph FuseLocalListProjections()
        => FuseLocalListProjections(null);

    private PineControlFlowGraph FuseLocalListProjections(OptimizationContext? context)
    {
        var blocks =
            RewriteBlocks(
                block =>
                {
                    var operations = new OperationBuilder(block.Operations);

                    for (var index = 0; index < block.Operations.Length; index++)
                    {
                        var get = block.Operations[index];

                        if (index + 1 < block.Operations.Length &&
                            get.Instruction.Kind is StackInstructionKind.Local_Get &&
                            get.Instruction.LocalIndices.Length is 1 &&
                            get.Instruction.SingleLocalIndex is var local &&
                            get.Results.Length is 1 &&
                            block.Operations[index + 1] is { } projection &&
                            projection.Instruction.Kind is StackInstructionKind.Skip_Head_Const &&
                            projection.Instruction.SkipCount is { } skip &&
                            projection.Inputs.Length is 1 &&
                            projection.Inputs[0] == get.Results[0])
                        {
                            operations.Add(
                                new(
                                    StackInstruction.Local_Get_Skip_Head_Const(local, skip),
                                    [],
                                    projection.Results));

                            index++;
                            continue;
                        }

                        operations.Add(get);
                    }

                    return operations.Build(block);
                });

        var result = blocks == Blocks ? this : this with { Blocks = blocks };
        result.Validate(context);
        return result;
    }

    /// <summary>
    /// Stores a discarded sequence of literal stack values directly in the corresponding
    /// locals, so ordinary local liveness can remove individual unused destinations.
    /// </summary>
    public PineControlFlowGraph FuseLiteralLocalStores()
        => FuseLiteralLocalStores(null);

    private PineControlFlowGraph FuseLiteralLocalStores(OptimizationContext? context)
    {
        Validate(context);

        var changed = false;

        var blocks =
            RewriteBlocks(
                block =>
                {
                    var operations = new OperationBuilder(block.Operations);

                    for (var index = 0; index < block.Operations.Length; index++)
                    {
                        var store = block.Operations[index];

                        if (IsDescendingLocalStore(store.Instruction) &&
                            store.Instruction.LocalIndices[0] is var highest &&
                            store.Instruction.LocalIndices.Length is > 0 and var count &&
                            store.Inputs.IsEmpty && store.Results.IsEmpty &&
                            index + 1 < block.Operations.Length &&
                            block.Operations[index + 1] is { } pop &&
                            pop.Instruction.Kind is StackInstructionKind.Pop &&
                            pop.Instruction.PopCount is { } popCount &&
                            popCount >= count &&
                            pop.Inputs.Length == popCount &&
                            pop.Results.IsEmpty &&
                            operations.Count >= count)
                        {
                            var literalProducers =
                                Enumerable.Range(operations.Count - count, count)
                                .Select(position => operations[position]).ToArray();

                            if (literalProducers.Select(
                                (producer, position) =>
                                producer.Instruction.Kind is StackInstructionKind.Push_Literal &&
                                producer.Instruction.Literal is not null &&
                                producer.Inputs.IsEmpty &&
                                producer.Results.Length is 1 &&
                                producer.Results[0] == pop.Inputs[popCount - count + position])
                                .All(matches => matches))
                            {
                                operations.RemoveRange(operations.Count - count, count);

                                if (popCount > count)
                                {
                                    operations.Add(
                                        pop with
                                        {
                                            Instruction = StackInstruction.PopMultiple(popCount - count),
                                            Inputs = pop.Inputs[..(popCount - count)]
                                        });
                                }

                                for (var position = 0; position < count; position++)
                                {
                                    operations.Add(
                                        new PineControlFlowOperation(
                                            StackInstruction.Local_Set_Literal(
                                                highest - count + position + 1,
                                                literalProducers[position].Instruction.Literal!.Evaluate()),
                                            [],
                                            []));
                                }

                                index++;
                                changed = true;
                                continue;
                            }
                        }

                        operations.Add(store);
                    }

                    return operations.Build(block);
                });

        if (!changed)
        {
            return this;
        }

        var result = this with { Blocks = blocks };
        result.Validate(context);
        return result;
    }

    private readonly record struct LocalUpdateSource(int LocalIndex, BigInteger? Increment);

    /// <summary>
    /// Replaces a discarded descending store of unchanged locals and independent constant
    /// increments with updates to just the affected locals.
    /// </summary>
    public PineControlFlowGraph FuseDescendingLocalIntegerAdditions(int parameterCount)
        => FuseDescendingLocalIntegerAdditions(parameterCount, null);

    private PineControlFlowGraph FuseDescendingLocalIntegerAdditions(int parameterCount, OptimizationContext? context)
    {
        Validate(context);

        var initializedAtEntry = DefinitelyInitializedLocals(parameterCount, context);
        ImmutableArray<PineBasicBlock>.Builder? blocks = null;

        foreach (var block in Blocks)
        {
            var initialized = initializedAtEntry[block.Id.Value]?.Clone() ?? default;
            var operations = new OperationBuilder(block.Operations);
            var blockChanged = false;

            for (var index = 0; index < block.Operations.Length; index++)
            {
                var store = block.Operations[index];

                if (IsDescendingLocalStore(store.Instruction) &&
                    store.Instruction.LocalIndices[0] is var highest &&
                    store.Instruction.LocalIndices.Length is > 0 and var count &&
                    store.Inputs.IsEmpty && store.Results.IsEmpty &&
                    index + 1 < block.Operations.Length &&
                    block.Operations[index + 1] is { } pop &&
                    pop.Instruction.Kind is StackInstructionKind.Pop &&
                    pop.Instruction.PopCount == count &&
                    pop.Inputs.Length == count &&
                    pop.Results.IsEmpty &&
                    TryGetDiscardedLocalUpdates(
                        block.Operations,
                        index,
                        highest,
                        count,
                        pop.Inputs,
                        initialized,
                        out var start,
                        out var updates))
                {
                    // Only remove operations that are still immediately before this store.
                    var removedCount = index - start;

                    if (removedCount <= operations.Count &&
                        Enumerable.Range(0, removedCount).All(
                            offset =>
                            ReferenceEquals(
                                operations[operations.Count - removedCount + offset],
                                block.Operations[start + offset])))
                    {
                        operations.RemoveRange(operations.Count - removedCount, removedCount);

                        foreach (var update in updates)
                        {
                            var instruction =
                                StackInstruction.Local_Int_Add_Const(
                                    update.LocalIndex,
                                    update.Increment!.Value);

                            operations.Add(new PineControlFlowOperation(instruction, [], []));
                            AddWrittenLocals(instruction, ref initialized);
                        }

                        index++;
                        blockChanged = true;
                        continue;
                    }
                }

                operations.Add(store);
                AddWrittenLocals(store.Instruction, ref initialized);
            }

            if (blockChanged)
            {
                blocks ??= Blocks.ToBuilder();
                blocks[block.Id.Value] = operations.Build(block);
            }
        }

        if (blocks is null)
        {
            return this;
        }

        var result = this with { Blocks = blocks.ToImmutable() };
        result.Validate(context);
        return result;
    }

    private static bool TryGetDiscardedLocalUpdates(
        ImmutableArray<PineControlFlowOperation> operations,
        int storeIndex,
        int highest,
        int count,
        ImmutableArray<PineVirtualValueId> discarded,
        LocalSet initialized,
        out int start,
        out List<LocalUpdateSource> updates)
    {
        start = storeIndex;
        updates = [];

        var sources = new LocalUpdateSource[count];

        for (var position = count - 1; position >= 0; position--)
        {
            BigInteger? increment = null;

            if (start > 0 &&
                operations[start - 1] is { } add &&
                add.Instruction.Kind is StackInstructionKind.Int_Add_Const &&
                add.Instruction.IntegerLiteral is { } literal &&
                add.Inputs.Length == 1 &&
                add.Results.Length == 1 &&
                add.Results[0] == discarded[position])
            {
                increment = literal;
                start--;
            }

            var value =
                increment is null
                ?
                discarded[position]
                :
                operations[start].Inputs[0];

            var destination = highest - count + position + 1;

            if (start == 0 ||
                operations[start - 1] is not { } get ||
                get.Instruction.Kind is not StackInstructionKind.Local_Get ||
                get.Instruction.LocalIndices.Length is not 1 ||
                get.Instruction.SingleLocalIndex != destination ||
                !get.Inputs.IsEmpty ||
                get.Results.Length != 1 ||
                get.Results[0] != value ||
                !initialized.Contains(destination))
            {
                return false;
            }

            start--;
            sources[position] = new LocalUpdateSource(destination, increment);
        }

        if (!sources.Any(source => source.Increment is not null))
        {
            return false;
        }

        updates.AddRange(sources.Where(source => source.Increment is not null));
        return true;
    }

    /// <summary>
    /// Fuses a local increment and its immediately discarded stack result into one local update.
    /// </summary>
    public PineControlFlowGraph FuseLocalIntegerAdditions()
        => FuseLocalIntegerAdditions(null);

    private PineControlFlowGraph FuseLocalIntegerAdditions(OptimizationContext? context)
    {
        var blocks =
            RewriteBlocks(
                block =>
                {
                    var operations = new OperationBuilder(block.Operations);

                    for (var index = 0; index < block.Operations.Length; index++)
                    {
                        if (index + 3 < block.Operations.Length &&
                            block.Operations[index] is { } get &&
                            get.Instruction.Kind is StackInstructionKind.Local_Get &&
                            get.Instruction.LocalIndices.Length is 1 &&
                            get.Instruction.SingleLocalIndex is >= 0 and var local &&
                            get.Inputs.IsEmpty &&
                            get.Results.Length is 1 &&
                            block.Operations[index + 1] is { } add &&
                            add.Instruction.Kind is StackInstructionKind.Int_Add_Const &&
                            add.Instruction.IntegerLiteral is { } increment &&
                            add.Inputs.Length is 1 &&
                            add.Inputs[0] == get.Results[0] &&
                            add.Results.Length is 1 &&
                            block.Operations[index + 2] is { } set &&
                            set.Instruction.Kind is StackInstructionKind.Local_Set &&
                            set.Instruction.LocalIndices.Length is 1 &&
                            set.Instruction.SingleLocalIndex == local &&
                            set.Inputs.IsEmpty &&
                            set.Results.IsEmpty &&
                            block.Operations[index + 3] is { } pop &&
                            pop.Instruction.Kind is StackInstructionKind.Pop &&
                            pop.Instruction.PopCount is 1 &&
                            pop.Inputs.Length is 1 &&
                            pop.Inputs[0] == add.Results[0] &&
                            pop.Results.IsEmpty)
                        {
                            operations.Add(
                                new(
                                    StackInstruction.Local_Int_Add_Const(local, increment),
                                    [],
                                    []));

                            index += 3;
                            continue;
                        }

                        operations.Add(block.Operations[index]);
                    }

                    return operations.Build(block);
                });

        var result = blocks == Blocks ? this : this with { Blocks = blocks };
        result.Validate(context);
        return result;
    }

    private static bool IsDescendingLocalStore(StackInstruction instruction) =>
        instruction.Kind is StackInstructionKind.Local_Set &&
        !instruction.LocalIndices.IsDefaultOrEmpty &&
        instruction.LocalIndices.Select((local, depth) => local == instruction.LocalIndices[0] - depth).All(
            equal => equal);
}
