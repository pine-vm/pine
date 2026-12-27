using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using System.Collections.Generic;

using Function = Pine.Core.DotNet.PineCSharpCompiler.Function;
using LocalType = Pine.Core.DotNet.PineCSharpLocalType;

namespace Pine.Core.DotNet;

internal sealed partial class PineCSharpEmitter
{
    private readonly record struct ValueBinding(
        int Local,
        PineValue? Literal = null,
        PineVirtualValueId? Projection = null,
        bool IsStore = false);

    /// <summary>Storage-free names for block values that are already available in native locals.</summary>
    private sealed class PineCSharpValueBindings
    {
        private readonly Dictionary<PineVirtualValueId, ValueBinding>?[] _aliases;

        private readonly HashSet<PineVirtualValueId> _methodScope = [];

        private readonly Dictionary<PineVirtualValueId, (LocalType Type, int Index)> _scratch = [];

        private readonly Dictionary<LocalType, int> _scratchCounts = [];

        public readonly HashSet<int> WrittenLocals = [];

        public PineCSharpValueBindings(
            Function function,
            PineCSharpFunctionPlan plan,
            IReadOnlyDictionary<string, LocalType> types)
        {
            _aliases = new Dictionary<PineVirtualValueId, ValueBinding>?[function.Graph.Blocks.Length];
            var definitions = new HashSet<PineVirtualValueId>();
            var parameterCount = function.Prepared.Parameters.ParamsPaths.Count;

            foreach (var block in plan.Blocks)
            {
                if (plan.DirectReturns.ContainsKey(block.Id))
                    continue;

                var aliases = BindLeadingStore(block);
                var projections = FindRepeatedProjections(block);
                Dictionary<int, int>? changingWrites = null;

                if (StoresParameter(block, parameterCount))
                {
                    changingWrites = [];
                    PineControlFlowGraph.CountChangingLocalWrites(block, changingWrites);
                }

                foreach (var parameter in block.Parameters)
                {
                    if (aliases?.ContainsKey(parameter) != true)
                        _methodScope.Add(parameter);
                }

                if (block.Terminator is PineControlFlowTerminator.ValueMap map && !definitions.Add(map.Result))
                    _methodScope.Add(map.Result);

                HashSet<int>? written = null;

                for (var index = block.Operations.Length - 1; index >= 0; index--)
                {
                    var operation = block.Operations[index];
                    var instruction = operation.Instruction;

                    if (instruction.Kind is
                        StackInstructionKind.Local_Set or StackInstructionKind.Local_Set_Literal or
                        StackInstructionKind.Local_Int_Add_Const)
                    {
                        foreach (var slot in instruction.LocalIndices)
                        {
                            if (changingWrites is not null && !changingWrites.ContainsKey(slot))
                                continue;

                            (written ??= []).Add(slot);
                            WrittenLocals.Add(slot);
                        }
                    }

                    for (var output = 0; output < operation.Results.Length; output++)
                    {
                        var value = operation.Results[output];

                        if (projections?.TryGetValue(value, out var projection) == true)
                        {
                            (aliases ??= []).Add(value, new(-1, Projection: projection));
                        }
                        else if (instruction.Kind == StackInstructionKind.Local_Get &&
                            written?.Contains(instruction.LocalIndices[output]) != true &&
                            types.GetValueOrDefault(RawValue(function, value)) ==
                            types.GetValueOrDefault(RawLocal(function, instruction.LocalIndices[output])))
                        {
                            (aliases ??= []).Add(value, new(instruction.LocalIndices[output]));
                        }
                        else if (instruction.Kind == StackInstructionKind.Push_Literal &&
                            instruction.Literal is { } wrapped &&
                            BindableLiteral(wrapped.Evaluate(), types.GetValueOrDefault(RawValue(function, value))))
                        {
                            (aliases ??= []).Add(value, new(-1, wrapped.Evaluate()));
                        }
                        else if (instruction.Kind != StackInstructionKind.Local_Get_Skip_Head_Const &&
                            operation.Results.Length == 1 && index + 1 < block.Operations.Length &&
                            block.Operations[index + 1] is
                            {
                                Instruction: { Kind: StackInstructionKind.Local_Set, PopCount: 1, LocalIndices: [var slot] },
                                Inputs: [var input]
                            } &&
                            input == value &&
                            types.GetValueOrDefault(RawValue(function, value)) ==
                            types.GetValueOrDefault(RawLocal(function, slot)))
                        {
                            (aliases ??= []).Add(value, new(slot, IsStore: true));
                        }
                        else if (!definitions.Add(value))
                            _methodScope.Add(value);
                    }
                }

                _aliases[block.Id.Value] = aliases;
            }

            if (plan.Blocks.Count >= 8)
            {
                var next = new Dictionary<LocalType, int>();

                foreach (var block in plan.Blocks)
                {
                    next.Clear();

                    for (var operationIndex = 0; operationIndex < block.Operations.Length; operationIndex++)
                    {
                        var operation = block.Operations[operationIndex];

                        if (operationIndex + 1 == block.Operations.Length &&
                            block.Terminator is PineControlFlowTerminator.ConditionalJump &&
                            operation.Instruction.Kind is
                            StackInstructionKind.Int_Less_Than_Binary or
                            StackInstructionKind.Int_Less_Than_Const or StackInstructionKind.Int_Less_Than_Or_Equal_Binary or
                            StackInstructionKind.Int_Less_Than_Or_Equal_Const or StackInstructionKind.Int_Greater_Than_Or_Equal_Const)
                        {
                            continue;
                        }

                        foreach (var result in operation.Results)
                        {
                            if (_methodScope.Contains(result) || _aliases[block.Id.Value]?.ContainsKey(result) == true)
                                continue;

                            var type = types.GetValueOrDefault(RawValue(function, result));
                            var index = next.GetValueOrDefault(type);
                            _scratch[result] = (type, index);
                            next[type] = index + 1;
                        }
                    }

                    foreach (var (type, count) in next)
                    {
                        if (_scratchCounts.GetValueOrDefault(type) < count)
                            _scratchCounts[type] = count;
                    }
                }
            }

            Dictionary<PineVirtualValueId, ValueBinding>? BindLeadingStore(PineBasicBlock block)
            {
                if (block.Operations.IsEmpty ||
                    block.Operations[0].Instruction is
                    not
                    { Kind: StackInstructionKind.Local_Set, LocalIndices: { Length: > 0 } destinations } store ||
                    store.PopCount != destinations.Length ||
                    block.Parameters.Length < destinations.Length)
                {
                    return null;
                }

                Dictionary<PineVirtualValueId, ValueBinding>? bindings = null;

                for (var index = 0; index < destinations.Length; index++)
                {
                    var local = destinations[index];
                    var value = block.Parameters[block.Parameters.Length - index - 1];

                    for (var previous = 0; previous < index; previous++)
                    {
                        if (destinations[previous] == local)
                            return null;
                    }

                    if (types.GetValueOrDefault(RawValue(function, value)) !=
                        types.GetValueOrDefault(RawLocal(function, local)))
                    {
                        return null;
                    }

                    (bindings ??= []).Add(value, new(local));
                }

                return bindings;
            }
        }

        private static bool StoresParameter(PineBasicBlock block, int parameterCount)
        {
            foreach (var operation in block.Operations)
            {
                if (operation.Instruction.Kind == StackInstructionKind.Local_Set)
                {
                    foreach (var local in operation.Instruction.LocalIndices)
                    {
                        if (local < parameterCount)
                            return true;
                    }
                }
            }

            return false;
        }

        private static Dictionary<PineVirtualValueId, PineVirtualValueId>? FindRepeatedProjections(
            PineBasicBlock block)
        {
            Dictionary<int, int>? changedAt = null;
            Dictionary<(int Slot, int Version, int Skip), PineVirtualValueId>? available = null;
            Dictionary<PineVirtualValueId, PineVirtualValueId>? reused = null;

            for (var index = 0; index < block.Operations.Length; index++)
            {
                var operation = block.Operations[index];
                var instruction = operation.Instruction;

                if (instruction.Kind is
                    StackInstructionKind.Local_Set or StackInstructionKind.Local_Set_Literal or
                    StackInstructionKind.Local_Int_Add_Const)
                {
                    foreach (var slot in instruction.LocalIndices)
                        (changedAt ??= [])[slot] = index + 1;
                }
                else if (instruction.Kind == StackInstructionKind.Local_Get_Skip_Head_Const)
                {
                    for (var output = 0; output < operation.Results.Length; output++)
                    {
                        var slot = instruction.LocalIndices[output];
                        var key = (slot, changedAt?.GetValueOrDefault(slot) ?? 0, instruction.SkipCount!.Value);
                        var value = operation.Results[output];
                        available ??= [];

                        if (available.TryGetValue(key, out var first))
                            (reused ??= []).Add(value, first);

                        else
                            available.Add(key, value);
                    }
                }
            }

            return reused;
        }

        private static bool BindableLiteral(PineValue value, LocalType type) =>
            type switch
            {
                LocalType.Pine => true,

                LocalType.Boolean =>
                value.Equals(PineKernelValues.TrueValue) || value.Equals(PineKernelValues.FalseValue),

                LocalType.Integer =>
                IntegerEncoding.ParseSignedIntegerStrict(value).IsOkOrNullable() is { } integer &&
                integer > int.MinValue && integer <= int.MaxValue,

                _ =>
                false
            };

        public IReadOnlyDictionary<PineVirtualValueId, ValueBinding>? Aliases(PineBlockId block) =>
            _aliases[block.Value];

        public IEnumerable<PineVirtualValueId> MethodScope => _methodScope;

        public bool IsBlockScoped(PineVirtualValueId value) => !_methodScope.Contains(value);

        public bool TryScratch(PineVirtualValueId value, out (LocalType Type, int Index) scratch) =>
            _scratch.TryGetValue(value, out scratch);

        public IEnumerable<KeyValuePair<LocalType, int>> ScratchCounts => _scratchCounts;
    }

    private static string Scratch(Function function, LocalType type, int index) =>
        "temporary_" + function.Identity.Index + "_" + (int)type + "_" + index;
}
