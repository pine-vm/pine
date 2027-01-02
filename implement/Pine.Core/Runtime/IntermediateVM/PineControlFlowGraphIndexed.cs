using Pine.Core.CodeAnalysis;
using Pine.Core.Internal;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Numerics;

using Kind = Pine.Core.Runtime.IntermediateVM.StackInstructionKind;
using Move = Pine.Core.Runtime.IntermediateVM.InstructionOperands.Move;

namespace Pine.Core.Runtime.IntermediateVM;

public sealed partial record PineControlFlowGraph
{
    /// <summary>
    /// Assign slots directly from the graph. Branches name block IDs until
    /// instruction selection, move scheduling and literal fusion are complete.
    /// </summary>
    public StackFrameInstructions LowerToFrame(
        StaticFunctionInterface parameters,
        PineValueClass? constraint,
        ReturnValueLayout returns)
    {
        Validate();
        var predecessors = BuildPredecessors();
        var live = AnalyzeLocalLiveness(null, predecessors: predecessors);
        var parameterCount = parameters.ParamsPaths.Count;
        var locals = parameterCount;
        var homes = new Dictionary<int, int>();

        for (var i = 0; i < parameterCount; ++i)
            homes.Add(i, i);

        foreach (var block in Blocks)
        {
            foreach (var operation in block.Operations)
            {
                locals = StackFrameInstructions.IncludeLocals(locals, operation.Instruction, block.Id.Value);

                foreach (var local in ReadLocals(operation.Instruction))
                {
                    if (live.LiveIn[Entry.Value].Contains(local) && local >= parameterCount)
                        throw new InvalidOperationException("Uninitialized local at frame entry: " + local);

                    if (live.LiveIn[block.Id.Value].Contains(local))
                        homes.TryAdd(local, homes.Count);
                }
            }
        }

        var program = new ValueProgram(homes.Count, Blocks.Length);
        var maxDepth = 0;

        for (var index = 0; index < Blocks.Length; ++index)
        {
            var first = index;
            var block = Blocks[index];
            var values = new ValueBlock(block, homes);
            var pc = 0;
            BigInteger? length;

            while (true)
            {
                var operations = block.Operations.AsSpan();
                length = FusedLengthComparison(block);

                if (length is not null)
                    operations = operations[..^1];

                for (var op = 0; op < operations.Length;)
                {
                    var next = LogicalOperationEnd(operations, op);

                    for (; op < next; ++op)
                        values.Append(operations[op], pc);

                    ++pc;
                }

                // With no other entrance, the continuation can use the caller's
                // live definitions directly, including across a cached return.
                if (block.Terminator is not PineControlFlowTerminator.Invoke call ||
                    call.Continuation.Value != index + 1 || predecessors[call.Continuation].Count != 1 ||
                    StackInstruction.GetArity(call.Instruction).OutputCount != 1)
                {
                    break;
                }

                block = Blocks[++index];
                values.ContinueAfterCall(call, block, pc++);
            }

            var terminator = LowerTerminator(block, length);
            var exit = values.Finish(block.Terminator, terminator, live.LiveOut[block.Id.Value]);
            maxDepth = Math.Max(maxDepth, values.MaxDepth);
            program.Emit(first, values, exit, terminator, pc, block.Terminator is PineControlFlowTerminator.TailInvoke);
        }

        return
            new StackFrameInstructions(
                parameters,
                constraint,
                returns,
                checked(locals + maxDepth),
                homes.Count,
                program.SlotCount,
                program.Link(),
                program.Operands,
                program.WordSlotCount);
    }

    private static StackInstruction? LowerTerminator(PineBasicBlock block, BigInteger? length)
    {
        if (RequiredFallthroughTarget(block.Terminator) is { } next && next.Value != block.Id.Value + 1)
            throw new InvalidOperationException($"Invalid fall-through from block {block.Id.Value}.");

        return block.Terminator switch
        {
            PineControlFlowTerminator.Return returned =>
            StackInstruction.Return with { TakeCount = returned.ValueCount },

            PineControlFlowTerminator.Jump jump =>
            jump.IsFallThrough ? null : StackInstruction.Jump_Unconditional(jump.Target.Value),

            PineControlFlowTerminator.ConditionalJump conditional =>
            length is { } size
            ?
            StackInstruction.Jump_If_Length_Equal(conditional.Branch.Value, size)
            :
            StackInstruction.Jump_If_Equal(conditional.Branch.Value, conditional.Literal),

            PineControlFlowTerminator.Switch choice =>
            choice.Kind == PineSwitchKind.SliceSkipVarEqual
            ?
            StackInstruction.Switch_Jump_If_Slice_Skip_Var_Equal_Const(
                [.. choice.Cases.Select(item => new SliceSwitchCase(item.Literal, item.Target.Value))],
                choice.SkipCountMultiplier)
            :
            new(
                Kind.Switch_Jump_If_Equal_Const,
                SwitchJumpTable: choice.Cases.ToImmutableDictionary(item => item.Literal, item => item.Target.Value)),

            PineControlFlowTerminator.ValueMap map =>
            StackInstruction.Select_Value_Const(map.Map, jumpOffset: map.Fallback.Value),

            PineControlFlowTerminator.Invoke invoke => invoke.Instruction,
            PineControlFlowTerminator.TailInvoke tail => tail.InvokeInstruction,

            _ =>
            throw new NotImplementedException("LowerTerminator does not handle: " + block.Terminator.GetType().Name)
        };
    }

    private sealed class Definition(int slot, int position, StackInstruction? producer, Definition[] inputs)
    {
        public StackInstruction? Producer = producer;

        public Definition[] Inputs = inputs;

        public readonly int Position = position;

        public int Uses;

        public int Builds;

        public bool Elided;

        public WordRegion? Word;

        public int Slot = slot;

        public int Preferred = -1;

        public int LastUse = -1;
    }

    private readonly record struct ValueExit(
        Definition[] Inputs,
        Dictionary<int, Definition> Arguments,
        int ResultStart);

    private sealed class ValueBlock
    {
        private readonly Dictionary<int, int> _homes;

        private readonly List<Definition> _stack = [];

        private readonly Dictionary<PineVirtualValueId, Definition> _values = [];

        private readonly Dictionary<int, Definition> _versions = [];

        public readonly List<Definition> Definitions = [];

        public readonly List<Definition> Parameters = [];

        public int MaxDepth { get; private set; }

        public int Depth => _stack.Count;

        public ValueBlock(PineBasicBlock block, Dictionary<int, int> homes)
        {
            _homes = homes;

            foreach (var id in block.Parameters)
                Push(id, Parameter(homes.Count + Depth));
        }

        private Definition Parameter(int slot)
        {
            var value = new Definition(slot, -1, null, []);
            Parameters.Add(value);
            return value;
        }

        private Definition Local(int local)
        {
            if (!_versions.TryGetValue(local, out var value))
                _versions.Add(local, value = Parameter(_homes[local]));

            return value;
        }

        private void Push(PineVirtualValueId id, Definition value)
        {
            _values.Add(id, value);
            _stack.Add(value);
            MaxDepth = Math.Max(MaxDepth, Depth);
        }

        public void ContinueAfterCall(PineControlFlowTerminator.Invoke call, PineBasicBlock continuation, int pc)
        {
            var inputs = new Definition[call.Inputs.Length];

            for (var i = 0; i < inputs.Length; ++i)
            {
                inputs[i] = _values[call.Inputs[i]];
                ++inputs[i].Uses;
            }

            var result = new Definition(-1, pc, call.Instruction, inputs);
            Definitions.Add(result);
            _stack.Clear();

            foreach (var argument in call.Arguments.AsSpan()[..^1])
                _stack.Add(_values[argument]);

            _stack.Add(result);
            MaxDepth = Math.Max(MaxDepth, Depth);
            _values.Clear();

            for (var i = 0; i < Depth; ++i)
                _values.Add(continuation.Parameters[i], _stack[i]);
        }

        public void Append(PineControlFlowOperation operation, int pc)
        {
            var instruction = operation.Instruction;

            Definition Define(StackInstruction op, Definition[] inputs)
            {
                // Keep a projection as a use of the original component, even
                // across a call. Unused names, tags and enclosing builds then
                // have no live user and need neither a slot nor an assignment.
                if (op.Kind is Kind.Head_Generic or Kind.Skip_Head_Const &&
                    inputs[0].Producer is { Kind: Kind.Build_List or Kind.Build_List_With_Prefix } builder)
                {
                    var index = Math.Max(0, op.SkipCount ?? 0);
                    var prefix = builder.Literal?.ListItemsOrNull();
                    var offset = index - (prefix?.Count ?? 0);

                    if ((uint)offset < (uint)inputs[0].Inputs.Length)
                        return inputs[0].Inputs[offset];

                    var literal = offset < 0 ? prefix![index] : PineValueInProcess.EmptyList;
                    return Define(new(Kind.Push_Literal, Literal: literal), []);
                }

                var value = new Definition(-1, pc, op, inputs);

                foreach (var input in inputs)
                    ++input.Uses;

                if (op.Kind == Kind.Build_List)
                    value.Builds = 1;

                else if (op.Kind == Kind.Concat_Binary && inputs[0].Builds > 0 && inputs[1].Builds > 0 &&
                    inputs[0].Uses == 1 && inputs[1].Uses == 1)
                {
                    value.Builds = inputs[0].Builds + inputs[1].Builds;
                }

                Definitions.Add(value);
                return value;
            }

            switch (instruction.Kind)
            {
                case Kind.Local_Get:
                case Kind.Local_Get_Skip_Head_Const:
                    for (var index = 0; index < instruction.LocalIndices.Length; index++)
                    {
                        var value = Local(instruction.LocalIndices[index]);

                        if (instruction.Kind == Kind.Local_Get_Skip_Head_Const)
                            value = Define(StackInstruction.Skip_Head_Const(instruction.SkipCount!.Value), [value]);

                        Push(operation.Results[index], value);
                    }

                    return;

                case Kind.Local_Set:

                    // Stores may peek without consuming, or discard more values than they read.
                    for (var index = 0; index < instruction.LocalIndices.Length; index++)
                        _versions[instruction.LocalIndices[index]] = _stack[^(index + 1)];

                    break;

                case Kind.Local_Set_Literal:
                    _versions[instruction.SingleLocalIndex] =
                        Define(new(Kind.Push_Literal, Literal: instruction.Literal), []);

                    break;

                case Kind.Local_Int_Add_Const:
                    foreach (var local in instruction.LocalIndices)
                    {
                        _versions[local] =
                            Define(
                                StackInstruction.Int_Add_Const(instruction.IntegerLiteral!.Value),
                                [
                                Local(local)
                                ]);
                    }

                    break;

                case Kind.Pop:
                    break;

                default:
                    var inputs = new Definition[operation.Inputs.Length];

                    for (var index = 0; index < inputs.Length; ++index)
                        inputs[index] = _values[operation.Inputs[index]];

                    var result = Define(instruction, inputs);
                    _stack.RemoveRange(Depth - inputs.Length, inputs.Length);

                    if (operation.Results.Length == 1)
                        Push(operation.Results[0], result);

                    else if (!operation.Results.IsEmpty)
                    {
                        throw new InvalidOperationException(
                            "Unexpected multiple ordinary results: " + instruction.Kind);
                    }

                    return;
            }

            _stack.RemoveRange(Depth - operation.Inputs.Length, operation.Inputs.Length);
        }

        public ValueExit Finish(PineControlFlowTerminator control, StackInstruction? terminator, LocalSet liveOut)
        {
            var effect = terminator is null ? default : StackInstruction.GetArity(terminator);
            var baseDepth = Depth - effect.InputCount;
            var inputs = new Definition[effect.InputCount];
            _stack.CopyTo(baseDepth, inputs, 0, inputs.Length);
            var arguments = new Dictionary<int, Definition>();

            foreach (var (slot, value) in _versions)
            {
                if (liveOut.Contains(slot))
                    arguments.Add(_homes[slot], value);
            }
            // Each successor's prefix uses the same ABI. The trailing values of
            // an invocation or a successful map lookup are defined on that edge.
            foreach (var edge in Successors(control))
            {
                for (var i = 0; i < baseDepth; ++i)
                {
                    var argument = _values[edge.Arguments[i]];

                    if (!arguments.TryAdd(_homes.Count + i, argument) && arguments[_homes.Count + i] != argument)
                        throw new InvalidOperationException("Conflicting outgoing argument order.");
                }
            }

            foreach (var (slot, value) in arguments)
            {
                value.Preferred = slot;
                value.LastUse = Definitions.Count;
                ++value.Uses;
            }

            foreach (var value in inputs)
            {
                value.LastUse = Definitions.Count;
                ++value.Uses;
            }

            // Work backwards from users, not stack pops. This also removes the
            // unobserved placeholders left by graph scalar replacement.
            for (var index = Definitions.Count - 1; index >= 0; --index)
            {
                var value = Definitions[index];

                if (value.Elided || value.LastUse < 0 && IsDiscardable(value.Producer!))
                    continue;

                if (value.LastUse >= 0)
                    value.Word = WordRegion.TryCreate(value);

                if (value.Builds > 1 && value.LastUse >= 0)
                    ReifyFixedList(value);

                if (value.Producer!.Kind is Kind.Build_List or Kind.Build_List_With_Prefix)
                    ContractListLiterals(value);

                value.LastUse = Math.Max(value.LastUse, index);

                foreach (var input in value.Inputs)
                    input.LastUse = Math.Max(input.LastUse, index);
            }

            MaxDepth = Math.Max(MaxDepth, baseDepth + effect.OutputCount);
            return new(inputs, arguments, _homes.Count + baseDepth);
        }

        private static void ContractListLiterals(Definition list)
        {
            if (!Array.Exists(
                list.Inputs,
                static input => input.Producer is { Kind: Kind.Push_Literal, Literal: not null }))
            {
                return;
            }

            var prefix =
                list.Producer!.Kind == Kind.Build_List_With_Prefix
                ?
                list.Producer.Literal?.ListItemsOrNull() ??
                throw new InvalidOperationException("Missing list prefix.")
                :
                null;

            var prefixCount = prefix?.Count ?? 0;
            var literals = new List<PineValueInProcess>(prefixCount + 1);
            var inputs = new List<Definition>(list.Inputs.Length - 1);
            var literalIndices = ImmutableArray.CreateBuilder<int>();

            for (var index = 0; index < prefixCount; ++index)
            {
                literals.Add(prefix![index]);
                literalIndices.Add(index);
            }

            var prefixOnly = true;

            for (var index = 0; index < list.Inputs.Length; ++index)
            {
                var input = list.Inputs[index];

                if (input.Producer is { Kind: Kind.Push_Literal, Literal: { } literal })
                {
                    literals.Add(literal);
                    literalIndices.Add(prefixCount + index);
                    prefixOnly &= inputs.Count == 0;
                }
                else
                    inputs.Add(input);
            }

            list.Producer =
                prefixOnly && list.Builds <= 1
                ?
                new(
                    Kind.Build_List_With_Prefix,
                    Literal: PineValueInProcess.CreateList(literals),
                    TakeCount: inputs.Count)
                :
                new(
                    Kind.Build_List_With_Literals,
                    Literal: PineValueInProcess.CreateList(literals),
                    TakeCount: inputs.Count)
                {
                    LiteralItemIndices = literalIndices.ToImmutable()
                };

            list.Inputs = [.. inputs];
        }

        // A single-use tree of fresh lists has a known length and no escaping
        // intermediate identity. Fill the final immutable list in source order;
        // otherwise retain the general concat (including blob and mixed cases).
        private static void ReifyFixedList(Definition root)
        {
            var pending = new Stack<Definition>();
            var items = new List<Definition>();
            var merged = new List<Definition>();
            pending.Push(root);
            var builds = 0;

            while (pending.TryPop(out var node))
            {
                if (node != root && node.Uses != 1)
                    return;

                if (node.Producer?.Kind == Kind.Build_List)
                {
                    ++builds;
                    items.AddRange(node.Inputs);
                }
                else if (node.Producer?.Kind == Kind.Concat_Binary)
                {
                    pending.Push(node.Inputs[1]);
                    pending.Push(node.Inputs[0]);
                    merged.Add(node);
                }
                else
                    return;
            }

            foreach (var node in merged)
                node.Elided = node != root;

            root.Producer = StackInstruction.Build_List(items.Count);
            root.Builds = builds;
            root.Inputs = [.. items];
        }
    }

    private sealed partial class ValueProgram(int locals, int blockCount)
    {
        private readonly List<IndexedInstruction> _code = [];

        private readonly int[] _targets = new int[blockCount];

        private readonly List<Move> _pending = [];

        private readonly HashSet<int> _occupied = [];

        private readonly List<InstructionOperands.LiteralWrite> _literalWrites = [];

        private readonly HashSet<int> _slotsTouchedSinceLiteralRun = [];

        public readonly InstructionOperands Operands = new();

        public int SlotCount { get; private set; }

        public void Emit(
            int blockId,
            ValueBlock block,
            ValueExit exit,
            StackInstruction? instruction,
            int terminal,
            bool tail)
        {
            var start = _targets[blockId] = _code.Count;
            _occupied.Clear();
            var next = locals;
            var blockSize = locals;

            foreach (var parameter in block.Parameters)
            {
                if (parameter.LastUse >= 0)
                    _occupied.Add(parameter.Slot);

                blockSize = Math.Max(blockSize, parameter.Slot + 1);
            }

            var accounted = 0;
            var literalPc = -1;
            var literalWork = 0;

            void FinishLiteralRun()
            {
                if (literalPc < 0)
                    return;

                _code[literalPc] =
                    Operands.EncodeLiteralWrites(
                        System.Runtime.InteropServices.CollectionsMarshal.AsSpan(_literalWrites),
                        literalWork);

                _literalWrites.Clear();
                _slotsTouchedSinceLiteralRun.Clear();
                literalPc = -1;
            }

            for (var index = 0; index < block.Definitions.Count; ++index)
            {
                var node = block.Definitions[index];

                if (node.LastUse < 0)
                    continue;

                var producer = node.Producer!;

                if (literalPc >= 0 && (node.Word is not null || IsInvocation(producer.Kind)))
                {
                    FinishLiteralRun();
                }

                foreach (var input in node.Inputs)
                {
                    if (literalPc >= 0)
                        _slotsTouchedSinceLiteralRun.Add(input.Slot);

                    if (input.LastUse == index)
                    {
                        _occupied.Remove(input.Slot);

                        if (input.Slot >= locals)
                            next = Math.Min(next, input.Slot);
                    }
                }

                if (node.Preferred >= 0 && !_occupied.Contains(node.Preferred))
                    node.Slot = node.Preferred;

                else
                {
                    while (_occupied.Contains(next))
                        ++next;

                    node.Slot = next;
                }

                if (node.LastUse > index)
                    _occupied.Add(node.Slot);

                blockSize = Math.Max(blockSize, node.Slot + 1);

                var weight = node.Position + 1 - accounted;

                if (node.Word is { } word)
                {
                    EmitWordRegion(word, node, weight);
                }
                else if (producer.Kind == Kind.Push_Literal)
                {
                    if (literalPc < 0 || _slotsTouchedSinceLiteralRun.Contains(node.Slot))
                    {
                        FinishLiteralRun();
                        literalPc = _code.Count;
                        literalWork = 0;
                        _code.Add(default);
                    }

                    _literalWrites.Add(new(node.Slot, producer.Literal!));
                    _slotsTouchedSinceLiteralRun.Add(node.Slot);

                    // Hoist the write, but charge nonadjacent work at its original position.
                    if (literalPc != _code.Count - 1)
                        continue;

                    literalWork += weight;
                }
                else
                {
                    if (literalPc >= 0)
                        _slotsTouchedSinceLiteralRun.Add(node.Slot);

                    EmitOperation(producer, node.Inputs, node.Slot, weight, node.Builds);
                }

                accounted = node.Position + 1;
            }

            FinishLiteralRun();
            var inputs = exit.Inputs;
            var returnStart = inputs.Length == 0 ? 0 : inputs[0].Slot;

            foreach (var (target, value) in exit.Arguments)
            {
                if (value.Slot != target)
                    _pending.Add(new(value.Slot, target));
            }

            // Preserve predicate and call operands when a simultaneous transfer
            // overwrites their current slot. All outgoing edges have the same prefix.
            blockSize = Math.Max(blockSize, exit.ResultStart);
            var scratch = blockSize;

            if (instruction?.Kind == Kind.Return && !IsContiguous(inputs))
            {
                returnStart = locals;

                for (var i = 0; i < inputs.Length; i++)
                {
                    var target = locals + i;

                    if (inputs[i].Slot != target)
                        _pending.Add(new(inputs[i].Slot, target));
                }

                blockSize = Math.Max(blockSize, locals + inputs.Length);
                scratch = blockSize;
            }
            else if (_pending.Count > 0)
            {
                foreach (var input in inputs)
                {
                    if (exit.Arguments.TryGetValue(input.Slot, out var replacement) && replacement != input)
                    {
                        _pending.Add(new(input.Slot, scratch));
                        input.Slot = scratch++;
                    }
                }
            }

            if (_pending.Count == 1)
            {
                var move = _pending[0];
                _pending.Clear();
                _code.Add(new(VmOpcode.Copy_Slot, move.Destination, move.Source, -1, terminal - accounted, null, 0));
                accounted = terminal;
            }
            else if (_pending.Count != 0)
            {
                var moves = ScheduleMoves(_pending, scratch, out var required);
                _pending.Clear();
                blockSize = Math.Max(blockSize, required);

                _code.Add(
                    new(
                        VmOpcode.Copy_Slots,
                        -1,
                        -1,
                        -1,
                        terminal - accounted,
                        moves.Length,
                        Operands.AddMoves(moves)));

                accounted = terminal;
            }

            SlotCount = Math.Max(SlotCount, blockSize);

            if (instruction is null)
            {
                if (accounted != terminal)
                {
                    if (_code.Count == start)
                        _code.Add(new(VmOpcode.Account_Work, -1, -1, -1, terminal - accounted, null, 0));

                    else
                        _code[^1] = _code[^1] with { LogicalCount = _code[^1].LogicalCount + terminal - accounted };
                }

                return;
            }

            var resultCount = StackInstruction.GetArity(instruction).OutputCount;
            SlotCount = Math.Max(SlotCount, exit.ResultStart + resultCount);
            // A backward jump must remain negative even if every operation in
            // the loop was a copy. Quotas and iteration callbacks rely on this.
            if (start == _code.Count && terminal > 0 && HasBackEdge(instruction, blockId))
            {
                _code.Add(new(VmOpcode.Account_Work, -1, -1, -1, terminal - accounted, null, 0));
                accounted = terminal;
            }

            if (instruction.Kind == Kind.Return)
            {
                _code.Add(
                    new(
                        VmOpcode.Return,
                        -1,
                        returnStart,
                        returnStart + 1,
                        terminal + 1 - accounted,
                        inputs.Length,
                        0));
            }
            else
                EmitOperation(instruction, inputs, exit.ResultStart, terminal + 1 - accounted);

            if (tail)
            {
                _code.Add(new(VmOpcode.Return, -1, exit.ResultStart, exit.ResultStart + 1, 1, resultCount, 0));
            }
        }

        private static bool IsContiguous(Definition[] inputs)
        {
            for (var i = 1; i < inputs.Length; ++i)
            {
                if (inputs[i].Slot != inputs[0].Slot + i)
                    return false;
            }

            return true;
        }

        private static bool HasBackEdge(StackInstruction instruction, int blockId)
        {
            if (instruction.SwitchJumpTable is { } table)
            {
                foreach (var target in table.Values)
                {
                    if (target <= blockId)
                        return true;
                }
            }

            foreach (var item in instruction.SliceSwitchCases.AsSpan())
            {
                if (item.JumpOffset <= blockId)
                    return true;
            }

            return instruction.JumpOffset <= blockId;
        }

        private void EmitOperation(
            StackInstruction instruction,
            Definition[] inputs,
            int destination,
            int count,
            int builds = 0)
        {
            if (instruction.Kind == Kind.Build_List_With_Literals)
            {
                _code.Add(
                    Operands.EncodeMixedList(
                        instruction,
                        Array.ConvertAll(inputs, value => value.Slot),
                        destination,
                        count,
                        builds));

                return;
            }

            var input0 = inputs.Length == 0 ? -1 : inputs[0].Slot;
            var input1 = inputs.Length < 2 ? -1 : inputs[1].Slot;

            var opcode =
                instruction.Kind.ToVmOpcodeOrNull() ??
                throw new InvalidOperationException($"Instruction kind {instruction.Kind} cannot be emitted.");

            var (immediate, data) = Operands.Encode(opcode, instruction);

            // The graph sees a total expression. Only the match edge defines the physical
            // destination, so skip over a single miss write. Both edges rejoin immediately.
            if (opcode == VmOpcode.List_Map_Find)
            {
                _code.Add(new(opcode, destination, input0, input1, count, Immediate: 2, Data: data));
                _code.Add(Operands.EncodeLiteralWrites([new(destination, PineValueInProcess.EmptyList)], 1));
                return;
            }

            if (opcode == VmOpcode.Build_List)
                data = builds;

            if (opcode == VmOpcode.Slice_Skip_Var_Take_Var)
                immediate = inputs[2].Slot;

            else if (inputs.Length > 2)
            {
                for (var i = 2; i < inputs.Length; i++)
                {
                    if (inputs[i].Slot == input1 + i - 1)
                        continue;

                    input1 = Operands.Gather(Array.ConvertAll(inputs, value => value.Slot));
                    break;
                }
            }

            _code.Add(new(opcode, destination, input0, input1, count, immediate, data));
        }

        public IndexedInstruction[] Link()
        {
            for (var pc = 0; pc < _code.Count; pc++)
            {
                var operation = _code[pc];

                if (_relativeWordJumps?.Contains(pc) is true)
                    continue;

                if (operation.Opcode is
                    VmOpcode.Jump_Const or VmOpcode.Jump_If_Equal_Const or
                    VmOpcode.Jump_If_Length_Equal_Const or VmOpcode.Select_Value_Const &&
                    operation.Immediate is { } jump)
                {
                    _code[pc] = operation with { Immediate = _targets[jump] - pc };
                }
                else if (operation.Opcode is
                    VmOpcode.Switch_Jump_If_Equal_Const or VmOpcode.Switch_Jump_If_Slice_Skip_Var_Equal_Const)
                {
                    Operands.RelocateSwitch(operation, _targets, pc);
                }
            }

            return [.. _code];
        }
    }

    private static ImmutableArray<Move> ScheduleMoves(List<Move> pending, int scratch, out int required)
    {
        required = scratch;

        var moves = ImmutableArray.CreateBuilder<Move>(pending.Count);
        var readers = new Dictionary<int, int>();
        var sources = new Dictionary<int, int>();
        var ready = new Stack<int>();

        foreach (var (source, destination) in pending)
        {
            sources.Add(destination, source);
            readers[source] = readers.GetValueOrDefault(source) + 1;
        }

        foreach (var destination in sources.Keys)
        {
            if (!readers.ContainsKey(destination))
                ready.Push(destination);
        }

        while (ready.TryPop(out var destination))
        {
            var source = sources[destination];
            sources.Remove(destination);
            moves.Add(new(source, destination));

            if (--readers[source] == 0 && sources.ContainsKey(source))
                ready.Push(source);
        }

        // All remaining destinations have exactly one reader and form disjoint cycles.
        foreach (var (_, first) in pending)
        {
            if (!sources.ContainsKey(first))
                continue;

            required = scratch + 1;
            moves.Add(new(first, scratch));
            var target = first;

            while (sources.Remove(target, out var source))
            {
                moves.Add(new(source == first ? scratch : source, target));
                target = source;
            }
        }

        return moves.ToImmutable();
    }
}
