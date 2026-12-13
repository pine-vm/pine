using Pine.Core.CodeAnalysis;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Kind = Pine.Core.Runtime.IntermediateVM.StackInstructionKind;
using Move = Pine.Core.Runtime.IntermediateVM.InstructionOperands.Move;

namespace Pine.Core.Runtime.IntermediateVM;

public sealed partial record PineControlFlowGraph
{
    /// <summary>
    /// The logical listing supplies source positions and branch metadata. Only the value
    /// graph decides where results live; no operand stack survives into execution.
    /// </summary>
    internal StackFrameInstructions LowerToFrame(
        StaticFunctionInterface parameters,
        PineValueClass? constraint,
        ReturnValueLayout returns)
    {
        var offsets = new int[Blocks.Length + 1];
        var logical = LowerToStackInstructions(offsets);
        var locals = StackFrameInstructions.ComputeLocalsCount(logical, parameters);
        var live = AnalyzeLocalLiveness(null);
        var parameterCount = parameters.ParamsPaths.Count;
        var homes = new Dictionary<int, int>();

        for (var i = 0; i < parameterCount; ++i)
            homes.Add(i, i);

        foreach (var block in Blocks)
        {
            foreach (var operation in block.Operations)
            {
                foreach (var local in ReadLocals(operation.Instruction))
                {
                    if (live.LiveIn[Entry.Value].Contains(local) && local >= parameterCount)
                        return new(parameters, logical, constraint, returns);

                    if (live.LiveIn[block.Id.Value].Contains(local))
                        homes.TryAdd(local, homes.Count);
                }
            }
        }

        var program = new ValueProgram(homes.Count, logical);
        var maxDepth = 0;

        foreach (var block in Blocks)
        {
            var start = offsets[block.Id.Value];
            var end = offsets[block.Id.Value + 1];
            var values = new ValueBlock(block, homes);
            var operations = block.Operations.AsSpan();

            if (FusedLengthComparison(block) is not null)
                operations = operations[..^1];

            var pc = start;

            for (var index = 0; index < operations.Length;)
            {
                var next = FusedOperationEnd(operations, index, out _, out _);

                for (; index < next; ++index)
                    values.Append(operations[index], pc);

                ++pc;
            }

            var terminator = pc == end ? null : logical[pc];
            var exit = values.Finish(block.Terminator, terminator, live.LiveOut[block.Id.Value]);
            maxDepth = Math.Max(maxDepth, values.MaxDepth);
            program.Emit(values, exit, start, pc, end);
        }

        return
            new StackFrameInstructions(
                parameters,
                logical,
                constraint,
                returns,
                locals,
                maxDepth,
                homes.Count,
                program.SlotCount,
                program.Link(),
                program.Operands,
                [.. program.Positions]);
    }

    private sealed class Definition(int slot, int position, StackInstruction? producer, Definition[] inputs)
    {
        public StackInstruction? Producer = producer;

        public Definition[] Inputs = inputs;

        public readonly int Position = position;

        public int Uses;

        public int Builds;

        public bool Elided;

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

        public void Append(PineControlFlowOperation operation, int pc)
        {
            var instruction = operation.Instruction;

            Definition Define(StackInstruction op, Definition[] inputs)
            {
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
            var effect = terminator is null ? default : StackInstruction.GetStackEffect(terminator);
            var baseDepth = Depth - effect.PopCount;
            var inputs = new Definition[effect.PopCount];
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

                if (value.Builds > 1 && value.LastUse >= 0)
                    ReifyFixedList(value);

                value.LastUse = Math.Max(value.LastUse, index);

                foreach (var input in value.Inputs)
                    input.LastUse = Math.Max(input.LastUse, index);
            }

            MaxDepth = Math.Max(MaxDepth, baseDepth + effect.PushCount);
            return new(inputs, arguments, _homes.Count + baseDepth);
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

    private sealed class ValueProgram(int locals, ImmutableArray<StackInstruction> logical)
    {
        private readonly List<IndexedInstruction> _code = [];

        private readonly int[] _targets = new int[logical.Length + 1];

        private readonly List<Move> _pending = [];

        private readonly HashSet<int> _occupied = [];

        public readonly List<int> Positions = [];

        public readonly InstructionOperands Operands = new();

        public int SlotCount { get; private set; }

        public void Emit(ValueBlock block, ValueExit exit, int start, int terminal, int end)
        {
            _targets[start] = _code.Count;
            _occupied.Clear();
            var next = locals;
            var blockSize = locals;

            foreach (var parameter in block.Parameters)
            {
                if (parameter.LastUse >= 0)
                    _occupied.Add(parameter.Slot);

                blockSize = Math.Max(blockSize, parameter.Slot + 1);
            }

            var accounted = start;

            for (var index = 0; index < block.Definitions.Count; ++index)
            {
                var node = block.Definitions[index];

                if (node.LastUse < 0)
                    continue;

                foreach (var input in node.Inputs)
                {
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

                EmitOperation(
                    node.Producer!,
                    node.Inputs,
                    node.Slot,
                    node.Position,
                    node.Position + 1 - accounted,
                    node.Builds);

                accounted = node.Position + 1;
            }

            var instruction = terminal == end ? null : logical[terminal];
            var inputs = exit.Inputs;

            foreach (var (target, value) in exit.Arguments)
            {
                if (value.Slot != target)
                    _pending.Add(new(value.Slot, target));
            }

            // Preserve predicate and call operands when a simultaneous transfer
            // overwrites their current slot. All outgoing edges have the same prefix.
            blockSize = Math.Max(blockSize, exit.ResultStart);
            var scratch = blockSize;

            if (instruction?.Kind == Kind.Return && inputs.Length > 1)
            {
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

            if (_pending.Count != 0)
            {
                var moves = ScheduleMoves(_pending, scratch, out var required);
                _pending.Clear();
                blockSize = Math.Max(blockSize, required);
                Positions.Add(Math.Max(start, terminal - 1));
                _code.Add(new(Kind.Local_Set_Sparse, 0, 0, 0, terminal - accounted, null, Operands.AddMoves(moves)));
                accounted = terminal;
            }

            SlotCount = Math.Max(SlotCount, blockSize);

            if (instruction is null)
            {
                if (accounted != end)
                {
                    if (_code.Count == _targets[start])
                    {
                        Positions.Add(start);
                        _code.Add(new(Kind.Pop, locals, locals - 1, 0, end - accounted, null, 0));
                    }
                    else
                        _code[^1] = _code[^1] with { LogicalCount = _code[^1].LogicalCount + end - accounted };
                }

                return;
            }

            var resultCount = StackInstruction.GetStackEffect(instruction).PushCount;
            SlotCount = Math.Max(SlotCount, exit.ResultStart + resultCount);
            // A backward jump must remain negative even if every operation in
            // the loop was a copy. Quotas and iteration callbacks rely on this.
            if (_targets[start] == _code.Count && terminal > start &&
                (instruction.JumpOffset < 0 ||
                instruction.Kind is Kind.Switch_Jump_If_Equal_Const or
                    Kind.Switch_Jump_If_Slice_Skip_Var_Equal_Const))
            {
                Positions.Add(start);
                _code.Add(new(Kind.Pop, locals, locals - 1, 0, terminal - accounted, null, 0));
                accounted = terminal;
            }

            if (instruction.Kind == Kind.Return)
            {
                var first = inputs.Length == 1 ? inputs[0].Slot : locals;
                Positions.Add(terminal);
                _code.Add(new(Kind.Return, first, first + inputs.Length - 1, 0, terminal + 1 - accounted, null, 0));
            }
            else
                EmitOperation(instruction, inputs, exit.ResultStart, terminal, terminal + 1 - accounted);

            if (terminal + 1 < end)
            {
                Positions.Add(terminal + 1);
                _code.Add(new(Kind.Return, exit.ResultStart, exit.ResultStart + resultCount - 1, 0, 1, null, 0));
            }
        }

        private void EmitOperation(
            StackInstruction instruction,
            Definition[] inputs,
            int destination,
            int pc,
            int count,
            int builds = 0)
        {
            var last = inputs.Length == 0 ? -1 : inputs[^1].Slot;
            var previous = inputs.Length < 2 ? -1 : inputs[^2].Slot;
            var (immediate, data) = Operands.Encode(instruction, last);

            if (instruction.Kind == Kind.Build_List)
                data = builds;

            if (instruction.Kind == Kind.Slice_Skip_Var_Take_Var)
                immediate = inputs[0].Slot;

            else if (inputs.Length > 2 ||
                instruction.Kind is Kind.Build_List_With_Prefix or
                Kind.Invoke_StackFrame_Const or Kind.Eval_Multi)
            {
                for (var i = 0; i < inputs.Length; i++)
                {
                    if (inputs[i].Slot == last - (inputs.Length - 1 - i))
                        continue;

                    last = Operands.Gather(Array.ConvertAll(inputs, value => value.Slot));
                    break;
                }
            }

            Positions.Add(pc);
            _code.Add(new(instruction.Kind, destination, last, previous, count, immediate, data));
        }

        public IndexedInstruction[] Link()
        {
            _targets[logical.Length] = _code.Count;

            for (var pc = 0; pc < _code.Count; pc++)
            {
                var operation = _code[pc];
                var position = Positions[pc];
                int Offset(int delta) => _targets[position + delta] - pc;

                if (operation.Kind is Kind.Jump_Const or Kind.Jump_If_Equal_Const or
                    Kind.Jump_If_Length_Equal_Const or Kind.Select_Value_Const && operation.Immediate is { } jump)
                {
                    _code[pc] = operation with { Immediate = Offset(jump) };
                }
                else if (operation.Kind is Kind.Switch_Jump_If_Equal_Const or Kind.Switch_Jump_If_Slice_Skip_Var_Equal_Const)
                    Operands.RelocateSwitch(operation, Offset);
            }

            return [.. _code];
        }
    }

    private static ImmutableArray<Move> ScheduleMoves(List<Move> pending, int scratch, out int required)
    {
        required = scratch;

        if (pending.Count == 1)
            return [pending[0]];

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
