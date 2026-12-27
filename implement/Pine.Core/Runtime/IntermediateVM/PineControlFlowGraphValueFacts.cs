using Pine.Core.Encodings;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;

namespace Pine.Core.Runtime.IntermediateVM;

public sealed partial record PineControlFlowGraph
{
    // Facts describe the observable value, not its chosen runtime representation.
    // Numeric bounds are only retained for canonical small signed integers.
    private sealed record SequenceProof(
        bool? IsBlob,
        int MinimumLength,
        int MaximumLength,
        ulong Ones = 0,
        ulong Zeros = 0,
        (long Lower, long Upper)? Integer = null)
    {
        public static SequenceProof Blob(PineValue.BlobValue value)
        {
            var bytes = value.Bytes.Span;

            if (bytes.Length > sizeof(ulong))
                return new(true, bytes.Length, bytes.Length);

            ulong bits = 0;

            foreach (var item in bytes)
                bits = (bits << 8) | item;

            return
                new(
                    true,
                    bytes.Length,
                    bytes.Length,
                    bits,
                    ~bits,
                    IntegerEncoding.TryParseSignedIntegerStrict(bytes, out var integer)
                    ?
                    ((long)integer, (long)integer)
                    :
                    null);
        }

        public SequenceProof Join(SequenceProof other) =>
            new(
                IsBlob == other.IsBlob ? IsBlob : null,
                Math.Min(MinimumLength, other.MinimumLength),
                Math.Max(MaximumLength, other.MaximumLength),
                Ones & other.Ones,
                Zeros & other.Zeros,
                Integer is { } left && other.Integer is { } right
                ?
                (Math.Min(left.Lower, right.Lower), Math.Max(left.Upper, right.Upper))
                :
                null);

        public bool Excludes(PineValue literal)
        {
            if (IsBlob is { } blob && blob != (literal is PineValue.BlobValue))
                return true;

            var length =
                literal is PineValue.BlobValue bytes ? bytes.Bytes.Length : ((PineValue.ListValue)literal).Items.Length;

            if (length < MinimumLength || length > MaximumLength)
                return true;

            if (literal is not PineValue.BlobValue candidate || length > sizeof(ulong))
                return false;

            var actual = Blob(candidate);

            return
                (Ones & actual.Zeros) != 0 || (Zeros & actual.Ones) != 0 ||
                Integer is not null && actual.Integer is null;
        }

        public bool? Predicate(StackInstruction instruction)
        {
            if (instruction.Kind == StackInstructionKind.Is_Blob_Value)
                return IsBlob;

            if (instruction.Kind == StackInstructionKind.Is_List_Value)
                return !IsBlob;

            if (instruction.IntegerLiteral is not { } constant)
                return null;

            if (instruction.Kind == StackInstructionKind.Length_Equal_Const)
            {
                return
                    constant < MinimumLength || constant > MaximumLength
                    ?
                    false
                    :
                    MinimumLength == MaximumLength ? true : null;
            }

            if (Integer is not { } range)
                return null;

            return instruction.Kind switch
            {
                StackInstructionKind.Int_Less_Than_Const =>
                range.Upper < constant ? true : range.Lower >= constant ? false : null,

                StackInstructionKind.Int_Less_Than_Or_Equal_Const =>
                range.Upper <= constant ? true : range.Lower > constant ? false : null,

                StackInstructionKind.Int_Greater_Than_Or_Equal_Const =>
                range.Lower >= constant ? true : range.Upper < constant ? false : null,

                _ =>
                null
            };
        }
    }

    private readonly record struct ValueFacts(
        PineValue? ExactValue,
        int? ExplicitLength,
        ImmutableArray<KeyValuePair<int, PineValue>> Elements,
        SequenceProof? Proof = null)
    {
        public static ValueFacts Unknown => new(null, null, []);

        public bool IsUnknown =>
            ExactValue is null && ExplicitLength is null && Elements.IsDefaultOrEmpty && Proof is null;

        public SequenceProof? Shape =>
            Proof ??
            (KnownListLength is { } length
            ?
            new(false, length, length)
            :
            ExactValue is PineValue.BlobValue blob ? SequenceProof.Blob(blob) : null);

        public static ValueFacts ForLiteral(PineValue value) =>
            new(value, null, []);

        public static ValueFacts ForConstructedList(
            PineValue.ListValue prefix,
            ImmutableArray<PineVirtualValueId> inputs,
            ValueFlowTrace trace)
        {
            var elements = ImmutableArray.CreateBuilder<KeyValuePair<int, PineValue>>();

            for (var index = 0; index < prefix.Items.Length; index++)
            {
                elements.Add(new(index, prefix.Items.Span[index]));
            }

            for (var index = 0; index < inputs.Length; index++)
            {
                if (trace.Value(inputs[index]).Facts.ExactValue is { } item)
                {
                    elements.Add(new(prefix.Items.Length + index, item));
                }
            }

            return new(null, prefix.Items.Length + inputs.Length, elements.ToImmutable());
        }

        public int? KnownListLength =>
            ExactValue is PineValue.ListValue list
            ?
            list.Items.Length
            :
            ExplicitLength;

        public PineValue? KnownListElement(int index)
        {
            if (ExactValue is { } exact)
            {
                return PineValueInProcess.Create(exact).GetElementAt(index).Evaluate();
            }

            if (KnownListLength is { } length && index >= length)
            {
                return PineValue.EmptyList;
            }

            var low = 0;
            var high = Elements.Length - 1;

            while (low <= high)
            {
                var middle = low + (high - low) / 2;
                var element = Elements[middle];

                if (element.Key == index)
                    return element.Value;

                if (element.Key < index)
                    low = middle + 1;

                else
                    high = middle - 1;
            }

            return null;
        }

        public bool? EqualsLiteral(PineValue literal)
        {
            if (ExactValue is { } exact)
            {
                return
                    PineValueInProcess.AreEqual(
                        PineValueInProcess.Create(exact),
                        PineValueInProcess.Create(literal));
            }

            if (Proof?.Excludes(literal) is true)
                return false;

            if (KnownListLength is not { } length)
            {
                return null;
            }

            if (literal is not PineValue.ListValue list || list.Items.Length != length)
            {
                return false;
            }

            foreach (var element in Elements)
            {
                if (!element.Value.Equals(list.Items.Span[element.Key]))
                {
                    return false;
                }
            }

            return
                length is 0 ||
                Elements.Length == length
                ?
                true
                :
                null;
        }

        public ValueFacts Meet(ValueFacts other)
        {
            if (IsUnknown || other.IsUnknown)
                return Unknown;

            var exact = ExactValue is { } value && value.Equals(other.ExactValue) ? value : null;

            var length =
                KnownListLength is { } knownLength && other.KnownListLength == knownLength
                ?
                knownLength
                :
                ExplicitLength is { } explicitLength && other.ExplicitLength == explicitLength
                ?
                (int?)explicitLength
                :
                null;

            ImmutableArray<KeyValuePair<int, PineValue>>.Builder? common = null;
            var left = 0;
            var right = 0;

            // Only explicitly retained elements participate, including their agreement with an exact list.
            // Expanding both exact lists here would introduce proofs the previous meet did not retain.
            while (left < Elements.Length || right < other.Elements.Length)
            {
                var takeLeft =
                    right == other.Elements.Length ||
                    left < Elements.Length && Elements[left].Key <= other.Elements[right].Key;

                var element = takeLeft ? Elements[left++] : other.Elements[right++];
                var sameIndex = takeLeft && right < other.Elements.Length && element.Key == other.Elements[right].Key;

                var matches =
                    sameIndex && element.Value.Equals(other.Elements[right].Value) ||
                    length is not null &&
                    (takeLeft
                    ?
                    other.ExactValue is PineValue.ListValue otherList &&
                    otherList.Items.Span[element.Key].Equals(element.Value)
                    :
                    ExactValue is PineValue.ListValue list &&
                    list.Items.Span[element.Key].Equals(element.Value));

                if (sameIndex)
                {
                    if (length is not null && ExactValue is PineValue.ListValue exactList &&
                        exactList.Items.Span[element.Key].Equals(other.Elements[right].Value))
                    {
                        matches = true;
                        element = other.Elements[right];
                    }

                    right++;
                }

                if (matches)
                    (common ??= ImmutableArray.CreateBuilder<KeyValuePair<int, PineValue>>()).Add(element);
            }

            var proof = exact is null && length is null && Shape is { } a && other.Shape is { } b ? a.Join(b) : null;
            return new(exact, length, common?.ToImmutable() ?? [], proof);
        }

        public bool SameFacts(ValueFacts other)
        {
            if (!Equals(ExactValue, other.ExactValue) || ExplicitLength != other.ExplicitLength ||
                Elements.Length != other.Elements.Length || Proof != other.Proof)
            {
                return false;
            }

            for (var index = 0; index < Elements.Length; index++)
            {
                if (Elements[index].Key != other.Elements[index].Key ||
                    !Elements[index].Value.Equals(other.Elements[index].Value))
                {
                    return false;
                }
            }

            return true;
        }
    }

    // Identities are scoped to one state, not tied to slots or to definitions that can reexecute.
    private readonly record struct FlowValue(int Identity, ValueFacts Facts);

    private sealed record ValueFlowState(
        ImmutableArray<FlowValue> Parameters,
        Dictionary<int, FlowValue> Locals,
        int NextIdentity)
    {
        public ValueFlowState Meet(ValueFlowState incoming)
        {
            var nextIdentity = NextIdentity;
            var changed = false;
            var groups = new Dictionary<(int Left, int Right), FlowValue>();
            var retainedIdentities = new HashSet<int>();
            var parameters = ImmutableArray.CreateBuilder<FlowValue>(Parameters.Length);
            var locals = new Dictionary<int, FlowValue>(Locals.Count);

            FlowValue Merge(FlowValue left, FlowValue right)
            {
                var key = (left.Identity, right.Identity);

                if (!groups.TryGetValue(key, out var merged))
                {
                    // Intersect the two copy partitions. Keep the old ID unless a group splits.
                    var identity = retainedIdentities.Add(left.Identity) ? left.Identity : nextIdentity++;
                    merged = new(identity, left.Facts.Meet(right.Facts));
                    groups.Add(key, merged);
                }

                changed |= merged.Identity != left.Identity || !merged.Facts.SameFacts(left.Facts);
                return merged;
            }

            for (var index = 0; index < Parameters.Length; index++)
                parameters.Add(Merge(Parameters[index], incoming.Parameters[index]));

            foreach (var (slot, value) in Locals)
            {
                if (incoming.Locals.TryGetValue(slot, out var other))
                    locals.Add(slot, Merge(value, other));

                else
                    changed = true;
            }

            return changed ? new(parameters.MoveToImmutable(), locals, nextIdentity) : this;
        }
    }

    private readonly record struct LiteralTest(FlowValue Subject, PineValue Literal, bool Negated);

    private sealed class ValueFlowTrace(PineBasicBlock block, ValueFlowState state)
    {
        private readonly Dictionary<PineVirtualValueId, FlowValue> _values = new(block.Parameters.Length);

        private Dictionary<int, (PineVirtualValueId Producer, LiteralTest Test)>? _tests;

        private int _nextIdentity = state.NextIdentity;

        public Dictionary<int, FlowValue> Locals { get; } = new(state.Locals);

        public List<PineVirtualValueId> Stack { get; } = [.. block.Parameters];

        public FlowValue NewValue(ValueFacts facts) => new(_nextIdentity++, facts);

        public void Set(PineVirtualValueId id, FlowValue value) => _values.Add(id, value);

        public FlowValue Value(PineVirtualValueId id)
        {
            if (!_values.TryGetValue(id, out var value))
            {
                // Invoke and value-map terminators can define new values on their continuation edges.
                value = NewValue(ValueFacts.Unknown);
                _values.Add(id, value);
            }

            return value;
        }

        public FlowValue ReadLocal(int slot)
        {
            if (!Locals.TryGetValue(slot, out var value))
            {
                value = NewValue(ValueFacts.Unknown);
                Locals.Add(slot, value);
            }

            return value;
        }

        public ValueFacts LocalFacts(int slot) =>
            Locals.TryGetValue(slot, out var value) ? value.Facts : ValueFacts.Unknown;

        public int CanonicalLocal(int slot)
        {
            if (!Locals.TryGetValue(slot, out var value))
                return slot;

            var canonical = slot;

            foreach (var (otherSlot, otherValue) in Locals)
            {
                if (otherSlot < canonical && otherValue.Identity == value.Identity)
                    canonical = otherSlot;
            }

            return canonical;
        }

        public void RecordTest(PineVirtualValueId producer, FlowValue result, LiteralTest test) =>
            (_tests ??= [])[result.Identity] = (producer, test);

        public PineValue? ConstantComparisonResult(PineControlFlowOperation operation) =>
            _tests is not null &&
            operation.Results is [var producer] &&
            Value(producer) is { } result &&
            _tests.TryGetValue(result.Identity, out var comparison) &&
            comparison.Producer == producer
            ?
            result.Facts.ExactValue
            :
            null;

        public ValueFlowState? OnEdge(PineControlFlowTerminator terminator, Successor edge)
        {
            var match = edge.MatchingLiteral;

            var selected =
                match is not null || terminator is PineControlFlowTerminator.ConditionalJump
                ?
                Value(Stack[^1])
                :
                default;

            LiteralTest? implied = null;

            if (terminator is PineControlFlowTerminator.ConditionalJump conditional)
            {
                if (selected.Facts.EqualsLiteral(conditional.Literal) is { } equal && equal != (match is not null))
                    return null;

                if (_tests is not null && _tests.TryGetValue(selected.Identity, out var comparison) &&
                    (conditional.Literal == PineKernelValues.TrueValue ||
                    conditional.Literal == PineKernelValues.FalseValue))
                {
                    // A materialized comparison is Boolean even on its nonmatching edge.
                    match ??=
                        conditional.Literal == PineKernelValues.TrueValue
                        ?
                        PineKernelValues.FalseValue
                        :
                        PineKernelValues.TrueValue;

                    if ((match == PineKernelValues.TrueValue) != comparison.Test.Negated)
                        implied = comparison.Test;
                }
            }

            PineValue? Refinement(FlowValue value)
            {
                if (match is not null && value.Identity == selected.Identity)
                    return match;

                if (implied is { } known && value.Identity == known.Subject.Identity)
                    return known.Literal;

                return null;
            }

            var parameters = ImmutableArray.CreateBuilder<FlowValue>(edge.Arguments.Length);

            foreach (var argument in edge.Arguments)
            {
                var value = Value(argument);

                parameters.Add(
                    Refinement(value) is { } literal ? value with { Facts = ValueFacts.ForLiteral(literal) } : value);
            }

            Dictionary<int, FlowValue>? refinedLocals = null;

            if (match is not null)
            {
                foreach (var (slot, value) in Locals)
                {
                    if (Refinement(value) is { } literal && !literal.Equals(value.Facts.ExactValue))
                    {
                        refinedLocals ??= new(Locals);
                        refinedLocals[slot] = value with { Facts = ValueFacts.ForLiteral(literal) };
                    }
                }
            }

            // The trace is complete; successors can share the unmodified slot map.
            return new(parameters.MoveToImmutable(), refinedLocals ?? Locals, _nextIdentity);
        }
    }

    /// <summary>
    /// Propagates proven values through stack parameters and local slots, including loop edges,
    /// then removes equality branches whose outcome is known on every incoming path.
    /// </summary>
    public PineControlFlowGraph ForwardProvenEqualityBranches()
        => ForwardProvenEqualityBranches(null);

    private PineControlFlowGraph ForwardProvenEqualityBranches(OptimizationContext? context)
    {
        Validate(context);

        return ForwardProvenEqualityBranches(context?.GetValueFlow(this) ?? AnalyzeValueFlow(), context);
    }

    private ValueFlowState?[] AnalyzeValueFlow(
        PineControlFlowGraph? previousGraph = null,
        ValueFlowState?[]? previousStates = null)
    {
        var states =
            previousStates is null ? new ValueFlowState?[Blocks.Length] : (ValueFlowState?[])previousStates.Clone();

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

        if (previousGraph is not null)
        {
            // A rewrite can strengthen a proof. Discard the entire dependent region,
            // including cycles, before meeting the unchanged boundary inputs again.
            var dirty = new bool[Blocks.Length];

            foreach (var block in Blocks)
            {
                if (!ReferenceEquals(block, previousGraph.Blocks[block.Id.Value]))
                    Enqueue(block.Id);
            }

            while (pending.TryDequeue(out var id))
            {
                dirty[id.Value] = true;
                states[id.Value] = null;

                foreach (var edge in Successors(Blocks[id.Value].Terminator))
                    Enqueue(edge.Target);
            }

            Array.Clear(queued);

            foreach (var block in Blocks)
            {
                if (states[block.Id.Value] is null)
                    continue;

                foreach (var edge in Successors(block.Terminator))
                {
                    if (dirty[edge.Target.Value])
                    {
                        Enqueue(block.Id);
                        break;
                    }
                }
            }
        }

        if (states[Entry.Value] is null)
        {
            states[Entry.Value] = new ValueFlowState([], [], 0);
            Enqueue(Entry);
        }

        while (pending.TryDequeue(out var id))
        {
            queued[id.Value] = false;
            var block = Blocks[id.Value];
            var trace = TraceValueFacts(block, states[id.Value]!);

            foreach (var edge in Successors(block.Terminator))
            {
                if (trace.OnEdge(block.Terminator, edge) is not { } incoming)
                    continue;

                var previous = states[edge.Target.Value];
                var merged = previous is null ? incoming : previous.Meet(incoming);

                if (ReferenceEquals(previous, merged))
                    continue;

                states[edge.Target.Value] = merged;

                Enqueue(edge.Target);
            }
        }

        return states;
    }

    /// <summary>
    /// Forwards local reads between slots proven to hold the same value on all incoming edges.
    /// </summary>
    public PineControlFlowGraph ForwardEquivalentLocalReads()
        => ForwardEquivalentLocalReads(null);

    private PineControlFlowGraph ForwardEquivalentLocalReads(OptimizationContext? context)
    {
        Validate(context);

        var states = context?.GetValueFlow(this) ?? AnalyzeValueFlow();

        var blocks =
            RewriteBlocks(
                block =>
                {
                    if (states[block.Id.Value] is not { } state)
                        return block;

                    var operations = new OperationBuilder(block.Operations);

                    TraceValueFacts(
                        block,
                        state,
                        (operation, trace) =>
                        {
                            var instruction = operation.Instruction;

                            if (instruction.Kind is
                                StackInstructionKind.Local_Get or
                                StackInstructionKind.Local_Get_Skip_Head_Const &&
                                instruction.LocalIndices is [var slot] &&
                                trace.CanonicalLocal(slot) is var canonical && canonical != slot)
                            {
                                operation = operation with { Instruction = instruction.WithLocalIndex(canonical) };
                            }

                            operations.Add(operation);
                        });

                    return operations.Build(block);
                });

        var result = blocks == Blocks ? this : this with { Blocks = blocks };
        result.Validate(context);
        return result;
    }

    /// <summary>
    /// Uses the same stack and local value facts as branch forwarding to evaluate projections
    /// of known values and replace initialized local reads with their proven literals.
    /// </summary>
    public PineControlFlowGraph FoldKnownLiteralValues(int parameterCount)
        => FoldKnownLiteralValues(parameterCount, null);

    private PineControlFlowGraph FoldKnownLiteralValues(int parameterCount, OptimizationContext? context)
    {
        Validate(context);

        var states = context?.GetValueFlow(this) ?? AnalyzeValueFlow();
        var initializedAtEntry = DefinitelyInitializedLocals(parameterCount, context);
        var changed = false;

        var blocks =
            RewriteBlocks(
                block =>
                {
                    if (states[block.Id.Value] is not { } state)
                    {
                        return block;
                    }

                    var initialized = initializedAtEntry[block.Id.Value]?.Clone() ?? default;
                    var operations = new OperationBuilder(block.Operations);

                    TraceValueFacts(
                        block,
                        state,
                        (operation, trace) =>
                        {
                            var instruction = operation.Instruction;
                            PineValue? literal = null;

                            if (instruction.Kind is StackInstructionKind.Local_Get &&
                                instruction.LocalIndices.Length is 1 &&
                                instruction.SingleLocalIndex is { } local &&
                                initialized.Contains(local))
                            {
                                literal = trace.LocalFacts(local).ExactValue;
                            }
                            else if (instruction.Kind is StackInstructionKind.Local_Get_Skip_Head_Const &&
                                instruction.LocalIndices.Length is 1 &&
                                instruction.SingleLocalIndex is { } projectedLocal &&
                                initialized.Contains(projectedLocal) &&
                                instruction.SkipCount is { } skip)
                            {
                                literal =
                                    trace.LocalFacts(projectedLocal)
                                    .KnownListElement(Math.Max(0, skip));
                            }
                            else if (instruction.Kind is StackInstructionKind.Select_Value_Const &&
                                operation.Inputs is [var mapInput] &&
                                KnownValueMapResult(
                                    instruction,
                                    trace.Value(mapInput).Facts.ExactValue) is { } selected)
                            {
                                literal = selected;

                                if (operations.Count > 0 &&
                                    operations[^1] is { } previous &&
                                    previous.Instruction.Kind is StackInstructionKind.Push_Literal &&
                                    previous.Results is [var pushed] && pushed == mapInput)
                                {
                                    operations.RemoveAt(operations.Count - 1);
                                }
                                else
                                {
                                    operations.Add(
                                        new PineControlFlowOperation(StackInstruction.Pop, [mapInput], []));
                                }
                            }
                            else if (instruction.Kind is StackInstructionKind.Head_Generic ||
                                instruction.Kind is StackInstructionKind.Skip_Head_Const &&
                                instruction.SkipCount is not null)
                            {
                                if (operation.Inputs.Length is 1 &&
                                    operations.Count > 0 &&
                                    operations[^1] is { } previous &&
                                    previous.Instruction.Kind is StackInstructionKind.Push_Literal &&
                                    previous.Results.Length is 1 &&
                                    previous.Results[0] == operation.Inputs[0])
                                {
                                    literal =
                                        trace.Value(operation.Inputs[0]).Facts
                                        .KnownListElement(Math.Max(0, instruction.SkipCount ?? 0));

                                    if (literal is not null)
                                    {
                                        operations.RemoveAt(operations.Count - 1);
                                    }
                                }
                            }
                            else if (operation.Inputs is [var subject] && operation.Results is [var output] &&
                                IsShapePredicate(instruction.Kind) &&
                                trace.Value(output).Facts.ExactValue is { } predicate)
                            {
                                literal = predicate;
                                operations.Add(new(StackInstruction.Pop, [subject], []));
                            }
                            else if (trace.ConstantComparisonResult(operation) is { } comparison)
                            {
                                literal = comparison;

                                operations.Add(
                                    new PineControlFlowOperation(
                                        StackInstruction.PopMultiple(operation.Inputs.Length),
                                        operation.Inputs,
                                        []));
                            }

                            if (literal is not null)
                            {
                                operations.Add(
                                    operation with
                                    {
                                        Instruction = StackInstruction.Push_Literal(literal),
                                        Inputs = []
                                    });

                                changed = true;
                            }
                            else
                            {
                                operations.Add(operation);
                            }

                            AddWrittenLocals(instruction, ref initialized);
                        });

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

    private PineControlFlowGraph ForwardProvenEqualityBranches(ValueFlowState?[] states, OptimizationContext? context)
    {
        var blocks =
            RewriteBlocks(
                block =>
                {
                    if (states[block.Id.Value] is not { } state)
                    {
                        return block;
                    }

                    var trace = TraceValueFacts(block, state);
                    var stack = trace.Stack;

                    PineBlockId target;
                    ImmutableArray<PineVirtualValueId> arguments;
                    bool fallThrough;

                    switch (block.Terminator)
                    {
                        case PineControlFlowTerminator.ConditionalJump conditional
                        when trace.Value(stack[^1]).Facts.EqualsLiteral(conditional.Literal) is { } equal:
                            fallThrough = !equal;
                            target = fallThrough ? conditional.FallThrough : conditional.Branch;

                            arguments =
                                fallThrough ? conditional.FallThroughArguments : conditional.BranchArguments;

                            break;

                        case PineControlFlowTerminator.Switch { Kind: PineSwitchKind.Equal } switchTerminator
                        when SelectKnownSwitchTarget(
                                switchTerminator,
                                trace.Value(stack[^1]).Facts)
                            is { } selected:
                            (target, fallThrough) = selected;
                            arguments = switchTerminator.Arguments;
                            break;

                        case PineControlFlowTerminator.Return:
                        case PineControlFlowTerminator.ValueMap:
                        case PineControlFlowTerminator.Jump:
                        case PineControlFlowTerminator.ConditionalJump:
                        case PineControlFlowTerminator.Switch:
                        case PineControlFlowTerminator.Invoke:
                        case PineControlFlowTerminator.TailInvoke:
                            return block;

                        default:
                            throw new NotImplementedException(
                                "ForwardProvenEqualityBranches does not handle terminator variant: " +
                                block.Terminator.GetType().Name);
                    }

                    var operations = block.Operations.ToBuilder();

                    var last =
                        operations.Count > 0 &&
                        operations[^1].Results is { Length: 1 } results &&
                        results[0] == stack[^1]
                        ?
                        operations[^1]
                        :
                        null;

                    var dropLast =
                        last?.Instruction.Kind is
                        StackInstructionKind.Push_Literal or
                        StackInstructionKind.Local_Get or
                        StackInstructionKind.Local_Get_Skip_Head_Const;

                    var discardResult =
                        last?.Instruction.Kind is
                        StackInstructionKind.Head_Generic or
                        StackInstructionKind.Skip_Head_Const or StackInstructionKind.Length or
                        StackInstructionKind.Length_Equal_Const ||
                        last is not null && trace.ConstantComparisonResult(last) is not null;

                    // An immediately preceding, pure stack push can be dropped together with
                    // the branch input; otherwise consume the input as the terminator did.
                    if (dropLast)
                    {
                        operations.RemoveAt(operations.Count - 1);
                    }
                    else if (discardResult)
                    {
                        operations[^1] =
                            last! with
                            {
                                Instruction = StackInstruction.PopMultiple(last.Inputs.Length),
                                Results = []
                            };
                    }
                    else
                    {
                        operations.Add(
                            new PineControlFlowOperation(
                                StackInstruction.Pop,
                                [stack[^1]],
                                []));
                    }

                    return
                        block with
                        {
                            Operations = operations.ToImmutable(),
                            Terminator = new PineControlFlowTerminator.Jump(target, arguments, fallThrough)
                        };
                });

        if (blocks == Blocks)
        {
            return this;
        }

        var result = this with { Blocks = blocks };
        result.Validate(context);
        return result.RemoveUnreachableBlocks(context);
    }

    private static (PineBlockId Target, bool FallThrough)? SelectKnownSwitchTarget(
        PineControlFlowTerminator.Switch dispatch,
        ValueFacts selector)
    {
        var hasUnknown = false;
        var exact = selector.ExactValue;

        foreach (var @case in dispatch.Cases)
        {
            var matches = exact is null ? selector.EqualsLiteral(@case.Literal) : exact.Equals(@case.Literal);

            if (matches is true)
            {
                return (@case.Target, exact is not null && @case.Target == dispatch.FallThrough);
            }

            hasUnknown |= matches is null;
        }

        return hasUnknown ? null : (dispatch.FallThrough, true);
    }

    private static PineValue? KnownValueMapResult(StackInstruction instruction, PineValue? key) =>
        instruction.Kind is StackInstructionKind.Select_Value_Const &&
        instruction.ValueMap is { } map && instruction.Literal is { } fallback &&
        instruction.JumpOffset is null && key is not null
        ?
        map.TryGetValue(key, out var selected) ? selected : fallback.Evaluate()
        :
        null;

    private static LiteralTest? TryGetLiteralTest(PineControlFlowOperation operation, ValueFlowTrace trace)
    {
        var instruction = operation.Instruction;

        switch (instruction.Kind)
        {
            case StackInstructionKind.Equal_Binary_Const:
            case StackInstructionKind.Not_Equal_Binary_Const:
                if (instruction.Literal is not { } literal)
                    return null;

                return
                    new(
                        trace.Value(operation.Inputs[0]),
                        literal.Evaluate(),
                        Negated: instruction.Kind is StackInstructionKind.Not_Equal_Binary_Const);

            case StackInstructionKind.Equal_Binary:
            case StackInstructionKind.Not_Equal_Binary:
                var left = trace.Value(operation.Inputs[0]);
                var right = trace.Value(operation.Inputs[1]);
                var negated = instruction.Kind is StackInstructionKind.Not_Equal_Binary;

                if (right.Facts.ExactValue is { } rightLiteral)
                    return new(left, rightLiteral, negated);

                if (left.Facts.ExactValue is { } leftLiteral)
                    return new(right, leftLiteral, negated);

                return null;

            default:
                return null;
        }
    }

    private static bool IsShapePredicate(StackInstructionKind kind) =>
        kind is
        StackInstructionKind.Is_List_Value or StackInstructionKind.Is_Blob_Value or
        StackInstructionKind.Length_Equal_Const or StackInstructionKind.Int_Less_Than_Const or
        StackInstructionKind.Int_Less_Than_Or_Equal_Const or StackInstructionKind.Int_Greater_Than_Or_Equal_Const;

    private static ValueFlowTrace TraceValueFacts(
        PineBasicBlock block,
        ValueFlowState state,
        Action<PineControlFlowOperation, ValueFlowTrace>? visitOperation = null)
    {
        var trace = new ValueFlowTrace(block, state);
        var stack = trace.Stack;

        for (var index = 0; index < stack.Count; index++)
            trace.Set(stack[index], state.Parameters[index]);

        foreach (var operation in block.Operations)
        {
            var instruction = operation.Instruction;

            if (instruction.Kind is StackInstructionKind.Local_Set)
            {
                for (var depth = 0; depth < instruction.LocalIndices.Length; depth++)
                {
                    trace.Locals[instruction.LocalIndices[depth]] = trace.Value(stack[^(depth + 1)]);
                }
            }
            else if (instruction.Kind is StackInstructionKind.Local_Set_Literal &&
                instruction.SingleLocalIndex is { } literalLocal &&
                instruction.Literal is { } localLiteral)
            {
                trace.Locals[literalLocal] = trace.NewValue(ValueFacts.ForLiteral(localLiteral.Evaluate()));
            }
            else
            {
                foreach (var local in WrittenLocals(instruction))
                    trace.Locals.Remove(local);
            }

            var facts = ValueFacts.Unknown;
            var test = TryGetLiteralTest(operation, trace);

            switch (instruction.Kind)
            {
                case StackInstructionKind.Push_Literal when instruction.Literal is { } literal:
                    facts = ValueFacts.ForLiteral(literal.Evaluate());
                    break;

                case StackInstructionKind.Equal_Binary_Const:
                case StackInstructionKind.Not_Equal_Binary_Const:
                case StackInstructionKind.Equal_Binary:
                case StackInstructionKind.Not_Equal_Binary:
                    if (test is { } comparison &&
                        comparison.Subject.Facts.EqualsLiteral(comparison.Literal) is { } equal)
                    {
                        facts = ValueFacts.ForLiteral(BuiltinFunction.ValueFromBool(equal != comparison.Negated));
                    }

                    break;

                case StackInstructionKind.Select_Value_Const when operation.Inputs is [var mapInput]:
                    if (KnownValueMapResult(
                        instruction,
                        trace.Value(mapInput).Facts.ExactValue) is { } selected)
                    {
                        facts = ValueFacts.ForLiteral(selected);
                    }

                    break;

                case StackInstructionKind.Build_List when instruction.TakeCount is >= 0:
                    facts =
                        ValueFacts.ForConstructedList(PineValue.EmptyList, operation.Inputs, trace);

                    break;

                case StackInstructionKind.Build_List_With_Prefix
                when instruction.TakeCount is >= 0 &&
                    instruction.Literal?.Evaluate() is PineValue.ListValue prefix:
                    facts = ValueFacts.ForConstructedList(prefix, operation.Inputs, trace);
                    break;

                case StackInstructionKind.Head_Generic or StackInstructionKind.Skip_Head_Const or
                    StackInstructionKind.Local_Get_Skip_Head_Const
                when instruction.Kind is not StackInstructionKind.Local_Get_Skip_Head_Const ||
                        instruction.LocalIndices.Length is 1:
                    var source =
                        instruction.Kind is StackInstructionKind.Local_Get_Skip_Head_Const
                        ?
                        trace.LocalFacts(instruction.SingleLocalIndex)
                        :
                        trace.Value(operation.Inputs[0]).Facts;

                    if (source.KnownListElement(Math.Max(0, instruction.SkipCount ?? 0)) is { } known)
                    {
                        facts = ValueFacts.ForLiteral(known);
                    }

                    break;

                case StackInstructionKind.Length:
                    if (trace.Value(operation.Inputs[0]).Facts.Shape is { } shape)
                    {
                        facts =
                            shape.MinimumLength == shape.MaximumLength
                            ?
                            ValueFacts.ForLiteral(IntegerEncoding.EncodeSignedInteger(shape.MinimumLength))
                            :
                            new(null, null, [], new(true, 2, 5, Integer: (shape.MinimumLength, shape.MaximumLength)));
                    }

                    break;

                case var kind when IsShapePredicate(kind):
                    if (trace.Value(operation.Inputs[0]).Facts.Shape?.Predicate(instruction) is { } proven)
                        facts = ValueFacts.ForLiteral(BuiltinFunction.ValueFromBool(proven));

                    break;
            }

            for (var index = 0; index < operation.Results.Length; index++)
            {
                var value =
                    instruction.Kind is StackInstructionKind.Local_Get
                    ?
                    trace.ReadLocal(instruction.LocalIndices[index])
                    :
                    trace.NewValue(facts);

                trace.Set(operation.Results[index], value);

                if (test is { } literalTest)
                    trace.RecordTest(operation.Results[index], value, literalTest);
            }

            visitOperation?.Invoke(operation, trace);

            var popCount = StackInstruction.GetArity(instruction).InputCount;
            stack.RemoveRange(stack.Count - popCount, popCount);
            stack.AddRange(operation.Results);
        }

        return trace;
    }
}
