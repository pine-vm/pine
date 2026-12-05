using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Numerics;
using System.Runtime.InteropServices;

using Function = Pine.Core.DotNet.PineCSharpCompiler.Function;

namespace Pine.Core.DotNet;

/// <summary>
/// Proves a cursor-shaped CFG: decisions inspect one invariant source at one numeric cursor,
/// successful edges update state, and misses return without evaluating state arithmetic.
/// </summary>
internal sealed record PineCSharpCursorPlan(
    int SourceParameter, ImmutableArray<int> SourcePath, int OffsetParameter,
    BigInteger Multiplier, PineCSharpCursorPlan.Decision Body,
    PineCSharpCursorPlan.Decision.Return Miss, int MinimumLength)
{
    internal abstract record Value
    {
        internal sealed record Parameter(int Index) : Value;

        internal sealed record Projection(Value Source, int Index) : Value;

        internal sealed record Constant(PineValue Literal) : Value;

        internal sealed record Add(Value Operand, BigInteger Amount) : Value;
    }

    internal abstract record Decision
    {
        internal sealed record Return(ImmutableArray<Value> Values) : Decision;

        internal sealed record Continue(ImmutableArray<Value> Arguments) : Decision;

        internal sealed record Match(
            ImmutableArray<(PineValue Literal, Decision Next)> Cases, Decision Otherwise) : Decision;
    }

    public static PineCSharpCursorPlan? TryCreate(Function function, int matchLimit)
    {
        if (matchLimit == 0 || function.Calls.Count != 0)
            return null;

        var parameterCount = function.Prepared.Parameters.ParamsPaths.Count;
        Value? source = null;
        int? offsetParameter = null;
        BigInteger? multiplier = null;
        var minimumLength = int.MaxValue;
        var continuations = new List<Decision.Continue>();
        var projections = new HashSet<Value.Projection>();
        var remaining = 512;
        var supported = true;
        var cleanMiss = true;

        var initialLocals = new Dictionary<int, Value>(parameterCount);

        for (var index = 0; index < parameterCount; index++)
            initialLocals.Add(index, new Value.Parameter(index));

        Decision? Visit(
            PineBlockId id,
            IReadOnlyList<Value> arguments,
            Dictionary<int, Value> locals,
            HashSet<PineBlockId> path,
            bool arithmetic)
        {
            if (--remaining < 0 || !path.Add(id))
                return null;

            var block = function.Graph.Blocks[id.Value];

            if (block.Parameters.Length != arguments.Count)
                return null;

            var values = new Dictionary<PineVirtualValueId, Value>(block.Parameters.Length);
            var stack = new List<Value>(arguments.Count);

            for (var index = 0; index < arguments.Count; index++)
            {
                var argument = arguments[index];
                values.Add(block.Parameters[index], argument);
                stack.Add(argument);
            }

            foreach (var operation in block.Operations)
            {
                var instruction = operation.Instruction;
                Value[] results;

                switch (instruction.Kind)
                {
                    case StackInstructionKind.Local_Get:
                    case StackInstructionKind.Local_Get_Skip_Head_Const:
                        results = new Value[instruction.LocalIndices.Length];

                        for (var index = 0; index < results.Length; index++)
                        {
                            if (!locals.TryGetValue(instruction.LocalIndices[index], out var local))
                                return null;

                            results[index] =
                                instruction.Kind == StackInstructionKind.Local_Get
                                ?
                                local
                                :
                                new Value.Projection(local, instruction.SkipCount!.Value);
                        }

                        break;

                    case StackInstructionKind.Skip_Head_Const:
                        results = [new Value.Projection(values[operation.Inputs[0]], instruction.SkipCount!.Value)];
                        break;

                    case StackInstructionKind.Local_Set:
                        for (var index = 0; index < instruction.LocalIndices.Length; index++)
                            locals[instruction.LocalIndices[index]] = stack[stack.Count - index - 1];

                        results = [];
                        break;

                    case StackInstructionKind.Local_Set_Literal:
                        locals[instruction.SingleLocalIndex] = new Value.Constant(instruction.Literal!.Evaluate());
                        results = [];
                        break;

                    case StackInstructionKind.Push_Literal:
                        results = [new Value.Constant(instruction.Literal!.Evaluate())];
                        break;

                    case StackInstructionKind.Int_Add_Const:
                        arithmetic = true;
                        results = [new Value.Add(values[operation.Inputs[0]], instruction.IntegerLiteral!.Value)];
                        break;

                    case StackInstructionKind.Local_Int_Add_Const:
                        arithmetic = true;

                        foreach (var index in instruction.LocalIndices)
                        {
                            if (!locals.TryGetValue(index, out var value))
                                return null;

                            locals[index] = new Value.Add(value, instruction.IntegerLiteral!.Value);
                        }

                        results = [];
                        break;

                    case StackInstructionKind.Pop:
                        results = [];
                        break;

                    default:
                        return null;
                }

                if (results.Length != operation.Results.Length)
                    return null;

                for (var index = 0; index < results.Length; index++)
                {
                    var result = results[index];
                    values[operation.Results[index]] = result;

                    if (result is Value.Projection projection)
                        projections.Add(projection);
                }

                stack.RemoveRange(stack.Count - operation.Inputs.Length, operation.Inputs.Length);
                stack.AddRange(results);
            }

            Decision? Edge(PineBlockId target, IReadOnlyList<Value> args)
            {
                if (target == function.Graph.Entry)
                {
                    if (args.Count is not 0)
                        return null;

                    var updates = ImmutableArray.CreateBuilder<Value>(parameterCount);

                    for (var index = 0; index < parameterCount; index++)
                    {
                        if (!locals.TryGetValue(index, out var local))
                            return null;

                        updates.Add(local);
                    }

                    var continuation = new Decision.Continue(updates.MoveToImmutable());
                    continuations.Add(continuation);
                    return continuation;
                }

                return Visit(target, args, new(locals), [.. path], arithmetic);
            }

            Value[] Arguments(ImmutableArray<PineVirtualValueId> ids)
            {
                if (ids.IsEmpty)
                    return [];

                var args = new Value[ids.Length];

                for (var index = 0; index < args.Length; index++)
                    args[index] = values[ids[index]];

                return args;
            }

            switch (block.Terminator)
            {
                case PineControlFlowTerminator.Return returned:
                    if (arithmetic)
                        cleanMiss = false;

                    return
                        new Decision.Return(
                            ImmutableArray.Create(CollectionsMarshal.AsSpan(stack)[^returned.ValueCount..]));

                case PineControlFlowTerminator.Jump jump:
                    return Edge(jump.Target, Arguments(jump.Arguments));

                case PineControlFlowTerminator.Switch choice:
                    if (choice.Kind != PineSwitchKind.SliceSkipVarEqual ||
                        stack[^1] is not Value.Parameter cursor ||
                        source is not null && source != stack[^2] ||
                        offsetParameter is not null && offsetParameter != cursor.Index ||
                        multiplier is not null && multiplier != choice.SkipCountMultiplier)
                    {
                        return null;
                    }

                    source = stack[^2];
                    offsetParameter = cursor.Index;
                    multiplier = choice.SkipCountMultiplier;
                    var cases = ImmutableArray.CreateBuilder<(PineValue, Decision)>(choice.Cases.Length);
                    var decisions = new Dictionary<PineBlockId, Decision>();
                    var edgeArgs = Arguments(choice.Arguments);

                    foreach (var item in choice.Cases)
                    {
                        if (item.Literal is not PineValue.BlobValue { Bytes.Length: > 0 } literal)
                            return null;

                        minimumLength = Math.Min(minimumLength, literal.Bytes.Length);

                        if (!decisions.TryGetValue(item.Target, out var next))
                        {
                            next = Edge(item.Target, edgeArgs);

                            if (next is null)
                                return null;

                            decisions.Add(item.Target, next);
                        }

                        cases.Add((item.Literal, next));
                    }

                    var fallback = Edge(choice.FallThrough, edgeArgs);

                    return fallback is null ? null : new Decision.Match(cases.MoveToImmutable(), fallback);

                case PineControlFlowTerminator.ConditionalJump:
                case PineControlFlowTerminator.Invoke:
                case PineControlFlowTerminator.ValueMap:
                case PineControlFlowTerminator.TailInvoke:
                    return null;

                default:
                    throw new NotImplementedException("TryCreate does not handle: " + block.Terminator.GetType().Name);
            }
        }

        var body = Visit(function.Graph.Entry, [], initialLocals, [], false);

        if (body is null || source is null || offsetParameter is null || multiplier is null || !cleanMiss ||
            continuations.Count == 0)
        {
            return null;
        }

        var sourceAncestors = new HashSet<Value.Projection>();
        var path = new List<int>();

        while (source is Value.Projection projection)
        {
            sourceAncestors.Add(projection);
            path.Add(projection.Index);
            source = projection.Source;
        }

        if (!projections.IsSubsetOf(sourceAncestors) || source is not Value.Parameter sourceParameter)
            return null;

        path.Reverse();

        foreach (var next in continuations)
        {
            if (next.Arguments[sourceParameter.Index] != sourceParameter)
                return null;

            var offset = next.Arguments[offsetParameter.Value];

            while (offset is Value.Add add)
                offset = add.Operand;

            if (offset is not Value.Parameter parameter || parameter.Index != offsetParameter.Value)
                return null;
        }

        var miss = body;

        while (miss is Decision.Match match)
            miss = match.Otherwise;

        if (miss is not Decision.Return returnedMiss)
            return null;

        foreach (var value in returnedMiss.Values)
        {
            if (value is not Value.Parameter and not Value.Constant)
                return null;
        }

        void Check(Decision decision)
        {
            switch (decision)
            {
                case Decision.Match match:
                    var groups = new Dictionary<int, List<(PineValue Literal, Decision Next)>>();

                    foreach (var item in match.Cases)
                    {
                        var length = ((PineValue.BlobValue)item.Literal).Bytes.Length;

                        if (!groups.TryGetValue(length, out var group))
                        {
                            group = [];
                            groups.Add(length, group);
                        }

                        group.Add(item);
                    }

                    foreach (var (length, group) in groups)
                    {
                        supported &=
                            PineCSharpConstantMatch.TryPlan<Decision>(
                                CollectionsMarshal.AsSpan(group),
                                (true, length),
                                matchLimit) is not null;
                    }

                    var visited = new HashSet<Decision>();

                    foreach (var (_, next) in match.Cases)
                    {
                        if (visited.Add(next))
                            Check(next);
                    }

                    Check(match.Otherwise);
                    break;

                case Decision.Return:
                case Decision.Continue:
                    break;

                default:
                    throw new NotImplementedException("Check does not handle: " + decision.GetType().Name);
            }
        }

        Check(body);

        return
            supported
            ?
            new(
                sourceParameter.Index,
                [.. path],
                offsetParameter.Value,
                multiplier.Value,
                body,
                returnedMiss,
                minimumLength)
            :
            null;
    }
}
