using Pine.Core.CodeAnalysis;
using Pine.Core.CodeGen.Pine;
using Pine.Core.PineLanguage;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using ExpressionReduction = Pine.Core.Runtime.InternalExpression.ExpressionReduction;
using RecognizedCall = Pine.Core.Runtime.InternalExpression.RecognizedCall;
using Expression = Pine.Core.Runtime.InternalExpression.Expression;

namespace Pine.Core.Runtime.IntermediateVM;

internal partial class InternalPineIRCompiler
{
    private static bool CanWriteMembershipResult(ReturnValueLayout? layout) =>
        layout is null ||
        layout is { SlotCount: 1, Recipe: ReturnValueLayout.Node.Component } && !layout.Slots[0].IsMapped;

    private static NodeCompilationResult? TryCompileFixedMembership(
        Expression selector,
        IReadOnlyList<(PineValue Literal, Expression Branch)> cases,
        Expression fallback,
        CompilationContext context,
        NodeCompilationResult prior,
        PineVMParseCache parseCache)
    {
        if (fallback.ContainsMalformed ||
            cases.Any(
                arm => arm.Branch is not Expression.Literal { Value: var value, MalformedEncoding: null } ||
                    value != PineKernelValues.TrueValue))
        {
            return null;
        }

        var keys = cases.Select(arm => arm.Literal);

        if (fallback is not Expression.Literal { Value: var no, MalformedEncoding: null } ||
            no != PineKernelValues.FalseValue)
        {
            // Boolean simplification can remove the final comparison's true/false branches.
            if (TryParseEqualCondition(fallback, parseCache) is not { } last || last.ComparedExpression != selector)
                return null;

            keys = keys.Append(last.Literal);
        }
        else if (cases.Count < 2)
        {
            return null;
        }

        return
            CompileExpressionTransitive(selector, context with { IsTailPosition = false }, prior, parseCache)
            .AppendInstruction(StackInstruction.Equal_Any_Const(PineValue.List([.. keys])));
    }

    private static NodeCompilationResult? TryFuseFixedMembershipBranch(
        NodeCompilationResult condition,
        PineValue jumpLiteral,
        PineControlFlowFragment fallThrough,
        PineControlFlowFragment branch,
        int resultCount)
    {
        var jumpOnMatch = jumpLiteral == PineKernelValues.TrueValue;
        var nodes = condition.Fragment.Nodes;

        // A local store after the membership operation can make its Boolean available to other consumers.
        if ((!jumpOnMatch && jumpLiteral != PineKernelValues.FalseValue) ||
            nodes is
            not [.., PineControlFlowNode.Operation
            {
                Instruction:
                {
                    Kind: StackInstructionKind.Equal_Any_Const or StackInstructionKind.Slice_Skip_Var_Equal_Any_Const,
                    Literal: { } literal
                } instruction
            }] ||
            literal.Evaluate() is not PineValue.ListValue keys)
        {
            return null;
        }

        var cases = ImmutableArray.CreateBuilder<PineSwitchFragmentCase>(keys.Items.Length);
        var seen = new HashSet<PineValue>();

        foreach (var key in keys.Items.Span)
        {
            if (seen.Add(key))
                cases.Add(new(key, BranchIndex: 0));
        }

        var slice = instruction.Kind is StackInstructionKind.Slice_Skip_Var_Equal_Any_Const;

        var fused =
            new PineControlFlowNode.Switch(
                Kind: slice ? PineSwitchKind.SliceSkipVarEqual : PineSwitchKind.Equal,
                Cases: cases.ToImmutable(),
                Default: jumpOnMatch ? fallThrough : branch,
                Branches: [jumpOnMatch ? branch : fallThrough],
                SkipCountMultiplier: slice ? instruction.IntegerLiteral!.Value : 1,
                ResultCount: resultCount);

        return condition with { Fragment = new(nodes.SetItem(nodes.Count - 1, fused)) };
    }

    // Inlining an Elm string predicate can expose a slice wrapped in a single-field
    // tag. Project it only if every key has the same wrapper.
    private static NodeCompilationResult CompileLiteralMembership(
        Expression selector,
        PineValue.ListValue keys,
        CompilationContext context,
        NodeCompilationResult prior,
        PineVMParseCache parseCache)
    {
        if (selector is Expression.List &&
            ExpressionReduction.TryUnwrapSingleFieldTagFromAllBranches(selector, parseCache) is { } tag)
        {
            var projected = new PineValue[keys.Items.Length];

            for (var i = 0; i < keys.Items.Length; i++)
            {
                var literal = Expression.LiteralInstance(keys.Items.Span[i]);

                if (ExpressionReduction.TryUnwrapSingleFieldTagFromAllBranches(literal, parseCache)
                    is not { inner: Expression.Literal field } tagged ||
                    tagged.marker != tag.marker || tagged.tag != tag.tag)
                {
                    return CompilePlainMembership();
                }

                projected[i] = field.Value;
            }

            selector = tag.inner;
            keys = PineValue.List(projected);
        }

        // A shorter key could match a truncated last slice, but must never
        // match a prefix of a full-width window.
        if (keys.Items.Length > 0 &&
            TryParseConstantWidthSlice(selector, parseCache) is { } slice &&
            AllKeysHaveWidth(keys, slice.Width))
        {
            var (inputs, multiplier) = CompileSliceInputs(slice.Source, slice.Offset, context, prior, parseCache);
            return inputs.AppendInstruction(StackInstruction.Slice_Skip_Var_Equal_Any_Const(keys, multiplier));
        }

        return CompilePlainMembership();

        NodeCompilationResult CompilePlainMembership() =>
            CompileExpressionTransitive(selector, context, prior, parseCache)
            .AppendInstruction(StackInstruction.Equal_Any_Const(keys));
    }

    private static bool AllKeysHaveWidth(PineValue.ListValue keys, System.Numerics.BigInteger width)
    {
        foreach (var key in keys.Items.Span)
        {
            if (Internal.BuiltinFunctionSpecialized.length_as_int(key) != width)
                return false;
        }

        return true;
    }

    private static NodeCompilationResult? TryCompileVariableMembership(
        Expression.Eval eval,
        CompilationContext context,
        NodeCompilationResult prior,
        PineVMParseCache parseCache)
    {
        context = context with { IsTailPosition = false };

        if (RecognizedCall.TryRecognize(eval) is RecognizedCall.EqualAny call)
            return CompileMembership(call.Item, call.Sequence);

        if (eval.ContainsMalformed ||
            eval.Encoded is not Expression.Literal { Value: var encoded } ||
            encoded != ListMembershipExpressionTemplate.LegacyEncodedBody ||
            eval.Environment is not Expression.List { Items: [Expression.Literal self, var item, var items] } ||
            self.Value != encoded)
        {
            return null;
        }

        // The old body rejects blobs. Only a one-byte probe can distinguish
        // that behavior from ordinary membership when the sequence is unknown.
        if (items is Expression.List or Expression.Literal { Value: PineValue.ListValue } ||
            item is Expression.List or Expression.Literal { Value: not PineValue.BlobValue { Bytes.Length: 1 } })
        {
            return CompileMembership(item, items);
        }

        // Bind both arguments before the guard, just as Pine evaluates the Eval environment.
        var (afterItem, itemSlot) = CompileExpressionTransitiveAsLocal(item, context, prior, parseCache);

        var (afterItems, itemsSlot) =
            CompileExpressionTransitiveAsLocal(
                items,
                context,
                afterItem.AppendInstruction(StackInstruction.Pop),
                parseCache);

        var miss =
            PineControlFlowFragment.Empty.AppendOperations(
                [
                StackInstruction.Push_Literal(PineKernelValues.FalseValue)
                ]);

        var search =
            PineControlFlowFragment.Empty.AppendOperations(
                [
                StackInstruction.Local_Get(itemSlot),
                StackInstruction.Local_Get(itemsSlot),
                StackInstruction.Equal_Any_Binary
                ]);

        return
            afterItems.AppendInstruction(StackInstruction.Is_List_Value)
            .AppendNode(new PineControlFlowNode.Conditional(PineKernelValues.TrueValue, miss, search));

        NodeCompilationResult CompileMembership(Expression probe, Expression sequence)
        {
            if (sequence is Expression.Literal { Value: PineValue.ListValue keys })
                return CompileLiteralMembership(probe, keys, context, prior, parseCache);

            var afterProbe = CompileExpressionTransitive(probe, context, prior, parseCache);

            return
                CompileExpressionTransitive(sequence, context, afterProbe, parseCache)
                .AppendInstruction(StackInstruction.Equal_Any_Binary);
        }
    }
}
