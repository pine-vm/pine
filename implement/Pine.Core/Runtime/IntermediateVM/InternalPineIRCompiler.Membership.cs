using Pine.Core.CodeAnalysis;
using Pine.Core.CodeGen.Pine;
using Pine.Core.PineLanguage;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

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
                Instruction: { Kind: StackInstructionKind.Equal_Any_Const, Literal: { } literal }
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

        var fused =
            new PineControlFlowNode.Switch(
                Kind: PineSwitchKind.Equal,
                Cases: cases.ToImmutable(),
                Default: jumpOnMatch ? fallThrough : branch,
                Branches: [jumpOnMatch ? branch : fallThrough],
                SkipCountMultiplier: 1,
                ResultCount: resultCount);

        return condition with { Fragment = new(nodes.SetItem(nodes.Count - 1, fused)) };
    }

    private static NodeCompilationResult? TryCompileVariableMembership(
        Expression.Eval eval,
        CompilationContext context,
        NodeCompilationResult prior,
        PineVMParseCache parseCache)
    {
        if (eval.ContainsMalformed ||
            eval.Encoded is not Expression.Literal { Value: var encoded } ||
            encoded != ListMembershipExpressionTemplate.EncodedBody ||
            eval.Environment is not Expression.List { Items: [Expression.Literal self, var item, var items] } ||
            self.Value != encoded)
        {
            return null;
        }

        context = context with { IsTailPosition = false };
        var afterItem = CompileExpressionTransitive(item, context, prior, parseCache);

        return
            CompileExpressionTransitive(items, context, afterItem, parseCache)
            .AppendInstruction(StackInstruction.Equal_Any_Binary);
    }
}
