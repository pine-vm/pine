using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Frozen;
using System.Collections.Generic;
using System.Linq;
using Xunit;

using Expression = Pine.Core.PineLanguage.Expression;
using IR = Pine.Core.Elm.ElmCompilerInDotnet.IntermediateRepresentation;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet;

public class PatternCompilerTests
{
    private static readonly Expression s_runtimeInvocation =
        new Expression.Eval(Expression.EnvironmentInstance, Expression.EmptyList);

    [Fact]
    public void Small_runtime_call_is_shared_when_used_in_the_test_and_a_branch()
    {
        var inlinedCase =
            Expression.ConditionalInst(
                BuiltinHelpers.ApplyBuiltinEqualBinary(s_runtimeInvocation, Expression.EmptyList),
                falseBranch: Expression.EmptyList,
                trueBranch: Expression.ListInst([s_runtimeInvocation]));

        PatternCompiler.ShouldShareCaseScrutinee(s_runtimeInvocation, inlinedCase).Should().BeTrue();
    }

    [Fact]
    public void Case_scrutinee_with_single_runtime_invocation_use_is_inlined()
    {
        PatternCompiler.ShouldShareCaseScrutinee(s_runtimeInvocation, s_runtimeInvocation).Should().BeFalse();
    }

    [Theory]
    [InlineData(400, false)]
    [InlineData(600, true)]
    public void Statically_known_call_keeps_the_code_expansion_budget(int uses, bool shouldShare)
    {
        var knownCall =
            new Expression.Eval(
                Expression.LitralInst(ExpressionEncoding.EncodeExpressionAsValue(Expression.EnvironmentInstance)),
                Expression.EnvironmentInstance);

        var inlinedCase = Expression.ListInst([.. Enumerable.Repeat<Expression>(knownCall, uses)]);

        PatternCompiler.ShouldShareCaseScrutinee(knownCall, inlinedCase).Should().Be(shouldShare);
    }

    [Fact]
    public void Calls_on_mutually_exclusive_paths_do_not_need_sharing()
    {
        var inlinedCase =
            Expression.ConditionalInst(
                Expression.EnvironmentInstance,
                falseBranch: Expression.ListInst([s_runtimeInvocation]),
                trueBranch: s_runtimeInvocation);

        PatternCompiler.ShouldShareCaseScrutinee(s_runtimeInvocation, inlinedCase).Should().BeFalse();
    }

    [Fact]
    public void Sharing_does_not_move_a_call_out_of_an_optional_branch()
    {
        var inlinedCase =
            Expression.ConditionalInst(
                Expression.EnvironmentInstance,
                falseBranch: Expression.EmptyList,
                trueBranch: Expression.ListInst([s_runtimeInvocation, s_runtimeInvocation]));

        PatternCompiler.ShouldShareCaseScrutinee(s_runtimeInvocation, inlinedCase).Should().BeFalse();
    }

    [Fact]
    public void Cheap_case_scrutinee_is_inlined()
    {
        var read = BuiltinHelpers.BuildPathToParameter(0);

        PatternCompiler.ShouldShareCaseScrutinee(read, Expression.ListInst([read, read])).Should().BeFalse();
    }

    [Fact]
    public void Case_worker_only_evaluates_a_captured_call_in_the_arm_that_uses_it()
    {
        var binding = new BindingId.Local(new FunctionId.Source(DeclQualifiedName.FromString("Test.match")), 0);

        var capturedCall =
            new Expression.Eval(BuiltinHelpers.BuildPathToParameter(0), BuiltinHelpers.BuildPathToParameter(2));

        var context =
            new ExpressionCompilationContext(
                new Dictionary<BindingId, int>(),
                new Dictionary<BindingId, Expression> { [binding] = capturedCall },
                new([], [], []),
                new(FrozenSet<string>.Empty, [], []),
                "Test",
                new PineVMParseCache(),
                null);

        var expression =
            PatternCompiler.CompileCaseBlockViaInvocation(
                BuiltinHelpers.BuildPathToParameter(1),
                [
                    new IR.Case(
                        new Pattern.IntPattern(1),
                        new IR.Expression.LiteralValue(IntegerEncoding.EncodeSignedInteger(7))),
                    new IR.Case(new Pattern.AllPattern(), new IR.Expression.Identifier(new Reference.Local(binding)))
                ],
                context)
            .Extract(error => throw new InvalidOperationException(error.ToString()));

        var vm = ElmCompilerTestHelper.PineVMForProfiling(_ => { });
        var argument = IntegerEncoding.EncodeSignedInteger(42);
        var identity = ExpressionEncoding.EncodeExpressionAsValue(Expression.EnvironmentInstance);

        expression.Should().BeOfType<Expression.Eval>().Which.Environment.EvalCount.Should().Be(0);

        vm.EvaluateExpression(
            expression,
            PineValue.List(
                [
                PineValue.EmptyList,
                identity,
                IntegerEncoding.EncodeSignedInteger(1),
                argument
                ]))
            .IsOkOrNull().Should().Be(IntegerEncoding.EncodeSignedInteger(7));

        vm.EvaluateExpression(
            expression,
            PineValue.List(
                [
                PineValue.EmptyList,
                identity,
                IntegerEncoding.EncodeSignedInteger(2),
                argument
                ]))
            .IsOkOrNull().Should().Be(argument);
    }
}
