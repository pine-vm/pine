using AwesomeAssertions;
using Pine.Core.CodeGen.Pine;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Runtime.IntermediateVM;
using System.Linq;
using Xunit;

using Value = Pine.Core.Internal.PineValueInProcess;
using VM = Pine.Core.Runtime.IntermediateVM.PineVM;

namespace Pine.Core.Tests.Runtime.IntermediateVM;

public class HigherOrderInterpreterTests
{
    private static PineValue.ListValue Wrapper(int arity, PineValue target) =>
        (PineValue.ListValue)FunctionValueBuilder.TryBuildCurriedFunctionValueAsTemplateFromEncodedBody(
            target, arity, [PineValue.Blob([42])])!;

    private static Value Reference(PineValue program, Value[] arguments)
    {
        var value = Value.Create(program);

        foreach (var argument in arguments)
            value = ValueInterpreter.Reference.Evaluate(value, argument);

        return value;
    }

    [Theory]
    [InlineData(2)]
    [InlineData(3)]
    [InlineData(4)]
    public void Fused_saturated_and_partial_applications_preserve_order_and_captured_values(int order)
    {
        var target = ExpressionEncoding.EncodeExpressionAsValue(Expression.EnvironmentInstance);
        var arguments = Enumerable.Range(0, order)
            .Select(i => Value.CreateList1(Value.Create(PineValue.Blob([(byte)i])))).ToArray();

        foreach (var arity in new[] { order, order + 1 })
        {
            var program = Wrapper(arity, target);
            var interpreter = new ConstructorInterpreter();
            interpreter.TryApply(program, arguments, out var code, out var input).Should().BeTrue();
            (code is null).Should().Be(arity > order);
            var actual = code is null ? input! : ValueInterpreter.Reference.Evaluate(code, input!);
            actual.Evaluate().Should().Be(Reference(program, arguments).Evaluate());
        }
    }

    [Theory]
    [InlineData(2)]
    [InlineData(3)]
    [InlineData(4)]
    public void Dynamic_application_prepares_the_terminal_without_a_plan(int order)
    {
        var target = ExpressionEncoding.EncodeExpressionAsValue(Expression.EnvironmentInstance);
        var program = Wrapper(order, target);
        var args = Enumerable.Range(0, order).Select(i => PineValue.Blob([(byte)i])).ToArray();
        Expression application = Expression.EnvironmentInstance;

        foreach (var arg in args)
            application = new Expression.Eval(application, Expression.LitralInst(arg));

        var vm = VM.CreateCustom(null, null, null, null, true, null, null, false, null, null, null, null, null, null);
        var report = vm.EvaluateExpressionOnCustomStack(application, program, VM.EvaluationConfig.Default)
            .Extract(error => throw new System.Exception(error.ToString()));

        report.ReturnValue.Evaluate().Should().Be(Reference(program, [.. args.Select(Value.Create)]).Evaluate());
        report.CachedWorkCounters.ExpressionTemplatePlanParseCount.Should().Be(0);
        report.Counters.TemplateDirectInvocationCount.Should().Be(0);
        vm.ParseCache.GetValidatedExpression(program).Should().BeNull();

        var limited = VM.EvaluationConfig.Default with { InvocationCountLimit = 0 };
        vm.EvaluateExpressionOnCustomStack(application, program, limited).IsErrOrNull()!
            .Reason.Should().BeOfType<EvaluationErrorReason.QuotaExhausted>();
    }
}
