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
    [InlineData(1)]
    [InlineData(2)]
    [InlineData(3)]
    [InlineData(4)]
    public void Fused_saturated_and_partial_applications_preserve_order_and_captured_values(int order)
    {
        var target = ExpressionEncoding.EncodeExpressionAsValue(Expression.EnvironmentInstance);

        var arguments =
            Enumerable.Range(0, order)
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
    [InlineData(1)]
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

        var vm = Create();

        var report =
            vm.EvaluateExpressionOnCustomStack(application, program, VM.EvaluationConfig.Default)
            .Extract(error => throw new System.Exception(error.ToString()));

        report.ReturnValue.Evaluate().Should().Be(Reference(program, [.. args.Select(Value.Create)]).Evaluate());
        report.CachedWorkCounters.ExpressionTemplatePlanParseCount.Should().Be(0);
        report.Counters.TemplateDirectInvocationCount.Should().Be(0);
        vm.ParseCache.GetValidatedExpression(program).Should().BeNull();

        var limited = VM.EvaluationConfig.Default with { InvocationCountLimit = 0 };

        vm.EvaluateExpressionOnCustomStack(application, program, limited).IsErrOrNull()!
            .Reason.Should().BeOfType<EvaluationErrorReason.QuotaExhausted>();
    }

    private static VM Create(IInvocationCacheAccess? cache = null) =>
        VM.CreateCustom(
            evalCache: null,
            evaluationConfigDefault: null,
            reportFunctionApplication: null,
            compilationEnvClasses: null,
            disableReductionInCompilation: true,
            selectPrecompiled: null,
            skipInlineForExpression: null,
            enableTailRecursionOptimization: false,
            parseCache: null,
            precompiledLeaves: null,
            reportEnterPrecompiledLeaf: null,
            reportExitPrecompiledLeaf: null,
            optimizationParametersSerial: null,
            cacheFileStore: null,
            invocationCache: cache,
            invocationCacheConfiguration: new(0, 100, 0, 100));

    [Fact]
    public void Escaped_constructor_is_a_lazy_list_and_can_resume_across_a_projection()
    {
        var target = ExpressionEncoding.EncodeExpressionAsValue(Expression.EnvironmentInstance);
        var program = Wrapper(3, target);
        var first = PineValue.Blob([1]);
        var second = PineValue.Blob([2]);
        var third = PineValue.Blob([3]);
        var partial = new Expression.Eval(Expression.EnvironmentInstance, Expression.LitralInst(first));
        var vm = Create(new ConcurrentInvocationCache());

        var result =
            vm.EvaluateExpressionOnCustomStack(partial, program, VM.EvaluationConfig.Default)
            .IsOkOrNull()!.ReturnValue;

        result.DeferredConstructor.Should().NotBeNull();
        result.MayContainDeferred.Should().BeTrue();
        var expected = Reference(program, [Value.Create(first)]).Evaluate();
        var fields = ((PineValue.ListValue)expected).Items;
        result.GetLength().Should().Be(fields.Length);
        result.GetElementAt(0).Evaluate().Should().Be(fields.Span[0]);
        result.GetElementAt(1).Should().BeSameAs(result.GetElementAt(1));
        result.EvaluatedOrNull.Should().BeNull();

        var carried = Value.CreateList([Value.EmptyBlob, result, Value.EmptyList, Value.EmptyBlob]);
        Value.Skip(1, carried).MayContainDeferred.Should().BeTrue();
        Value.Take(3, carried).MayContainDeferred.Should().BeTrue();

        Value.ConcatBinary(Value.CreateList1(result), Value.CreateList1(Value.EmptyBlob))
            .MayContainDeferred.Should().BeTrue();

        var restored = Expression.BuiltinInst("head", Expression.ListInst([partial]));

        var resumed =
            new Expression.Eval(
                new Expression.Eval(restored, Expression.LitralInst(second)),
                Expression.LitralInst(third));

        var report = vm.EvaluateExpressionOnCustomStack(resumed, program, VM.EvaluationConfig.Default).IsOkOrNull()!;

        report.ReturnValue.Evaluate().Should().Be(
            Reference(program, [Value.Create(first), Value.Create(second), Value.Create(third)]).Evaluate());

        report.CachedWorkCounters.ExpressionTemplatePlanParseCount.Should().Be(0);
        vm.ParseCache.GetValidatedExpression(expected).Should().BeNull();

        result.Evaluate().Should().Be(expected);
        result.MayContainDeferred.Should().BeFalse();
        result.Evaluate().Should().BeSameAs(result.EvaluatedOrNull);
    }

    [Fact]
    public void An_unused_argument_is_not_retained_by_an_escaped_program()
    {
        var tag = StringEncoding.ValueFromString("Environment");
        var ignored = Value.Create(PineValue.Blob([1, 2, 3]));

        var program =
            ExpressionEncoding.EncodeExpressionAsValue(
                Expression.ListInst([Expression.LitralInst(tag)]));

        var interpreter = new ConstructorInterpreter();

        interpreter.TryApply((PineValue.ListValue)program, [ignored], out var target, out var result)
            .Should().BeTrue();

        target.Should().BeNull();
        result!.DeferredConstructor!.Arguments[0].Should().BeSameAs(Value.EmptyList);
        result.Evaluate().Should().Be(ExpressionEncoding.EncodeExpressionAsValue(Expression.EnvironmentInstance));
    }

    [Fact]
    public void Over_application_and_nonconstructor_bodies_fall_back_without_forcing_arguments()
    {
        var env = Expression.EnvironmentInstance;
        var target = ExpressionEncoding.EncodeExpressionAsValue(env);
        var program = Wrapper(2, target);
        var opaque = Value.CreateList1(Value.EmptyBlob);
        var interpreter = new ConstructorInterpreter();

        interpreter.TryApply(program, [opaque, opaque, opaque], out _, out _).Should().BeFalse();
        var computation = ExpressionEncoding.EncodeExpressionAsValue(Expression.BuiltinInst("head", env));
        interpreter.TryApply((PineValue.ListValue)computation, [opaque, opaque], out _, out _).Should().BeFalse();
        opaque.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void Cache_lookup_and_publication_skip_deferred_arguments()
    {
        var program = Wrapper(2, ExpressionEncoding.EncodeExpressionAsValue(Expression.EnvironmentInstance));
        var cache = new CheckCache();
        var vm = Create(cache);

        var getBody = Expression.BuiltinInst("head", Expression.EnvironmentInstance);
        var body = Expression.BuiltinInst("length", Expression.EnvironmentInstance);
        var argument = PineValue.List([ExpressionEncoding.EncodeExpressionAsValue(body), program]);
        var code = Expression.BuiltinInst("head", Expression.BuiltinInst("reverse", Expression.EnvironmentInstance));
        var dynamicPartial = new Expression.Eval(code, Expression.LitralInst(PineValue.EmptyBlob));
        var root = new Expression.Eval(getBody, Expression.ListInst([dynamicPartial]));

        vm.EvaluateExpression(root, argument).IsOkOrNull().Should().Be(IntegerEncoding.EncodeSignedInteger(1));
        cache.Probes.Should().BeGreaterThan(0);
        cache.Reads.Should().Be(0);
        cache.Writes.Should().Be(0);
    }

    private sealed class CheckCache : IInvocationCacheAccess
    {
        public int Probes;

        public int Reads;

        public int Writes;

        public bool MayContainExpression(PineValue expressionValue)
        {
            if (expressionValue is PineValue.ListValue list && list.Stages[0] is ProgramStages.Stage.Constructor)
                return false;

            ++Probes;
            return true;
        }

        public bool TryGet(EvalCacheEntryKey key, out PineValue value)
        {
            ++Reads;
            value = null!;
            return false;
        }

        public bool TryAdd(EvalCacheEntryKey key, PineValue value)
        {
            ++Writes;
            return false;
        }
    }
}
