using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.DotNet;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Runtime.IntermediateVM;
using System.Collections.Generic;
using Xunit;

using VM = Pine.Core.Runtime.IntermediateVM.PineVM;

namespace Pine.Core.Tests.Runtime.IntermediateVM;

public class MalformedExpressionTests
{
    private static readonly PineValue s_seven = IntegerEncoding.EncodeSignedInteger(7);

    private static readonly Expression s_sevenLiteral = Expression.LitralInst(s_seven);

    private static readonly PineValue s_sevenCode = ExpressionEncoding2026.EncodeExpressionAsValue(s_sevenLiteral);

    private static readonly PineValue s_bad = StringEncoding.ValueFromString("malformed code");

    private static readonly Expression s_failure = Eval(s_bad, Expression.EmptyList);

    private static readonly PineValue s_badList = Node("List", s_bad, s_sevenCode);

    private static readonly PineValue s_badConditional =
        Node("Conditional", Node("Litral", PineKernelValues.TrueValue), s_bad, s_sevenCode);

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Malformed_operands_do_not_invalidate_their_parents(bool direct)
    {
        var vm = CreateVm();
        var partialList = Eval(s_badList, s_failure);
        Expression malformedPredicate = new Expression.Conditional(s_failure, s_sevenLiteral, s_sevenLiteral);

        var constructedListCode =
            Expression.ListInst(
                [Expression.LitralInst(StringEncoding.ValueFromString("List")), s_failure]);

        (Expression Expr, PineValue Expected)[] cases =
            [
                (Eval(s_sevenCode, s_failure), s_seven),
                (Eval(s_badConditional, s_failure), s_seven),
                (Builtin("head", Expression.ListInst([s_sevenLiteral, s_failure])), s_seven),
                (Builtin("length", Expression.ListInst([malformedPredicate])), IntegerEncoding.EncodeSignedInteger(1)),
                (Builtin("length", partialList), IntegerEncoding.EncodeSignedInteger(2)),
                (Builtin("head", Builtin("reverse", partialList)), s_seven),
                (Builtin(
                    "skip",
                    Expression.ListInst([Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(1)), partialList])),
                PineValue.List([s_seven])),
                (Builtin(
                    "head",
                    Builtin(
                        "concat",
                        Expression.ListInst([Expression.ListInst([s_sevenLiteral]), partialList]))),
                s_seven),
                (Builtin("equal", Expression.ListInst([partialList, Expression.EmptyList])),
                PineKernelValues.FalseValue),
                (Builtin("length", new Expression.Eval(constructedListCode, s_failure)),
                IntegerEncoding.EncodeSignedInteger(1)),
                (Eval(Node("Label", s_bad, Node("Litral", s_bad)), s_failure), s_bad),
                (Eval(
                    Node("Builtin", StringEncoding.ValueFromString("head"), Node("Environment")),
                    Expression.ListInst([s_sevenLiteral, s_failure])),
                s_seven)
            ];

        foreach (var (expr, expected) in cases)
        {
            if (direct)
                Direct().EvaluateExpressionDefault(expr, PineValue.EmptyList).Should().Be(expected, expr.ToString());

            else
                Evaluate(vm, expr).IsOkOrNull()!.ReturnValue.Evaluate().Should().Be(expected, expr.ToString());
        }

        ExpressionEncoding2026.ParseExpressionFromValue(s_badConditional).IsErrOrNull().Should().NotBeNull();
    }

    [Fact]
    public void Substitution_is_local_for_static_and_dynamic_code()
    {
        var vm = CreateVm();
        var empty = PineValue.EmptyList;
        var zero = IntegerEncoding.EncodeSignedInteger(0);
        var length = StringEncoding.ValueFromString("length");
        var unknown = Node("Builtin", StringEncoding.ValueFromString("or"), Node("Litral", PineKernelValues.TrueValue));

        (PineValue Code, PineValue Expected)[] cases =
            [
                (s_bad, empty),
                (s_badList, PineValue.List([empty, s_seven])),
                (Node("Conditional", s_bad, s_sevenCode, s_bad), s_seven),
                (Node("Conditional", Node("Litral", PineKernelValues.TrueValue), s_sevenCode, s_bad), empty),
                (Node("Builtin", length, s_bad), zero),
                (Node("Builtin", length, unknown), zero),
                (unknown, empty),
                (Node("Builtin", PineValue.List([length]), s_bad), empty),
                (Node("Builtin", length, s_bad, s_bad), empty),
                (Node("Eval", Node("Litral", Node("Builtin", length, Node("Environment"))), s_bad), zero),
                (Node("List", Node("Label", s_bad, s_bad), Node("Litral", unknown)), PineValue.List([empty, unknown]))
            ];

        foreach (var (code, expected) in cases)
        {
            var expression = Eval(code, Expression.EmptyList);
            var dynamicEval = new Expression.Eval(Expression.EnvironmentInstance, Expression.EmptyList);
            var decoded = ExpressionEncoding2026.DecodeExpressionFromValue(code);
            ExpressionEncoding.EncodeExpressionAsValue(decoded).Should().Be(code);
            Evaluate(vm, decoded).IsOkOrNull()!.ReturnValue.Evaluate().Should().Be(expected);
            Direct().EvaluateExpressionDefault(expression, empty).Should().Be(expected);
            Evaluate(vm, expression).IsOkOrNull()!.ReturnValue.Evaluate().Should().Be(expected);
            Evaluate(vm, dynamicEval, code).IsOkOrNull()!.ReturnValue.Evaluate().Should().Be(expected);
        }
    }

    [Fact]
    public void Compiled_CSharp_preserves_valid_parents_and_the_callee_environment()
    {
        var code =
            Node(
                "List",
                Node("Conditional", s_bad, Node("Environment"), s_bad),
                Node("Builtin", StringEncoding.ValueFromString("length"), s_bad),
                s_badList);

        var compilation =
            PineCSharpCompiler.Compile(Eval(code, Expression.EnvironmentInstance))
            .Extract(error => throw new System.InvalidOperationException(error.Describe()));

        using var assembly =
            PineCSharpAssembly.Load(compilation)
            .Extract(errors => throw new System.InvalidOperationException(string.Join("\n", errors)));

        assembly.Evaluate(PineValueInProcess.Create(s_seven))!.Evaluate().Should().Be(
            PineValue.List(
                [
                s_seven,
                IntegerEncoding.EncodeSignedInteger(0),
                PineValue.List([PineValue.EmptyList, s_seven])
                ]));
    }

    [Fact]
    public void Unknown_builtin_has_a_fixed_value_even_when_constructed_directly()
    {
        var expression = Expression.BuiltinInst("or", Expression.LitralInst(PineKernelValues.TrueValue));
        Direct().EvaluateExpressionDefault(expression, PineValue.EmptyList).Should().Be(PineValue.EmptyList);
        Evaluate(CreateVm(), expression).IsOkOrNull()!.ReturnValue.Evaluate().Should().Be(PineValue.EmptyList);
        BuiltinFunction.ApplyFunctionGeneric("or", PineKernelValues.TrueValue).Should().Be(PineValue.EmptyList);
    }

    [Fact]
    public void A_successful_request_uses_existing_vm_instructions_without_replay()
    {
        var report =
            Evaluate(CreateVm(), new Expression.Eval(Expression.EnvironmentInstance, Expression.EmptyList), s_sevenCode)
            .IsOkOrNull()!;

        report.ReturnValue.Evaluate().Should().Be(s_seven);
        report.Counters.InstructionCount.Should().BePositive();
        report.Counters.DirectInterpreterExpressionCount.Should().Be(0);
    }

    [Fact]
    public void Malformed_code_uses_the_same_invocation_budget_as_explicit_empty_lists()
    {
        var expression = Builtin("length", new Expression.Eval(Expression.EnvironmentInstance, Expression.EmptyList));
        var vm = CreateVm();
        var validList = Node("List", Node("Litral", PineValue.EmptyList), s_sevenCode);
        var budget = Evaluate(vm, expression, validList).IsOkOrNull()!.Counters.InvocationCount;
        var config = VM.EvaluationConfig.Unbounded with { InvocationCountLimit = checked((int)budget) };

        vm.EvaluateExpressionOnCustomStack(expression, s_badList, config with { InvocationCountLimit = 0 })
            .IsErrOrNull()!.Reason.Should().Be(
            new EvaluationErrorReason.QuotaExhausted(EvaluationQuotaKind.InvocationCount, 0));

        var report =
            vm.EvaluateExpressionOnCustomStack(expression, s_badList, config)
            .Extract(error => throw new System.InvalidOperationException(error.ToString()));

        report.ReturnValue.Evaluate().Should().Be(IntegerEncoding.EncodeSignedInteger(2));
        report.Counters.DirectInterpreterExpressionCount.Should().Be(0);
    }

    [Fact]
    public void The_vm_reports_no_stop_for_malformed_nodes()
    {
        var stops = new List<EvaluationErrorReason?>();

        var vm =
            CreateVm(
                (in EvaluationEvent item) =>
                {
                    if (item.Kind is EvaluationEventKind.EvaluationStopped)
                        stops.Add(item.StopReason);
                });

        var partialList = new Expression.Eval(Expression.EnvironmentInstance, Expression.EmptyList);
        Evaluate(vm, Builtin("length", partialList), s_badList).IsOk().Should().BeTrue();
        Evaluate(vm, partialList, s_badList).IsOk().Should().BeTrue();
        stops.Should().BeEmpty();
    }

    private static Result<EvaluationError, EvaluationReport> Evaluate(
        VM vm, Expression expression, PineValue? environment = null) =>
        vm.EvaluateExpressionOnCustomStack(
            expression,
            environment ?? PineValue.EmptyList,
            VM.EvaluationConfig.Unbounded);

    private static Expression Eval(PineValue code, Expression environment) =>
        new Expression.Eval(Expression.LitralInst(code), environment);

    private static Expression Builtin(string name, Expression input) =>
        Expression.BuiltinInst(name, input);

    private static PineValue Node(string tag, params PineValue[] fields) =>
        PineValue.List([StringEncoding.ValueFromString(tag), .. fields]);

    private static DirectInterpreter Direct() => DirectInterpreter.WithoutEvalCaching(new PineVMParseCache());

    private static VM CreateVm(ReportEvaluationEvent? reportEvaluationEvent = null) =>
        VM.CreateCustom(
            evalCache: null,
            evaluationConfigDefault: null,
            reportFunctionApplication: null,
            compilationEnvClasses: null,
            disableReductionInCompilation: false,
            selectPrecompiled: null,
            skipInlineForExpression: null,
            enableTailRecursionOptimization: true,
            parseCache: null,
            precompiledLeaves: null,
            reportEnterPrecompiledLeaf: null,
            reportExitPrecompiledLeaf: null,
            optimizationParametersSerial: null,
            cacheFileStore: null,
            reportEvaluationEvent: reportEvaluationEvent);
}
