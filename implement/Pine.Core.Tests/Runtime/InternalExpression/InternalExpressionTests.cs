using AwesomeAssertions;
using Pine.Core.Addressing;
using Pine.Core.CodeAnalysis;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Runtime.IntermediateVM;
using Pine.Core.Runtime.InternalExpression;
using Pine.Core.Tests.Elm.ElmCompilerInDotnet;
using System;
using System.Collections.Frozen;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.IO;
using System.Linq;
using System.Numerics;
using System.Security.Cryptography;
using Xunit;

using Canonical = Pine.Core.PineLanguage.Expression;
using Expression = Pine.Core.Runtime.InternalExpression.Expression;
using BuiltinFunction = Pine.Core.Runtime.InternalExpression.BuiltinFunction;
using VM = Pine.Core.Runtime.IntermediateVM.PineVM;

namespace Pine.Core.Tests.Runtime.InternalExpression;

public class InternalExpressionTests
{
    [Theory]
    [InlineData("arithmetic", "BuiltinBinary(IntAdd, BuiltinBinary(IntMul, Literal(0x0405), Environment), Literal(0x0404))")]
    [InlineData("selection", "Literal(0x0408)")]
    [InlineData("length", "Literal(0x04)")]
    [InlineData("concat", "List(Environment)")]
    [InlineData("take", "BuiltinBinary(Take, Literal(0x0402), Environment)")]
    [InlineData("skip", "BuiltinBinary(Skip, Literal(0x0405), Environment)")]
    public void Early_fused_reductions_have_rendered_snapshots_and_preserve_evaluation(
        string scenario,
        string snapshot)
    {
        var environment = Canonical.EnvironmentInstance;

        var source =
            scenario switch
            {
                "arithmetic" =>
                Call(
                    "int_add",
                    Call("int_mul", Integer(2), environment),
                    Call("int_add", Call("int_mul", Integer(3), environment), Integer(4))),

                "selection" =>
                Canonical.BuiltinInst(
                    "head",
                    Call(
                        "skip",
                        Integer(2),
                        Canonical.ListInst([environment, Integer(7), Integer(8)]))),

                "length" =>
                Call(
                    "equal",
                    Canonical.BuiltinInst(
                        "length",
                        Call(
                            "concat",
                            Canonical.ListInst([environment]),
                            Canonical.ListInst([environment, environment]))),
                    Integer(3)),

                "concat" =>
                Call("concat", Canonical.LitralInst(PineValue.EmptyList), Canonical.ListInst([environment])),

                "take" => Call("take", Integer(2), Call("take", Integer(5), environment)),
                "skip" => Call("skip", Integer(2), Call("skip", Integer(3), environment)),

                _ =>
                throw new ArgumentOutOfRangeException(nameof(scenario))
            };

        var cache = new PineVMParseCache();

        var retained =
            cache.ParseInternalExpression(ExpressionEncoding2026.EncodeExpressionAsValue(source))
            .Extract(error => throw new InvalidOperationException(error));

        var reduced =
            ExpressionReduction.ReduceExpressionBottomUp(
                retained,
                ReductionConfig.Default,
                cache,
                new Dictionary<(Expression, ReductionConfig), Expression>());

        Render(reduced).Should().Be(snapshot);
        var interpreter = ExpressionInterpreter.WithoutEvalCaching(cache);

        foreach (var value in new[]
        {
            PineValue.EmptyList, PineValue.Blob([4, 1]), PineValue.Blob([1, 2, 3, 4, 5, 6]),
            PineValue.List([PineValue.EmptyBlob, PineValue.EmptyList, IntegerEncoding.EncodeSignedInteger(7)])
        })
        {
            interpreter.EvaluateExpressionDefault(ExpressionConversion.ToCanonical(reduced), value)
                .Should().Be(interpreter.EvaluateExpressionDefault(source, value));
        }
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Immutable_policy_lookups_use_native_keys_without_allocating_canonical_views(bool frozen)
    {
        var source = Call("equal", Canonical.EnvironmentInstance, Integer(7));

        IReadOnlyDictionary<Canonical, int> table =
            frozen
            ?
            new Dictionary<Canonical, int> { [source] = 42 }.ToFrozenDictionary()
            :
            ImmutableDictionary<Canonical, int>.Empty.Add(source, 42);

        var lookup = ExpressionLookup<int>.Create(table) ?? throw new InvalidOperationException();

        var query =
            new Expression.BuiltinBinary(
                BuiltinFunction.Equal,
                Expression.Environment.Instance,
                new Expression.Literal(IntegerEncoding.EncodeSignedInteger(7)));

        // Initialize the runtime's structural comparers independently of test order.
        // The measured lookup is still the first lookup of this key.
        EqualityComparer<Expression>.Default.Equals(query, ExpressionConversion.FromCanonical(source)).Should().BeTrue();

        var before = GC.GetAllocatedBytesForCurrentThread();
        var found = lookup.TryGetValue(query, out var value);
        var allocated = GC.GetAllocatedBytesForCurrentThread() - before;
        found.Should().BeTrue();
        value.Should().Be(42);
        allocated.Should().Be(0);
    }

    [Fact]
    public void Mutable_policy_lookups_preserve_replacement_removal_and_custom_key_comparers()
    {
        var source = Call("equal", Canonical.EnvironmentInstance, Integer(7));
        var retained = ExpressionConversion.FromCanonicalCached(source);
        var table = new Dictionary<Canonical, int> { [source] = 1 };
        var lookup = ExpressionLookup<int>.Create(table) ?? throw new InvalidOperationException();
        lookup.TryGetValue(retained, out var first).Should().BeTrue();
        first.Should().Be(1);
        table[source] = 2;
        lookup.TryGetValue(retained, out var replacement).Should().BeTrue();
        replacement.Should().Be(2);
        table.Remove(source);
        lookup.ContainsKey(retained).Should().BeFalse();

        var referenceTable =
            new Dictionary<Canonical, int>(ReferenceEqualityComparer.Instance) { [source] = 1 }
            .ToFrozenDictionary(ReferenceEqualityComparer.Instance);

        var referenceLookup = ExpressionLookup<int>.Create(referenceTable) ?? throw new InvalidOperationException();
        referenceLookup.ContainsKey(retained).Should().BeTrue();

        referenceLookup.ContainsKey(
            ExpressionConversion.FromCanonicalCached(
                Call("equal", Canonical.EnvironmentInstance, Integer(7)))).Should().BeFalse();
    }

    [Fact]
    public void Fused_direct_evaluation_matches_the_canonical_oracle_for_every_builtin()
    {
        var cache = new PineVMParseCache();
        var interpreter = ExpressionInterpreter.WithoutEvalCaching(cache);

        foreach (var function in Enum.GetValues<BuiltinFunction>())
        {
            var canonical = Call(BuiltinFunctions.ToName(function), Integer(1), Canonical.EnvironmentInstance);
            var retained = ExpressionConversion.FromCanonicalCached(canonical);

            foreach (var environment in new[]
            {
                PineValue.EmptyList, PineValue.Blob([4, 2]), PineValue.Blob([1, 2, 3]),
                PineValue.List([PineValue.EmptyBlob, IntegerEncoding.EncodeSignedInteger(9)])
            })
            {
                var direct =
                    Core.Runtime.IntermediateVM.PineVM.EvalDirect(retained, PineValueInProcess.Create(environment))
                    ?? throw new InvalidOperationException("A static builtin pair should support direct evaluation.");

                direct.value.Evaluate().Should().Be(interpreter.EvaluateExpressionDefault(canonical, environment));
            }
        }
    }

    [Fact]
    public void Fused_recognition_does_not_bypass_deprecated_wrapper_validation()
    {
        var environment = ExpressionEncoding2026.EncodeExpressionAsValue(Canonical.EnvironmentInstance);

        var legacyLength =
            ExpressionEncoding2024.EncodeExpressionAsValue(
                Canonical.BuiltinInst("length", Canonical.EnvironmentInstance));

        var legacySkip =
            ExpressionEncoding2024.EncodeExpressionAsValue(Call("skip", Integer(2), Canonical.EnvironmentInstance));

        var malformed =
            new[]
            {
                PineValue.List(
                    [
                        StringEncoding.ValueFromString("Builtin"), StringEncoding.ValueFromString("equal"),
                        PineValue.List([StringEncoding.ValueFromString("List"), legacyLength, environment])
                    ]),
                PineValue.List(
                    [
                    StringEncoding.ValueFromString("Builtin"),
                    StringEncoding.ValueFromString("head"),
                    legacySkip
                    ]),
                PineValue.List(
                    [
                        StringEncoding.ValueFromString("Builtin"), StringEncoding.ValueFromString("equal"),
                        ExpressionEncoding2024.EncodeExpressionAsValue(Canonical.ListInst([Integer(1), Integer(2)]))
                    ])
            };

        var cache = new PineVMParseCache();

        foreach (var value in malformed)
        {
            ExpressionValueEncoding.ParseExpressionFromValue(value).IsErrOrNull().Should().NotBeNull();
            cache.ParseInternalExpression(value).IsErrOrNull().Should().NotBeNull();
            cache.ParseExpression(value).IsErrOrNull().Should().NotBeNull();
        }

        var legacyConstruction =
            new Expression.List(
                [
                new Expression.Literal(StringEncoding.ValueFromString("Literal")),
                new Expression.List([Expression.Environment.Instance])
                ]);

        ExpressionReduction.TryDecodeApplicationOfConstructedEncoding(
            legacyConstruction,
            Expression.Environment.Instance,
            cache)
            .Should().BeNull();
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Reduction_cache_adapters_preserve_caller_storage_and_collection_contracts(bool shared)
    {
        IDictionary<(Canonical, ReductionConfig), Canonical> canonicalCache =
            shared
            ?
            new RetainedReductionCache()
            :
            new Dictionary<(Canonical, ReductionConfig), Canonical>();

        var source = Call("equal", Canonical.EnvironmentInstance, Integer(1));
        var retained = ExpressionConversion.FromCanonicalCached(source);
        var initial = Integer(2);
        canonicalCache[(source, ReductionConfig.Default)] = initial;

        var nativeCache =
            CanonicalExpressionAdapter.ToInternal(canonicalCache)
            ?? throw new InvalidOperationException("A supplied cache must have a native adapter.");

        nativeCache[(retained, ReductionConfig.Default)].Should()
            .BeSameAs(ExpressionConversion.FromCanonicalCached(initial));

        var replacement = Integer(3);
        nativeCache[(retained, ReductionConfig.Default)] = ExpressionConversion.FromCanonicalCached(replacement);
        canonicalCache[(source, ReductionConfig.Default)].Should().BeSameAs(replacement);

        KeyValuePair<(Expression, ReductionConfig), Expression>[] copied =
            new KeyValuePair<(Expression, ReductionConfig), Expression>[2];

        nativeCache.CopyTo(copied, 1);
        copied[1].Key.Should().Be((retained, ReductionConfig.Default));
        copied[1].Value.Should().BeSameAs(ExpressionConversion.FromCanonicalCached(replacement));
        Action insufficientDestination = () => nativeCache.CopyTo([], 0);
        insufficientDestination.Should().Throw<ArgumentException>();
    }

    [Fact]
    public void Frame_equality_and_hashing_ignore_lazy_representation_caches()
    {
        var source = Call("equal", Canonical.EnvironmentInstance, Integer(1));
        var retained = ExpressionConversion.FromCanonical(source);

        var instructions =
            TestFrame.Create(
                StaticFunctionInterface.Generic,
                [StackInstruction.Push_Literal(PineValue.EmptyList), StackInstruction.Return]);

        var input = StackFrameInput.GenericFromEnvironmentValue(PineValue.EmptyList);
        var slots = new PineValueInProcess[instructions.SlotCount];

        var frame =
            new StackFrame(
                null,
                new ExpressionIdentity(retained),
                instructions,
                input,
                slots,
                default,
                null);

        var hash = frame.GetHashCode();
        var copy = frame with { };
        _ = frame.Expression;
        frame.Should().Be(copy);
        frame.GetHashCode().Should().Be(hash);

        frame.Should().Be(
            new StackFrame(
                null,
                source,
                instructions,
                input,
                slots,
                default,
                null));
    }

    [Fact]
    public void Production_parsing_and_cached_metrics_commute_with_canonical_parsing()
    {
        var cache = new PineVMParseCache();

        foreach (var canonical in CanonicalCorpus())
        {
            foreach (var encoded in new[] { ExpressionEncoding2026.EncodeExpressionAsValue(canonical) })
            {
                var expected = cache.ParseExpression(encoded).Extract(error => throw new Exception(error));
                var retained = cache.ParseInternalExpression(encoded).Extract(error => throw new Exception(error));
                retained.Should().Be(ExpressionConversion.FromCanonical(expected));
                ExpressionConversion.FromCanonicalCached(canonical).Should().Be(retained);
                ExpressionConversion.ToCanonical(retained).Should().Be(expected);
                var fused = ExpressionFusion.Fuse(retained);
                ExpressionConversion.ToCanonical(fused).Should().Be(expected);
                fused.SubexpressionCount.Should().Be(expected.SubexpressionCount);
                fused.EvalCount.Should().Be(expected.EvalCount);
                fused.ConditionCount.Should().Be(expected.ConditionCount);
                fused.BuiltinCount.Should().Be(expected.BuiltinCount);
                fused.MaxDepth.Should().Be(expected.MaxDepth);
                fused.ReferencesEnvironment.Should().Be(expected.ReferencesEnvironment);

                cache.ParseInternalExpression(encoded).Extract(error => throw new Exception(error)).Should().BeSameAs(
                    retained);
            }
        }
    }

    [Fact]
    public void Final_fusion_skips_wrappers_and_preserves_unchanged_nodes()
    {
        var canonical =
            Canonical.ListInst(
                [
                    Call("equal", Canonical.EnvironmentInstance, Integer(7)),
                    Call(
                        "equal",
                        Canonical.EnvironmentInstance,
                        Canonical.BuiltinInst(
                            "length",
                            Canonical.BuiltinInst("reverse", Canonical.EnvironmentInstance))),
                    Path(IntegerEncoding.EncodeSignedInteger(2))
                ]);

        var general = ExpressionConversion.FromCanonical(canonical, fusePopularShapes: false);
        var fused = ExpressionFusion.Fuse(general);

        Render(fused).Should().Be(
            "List(BuiltinBinary(Equal, Environment, Literal(0x0407)), Length_Equal_Binary(Builtin(Reverse, Environment), Environment, False), HeadSkip(2, Environment))");

        ExpressionConversion.ToCanonical(fused).Should().Be(canonical);
        ExpressionFusion.Fuse(fused).Should().BeSameAs(fused);
        var noOp = new Expression.List([Expression.Environment.Instance, new Expression.Literal(PineValue.EmptyBlob)]);
        ExpressionFusion.Fuse(noOp).Should().BeSameAs(noOp);

        ExpressionReduction.TransformPineExpressionWithOptionalReplacement(_ => null, fused).expr.Should().BeSameAs(
            fused);
    }

    [Fact]
    public void True_branch_specialization_sees_switch_arm_guards()
    {
        var firstKey = PineValue.Blob([42]);
        var firstResult = new Expression.Literal(PineValue.Blob([43]));
        var fallback = new Expression.Literal(PineValue.EmptyList);
        var environment = Expression.EnvironmentInstance;
        var guard = new Expression.BuiltinBinary(BuiltinFunction.Equal, new Expression.Literal(firstKey), environment);

        var dispatch =
            new Expression.Switch(
                environment,
                [
                    new(firstKey, LiteralOnLeft: true, firstResult),
                    new(PineValue.Blob([44]), LiteralOnLeft: false, new Expression.Literal(PineValue.Blob([45])))
                ],
                fallback);

        ExpressionReduction.ReduceConditionalBottomUp(
            new Expression.Conditional(guard, fallback, dispatch),
            new PineVMParseCache(),
            reducedExpressionCache: null,
            ReductionConfig.Default)
            .Should().Be(new Expression.Conditional(guard, fallback, firstResult));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void True_branch_specialization_requires_an_integer_guard_to_infer_order(bool assumeSorted)
    {
        var environment = Expression.EnvironmentInstance;
        var first = new Expression.HeadSkip(0, environment);
        var second = new Expression.HeadSkip(1, environment);

        Expression guard =
            assumeSorted
            ?
            Expression.IntGreaterThan(second, first)
            :
            new Expression.BuiltinBinary(
                BuiltinFunction.Equal,
                environment,
                new Expression.Literal(PineValue.EmptyBlob));

        var candidate = Expression.IntGreaterThanOrEqual(second, first);
        var fallback = new Expression.Literal(PineValue.EmptyList);
        Expression expected = assumeSorted ? new Expression.Literal(PineKernelValues.TrueValue) : candidate;

        ExpressionReduction.ReduceConditionalBottomUp(
            new Expression.Conditional(guard, fallback, candidate),
            new PineVMParseCache(),
            reducedExpressionCache: null,
            ReductionConfig.Default)
            .Should().Be(new Expression.Conditional(guard, fallback, expected));
    }

    [Fact]
    public void Retained_traversal_avoids_per_leaf_iterator_allocations()
    {
        var tree = new Expression.List([.. Enumerable.Repeat(Expression.Environment.Instance, 1024)]);
        _ = Count(tree);
        var before = GC.GetAllocatedBytesForCurrentThread();
        var count = Count(tree);
        var allocated = GC.GetAllocatedBytesForCurrentThread() - before;
        count.Should().Be(1025);
        allocated.Should().BeLessThan(24_000);

        static int Count(Expression root)
        {
            var count = 0;

            foreach (var node in Expression.EnumerateSelfAndDescendants(root))
                count++;

            return count;
        }
    }

    [Fact]
    public void Binary_builtin_fusion_covers_every_identifier_without_retaining_the_input_list()
    {
        var names = Enum.GetValues<BuiltinFunction>();

        var source =
            names.Select(
                function => Call(BuiltinFunctions.ToName(function), Canonical.EnvironmentInstance, Integer(7))).ToArray();

        var fused = source.Select(expression => ExpressionConversion.FromCanonical(expression)).ToArray();

        string.Join("\n", fused.Select(Render)).Should().Be(
            """
            BuiltinBinary(Equal, Environment, Literal(0x0407))
            BuiltinBinary(Length, Environment, Literal(0x0407))
            BuiltinBinary(Head, Environment, Literal(0x0407))
            BuiltinBinary(Skip, Environment, Literal(0x0407))
            BuiltinBinary(Take, Environment, Literal(0x0407))
            BuiltinBinary(Concat, Environment, Literal(0x0407))
            BuiltinBinary(Reverse, Environment, Literal(0x0407))
            BuiltinBinary(IntAdd, Environment, Literal(0x0407))
            BuiltinBinary(IntMul, Environment, Literal(0x0407))
            BuiltinBinary(BitAnd, Environment, Literal(0x0407))
            BuiltinBinary(BitOr, Environment, Literal(0x0407))
            BuiltinBinary(BitXor, Environment, Literal(0x0407))
            BuiltinBinary(BitNot, Environment, Literal(0x0407))
            BuiltinBinary(BitShiftLeft, Environment, Literal(0x0407))
            BuiltinBinary(BitShiftRight, Environment, Literal(0x0407))
            """);

        for (var index = 0; index < source.Length; index++)
        {
            var general = ExpressionConversion.FromCanonical(source[index], fusePopularShapes: false);
            ExpressionFusion.Fuse(general).Should().Be(fused[index]);
            ExpressionFusion.Fuse(fused[index]).Should().BeSameAs(fused[index]);
            Expression.EnumerateSelfAndDescendants(general).Count().Should().Be(4);
            Expression.EnumerateSelfAndDescendants(fused[index]).Count().Should().Be(3);

            foreach (var encoded in new[] { ExpressionEncoding2026.EncodeExpressionAsValue(source[index]) })
            {
                ExpressionValueEncoding.ParseExpressionFromValue(encoded)
                    .Extract(error => throw new Exception(error)).Should().Be(fused[index]);
            }

            ExpressionReduction.IsKnownBooleanExpression(fused[index]).Should()
                .Be(names[index] is BuiltinFunction.Equal);

            var changed =
                ExpressionReduction.TransformPineExpressionWithOptionalReplacement(
                    expression =>
                    expression is Expression.Environment ? new Expression.Literal(PineValue.EmptyList) : null,
                    fused[index]).expr;

            ExpressionConversion.ToCanonical(changed).Should().Be(
                Call(BuiltinFunctions.ToName(names[index]), Canonical.LitralInst(PineValue.EmptyList), Integer(7)));
        }

        ExpressionAnalysis.TryParseExprAsPathInEnv(
            ExpressionConversion.FromCanonical(Path(PineValue.Blob([4, 0, 2])))).Should().Equal(2);
    }

    [Fact]
    public void Binary_builtin_independent_evaluation_substitutes_malformed_code_before_the_second_operand()
    {
        var invalidLeft =
            new Expression.Eval(
                new Expression.Literal(PineValue.EmptyBlob),
                new Expression.Literal(PineValue.EmptyList));

        var environmentRight = Expression.Environment.Instance;
        var cache = new PineVMParseCache();
        ExpressionReduction.TryEvalIndependent(invalidLeft, cache).Value.Should().Be(PineValue.EmptyList);

        foreach (var function in Enum.GetValues<BuiltinFunction>())
        {
            var binary =
                new Expression.BuiltinBinary(
                    function,
                    new Expression.Literal(IntegerEncoding.EncodeSignedInteger(1)),
                    new Expression.Literal(IntegerEncoding.EncodeSignedInteger(2)));

            ExpressionReduction.TryEvalIndependent(binary, cache).Value.Should().Be(
                Core.PineLanguage.BuiltinFunction.ApplyFunctionGeneric(
                    BuiltinFunctions.ToName(function),
                    PineValue.List([IntegerEncoding.EncodeSignedInteger(1), IntegerEncoding.EncodeSignedInteger(2)])));

            ExpressionReduction.TryEvalIndependent(
                new Expression.BuiltinBinary(function, invalidLeft, environmentRight),
                cache)
                .Error.Should().Be(ExpressionReduction.TryEvalIndependent(environmentRight, cache).Error);
        }

        Action invalid = () => new Expression.BuiltinBinary((BuiltinFunction)1234, environmentRight, environmentRight);
        invalid.Should().Throw<ArgumentOutOfRangeException>();
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Native_fused_IR_matches_canonical_interpreter(bool blob)
    {
        var environment =
            blob
            ?
            PineValue.Blob([1, 2, 3])
            :
            PineValue.List(
                [
                IntegerEncoding.EncodeSignedInteger(1),
                IntegerEncoding.EncodeSignedInteger(2),
                PineValue.EmptyList
                ]);

        var source = Canonical.BuiltinInst("reverse", Canonical.EnvironmentInstance);

        Canonical[] cases =
            [
                Call("equal", source, Canonical.EnvironmentInstance),
                Call("equal", Canonical.BuiltinInst("length", source), Integer(3)),
                Call("equal", Integer(3), Canonical.BuiltinInst("length", source)),
                Call(
                    "equal",
                    Canonical.BuiltinInst("length", source),
                    Canonical.BuiltinInst("length", Canonical.EnvironmentInstance)),
                Call("equal", Canonical.LitralInst(PineValue.Blob([4, 0, 3])), Canonical.BuiltinInst("length", source)),
                Path(IntegerEncoding.EncodeSignedInteger(-2)),
                Path(IntegerEncoding.EncodeSignedInteger(2)),
                Path(IntegerEncoding.EncodeSignedInteger(int.MaxValue))
            ];

        var interpreter = ExpressionInterpreter.WithoutEvalCaching(new PineVMParseCache());

        foreach (var canonical in cases.Concat(
            Enum.GetValues<BuiltinFunction>().Select(
                function => Call(BuiltinFunctions.ToName(function), Integer(1), source))))
        {
            var retained = ExpressionConversion.FromCanonical(canonical);

            var graph =
                InternalExpressionCompilation.ControlFlowGraphFromExpression(
                    retained,
                    [],
                    null,
                    StaticFunctionInterface.Generic,
                    new PineVMParseCache());

            var compilation =
                new ExpressionCompilation(
                    TestFrame.Create(StaticFunctionInterface.Generic, graph.LowerToStackInstructions(), null),
                    []);

            var vm =
                Core.Runtime.IntermediateVM.PineVM.CreateCustom(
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
                    expressionCompilationOverrides:
                    new Dictionary<Expression, ExpressionCompilation> { [retained] = compilation });

            var expected =
                canonical is Canonical.Builtin builtin
                ?
                interpreter.EvaluateBuiltinExpressionGeneric(environment, builtin)
                :
                interpreter.EvaluateExpressionDefault(canonical, environment);

            vm.EvaluateExpression(canonical, environment).Extract(error => throw new Exception(error))
                .Should().Be(expected);
        }
    }

    private static Canonical Integer(BigInteger value) =>
        Canonical.LitralInst(IntegerEncoding.EncodeSignedInteger(value));

    private static Canonical Call(string name, params Canonical[] items) =>
        Canonical.BuiltinInst(name, Canonical.ListInst(items));

    private static Canonical Path(PineValue count) =>
        Canonical.BuiltinInst("head", Call("skip", Canonical.LitralInst(count), Canonical.EnvironmentInstance));

    private static byte[] Encode(Expression expression)
    {
        using var stream = new MemoryStream();
        ExpressionBinary.Encode(stream, expression);
        return stream.ToArray();
    }

    private static string Render(Expression expression) =>
        expression switch
        {
            Expression.Literal literal => "Literal(" + Value(literal.Value) + ")",
            Expression.List list => "List(" + string.Join(", ", list.Items.Select(Render)) + ")",
            Expression.ListMapFindBody => "ListMapFindBody",

            Expression.Eval eval when RecognizedCall.TryRecognize(eval) is RecognizedCall.ListMapFind search =>
            "ListMapFind(" + Render(search.Sequence) + ", " + Render(search.Callback) + ")",

            Expression.Eval eval => "Eval(" + Render(eval.Encoded) + ", " + Render(eval.Environment) + ")",
            Expression.Builtin builtin => "Builtin(" + builtin.Function + ", " + Render(builtin.Input) + ")",

            Expression.Conditional conditional =>
            "Conditional(" + Render(conditional.Condition) + ", " + Render(conditional.FalseBranch) + ", " +
            Render(conditional.TrueBranch) +
            ")",

            Expression.ConditionalChain chain =>
            "ConditionalChain(" + string.Join(", ", chain.Conditions.Select(Render)) + ", false: " +
            Render(chain.FalseBranch) + ", true: " + Render(chain.TrueBranch) + ")",

            Expression.Environment => "Environment",
            Expression.Label label => "Label(" + Value(label.Value) + ", " + Render(label.Tagged) + ")",

            Expression.BuiltinBinary binary =>
            "BuiltinBinary(" + binary.Function + ", " + Render(binary.Left) + ", " + Render(binary.Right) + ")",

            Expression.IntegerComparison comparison =>
            (comparison.Strict ? "IntGreaterThan(" : "IntGreaterThanOrEqual(") +
            Render(comparison.Left) + ", " + Render(comparison.Right) + ")",

            Expression.Length_Equal_Binary length =>
            "Length_Equal_Binary(" + Render(length.Sequence) + ", " + Render(length.Other) + ", " +
            length.LengthOnLeft +
            ")",

            Expression.HeadSkip head => "HeadSkip(" + head.Count + ", " + Render(head.Input) + ")",

            Expression.Switch dispatch =>
            "Switch(" + Render(dispatch.Selector) + ", " +
            string.Join(", ", dispatch.Arms.Select(arm => Value(arm.Key) + ": " + Render(arm.Branch))) +
            ", default: " + Render(dispatch.Default) + ")",

            _ =>
            throw new NotImplementedException(
                nameof(Render) + " does not handle expression variant: " + expression.GetType().Name)
        };

    private static string Value(PineValue value) =>
        value switch
        {
            PineValue.BlobValue blob => "0x" + Convert.ToHexStringLower(blob.Bytes.Span),
            PineValue.ListValue list => "[" + string.Join(",", list.Items.ToArray().Select(Value)) + "]",

            _ =>
            throw new NotImplementedException(nameof(Value) + " does not handle value variant: " + value.GetType().Name)
        };

    private static Canonical[] CanonicalCorpus() =>
        [
            Integer(7),
            Canonical.ListInst([]),
            Canonical.ListInst([Integer(1), Integer(2)]),
            new Canonical.Eval(Integer(0), Canonical.EnvironmentInstance),
            Canonical.BuiltinInst("length", Canonical.EnvironmentInstance),
            Canonical.ConditionalInst(Canonical.EnvironmentInstance, Integer(0), Integer(1)),
            Canonical.EnvironmentInstance,
            new Canonical.Label(PineValue.List([PineValue.Blob([0xff])]), Integer(7)),
            Canonical.BuiltinInst("equal", Canonical.EnvironmentInstance),
            Call("equal", Canonical.EnvironmentInstance, Integer(7)),
            Canonical.BuiltinInst("head", Canonical.EnvironmentInstance),
            Path(IntegerEncoding.EncodeSignedInteger(2)),
            Path(IntegerEncoding.EncodeSignedInteger(-3)),
            Path(IntegerEncoding.EncodeSignedInteger(int.MinValue)),
            Path(IntegerEncoding.EncodeSignedInteger(int.MaxValue)),
            Path(IntegerEncoding.EncodeSignedInteger(BigInteger.One << 100)),
            Path(PineValue.Blob([4, 0, 2])),
            Path(PineValue.Blob([2, 0])),
            Path(PineValue.EmptyList),
            Call("equal"),
            Call("equal", Integer(1), Integer(2), Integer(3)),
            Canonical.BuiltinInst("head", Call("skip", Integer(1))),
            Canonical.BuiltinInst("head", Call("skip", Canonical.EnvironmentInstance, Integer(1))),
            Call("equal", Canonical.BuiltinInst("length", Canonical.EnvironmentInstance), Integer(3)),
            Call("equal", Integer(3), Canonical.BuiltinInst("length", Canonical.EnvironmentInstance)),
            Call(
                "equal",
                Canonical.BuiltinInst("length", Path(IntegerEncoding.EncodeSignedInteger(2))),
                Canonical.EnvironmentInstance),
            Call(
                "equal",
                Canonical.EnvironmentInstance,
                Canonical.BuiltinInst("length", Canonical.EnvironmentInstance)),
            Call(
                "equal",
                Canonical.BuiltinInst("length", Canonical.EnvironmentInstance),
                Canonical.BuiltinInst("length", Integer(7))),
            Call("equal", Canonical.BuiltinInst("length", Canonical.EnvironmentInstance)),
            Call("equal", Canonical.BuiltinInst("length", Canonical.EnvironmentInstance), Integer(1), Integer(2))
        ];

    [Fact]
    public void Prefix_checks_fuse_and_round_trip_with_computed_and_literal_widths()
    {
        var sequence = Canonical.EnvironmentInstance;
        var computed = Canonical.BuiltinInst("head", sequence);
        var literal = Canonical.LitralInst(PineValue.BlobSingleByte(4));

        Canonical[] prefixes =
            [
            computed,
            literal,
            Canonical.ListInst([sequence, literal]),
            Canonical.BuiltinInst("length", sequence)
            ];

        foreach (var prefix in prefixes)
        {
            var source = Expression.PrefixCheck.CallWith(sequence, prefix);

            var expected =
                Expression.StartsWith(Expression.EnvironmentInstance, ExpressionConversion.FromCanonical(prefix));

            var value = ExpressionEncoding2026.EncodeExpressionAsValue(source);

            ExpressionConversion.FromCanonical(source).Should().Be(expected);

            ExpressionFusion.Fuse(ExpressionConversion.FromCanonical(source, fusePopularShapes: false)).Should().Be(
                expected);

            ExpressionConversion.ToCanonical(expected).Should().Be(source);
            ExpressionValueEncoding.EncodeExpressionAsValue(expected).Should().Be(value);

            new PineVMParseCache().ParseInternalExpression(value)
                .Extract(error => throw new Exception(error)).Should().Be(expected);

            expected.SubexpressionCount.Should().Be(source.SubexpressionCount);
            expected.MaxDepth.Should().Be(source.MaxDepth);
        }

        var unfolded = Call("equal", Call("take", Canonical.BuiltinInst("length", literal), sequence), literal);
        var retained = ExpressionConversion.FromCanonical(unfolded).Should().BeOfType<Expression.PrefixCheck>().Which;
        ExpressionConversion.ToCanonical(ExpressionBinary.Decode(Encode(retained), out _)).Should().Be(unfolded);

        var wrongLength = Call("equal", Call("take", Integer(2), sequence), literal);
        var otherPrefix = Call("equal", Call("take", Canonical.BuiltinInst("length", computed), sequence), literal);
        ExpressionConversion.FromCanonical(wrongLength).Should().NotBeOfType<Expression.PrefixCheck>();
        ExpressionConversion.FromCanonical(otherPrefix).Should().NotBeOfType<Expression.PrefixCheck>();
    }

    [Fact]
    public void A_positive_sign_excludes_a_negative_sum_but_does_not_validate_the_integer()
    {
        var value = Canonical.EnvironmentInstance;
        var sign = Canonical.LitralInst(PineValue.BlobSingleByte(4));
        var negative = Canonical.LitralInst(PineValue.BlobSingleByte(2));
        var sum = Call("int_add", value, Integer(1));
        var check = Expression.PrefixCheck.CallWith(value, sign);
        var cache = new PineVMParseCache();
        var interpreter = ExpressionInterpreter.WithoutEvalCaching(cache);

        foreach (var prefix in new[] { sign, negative })
        {
            var source =
                Canonical.ConditionalInst(
                    check,
                    falseBranch: Integer(0),
                    trueBranch: Expression.PrefixCheck.CallWith(sum, prefix));

            var reduced =
                ExpressionReduction.ReduceExpressionBottomUp(
                    ExpressionConversion.FromCanonical(source),
                    ReductionConfig.Default,
                    cache);

            if (prefix == negative)
            {
                reduced.Should().BeOfType<Expression.Conditional>().Which.TrueBranch.Should().Be(
                    new Expression.Literal(PineKernelValues.FalseValue));
            }

            PineValue[] probes =
                [
                PineValue.BlobSingleByte(4), PineValue.Blob([4, 0, 1]), PineValue.EmptyBlob,
                IntegerEncoding.EncodeSignedInteger(0), IntegerEncoding.EncodeSignedInteger(-1)
                ];

            foreach (var input in probes)
            {
                interpreter.EvaluateExpressionDefault(ExpressionConversion.ToCanonical(reduced), input)
                    .Should().Be(interpreter.EvaluateExpressionDefault(source, input));
            }
        }
    }

    [Fact]
    public void Prefix_checks_match_ordinary_equality_for_lists_blobs_and_empty_sequences()
    {
        var sequence = Path(IntegerEncoding.EncodeSignedInteger(0));
        var prefix = Path(IntegerEncoding.EncodeSignedInteger(1));
        var dynamicCheck = Expression.PrefixCheck.CallWith(sequence, prefix);
        var vm = CreateSwitchTestVM();

        PineValue[] values =
            [
            PineValue.EmptyBlob, PineValue.Blob([4]), PineValue.Blob([4, 1]), PineValue.Blob([2, 1]),
            PineValue.EmptyList, PineValue.List([PineValue.EmptyList]), PineValue.List([PineValue.EmptyList, PineValue.EmptyBlob])
            ];

        foreach (var key in values)
        {
            var constantCheck =
                Expression.PrefixCheck.CallWith(Canonical.EnvironmentInstance, Canonical.LitralInst(key));

            foreach (var input in values)
            {
                var width = Pine.Core.PineLanguage.BuiltinFunction.length(key);
                var taken = Pine.Core.PineLanguage.BuiltinFunction.take(PineValue.List([width, input]));
                var expected = Pine.Core.PineLanguage.BuiltinFunction.ValueFromBool(taken == key);

                vm.EvaluateExpression(dynamicCheck, PineValue.List([input, key]))
                    .Extract(error => throw new Exception(error)).Should().Be(expected);

                vm.EvaluateExpression(constantCheck, input)
                    .Extract(error => throw new Exception(error)).Should().Be(expected);
            }
        }

        var sign = Expression.PrefixCheck.CallWith(sequence, Canonical.LitralInst(PineValue.BlobSingleByte(4)));
        LowerCall(sign).Should().ContainSingle(kind => kind == StackInstructionKind.Slice_Skip_Var_Equal_Const);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Integer_comparison_fuses_only_the_exact_expansion_and_preserves_metadata(bool strict)
    {
        var left = Path(IntegerEncoding.EncodeSignedInteger(1));
        var right = Canonical.BuiltinInst("head", Canonical.EnvironmentInstance);
        var product = Call("int_mul", right, Integer(-1));
        var sum = strict ? Call("int_add", product, left, Integer(-1)) : Call("int_add", product, left);
        var source = Canonical.BuiltinInst("head", sum);
        var a = ExpressionConversion.FromCanonical(left);
        var b = ExpressionConversion.FromCanonical(right);
        var expected = strict ? Expression.IntGreaterThan(a, b) : Expression.IntGreaterThanOrEqual(a, b);
        var general = ExpressionConversion.FromCanonical(source, fusePopularShapes: false);
        var value = ExpressionEncoding2026.EncodeExpressionAsValue(source);

        general.Should().BeOfType<Expression.Builtin>();
        ExpressionFusion.Fuse(general).Should().Be(expected);
        ExpressionConversion.FromCanonical(source).Should().Be(expected);
        ExpressionConversion.ToCanonical(expected).Should().Be(source);
        ExpressionValueEncoding.EncodeExpressionAsValue(expected).Should().Be(value);

        ExpressionValueEncoding.ParseExpressionFromValue(value, fusePopularShapes: false)
            .Extract(error => throw new Exception(error)).Should().Be(general);

        new PineVMParseCache().ParseInternalExpression(value)
            .Extract(error => throw new Exception(error)).Should().Be(expected);

        Expression.BuiltinInst(BuiltinFunction.Head, ExpressionConversion.FromCanonical(sum)).Should().Be(expected);
        expected.SubexpressionCount.Should().Be(source.SubexpressionCount);
        expected.MaxDepth.Should().Be(source.MaxDepth);
        expected.BuiltinCount.Should().Be(source.BuiltinCount);
        expected.ReferencesEnvironment.Should().BeTrue();
        ExpressionReduction.IsKnownBooleanExpression(expected).Should().BeFalse();

        var instructions =
            InternalExpressionCompilation.ControlFlowGraphFromExpression(
                expected,
                [],
                null,
                StaticFunctionInterface.Generic,
                new PineVMParseCache())
            .LowerToStackInstructions();

        instructions.Select(op => op.Kind).Should().Contain(
            strict ? StackInstructionKind.Int_Less_Than_Binary : StackInstructionKind.Int_Less_Than_Or_Equal_Binary);
    }

    [Fact]
    public void Constant_range_on_unsigned_bytes_uses_one_instruction()
    {
        var value = Call("concat", Canonical.LitralInst(PineKernelValues.TrueValue), Canonical.EnvironmentInstance);

        var range =
            Canonical.ConditionalInst(
                Expression.IntegerComparison.CallWith(value, Integer(64), strict: true),
                Canonical.LitralInst(PineKernelValues.FalseValue),
                Expression.IntegerComparison.CallWith(Integer(90), value, strict: false));

        LowerCall(range).Should().ContainSingle(op => op == StackInstructionKind.Int_Unsigned_In_Range_Const);
        var vm = CreateSwitchTestVM();

        foreach (var input in new PineValue[]
        {
            PineValue.EmptyBlob, PineValue.EmptyList, PineValue.Blob([64]), PineValue.Blob([65]),
            PineValue.Blob([0, 90]), PineValue.Blob([91])
        })
        {
            var expected = input == PineValue.Blob([65]) || input == PineValue.Blob([0, 90]);

            vm.EvaluateExpression(range, input)
                .Extract(error => throw new Exception(error)).Should().Be(
                Pine.Core.PineLanguage.BuiltinFunction.ValueFromBool(expected));
        }
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void Constant_range_guards_preserve_endpoints_and_non_integer_results(bool strictLower, bool strictUpper)
    {
        var input = Canonical.EnvironmentInstance;
        var lower = Expression.IntegerComparison.CallWith(input, Integer(-5), strictLower);
        var upper = Expression.IntegerComparison.CallWith(Integer(8), input, strictUpper);
        var no = Canonical.LitralInst(PineKernelValues.FalseValue);
        var range = Canonical.ConditionalInst(lower, falseBranch: no, trueBranch: upper);

        LowerCall(range).Should().ContainSingle(op => op == StackInstructionKind.Int_In_Range_Const);

        var different =
            Expression.IntegerComparison.CallWith(Integer(8), Canonical.BuiltinInst("head", input), strictUpper);

        LowerCall(Canonical.ConditionalInst(lower, falseBranch: no, trueBranch: different))
            .Should().NotContain(StackInstructionKind.Int_In_Range_Const);

        var vm = CreateSwitchTestVM();

        foreach (var number in new[] { -6, -5, -4, 0, 7, 8, 9 })
        {
            var inside = (strictLower ? -5 < number : -5 <= number) && (strictUpper ? number < 8 : number <= 8);

            vm.EvaluateExpression(range, IntegerEncoding.EncodeSignedInteger(number))
                .Extract(error => throw new Exception(error))
                .Should().Be(inside ? PineKernelValues.TrueValue : PineKernelValues.FalseValue);
        }

        foreach (var malformed in new PineValue[] { PineValue.EmptyList, PineValue.EmptyBlob, PineValue.BlobSingleByte(4) })
        {
            vm.EvaluateExpression(lower, malformed)
                .Extract(error => throw new Exception(error)).Should().Be(PineValue.EmptyList);

            vm.EvaluateExpression(range, malformed)
                .Extract(error => throw new Exception(error)).Should().Be(PineKernelValues.FalseValue);
        }
    }

    [Fact]
    public void Comparison_fusion_preserves_near_misses_and_rejects_malformed_wrappers()
    {
        var env = Canonical.EnvironmentInstance;
        var noncanonical = Canonical.LitralInst(PineValue.Blob([2, 0, 1]));
        var product = Call("int_mul", env, Integer(-1));

        foreach (var sum in new[]
        {
            Call("int_add", Call("int_mul", env, noncanonical), env),
            Call("int_add", Call("int_mul", env, Integer(-1), env), env),
            Call("int_add", Call("int_mul", Integer(-1), env), env),
            Call("int_add", Call("int_mul", env, Integer(1)), env),
            Call("int_add", product, env, noncanonical),
            Call("int_add", product, env, Integer(0)),
            Call("int_add", product, env, Integer(-1), Integer(-1))
        })
        {
            var source = Canonical.BuiltinInst("head", sum);
            var value = ExpressionEncoding2026.EncodeExpressionAsValue(source);

            var result =
                ExpressionValueEncoding.ParseExpressionFromValue(value)
                .Extract(error => throw new Exception(error));

            result.Should().BeOfType<Expression.Builtin>();
            result.Should().Be(ExpressionConversion.FromCanonical(source));
            ExpressionValueEncoding.EncodeExpressionAsValue(result).Should().Be(value);
        }

        var malformed =
            Canonical.BuiltinInst("head", Call("int_add", product, new Canonical.Malformed(PineValue.EmptyBlob)));

        var encoded = ExpressionEncoding2026.EncodeExpressionAsValue(malformed);
        ExpressionValueEncoding.ParseExpressionFromValue(encoded).IsErr().Should().BeTrue();
        var retained = new PineVMParseCache().ParseInternalExpressionWithoutResultAllocation(encoded).Executable;
        retained.Should().Be(ExpressionConversion.FromCanonical(malformed));
        retained.ContainsMalformed.Should().BeTrue();
        ExpressionValueEncoding.EncodeExpressionAsValue(retained, preserveMalformed: true).Should().Be(encoded);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Integer_comparison_agrees_with_canonical_execution_including_invalid_inputs(bool strict)
    {
        var left = Path(IntegerEncoding.EncodeSignedInteger(0));
        var right = Path(IntegerEncoding.EncodeSignedInteger(1));

        var comparison =
            new Expression.IntegerComparison(
                ExpressionConversion.FromCanonical(left),
                ExpressionConversion.FromCanonical(right),
                strict);

        var source = ExpressionConversion.ToCanonical(comparison);
        var vm = CreateSwitchTestVM();
        var cache = new PineVMParseCache();
        var interpreter = ExpressionInterpreter.WithoutEvalCaching(cache);

        PineValue[] values =
            [
            IntegerEncoding.EncodeSignedInteger(-1),
            IntegerEncoding.EncodeSignedInteger(0),
            IntegerEncoding.EncodeSignedInteger(1),
            IntegerEncoding.EncodeSignedInteger(BigInteger.One << 129),
            IntegerEncoding.EncodeSignedInteger(-(BigInteger.One << 129)),
            PineValue.Blob([2, 0]),
            PineValue.Blob([4, 0, 1]),
            PineKernelValues.TrueValue,
            PineValue.Blob([3, 42]),
            PineValue.EmptyBlob,
            PineValue.EmptyList
            ];

        foreach (var a in values)
        {
            foreach (var b in values)
            {
                var environment = PineValue.List([a, b]);
                var expected = interpreter.EvaluateExpressionDefault(source, environment);

                var direct = VM.EvalDirect(comparison, PineValueInProcess.Create(environment));
                (direct?.value.Evaluate()).Should().Be(expected);

                vm.EvaluateExpression(source, environment).Extract(error => throw new Exception(error))
                    .Should().Be(expected);

                var closed =
                    EnvironmentSubstitution.SubstituteEnvironmentNode(comparison, new Expression.Literal(environment));

                ExpressionReduction.TryEvaluateExpressionIndependent(closed, cache)
                    .Extract(error => throw new Exception(error)).Should().Be(expected);

                ExpressionReduction.ReduceExpressionBottomUp(closed, ReductionConfig.Default, cache)
                    .Should().Be(new Expression.Literal(expected));
            }
        }
    }

    [Fact]
    public void Loop_bodies_round_trip_as_singletons_and_keep_their_open_recursion()
    {
        Expression.RecursiveBody[] bodies =
            [
            Expression.EqualAnyBody.Instance, Expression.ListMapFindBody.Instance,
            Expression.ScanSliceBody.While, Expression.ScanSliceBody.Until
            ];

        bodies.Select(body => body.Encoded).Distinct().Should().HaveCount(bodies.Length);

        foreach (var body in bodies)
        {
            var source = ExpressionConversion.ToCanonical(body);
            var value = ExpressionEncoding.EncodeExpressionAsValue(source);
            var general = ExpressionConversion.FromCanonical(source, fusePopularShapes: false);

            body.Encoded.Should().Be(value);
            body.SubexpressionCount.Should().Be(source.SubexpressionCount);
            body.ReferencesEnvironment.Should().BeTrue();
            ExpressionConversion.FromCanonical(source).Should().BeSameAs(body);
            ExpressionFusion.Fuse(general).Should().BeSameAs(body);

            new PineVMParseCache().ParseInternalExpression(value)
                .Extract(error => throw new Exception(error)).Should().BeSameAs(body);

            ExpressionBinary.Decode(Encode(body), out _).Should().BeSameAs(body);
            Encode(body).Length.Should().BeLessThan(Encode(general).Length);
            general.Should().BeOfType<Expression.Conditional>();

            var changed =
                Canonical.ConditionalInst(
                    ((Canonical.Conditional)source).Condition,
                    Integer(22),
                    Integer(23));

            ExpressionConversion.FromCanonical(changed).Should().NotBeAssignableTo<Expression.RecursiveBody>();
        }
    }

    [Fact]
    public void List_map_find_recognizes_only_a_complete_call_and_retains_both_operands()
    {
        var body = Expression.ListMapFindBody.Instance;
        var env = Canonical.EnvironmentInstance;
        var call = body.CallWith(env, Canonical.BuiltinInst("head", env));
        var retained = (Expression.Eval)ExpressionConversion.FromCanonical(call);

        Render(body).Should().Be("ListMapFindBody");
        Render(retained).Should().Be("ListMapFind(Environment, Builtin(Head, Environment))");
        Render(ExpressionBinary.Decode(Encode(retained), out _)).Should().Be(Render(retained));
        LowerCall(call).Should().ContainSingle(kind => kind == StackInstructionKind.List_Map_Find);

        var self = retained.Encoded;
        var other = new Expression.Literal(Expression.EqualAnyBody.Instance.Encoded);

        foreach (var args in new[]
        {
            Expression.ListInst([other, self, self]),
            Expression.ListInst([self, self]),
            Expression.ListInst([self, self, self, self])
        })
        {
            var wrong = new Expression.Eval(self, args);
            RecognizedCall.TryRecognize(wrong).Should().BeNull();
            LowerCall(ExpressionConversion.ToCanonical(wrong)).Should().NotContain(StackInstructionKind.List_Map_Find);
        }
    }

    [Theory]
    [InlineData(0, false)]
    [InlineData(1, true)]
    [InlineData(2, false)]
    public void List_map_find_keeps_reverse_in_the_sequence_until_sequential_lowering(int reversals, bool reverse)
    {
        var env = Canonical.EnvironmentInstance;
        var sequence = env;

        for (var i = 0; i < reversals; ++i)
            sequence = Canonical.BuiltinInst("reverse", sequence);

        var callback = Canonical.LitralInst(ExpressionEncoding.EncodeExpressionAsValue(env));
        var call = Expression.ListMapFindBody.Instance.CallWith(sequence, callback);
        var retained = ExpressionConversion.FromCanonical(call);
        var search = RecognizedCall.TryRecognize(retained).Should().BeOfType<RecognizedCall.ListMapFind>().Subject;
        search.Sequence.Should().Be(ExpressionConversion.FromCanonical(sequence));
        search.Callback.Should().Be(ExpressionConversion.FromCanonical(callback));

        var instructions =
            InternalExpressionCompilation.ControlFlowGraphFromExpression(
                retained,
                [],
                null,
                StaticFunctionInterface.Generic,
                new PineVMParseCache())
            .LowerToStackInstructions();

        instructions.Single(op => op.Kind is StackInstructionKind.List_Map_Find).MapFindReverse.Should().Be(reverse);
        instructions.Should().NotContain(op => op.Kind == StackInstructionKind.Reverse);
        var first = PineValue.Blob([5]);
        var last = PineValue.Blob([8]);
        var input = PineValue.List([first, PineValue.EmptyBlob, last, PineValue.EmptyList]);
        var expected = reverse ? last : first;

        ExpressionInterpreter.WithoutEvalCaching(new PineVMParseCache()).EvaluateExpression(call, input)
            .Extract(error => throw new Exception(error)).Should().Be(expected);

        CreateSwitchTestVM().EvaluateExpression(call, input).Extract(error => throw new Exception(error)).Should().Be(
            expected);
    }

    [Fact]
    public void List_map_find_is_portable_for_empty_blobs_lists_and_mapped_values()
    {
        var env = Canonical.EnvironmentInstance;

        var callback =
            Canonical.LitralInst(ExpressionEncoding.EncodeExpressionAsValue(Canonical.BuiltinInst("head", env)));

        var call = Expression.ListMapFindBody.Instance.CallWith(env, callback);
        var interpreter = ExpressionInterpreter.WithoutEvalCaching(new PineVMParseCache());
        var vm = CreateSwitchTestVM();
        var empty = PineValue.EmptyList;
        var blob = PineValue.Blob([0]);
        var list = PineValue.List([empty]);
        var misses = PineValue.List([PineValue.List([empty]), PineValue.List([PineValue.EmptyBlob])]);

        Check(empty, empty);
        Check(blob, empty);
        Check(misses, empty);
        Check(PineValue.List([.. misses.Items.Span, PineValue.List([blob]), PineValue.List([list])]), blob);
        Check(PineValue.List([PineValue.List([list])]), list);

        void Check(PineValue input, PineValue expected)
        {
            interpreter.EvaluateExpression(call, input).Extract(error => throw new Exception(error)).Should().Be(
                expected);

            vm.EvaluateExpression(call, input).Extract(error => throw new Exception(error)).Should().Be(expected);
        }
    }

    [Fact]
    public void Recognition_checks_the_complete_call_and_keeps_dynamic_operands()
    {
        var env = Canonical.EnvironmentInstance;
        var member = Expression.EqualAnyBody.Instance.CallWith(Integer(7), env);
        var retained = (Expression.Eval)ExpressionConversion.FromCanonical(member);
        var recognized = RecognizedCall.TryRecognize(retained).Should().BeOfType<RecognizedCall.EqualAny>().Subject;
        recognized.Sequence.Should().Be(Expression.EnvironmentInstance);

        foreach (var body in new[] { Expression.ScanSliceBody.While, Expression.ScanSliceBody.Until })
        {
            var scan = ExpressionConversion.FromCanonical(body.CallWith(env, Integer(0), env, env));
            var call = RecognizedCall.TryRecognize(scan).Should().BeOfType<RecognizedCall.ScanSlice>().Subject;
            call.Body.Should().BeSameAs(body);
            call.Keys.Should().Be(Expression.EnvironmentInstance);
            call.Step.Should().Be(Expression.EnvironmentInstance);
        }

        var self = retained.Encoded;
        RecognizedCall.TryRecognize(new Expression.Eval(self, Expression.ListInst([self, self]))).Should().BeNull();
        var badSelf = new Expression.Literal(Expression.ScanSliceBody.While.Encoded);

        RecognizedCall.TryRecognize(new Expression.Eval(self, Expression.ListInst([badSelf, self, self])))
            .Should().BeNull();

        // The supplied self is a constant function. It must run after the first miss.
        var yes = Canonical.LitralInst(PineKernelValues.TrueValue);
        var otherSelf = Canonical.LitralInst(ExpressionEncoding.EncodeExpressionAsValue(yes));
        var frame = Canonical.ListInst([otherSelf, Integer(7), Canonical.ListInst([Integer(8)])]);
        var callOther = new Canonical.Eval(member.Encoded, frame);
        RecognizedCall.TryRecognize(ExpressionConversion.FromCanonical(callOther)).Should().BeNull();

        CreateSwitchTestVM().EvaluateExpression(callOther, PineValue.EmptyList)
            .Extract(error => throw new Exception(error)).Should().Be(PineKernelValues.TrueValue);
    }

    private static StackInstructionKind[] LowerCall(Canonical call) =>
        [
        .. InternalExpressionCompilation.ControlFlowGraphFromExpression(
            ExpressionConversion.FromCanonical(call),
            [],
            null,
            StaticFunctionInterface.Generic,
            new PineVMParseCache())
        .LowerToStackInstructions().Select(op => op.Kind)
        ];

    [Fact]
    public void Equal_any_compilation_preserves_list_and_byte_membership()
    {
        var item = Path(IntegerEncoding.EncodeSignedInteger(0));
        var sequence = Path(IntegerEncoding.EncodeSignedInteger(1));
        var body = Expression.EqualAnyBody.Instance;
        var call = body.CallWith(item, sequence);
        var instructions = LowerCall(call);
        instructions.Should().ContainSingle(op => op == StackInstructionKind.Equal_Any_Binary);
        instructions.Should().NotContain(StackInstructionKind.Is_List_Value);

        var a = PineValue.Blob([7]);
        var b = PineValue.Blob([8]);
        var pair = PineValue.Blob([7, 8]);
        var nested = PineValue.List([pair]);
        var members = PineValue.List([a, b, nested, a]);
        var fixedCall = body.CallWith(item, Canonical.LitralInst(members));
        LowerCall(fixedCall).Should().ContainSingle(op => op == StackInstructionKind.Equal_Any_Const);
        var interpreter = ExpressionInterpreter.WithoutEvalCaching(new PineVMParseCache());
        var vm = CreateSwitchTestVM();

        foreach (var needle in new PineValue[] { a, b, pair, nested, PineValue.EmptyBlob, PineValue.EmptyList })
        {
            foreach (var values in new PineValue[] { members, pair, PineValue.EmptyBlob, PineValue.EmptyList })
            {
                var environment = PineValue.List([needle, values]);
                var expected = interpreter.EvaluateExpressionDefault(call, environment);

                vm.EvaluateExpression(call, environment).Extract(error => throw new Exception(error)).Should().Be(
                    expected);

                if (values == members)
                {
                    vm.EvaluateExpression(fixedCall, environment)
                        .Extract(error => throw new Exception(error)).Should().Be(expected);
                }
            }
        }
    }

    [Fact]
    public void Older_membership_guards_only_when_a_probe_could_match_a_blob()
    {
        var code = Canonical.LitralInst(Core.CodeGen.Pine.ListMembershipExpressionTemplate.LegacyEncodedBody);
        var item = Path(IntegerEncoding.EncodeSignedInteger(0));
        var values = Path(IntegerEncoding.EncodeSignedInteger(1));

        Canonical Legacy(Canonical probe, Canonical sequence) =>
            new Canonical.Eval(code, Canonical.ListInst([code, probe, sequence]));

        var call = Legacy(item, values);
        var instructions = LowerCall(call);
        instructions.Should().ContainSingle(op => op == StackInstructionKind.Equal_Any_Binary);
        instructions.Should().ContainSingle(op => op == StackInstructionKind.Is_List_Value);

        var a = PineValue.Blob([7]);
        var pair = PineValue.Blob([7, 8]);
        var list = PineValue.List([a, pair]);
        var fixedList = Legacy(item, Canonical.LitralInst(list));
        LowerCall(fixedList).Should().Contain(StackInstructionKind.Equal_Any_Const);

        var fixedProbe = Legacy(Canonical.LitralInst(pair), values);
        var listArgument = Legacy(item, Canonical.ListInst([values]));

        foreach (var known in new[] { fixedProbe, listArgument })
        {
            var ops = LowerCall(known);
            ops.Should().Contain(StackInstructionKind.Equal_Any_Binary);
            ops.Should().NotContain(StackInstructionKind.Is_List_Value);
        }

        var interpreter = ExpressionInterpreter.WithoutEvalCaching(new PineVMParseCache());
        var vm = CreateSwitchTestVM();

        foreach (var expression in new[] { call, fixedList, fixedProbe, listArgument, Legacy(Canonical.LitralInst(a), values) })
        {
            foreach (var needle in new PineValue[] { a, pair, list })
            {
                foreach (var sequence in new PineValue[] { list, pair, PineValue.EmptyList, PineValue.EmptyBlob })
                {
                    var environment = PineValue.List([needle, sequence]);
                    var expected = interpreter.EvaluateExpressionDefault(expression, environment);

                    vm.EvaluateExpression(expression, environment).Extract(error => throw new Exception(error))
                        .Should().Be(expected);
                }
            }
        }
    }

    [Fact]
    public void Equal_any_fuses_tagged_slices_only_when_all_keys_have_the_same_tag_and_width()
    {
        var source = Path(IntegerEncoding.EncodeSignedInteger(0));
        var offset = Path(IntegerEncoding.EncodeSignedInteger(1));
        var slice = Call("take", Integer(2), Call("skip", Call("int_mul", offset, Integer(2)), source));
        var item = Canonical.ListInst([Integer(7), Integer(8), slice]);

        static PineValue Tagged(int tag, PineValue field) =>
            PineValue.List([IntegerEncoding.EncodeSignedInteger(7), IntegerEncoding.EncodeSignedInteger(tag), field]);

        Canonical Member(PineValue secondKey) =>
            Expression.EqualAnyBody.Instance.CallWith(
                item,
                Canonical.LitralInst(PineValue.List([Tagged(8, PineValue.Blob([1, 2])), secondKey])));

        var member = Member(Tagged(8, PineValue.Blob([3, 4])));
        var branch = Canonical.ConditionalInst(member, Integer(5), Integer(6));
        var truncated = Member(Tagged(8, PineValue.Blob([3])));
        var differentTag = Member(Tagged(9, PineValue.Blob([3, 4])));

        LowerCall(member).Should().ContainSingle(op => op == StackInstructionKind.Slice_Skip_Var_Equal_Any_Const);

        LowerCall(branch).Should().ContainSingle(
            op => op == StackInstructionKind.Switch_Jump_If_Slice_Skip_Var_Equal_Const);

        LowerCall(truncated).Should().Contain(StackInstructionKind.Equal_Any_Const);
        LowerCall(differentTag).Should().Contain(StackInstructionKind.Equal_Any_Const);

        var interpreter = ExpressionInterpreter.WithoutEvalCaching(new PineVMParseCache());
        var vm = CreateSwitchTestVM();

        PineValue[] offsets =
            [
            .. new[] { -1, 0, 1, 2, 3 }.Select(n => IntegerEncoding.EncodeSignedInteger(n)),
            PineValue.EmptyList, IntegerEncoding.EncodeSignedInteger(BigInteger.One << 130)
            ];

        foreach (var call in new[] { member, branch, truncated, differentTag })
        {
            foreach (var start in offsets)
            {
                var environment = PineValue.List([PineValue.Blob([1, 2, 3, 4, 3]), start]);
                var expected = interpreter.EvaluateExpressionDefault(call, environment);

                vm.EvaluateExpression(call, environment).Extract(error => throw new Exception(error)).Should().Be(
                    expected);
            }
        }
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void Scans_preserve_skip_semantics_and_use_a_separate_stride(bool whileMatching)
    {
        var body = whileMatching ? Expression.ScanSliceBody.While : Expression.ScanSliceBody.Until;
        var source = Path(IntegerEncoding.EncodeSignedInteger(0));
        var start = Path(IntegerEncoding.EncodeSignedInteger(1));
        var a = PineValue.Blob([1]);
        var b = PineValue.Blob([2]);
        var keys = PineValue.List([a, PineValue.Blob([2, 1]), PineValue.List([a]), PineValue.List([b, a])]);
        var call = body.CallWith(source, start, Integer(3), Canonical.LitralInst(keys));

        var opcode =
            whileMatching ? StackInstructionKind.Scan_Slice_While_Const : StackInstructionKind.Scan_Slice_Until_Const;

        LowerCall(call).Should().ContainSingle(op => op == opcode);
        LowerCall(body.CallWith(source, start, Integer(3), Canonical.EnvironmentInstance)).Should().NotContain(opcode);
        LowerCall(body.CallWith(source, start, Integer(0), Canonical.LitralInst(keys))).Should().NotContain(opcode);
        var interpreter = ExpressionInterpreter.WithoutEvalCaching(new PineVMParseCache());
        var vm = CreateSwitchTestVM();

        PineValue[] sequences =
            [
            PineValue.EmptyBlob, PineValue.EmptyList,
            PineValue.Blob([1, 2, 1, 2]), PineValue.Blob([3, 1, 3, 2, 1]),
            PineValue.List([a, b, a, b]), PineValue.List([b, b, a, b, a])
            ];

        PineValue[] offsets =
            [
            .. new[] { -7, -6, -1, 0, 1, 2, 3, 4, 5, 6 }.Select(n => IntegerEncoding.EncodeSignedInteger(n)),
            PineValue.Blob([4, 0, 1]), PineValue.Blob([2, 0]), PineValue.Blob([255]), PineValue.List([a]),
            IntegerEncoding.EncodeSignedInteger(BigInteger.One << 130)
            ];

        foreach (var sequence in sequences)
        {
            foreach (var offset in offsets)
            {
                var environment = PineValue.List([sequence, offset]);
                var expected = interpreter.EvaluateExpressionDefault(call, environment);

                vm.EvaluateExpression(call, environment).Extract(error => throw new Exception(error)).Should().Be(
                    expected);
            }
        }

        // Constant specialization must remain optional. Run with both keys
        // and stride supplied by the caller, including an empty set of keys.
        var runtimeCall =
            body.CallWith(
                source,
                start,
                Path(IntegerEncoding.EncodeSignedInteger(2)),
                Path(IntegerEncoding.EncodeSignedInteger(3)));

        LowerCall(runtimeCall).Should().NotContain(opcode);

        foreach (var runtimeKeys in new[] { keys, PineValue.EmptyList })
        {
            var frame =
                PineValue.List(
                    [
                    sequences[2],
                    IntegerEncoding.EncodeSignedInteger(-1),
                    IntegerEncoding.EncodeSignedInteger(2),
                    runtimeKeys
                    ]);

            vm.EvaluateExpression(runtimeCall, frame).Extract(error => throw new Exception(error))
                .Should().Be(interpreter.EvaluateExpressionDefault(runtimeCall, frame));
        }

        // -(2^130) is congruent to 2 modulo 3. Offset 2 stops both examples.
        var huge = IntegerEncoding.EncodeSignedInteger(-(BigInteger.One << 130));
        var input = PineValue.List([whileMatching ? PineValue.Blob([1, 1, 3]) : PineValue.Blob([3, 3, 1]), huge]);

        vm.EvaluateExpressionOnCustomStack(call, input, VM.EvaluationConfig.Unbounded)
            .Extract(error => throw new Exception(error.ToString())).ReturnValue.Evaluate()
            .Should().Be(IntegerEncoding.EncodeSignedInteger(2));

        vm.EvaluateExpressionOnCustomStack(call, input, VM.EvaluationConfig.Default)
            .IsErr().Should().BeTrue();
    }

    private static Expression[] RetainedCorpus() =>
        [
            .. CanonicalCorpus().Select(expression => ExpressionConversion.FromCanonical(expression)),
            Expression.EqualAnyBody.Instance,
            Expression.ListMapFindBody.Instance,
            Expression.ScanSliceBody.While,
            Expression.ScanSliceBody.Until,
            Expression.StartsWith(
                Expression.EnvironmentInstance,
                new Expression.HeadSkip(1, Expression.EnvironmentInstance)),
            Expression.StartsWith(Expression.EnvironmentInstance, new Expression.Literal(PineValue.BlobSingleByte(4))),
            Expression.IntGreaterThan(
                Expression.Environment.Instance,
                new Expression.HeadSkip(1, Expression.Environment.Instance)),
            Expression.IntGreaterThanOrEqual(
                new Expression.HeadSkip(2, Expression.Environment.Instance),
                Expression.Environment.Instance),
            ExpressionConversion.FromCanonical(ConditionalChainSource(3)),
            ExpressionConversion.FromCanonical(
                Canonical.ConditionalInst(
                    Call("equal", Integer(1), Canonical.EnvironmentInstance),
                    SwitchSource(Integer(10), Integer(20), Integer(30)),
                    Integer(40))),
            .. Enum.GetValues<BuiltinFunction>().Select(
                function => new Expression.Builtin(function, Expression.Environment.Instance)),
            .. Enum.GetValues<BuiltinFunction>().Select(
                function =>
                new Expression.BuiltinBinary(
                    function,
                    Expression.Environment.Instance,
                    Expression.Environment.Instance)),
            new Expression.Literal(PineValue.Blob([0, 1, 2, 255])),
            new Expression.Literal(PineValue.List([PineValue.Blob([7]), PineValue.EmptyList])),
            new Expression.Label(PineValue.Blob(new byte[4097]), Expression.Environment.Instance),
            new Expression.Label(
                StringEncoding.ValueFromString_2024("length"),
                new Expression.Literal(
                    PineValue.List([StringEncoding.ValueFromString("Condition"), PineValue.Blob([2, 0])])))
        ];

    [Fact]
    public void Elm_conjunction_compacts_a_chain_of_conditions_without_changing_canonical_encoding()
    {
        var (environment, _) =
            ElmCompilerTestHelper.CompileElmModules(
                [
                """
                module Test exposing (check)

                check : Bool -> Int -> Int -> Int -> Bool
                check optimize arity alternatives argumentCount =
                    optimize && arity == 1 && alternatives == 1 && argumentCount == 1
                """
                ],
                disableInlining: false);

        var value =
            environment.Modules.Single(module => module.moduleName is "Test").moduleContent.FunctionDeclarations["check"];

        var body =
            FunctionRecord.ParseFunctionRecordTagged(value, new PineVMParseCache())
            .Extract(error => throw new InvalidOperationException(error)).InnerFunction;

        var retained = ExpressionConversion.FromCanonical(body);

        Expression.EnumerateSelfAndDescendants(retained).OfType<Expression.ConditionalChain>()
            .Should().ContainSingle().Which.Conditions.Count.Should().Be(3);

        ExpressionValueEncoding.EncodeExpressionAsValue(retained).Should().Be(
            ExpressionEncoding.EncodeExpressionAsValue(body));
    }

    [Fact]
    public void Conditional_chain_binary_is_smaller_and_supports_long_chains()
    {
        var source = ConditionalChainSource(24);
        var chain = ExpressionConversion.FromCanonical(source).Should().BeOfType<Expression.ConditionalChain>().Which;
        var nested = chain.Expand();
        var bytes = Encode(chain);

        chain.ConditionCount.Should().Be(24);
        chain.SubexpressionCount.Should().Be(nested.SubexpressionCount);
        chain.MaxDepth.Should().Be(nested.MaxDepth);
        bytes.Length.Should().BeLessThan(Encode(nested).Length * 3 / 4);
        ExpressionBinary.Decode(bytes, out var consumed).Should().Be(chain);
        consumed.Should().Be(bytes.Length);

        var longChain =
            ExpressionConversion.FromCanonical(ConditionalChainSource(600))
            .Should().BeOfType<Expression.ConditionalChain>().Which;

        ExpressionBinary.Decode(Encode(longChain), out _).Should().Be(longChain);
    }

    [Fact]
    public void Conditional_chain_short_circuits_and_preserves_a_non_boolean_final_value()
    {
        var source = ConditionalChainSource(3);
        var chain = ExpressionBinary.Decode(Encode(ExpressionConversion.FromCanonical(source)), out _);
        var vm = CreateSwitchTestVM();

        var whenTrue = IntegerEncoding.EncodeSignedInteger(17);
        var whenFalse = PineKernelValues.FalseValue;

        foreach (var failingIndex in new[] { -1, 0, 1, 2 })
        {
            var environment =
                PineValue.List(
                    [
                    .. Enumerable.Range(0, 3).Select(
                        index => index == failingIndex ? PineValue.EmptyList : PineKernelValues.TrueValue)
                    ]);

            var expected = failingIndex < 0 ? whenTrue : whenFalse;

            VM.EvalDirect(chain, PineValueInProcess.Create(environment))?.value.Evaluate().Should().Be(expected);

            vm.EvaluateExpression(source, environment)
                .Extract(error => throw new InvalidOperationException(error)).Should().Be(expected);
        }

        var failing = new Expression.Eval(Expression.Environment.Instance, Expression.Environment.Instance);

        var skipped =
            new Expression.ConditionalChain(
                [new Expression.Literal(PineKernelValues.FalseValue), failing],
                new Expression.Literal(whenFalse),
                new Expression.Literal(whenTrue));

        VM.EvalDirect(skipped, PineValueInProcess.EmptyList)?.value.Evaluate().Should().Be(whenFalse);

        ExpressionReduction.TryEvaluateExpressionIndependent(skipped, new PineVMParseCache())
            .Extract(error => throw new InvalidOperationException(error)).Should().Be(whenFalse);
    }

    private static Canonical ConditionalChainSource(int count)
    {
        var whenFalse = Canonical.LitralInst(PineKernelValues.FalseValue);
        var tail = Integer(17);

        for (var index = count - 1; index >= 0; index--)
            tail = Canonical.ConditionalInst(Path(IntegerEncoding.EncodeSignedInteger(index)), whenFalse, tail);

        return tail;
    }

    private static Canonical SwitchSource(Canonical first, Canonical second, Canonical fallback) =>
        Canonical.ConditionalInst(
            Call("equal", Integer(1), Canonical.EnvironmentInstance),
            Canonical.ConditionalInst(
                Call("equal", Canonical.EnvironmentInstance, Canonical.LitralInst(PineValue.EmptyList)),
                fallback,
                second),
            first);

    [Fact]
    public void Switch_fuses_literal_equalities_and_evaluates_only_the_selected_arm()
    {
        var failingBranch = new Canonical.Eval(Integer(0), Canonical.EnvironmentInstance);
        var source = SwitchSource(Integer(10), Integer(20), failingBranch);
        var unfused = ExpressionConversion.FromCanonical(source, fusePopularShapes: false);
        var dispatch = ExpressionConversion.FromCanonical(source).Should().BeOfType<Expression.Switch>().Subject;

        Render(dispatch).Should().Be(
            "Switch(Environment, 0x0401: Literal(0x040a), []: Literal(0x0414), default: Eval(Literal(0x0400), Environment))");

        dispatch.SubexpressionCount.Should().Be(unfused.SubexpressionCount);
        dispatch.ConditionCount.Should().Be(unfused.ConditionCount);
        dispatch.BuiltinCount.Should().Be(unfused.BuiltinCount);
        dispatch.MaxDepth.Should().Be(unfused.MaxDepth);
        ExpressionConversion.ToCanonical(dispatch).Should().Be(source);
        unfused.Should().BeOfType<Expression.Conditional>();

        var vm = CreateSwitchTestVM();

        vm.EvaluateExpression(source, IntegerEncoding.EncodeSignedInteger(1))
            .Extract(error => throw new InvalidOperationException(error)).Should().Be(
            IntegerEncoding.EncodeSignedInteger(10));

        vm.EvaluateExpression(source, PineValue.EmptyList)
            .Extract(error => throw new InvalidOperationException(error)).Should().Be(
            IntegerEncoding.EncodeSignedInteger(20));

        vm.EvaluateExpression(SwitchSource(Integer(10), Integer(20), Integer(30)), PineValue.EmptyBlob)
            .Extract(error => throw new InvalidOperationException(error)).Should().Be(
            IntegerEncoding.EncodeSignedInteger(30));
    }

    private static Core.Runtime.IntermediateVM.PineVM CreateSwitchTestVM() =>
        Core.Runtime.IntermediateVM.PineVM.CreateCustom(
            evalCache: null,
            evaluationConfigDefault: null,
            reportFunctionApplication: null,
            compilationEnvClasses: null,
            disableReductionInCompilation: true,
            selectPrecompiled: null,
            skipInlineForExpression: null,
            enableTailRecursionOptimization: true,
            parseCache: null,
            precompiledLeaves: null,
            reportEnterPrecompiledLeaf: null,
            reportExitPrecompiledLeaf: null,
            optimizationParametersSerial: null,
            cacheFileStore: null);

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Switch_preserves_duplicate_keys_but_runs_only_the_first_match(bool includeDistinctKey)
    {
        var key = IntegerEncoding.EncodeSignedInteger(1);
        var firstValue = IntegerEncoding.EncodeSignedInteger(40);
        var failingBranch = new Canonical.Eval(Integer(0), Canonical.EnvironmentInstance);

        var tail =
            includeDistinctKey
            ?
            SwitchSource(failingBranch, Integer(20), Integer(30))
            :
            Canonical.ConditionalInst(
                Call("equal", Canonical.EnvironmentInstance, Integer(1)),
                Integer(30),
                failingBranch);

        var source =
            Canonical.ConditionalInst(Call("equal", Integer(1), Canonical.EnvironmentInstance), tail, Integer(40));

        var dispatch = ExpressionConversion.FromCanonical(source).Should().BeOfType<Expression.Switch>().Subject;

        dispatch.Arms.Take(2).Select(arm => arm.Key).Should().Equal(key, key);
        ExpressionConversion.ToCanonical(ExpressionBinary.Decode(Encode(dispatch), out _)).Should().Be(source);

        var directResult = Core.Runtime.IntermediateVM.PineVM.EvalDirect(dispatch, PineValueInProcess.Create(key));
        (directResult?.value.Evaluate()).Should().Be(firstValue);
        var vm = CreateSwitchTestVM();

        vm.EvaluateExpression(source, key).Extract(error => throw new InvalidOperationException(error))
            .Should().Be(firstValue);

        vm.EvaluateExpression(source, PineValue.EmptyBlob).Extract(error => throw new InvalidOperationException(error))
            .Should().Be(IntegerEncoding.EncodeSignedInteger(30));
    }

    [Fact]
    public void Switch_does_not_merge_distinct_selectors()
    {
        var tail = SwitchSource(Integer(10), Integer(20), Integer(30));

        var source =
            Canonical.ConditionalInst(Call("equal", Integer(2), Path(PineValue.Blob([4, 0]))), tail, Integer(50));

        var retained = ExpressionConversion.FromCanonical(source).Should().BeOfType<Expression.Conditional>().Subject;
        retained.FalseBranch.Should().BeOfType<Expression.Switch>();
        ExpressionConversion.ToCanonical(retained).Should().Be(source);
    }

    [Fact]
    public void Switch_binary_decoder_rejects_invalid_arm_orientation()
    {
        var constructors = ExpressionBinary.GetConstructorExpressions();
        var switchHash = PineValueHashTree.ComputeHash(constructors["Switch"]);
        var environmentHash = PineValueHashTree.ComputeHash(constructors["Environment"]);
        using var stream = new MemoryStream();

        using (var writer = new PineTreeBinaryEncoding.TreeEncoder<object>(stream.Write))
        {
            writer.StartExternalEval(switchHash.Span, 8);
            writer.StartExternalEval(environmentHash.Span, 0);
            writer.StartExternalEval(environmentHash.Span, 0);
            writer.Integer(1);
            writer.Integer(0);
            writer.StartExternalEval(environmentHash.Span, 0);
            writer.Integer(2);
            writer.Integer(2);
            writer.StartExternalEval(environmentHash.Span, 0);
        }

        Action decode = () => ExpressionBinary.Decode(stream.ToArray(), out _);
        decode.Should().Throw<InvalidDataException>().WithMessage("*Invalid switch operand order flag*");
    }

    [Fact]
    public void Conversion_snapshot_exposes_fused_shapes_and_preserves_exact_canonical_syntax()
    {
        var corpus = CanonicalCorpus();

        string.Join(
            "\n",
            corpus.Select(expression => Render(ExpressionConversion.FromCanonical(expression)))).Should().Be(
            """
            Literal(0x0407)
            List()
            List(Literal(0x0401), Literal(0x0402))
            Eval(Literal(0x0400), Environment)
            Builtin(Length, Environment)
            Conditional(Environment, Literal(0x0400), Literal(0x0401))
            Environment
            Label([0xff], Literal(0x0407))
            Builtin(Equal, Environment)
            BuiltinBinary(Equal, Environment, Literal(0x0407))
            Builtin(Head, Environment)
            HeadSkip(2, Environment)
            HeadSkip(-3, Environment)
            HeadSkip(-2147483648, Environment)
            HeadSkip(2147483647, Environment)
            Builtin(Head, BuiltinBinary(Skip, Literal(0x0410000000000000000000000000), Environment))
            Builtin(Head, BuiltinBinary(Skip, Literal(0x040002), Environment))
            Builtin(Head, BuiltinBinary(Skip, Literal(0x0200), Environment))
            Builtin(Head, BuiltinBinary(Skip, Literal([]), Environment))
            Builtin(Equal, List())
            Builtin(Equal, List(Literal(0x0401), Literal(0x0402), Literal(0x0403)))
            Builtin(Head, Builtin(Skip, List(Literal(0x0401))))
            Builtin(Head, BuiltinBinary(Skip, Environment, Literal(0x0401)))
            Length_Equal_Binary(Environment, Literal(0x0403), True)
            Length_Equal_Binary(Environment, Literal(0x0403), False)
            Length_Equal_Binary(HeadSkip(2, Environment), Environment, True)
            Length_Equal_Binary(Environment, Environment, False)
            Length_Equal_Binary(Environment, Builtin(Length, Literal(0x0407)), True)
            Builtin(Equal, List(Builtin(Length, Environment)))
            Builtin(Equal, List(Builtin(Length, Environment), Literal(0x0401), Literal(0x0402)))
            """);

        foreach (var canonical in corpus)
        {
            foreach (var fuse in new[] { false, true })
            {
                var retained = ExpressionConversion.FromCanonical(canonical, fuse);
                ExpressionConversion.ToCanonical(retained).Should().Be(canonical);

                ExpressionConversion.FromCanonical(ExpressionConversion.ToCanonical(retained), fuse).Should().Be(
                    retained);
            }
        }
    }

    [Fact]
    public void Builtin_enum_covers_all_language_names_and_unknown_builtins_lower_to_empty_lists()
    {
        var names = Enum.GetValues<BuiltinFunction>().Select(BuiltinFunctions.ToName).ToArray();

        string.Join(", ", names).Should().Be(
            "equal, length, head, skip, take, concat, reverse, int_add, int_mul, bit_and, bit_or, bit_xor, bit_not, bit_shift_left, bit_shift_right");

        foreach (var name in names)
        {
            BuiltinFunctions.ToName(BuiltinFunctions.FromName(name)).Should().Be(name);
            var canonical = Canonical.BuiltinInst(name, Canonical.EnvironmentInstance);
            ExpressionConversion.ToCanonical(ExpressionConversion.FromCanonical(canonical)).Should().Be(canonical);
            Pine.Core.PineLanguage.BuiltinFunction.ApplyFunctionGeneric(name, PineValue.EmptyList).Should().NotBeNull();
        }

        foreach (var name in new[] { "", "Equal", "equal_binary", "unknown", "negate", "int_is_sorted_asc" })
        {
            ExpressionConversion.FromCanonical(Call("equal", Canonical.BuiltinInst(name, Integer(0)), Integer(1)))
                .Should().Be(
                ExpressionConversion.FromCanonical(
                    Call("equal", Canonical.LitralInst(PineValue.EmptyList), Integer(1))));
        }

        Action invalidEnum = () => new Expression.Builtin((BuiltinFunction)1234, Expression.Environment.Instance);
        invalidEnum.Should().Throw<ArgumentOutOfRangeException>();
    }

    [Fact]
    public void Fused_binary_snapshot_has_only_constructor_hashes_and_retained_fields()
    {
        var expression = new Expression.HeadSkip(2, Expression.Environment.Instance);
        var bytes = Encode(expression);

        Convert.ToHexStringLower(bytes).Should().Be(
            "0800000007000000b9937055783274d3a36bf45b4cf2a56c3be282325678742baf38769ef1d22f09" +
            "030000020a040200" +
            "08000000070000008de96843187da81f001af05d563609093b806eb0fdc59d633312d046b61cb29603000000");

        Convert.ToHexStringLower(ExpressionBinary.ComputeHash(expression).Span).Should().Be(
            "6382af277a1ebd20c44e003af057ddc44b1558737dd591a891c6f9ce55c85061");

        ExpressionBinary.Decode(bytes, out var consumed).Should().Be(expression);
        consumed.Should().Be(92);
    }

    [Fact]
    public void Shared_constructor_hash_snapshot_and_unshared_legacy_wire_decode_to_the_same_retained_model()
    {
        var first = new Expression.HeadSkip(1, Expression.Environment.Instance);
        var second = new Expression.HeadSkip(2, Expression.Environment.Instance);
        var original = new Expression.List([first, second]);
        var bytes = Encode(original);
        bytes.Length.Should().Be(156);

        // HeadSkip's constructor is definition 4. The first environment Eval is definition 7.
        Convert.ToHexStringLower(bytes.AsSpan(136)).Should().Be(
            "0800000005000004030000020a04020005000007");

        ExpressionBinary.Decode(bytes, out _).Should().Be(original);

        // The old format used separate big-endian tags and counts, with no hash sharing here.
        var legacy =
            Convert.FromHexString(
                "0000000600000005" + Convert.ToHexString(bytes.AsSpan(8, 32)) + "0000000300000002" +
                "0000000600000005b9937055783274d3a36bf45b4cf2a56c3be282325678742baf38769ef1d22f09" +
                "0000000300000002000000010000000204010000" +
                "00000006000000058de96843187da81f001af05d563609093b806eb0fdc59d633312d046b61cb2960000000300000000" +
                "0000000600000005b9937055783274d3a36bf45b4cf2a56c3be282325678742baf38769ef1d22f09" +
                "0000000300000002000000010000000204020000" +
                "00000006000000058de96843187da81f001af05d563609093b806eb0fdc59d633312d046b61cb2960000000300000000");

        ExpressionBinary.Decode(legacy, out _).Should().Be(original);
        Encode(ExpressionBinary.Decode(legacy, out _)).Should().Equal(bytes);
        ExpressionBinary.ComputeHashUncached(original).ToArray().Should().Equal(SHA256.HashData(bytes));
    }

    [Fact]
    public void Binary_and_canonical_symmetries_hold_for_every_retained_variant_and_builtin()
    {
        var cache = new PineVMParseCache();
        var interpreter = ExpressionInterpreter.WithoutEvalCaching(cache);

        ValueResult<string, PineValue> Evaluate(PineValue expression, PineValue environment) =>
            interpreter.EvaluateExpressionDefault(
                cache.ParseExpression(expression).Extract(error => throw new InvalidOperationException(error)),
                environment);

        foreach (var original in RetainedCorpus())
        {
            var bytes = Encode(original);
            var decoded = ExpressionBinary.Decode(bytes, out var consumed);
            consumed.Should().Be(bytes.Length);
            decoded.Should().Be(original);
            Encode(decoded).Should().Equal(bytes);
            ExpressionConversion.ToCanonical(decoded).Should().Be(ExpressionConversion.ToCanonical(original));

            var interpreted =
                PineTreeBinaryEncoding.DecodeRoot(
                    bytes,
                    resolveExternalReference: ExpressionBinary.ResolveConstructorExpression,
                    evaluate: Evaluate)
                .Extract(error => throw new InvalidOperationException(error.ToString()));

            interpreted.Should().Be(
                ExpressionEncoding.EncodeExpressionAsValue(ExpressionConversion.ToCanonical(original)));

            ExpressionBinary.ComputeHash(original).ToArray().Should().Equal(SHA256.HashData(bytes));
            ExpressionBinary.ComputeHashUncached(original).ToArray().Should().Equal(SHA256.HashData(bytes));
        }
    }

    [Fact]
    public void Direct_canonical_value_encoding_and_decoding_commute_with_canonical_conversion()
    {
        var cache = new PineVMParseCache();

        foreach (var original in RetainedCorpus())
        {
            var canonical = ExpressionConversion.ToCanonical(original);
            var expectedValue = ExpressionEncoding.EncodeExpressionAsValue(canonical);
            var directValue = ExpressionValueEncoding.EncodeExpressionAsValue(original);
            directValue.Should().Be(expectedValue);

            ExpressionEncoding.ParseExpressionFromValue(directValue)
                .Extract(error => throw new InvalidOperationException(error)).Should().Be(canonical);

            foreach (var fuse in new[] { false, true })
            {
                var viaCanonical =
                    ExpressionConversion.FromCanonical(
                        ExpressionEncoding.ParseExpressionFromValue(expectedValue)
                        .Extract(error => throw new InvalidOperationException(error)),
                        fuse);

                var direct =
                    ExpressionValueEncoding.ParseExpressionFromValue(expectedValue, fuse)
                    .Extract(error => throw new InvalidOperationException(error));

                direct.Should().Be(viaCanonical);
                ExpressionConversion.ToCanonical(direct).Should().Be(canonical);
                ExpressionValueEncoding.EncodeExpressionAsValue(direct).Should().Be(expectedValue);
            }

            ExpressionValueEncoding.EncodeExpressionAsValue(
                cache.ParseInternalExpression(directValue).Extract(error => throw new InvalidOperationException(error)))
                .Should().Be(directValue);

            ExpressionEncoding2026.EncodeExpressionAsValue(
                cache.ParseExpression(directValue).Extract(error => throw new InvalidOperationException(error)))
                .Should().Be(directValue);
        }
    }

    [Fact]
    public void Production_parsers_reject_2024_encodings_and_noncanonical_compact_variants()
    {
        var corpus =
            CanonicalCorpus().Concat(
                [new Canonical.Label(StringEncoding.ValueFromString("legacy"), Canonical.EnvironmentInstance)]);

        foreach (var original in corpus)
        {
            var value = ExpressionEncoding2024.EncodeExpressionAsValue(original);

            foreach (var fuse in new[] { false, true })
                ExpressionValueEncoding.ParseExpressionFromValue(value, fuse).IsErr().Should().BeTrue();

            new PineVMParseCache().ParseInternalExpression(value).IsErr().Should().BeTrue();
            new PineVMParseCache().ParseExpression(value).IsErr().Should().BeTrue();
        }

        var cache = new PineVMParseCache();

        foreach (var value in NoncanonicalExpressionValues())
        {
            foreach (var fuse in new[] { false, true })
                ExpressionValueEncoding.ParseExpressionFromValue(value, fuse).IsErr().Should().BeTrue();

            cache.ParseInternalExpression(value).IsErr().Should().BeTrue();
            cache.ParseExpression(value).IsErr().Should().BeTrue();

            var construction =
                ExpressionConversion.FromCanonical(
                    Canonical.ListInst([.. value.Items.ToArray().Select(Canonical.LitralInst)]));

            ExpressionReduction.TryDecodeApplicationOfConstructedEncoding(
                construction,
                Expression.Environment.Instance,
                cache).Should().BeNull();
        }
    }

    private static PineValue.ListValue[] NoncanonicalExpressionValues()
    {
        var environment = ExpressionEncoding2026.EncodeExpressionAsValue(Canonical.EnvironmentInstance);
        var builtin = StringEncoding.ValueFromString("Builtin");

        var legacyLength =
            PineValue.List([builtin, StringEncoding.ValueFromString_2024("length"), environment]);

        var alias =
            PineValue.List([StringEncoding.ValueFromString("Condition"), environment, environment, environment]);

        return
            [
            alias,
            legacyLength,
            PineValue.List([StringEncoding.ValueFromString_2024("Environment")]),
            PineValue.List([StringEncoding.ValueFromString_2024("Litral"), PineValue.EmptyList]),
            PineValue.List(
                [
                builtin, StringEncoding.ValueFromString("equal"),
                PineValue.List([StringEncoding.ValueFromString("List"), legacyLength, environment])
                ]),
            PineValue.List(
                [
                builtin, StringEncoding.ValueFromString("head"),
                PineValue.List(
                    [
                    builtin, StringEncoding.ValueFromString_2024("skip"),
                    ExpressionEncoding2026.EncodeExpressionAsValue(
                        Canonical.ListInst([Integer(0), Canonical.EnvironmentInstance]))
                    ])
                ]),
            PineValue.List(
                [
                StringEncoding.ValueFromString("Conditional"),
                ExpressionEncoding2026.EncodeExpressionAsValue(Canonical.LitralInst(PineKernelValues.TrueValue)),
                alias, environment
                ])
            ];
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Eval_substitutes_noncanonical_nodes_including_constructed_code_with_and_without_optimizations(
        bool optimize)
    {
        var vm =
            Core.Runtime.IntermediateVM.PineVM.CreateCustom(
                evalCache: null,
                evaluationConfigDefault: null,
                reportFunctionApplication: null,
                compilationEnvClasses: null,
                disableReductionInCompilation: !optimize,
                selectPrecompiled: null,
                skipInlineForExpression: null,
                enableTailRecursionOptimization: optimize,
                parseCache: null,
                precompiledLeaves: null,
                reportEnterPrecompiledLeaf: null,
                reportExitPrecompiledLeaf: null,
                optimizationParametersSerial: null,
                cacheFileStore: null,
                disableGenericApplicationChainConsolidation: !optimize,
                disableDirectContinueForSimpleEval: !optimize,
                disableDirectEvalForSimpleTemplate: !optimize,
                disableDirectInvocation: !optimize);

        foreach (var value in NoncanonicalExpressionValues())
        {
            foreach (var code in new Canonical[]
            {
                Canonical.EnvironmentInstance,
                Canonical.LitralInst(value),
                Canonical.ListInst([.. value.Items.ToArray().Select(Canonical.LitralInst)])
            })
            {
                var result =
                    vm.EvaluateExpressionOnCustomStack(
                        new Canonical.Eval(code, Canonical.LitralInst(PineValue.EmptyList)),
                        value,
                        Core.Runtime.IntermediateVM.PineVM.EvaluationConfig.Unbounded);

                var expected =
                    value.Items.Length == 3 && value.Items.Span[1].Equals(StringEncoding.ValueFromString("equal"))
                    ?
                    PineKernelValues.TrueValue
                    :
                    PineValue.EmptyList;

                result.IsOkOrNull()!.ReturnValue.Evaluate().Should().Be(expected);
            }
        }
    }

    [Fact]
    public void Direct_value_parser_rejects_malformed_shapes_and_unknown_builtins_inside_fusions()
    {
        var environment = ExpressionEncoding.EncodeExpressionAsValue(Canonical.EnvironmentInstance);

        foreach (var invalid in new PineValue[]
        {
            PineValue.EmptyList, PineValue.Blob([0]),
            PineValue.List([StringEncoding.ValueFromString("Missing")]),
            PineValue.List([PineValue.Blob([0])]),
            PineValue.List([StringEncoding.ValueFromString("Litral")]),
            PineValue.List([StringEncoding.ValueFromString("Environment"), PineValue.Blob([0])]),
            PineValue.List([StringEncoding.ValueFromString("Eval"), environment]),
            PineValue.List([StringEncoding.ValueFromString("Conditional"), environment, environment]),
            PineValue.List([StringEncoding.ValueFromString("Label"), environment]),
            PineValue.List([StringEncoding.ValueFromString("Builtin"), PineValue.EmptyList, environment]),
            PineValue.List([StringEncoding.ValueFromString("List"), PineValue.Blob([0])])
        })
        {
            ExpressionValueEncoding.ParseExpressionFromValue(invalid).IsErrOrNull().Should().NotBeNull();
        }

        foreach (var name in new[] { "unknown", "Length", "equal_binary", "Length_Equal_Binary" })
        {
            var invalid =
                Call("equal", Canonical.BuiltinInst("length", Canonical.BuiltinInst(name, Integer(0))), Integer(1));

            ExpressionValueEncoding.ParseExpressionFromValue(ExpressionEncoding.EncodeExpressionAsValue(invalid))
                .IsErrOrNull().Should().Contain("Unknown Pine builtin");
        }
    }

    [Fact]
    public void Direct_canonical_codec_preserves_payload_and_child_identity_and_handles_deep_trees()
    {
        var payload = PineValue.List([PineValue.Blob([255]), PineValue.EmptyList]);
        var child = new Expression.Label(payload, new Expression.Literal(payload));
        var root = new Expression.List([child, child]);
        var value = ExpressionValueEncoding.EncodeExpressionAsValue(root);
        value.Items.Span[1].Should().BeSameAs(value.Items.Span[2]);

        var restored =
            (Expression.List)ExpressionValueEncoding.ParseExpressionFromValue(value)
            .Extract(error => throw new InvalidOperationException(error));

        restored.Items[0].Should().BeSameAs(restored.Items[1]);
        var label = (Expression.Label)restored.Items[0];
        label.Value.Should().BeSameAs(payload);
        ((Expression.Literal)label.Tagged).Value.Should().BeSameAs(payload);

        Expression deep = Expression.Environment.Instance;

        for (var depth = 0; depth < 600; depth++)
            deep = new Expression.Builtin(BuiltinFunction.Head, deep);

        var encoded = ExpressionValueEncoding.EncodeExpressionAsValue(deep);

        ExpressionValueEncoding.ParseExpressionFromValue(encoded)
            .Extract(error => throw new InvalidOperationException(error)).Should().Be(deep);
    }

    [Fact]
    public void Length_equal_wire_preserves_operand_order_and_rejects_invalid_ordering_flag()
    {
        var sequence = new Expression.HeadSkip(2, Expression.Environment.Instance);
        var other = new Expression.Eval(Expression.Environment.Instance, Expression.Environment.Instance);
        var left = new Expression.Length_Equal_Binary(sequence, other);
        var right = new Expression.Length_Equal_Binary(sequence, other, lengthOnLeft: false);
        Encode(left).Should().NotEqual(Encode(right));
        ExpressionBinary.ComputeHash(left).ToArray().Should().NotEqual(ExpressionBinary.ComputeHash(right).ToArray());

        var bytes = Encode(left);
        bytes[^2] = 2;
        Action decode = () => ExpressionBinary.Decode(bytes, out _);
        decode.Should().Throw<InvalidDataException>().WithMessage("*ordering flag*");
    }

    [Fact]
    public void Immutable_children_payload_sharing_and_nonfused_normalization_are_explicit()
    {
        var payload = PineValue.List([PineValue.Blob([7, 8, 9])]);

        Expression[] mutable =
            [
                new Expression.Literal(payload),
                new Expression.Label(payload, Expression.Environment.Instance)
            ];

        var retained = new Expression.List(mutable);
        mutable[0] = Expression.Environment.Instance;
        var decoded = (Expression.List)ExpressionBinary.Decode(Encode(retained), out _);
        decoded.Should().Be(retained);
        ((Expression.Literal)decoded.Items[0]).Value.Should().BeSameAs(((Expression.Label)decoded.Items[1]).Value);

        ExpressionConversion.ToCanonical(retained).Should().Be(
            Canonical.ListInst(
                [
                Canonical.LitralInst(payload),
                new Canonical.Label(payload, Canonical.EnvironmentInstance)
                ]));

        var generic =
            new Expression.Builtin(
                BuiltinFunction.Equal,
                new Expression.List(
                    ImmutableArray.Create<Expression>(
                        Expression.Environment.Instance,
                        Expression.Environment.Instance)));

        Render(ExpressionBinary.Decode(Encode(generic), out _)).Should().Be(
            "Builtin(Equal, List(Environment, Environment))");

        Render(ExpressionConversion.FromCanonical(ExpressionConversion.ToCanonical(generic))).Should().Be(
            "BuiltinBinary(Equal, Environment, Environment)");

        ExpressionConversion.FromCanonical(ExpressionConversion.ToCanonical(generic), fusePopularShapes: false)
            .Should().Be(generic);
    }

    [Fact]
    public void Canonical_expansion_keeps_evaluation_order_and_failure_semantics()
    {
        var cache = new PineVMParseCache();
        var interpreter = ExpressionInterpreter.WithoutEvalCaching(cache);
        var encodedIdentity = ExpressionEncoding.EncodeExpressionAsValue(Canonical.EnvironmentInstance);

        Canonical[] expressions =
            [
                .. CanonicalCorpus(),
                new Canonical.Eval(Canonical.LitralInst(encodedIdentity), Integer(7)),
                Call("equal", new Canonical.Eval(Canonical.LitralInst(encodedIdentity), Integer(7)), Integer(7))
            ];

        foreach (var original in expressions)
        {
            foreach (var environment in new[]
            {
                PineValue.EmptyList, PineValue.Blob([4, 1]),
                PineValue.List([PineValue.Blob([4, 1]), PineValue.Blob([4, 2]), PineValue.Blob([4, 3])])
            })
            {
                var restored =
                    ExpressionConversion.ToCanonical(
                        ExpressionBinary.Decode(
                            Encode(ExpressionConversion.FromCanonical(original)),
                            out _));

                var expected = interpreter.EvaluateExpressionDefault(original, environment);

                interpreter.EvaluateExpressionDefault(restored, environment).Should().Be(expected);
            }
        }
    }

    [Fact]
    public void Structural_sharing_and_embedding_survive_without_referenceable_scalar_wrappers()
    {
        var child = new Expression.HeadSkip(2, Expression.Environment.Instance);

        var original =
            new Expression.List(
                ImmutableArray.Create<Expression>(
                    child,
                    new Expression.HeadSkip(2, Expression.Environment.Instance)));

        var bytes = Encode(original);
        var restored = (Expression.List)ExpressionBinary.Decode(bytes, out _);
        restored.Items[0].Should().BeSameAs(restored.Items[1]);
        Encode(new Expression.List(ImmutableArray.Create<Expression>(child, child))).Should().Equal(bytes);
        new Dictionary<Expression, int> { [original] = 1 }.ContainsKey(restored).Should().BeTrue();

        using var stream = new MemoryStream();
        stream.WriteByte(0xaa);

        using (var encoder = new ExpressionBinary.Encoder(stream.Write))
        {
            encoder.WriteExpression(child);
            encoder.WriteExpression(original);
            encoder.WriteExpression(child);
        }

        var extent = (int)stream.Length - 1;
        ExpressionBinary.Encode(stream, Expression.Environment.Instance);
        stream.WriteByte(0xbb);
        using var decoder = new ExpressionBinary.Decoder(stream.ToArray().AsMemory(1));
        var first = decoder.ReadExpression();
        ((Expression.List)decoder.ReadExpression()).Items[0].Should().BeSameAs(first);
        decoder.ReadExpression().Should().BeSameAs(first);
        decoder.BytesRead.Should().Be(extent);

        ExpressionBinary.Decode(stream.ToArray().AsMemory(extent + 1), out var secondExtent)
            .Should().Be(Expression.Environment.Instance);

        stream.ToArray()[extent + 1 + secondExtent].Should().Be(0xbb);

        var canonical = ExpressionConversion.ToCanonical(original);
        var converted = (Expression.List)ExpressionConversion.FromCanonical(canonical);
        converted.Items[0].Should().BeSameAs(converted.Items[1]);
    }

    [Fact]
    public void Rejects_unknown_hashes_wrong_arities_types_truncations_and_skipped_entry_references()
    {
        var environment = Encode(Expression.Environment.Instance);
        var unknown = (byte[])environment.Clone();
        unknown.AsSpan(8, 32).Clear();
        var wrongArity = (byte[])environment.Clone();
        wrongArity[43] = 1;

        foreach (var bytes in new[] { unknown, wrongArity })
        {
            Action decode = () => ExpressionBinary.Decode(bytes, out _);
            decode.Should().Throw<InvalidDataException>();
        }

        var head = Encode(new Expression.HeadSkip(0, Expression.Environment.Instance));

        for (var length = 0; length < head.Length; length++)
        {
            Action decode = () => ExpressionBinary.Decode(head.AsMemory(0, length), out _);
            decode.Should().Throw<InvalidDataException>();
        }

        using (var stream = new MemoryStream())
        {
            PineTreeBinaryEncoding.Encode(stream, PineValue.EmptyList);
            Action decode = () => ExpressionBinary.Decode(stream.ToArray(), out _);
            decode.Should().Throw<InvalidDataException>();
        }

        foreach (var target in new byte[] { 1, 2 })
        {
            byte[] bytes = [.. environment, 5, 0, 0, target];

            Action decode =
                () =>
                {
                    using var reader = new ExpressionBinary.Decoder(bytes);
                    reader.ReadExpression();
                    reader.ReadExpression();
                };

            decode.Should().Throw<InvalidDataException>();
        }
    }

    [Fact]
    public void Rejects_invalid_inline_counts_and_builtin_ids_without_canonical_allocations()
    {
        foreach (var constructor in new[] { "HeadSkip", "Builtin", "BuiltinBinary" })
        {
            foreach (var value in new[]
            {
                PineValue.Blob([4, 0, 1]), PineValue.Blob([2, 0]),
                IntegerEncoding.EncodeSignedInteger(BigInteger.One << 40)
            })
            {
                using var stream = new MemoryStream();

                using (var writer = new PineTreeBinaryEncoding.TreeEncoder<object>(stream.Write))
                {
                    writer.StartExternalEval(
                        Pine.Core.Addressing.PineValueHashTree.ComputeHash(
                            ExpressionBinary.GetConstructorExpressions()[constructor]).Span,
                        constructor is "BuiltinBinary" ? 3 : 2);

                    writer.Blob(((PineValue.BlobValue)value).Bytes.Span);
                    writer.StartExternalEval(Encode(Expression.Environment.Instance).AsSpan(8, 32), 0);

                    if (constructor is "BuiltinBinary")
                        writer.StartExternalEval(Encode(Expression.Environment.Instance).AsSpan(8, 32), 0);
                }

                Action decode = () => ExpressionBinary.Decode(stream.ToArray(), out _);
                decode.Should().Throw<InvalidDataException>();
            }
        }

        foreach (var original in new Expression[]
        {
            new Expression.Builtin(BuiltinFunction.Length, Expression.Environment.Instance),
            new Expression.BuiltinBinary(
                BuiltinFunction.Length,
                Expression.Environment.Instance,
                Expression.Environment.Instance)
        })
        {
            var invalidFunction = Encode(original);
            invalidFunction[46] = 100;
            Action invalid = () => ExpressionBinary.Decode(invalidFunction, out _);
            invalid.Should().Throw<InvalidDataException>().WithMessage("*builtin identifier*");
        }
    }

    [Fact]
    public void Bounded_nesting_rejects_overflow_and_supports_deep_valid_expressions()
    {
        Expression deep = Expression.Environment.Instance;

        for (var depth = 0; depth < 100; depth++)
            deep = new Expression.Builtin(BuiltinFunction.Head, deep);

        ExpressionBinary.Decode(Encode(deep), out _).Should().Be(deep);

        for (var depth = 0; depth < 500; depth++)
            deep = new Expression.Builtin(BuiltinFunction.Head, deep);

        Action encode = () => Encode(deep);
        encode.Should().Throw<ArgumentException>();
        ExpressionConversion.FromCanonical(ExpressionConversion.ToCanonical(deep)).Should().Be(deep);

        using var stream = new MemoryStream();

        using (var writer = new PineTreeBinaryEncoding.TreeEncoder<object>(stream.Write))
        {
            var headHash = Encode(new Expression.HeadSkip(0, Expression.Environment.Instance)).AsSpan(8, 32).ToArray();

            for (var depth = 0; depth < 600; depth++)
            {
                writer.StartExternalEval(headHash, 2);
                writer.Integer(0);
            }

            writer.StartExternalEval(Encode(Expression.Environment.Instance).AsSpan(8, 32), 0);
        }

        Action decode = () => ExpressionBinary.Decode(stream.ToArray(), out _);
        decode.Should().Throw<InvalidDataException>();
    }
}
