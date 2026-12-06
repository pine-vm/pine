using AwesomeAssertions;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.CSharp.Syntax;
using Pine.Core.DotNet;
using Pine.Core.Encodings;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Linq;
using System.Numerics;
using System.Reflection;
using System.Threading;
using Xunit;

namespace Pine.Core.Tests.DotNet;

public class PineCSharpEmissionTests
{
    [Fact]
    public void Pine_CSharp_inlines_only_single_use_unmodified_literal_aliases()
    {
        var source =
            TestMethod(
                """
                PineValueInProcess single = global::Fixtures.Literals.Value_One;
                PineValueInProcess shared = global::Fixtures.Literals.Value_One;
                PineValueInProcess reassigned = global::Fixtures.Literals.Value_One;
                PineValueInProcess retained = global::Fixtures.Literals.Value_One;
                PineValueInProcess other = global::Fixtures.Literals.Value_Other;
                if (source.LengthEqual(0))
                    reassigned = source;
                return PineValueInProcess.CreateList(
                    new PineValueInProcess[] { single, shared, shared, reassigned, retained, other });
                """) +
            """

            namespace Fixtures
            {
                public static class Literals
                {
                    public static PineValueInProcess Value_One => PineValueInProcess.CreateInteger(1);
                    public static PineValueInProcess Value_Other => PineValueInProcess.CreateInteger(2);
                }
            }
            """;

        var optimized =
            PineCSharpSourceSimplification.Format(
                source,
                new HashSet<string> { "retained" },
                "Fixtures.Literals",
                new HashSet<string> { "global::Fixtures.Literals.Value_One" });

        var tree = SyntaxFactory.ParseCompilationUnit(optimized);

        var run =
            tree.DescendantNodes().OfType<MethodDeclarationSyntax>().Single(
                method => method.Identifier.ValueText == "Run");

        run.DescendantNodes().OfType<VariableDeclaratorSyntax>().Select(variable => variable.Identifier.ValueText)
            .Should().Equal("shared", "reassigned", "retained", "other");

        var array = run.DescendantNodes().OfType<ArrayCreationExpressionSyntax>().Should().ContainSingle().Subject;

        var literalAlias =
            tree.Usings.Single(directive => directive.Name?.ToString() == "global::Fixtures.Literals").Alias!;

        array.Initializer!.Expressions[0].ToString().Should().Be(literalAlias.Name.Identifier.ValueText + ".Value_One");

        AssertEquivalent(source, optimized, PineValueInProcess.EmptyList);
        AssertEquivalent(source, optimized, PineValueInProcess.CreateInteger(9));
    }

    [Fact]
    public void Pine_CSharp_inlines_single_use_Boolean_literals_across_branch_assignments()
    {
        var source =
            TestMethod(
                """
                bool result = default;
                bool shared = true;
                bool reassigned = false;
                bool retained = false;
                bool? optional = false;
                if (source.LengthEqual(0))
                {
                    bool single = false;
                    result = single;
                    reassigned = true;
                }
                else
                {
                    bool other = true;
                    result = other;
                }
                return PineValueInProcess.CreateList(
                    new PineValueInProcess[]
                    {
                        PineValueInProcess.CreateBool(result),
                        PineValueInProcess.CreateBool(shared),
                        PineValueInProcess.CreateBool(shared),
                        PineValueInProcess.CreateBool(reassigned),
                        PineValueInProcess.CreateBool(retained),
                        PineValueInProcess.CreateBool(optional is false)
                    });
                """);

        var optimized = PineCSharpSourceSimplification.Format(source, new HashSet<string> { "retained" });

        optimized.Should().Contain("result = false;").And.Contain("result = true;");
        optimized.Should().NotContain("bool single").And.NotContain("bool other");

        optimized.Should().Contain("bool shared").And.Contain("bool reassigned").And.Contain("bool retained")
            .And.Contain("bool? optional");

        AssertEquivalent(source, optimized, PineValueInProcess.EmptyList);
        AssertEquivalent(source, optimized, PineValueInProcess.CreateInteger(9));
    }

    [Fact]
    public void Pine_CSharp_forwards_single_use_computations_into_the_next_assignment_test_or_return()
    {
        var source =
            TestMethod(
                """
                bool predicate = !source.LengthEqual(1);
                if (!predicate)
                {
                    PineValueInProcess child = source.GetElementAt(0);
                    source = child;
                }
                PineValueInProcess result = PineValueInProcess.CreateInteger(source.GetLength());
                return result;
                """);

        var optimized = PineCSharpSourceSimplification.Format(source, new HashSet<string>());

        optimized.Should().Contain("if (source.LengthEqual(1))")
            .And.Contain("source = source.GetElementAt(0);")
            .And.Contain("return PineValueInProcess.CreateInteger(source.GetLength());");

        optimized.Should().NotContain("bool predicate").And.NotContain("PineValueInProcess child")
            .And.NotContain("PineValueInProcess result");

        AssertEquivalent(source, optimized, PineValueInProcess.EmptyList);
        AssertEquivalent(source, optimized, PineValueInProcess.Create(PineValue.List([PineValue.Blob([1, 2])])));
    }

    [Fact]
    public void Pine_CSharp_keeps_forwarding_locals_when_inlining_would_repeat_or_delay_work()
    {
        var source =
            TestMethod(
                """
                long number = source.GetLength();
                bool predicate = ++number == 1;
                if (source.LengthEqual(0) && predicate)
                    return PineValueInProcess.CreateBool(predicate);
                PineValueInProcess previous = PineValueInProcess.CreateInteger(number);
                Bump(ref number);
                return previous;
                """);

        var optimized = PineCSharpSourceSimplification.Format(source, new HashSet<string>());

        optimized.Should().Contain("bool predicate = ++number == 1;")
            .And.Contain("PineValueInProcess previous = PineValueInProcess.CreateInteger(number);")
            .And.Contain("return previous;");

        AssertEquivalent(source, optimized, PineValueInProcess.EmptyList);
        AssertEquivalent(source, optimized, PineValueInProcess.Create(PineValue.Blob([1])));
    }

    [Fact]
    public void Pine_CSharp_spread_call_results_do_not_use_forwarding_locals()
    {
        var compilation = Compile("spread-call");
        var syntax = SyntaxFactory.ParseCompilationUnit(compilation.MethodsSource);

        foreach (var variable in syntax.DescendantNodes().OfType<VariableDeclaratorSyntax>().Where(
            variable =>
            variable.Initializer?.Value is MemberAccessExpressionSyntax
            { Expression: IdentifierNameSyntax receiver } &&
            receiver.Identifier.ValueText.StartsWith("call_", StringComparison.Ordinal)))
        {
            var name = variable.Identifier.ValueText;

            syntax.DescendantNodes().OfType<AssignmentExpressionSyntax>().Any(
                assignment =>
                assignment.Right is IdentifierNameSyntax source && source.Identifier.ValueText == name)
                .Should().BeFalse("call result components should be assigned directly to their continuation bindings");
        }

        compilation.MethodsSource.Should().Contain("call_0_0.item0").And.Contain("call_0_0.item1");
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Pine_CSharp_gotos_to_return_or_throw_chains_are_inlined(bool throws)
    {
        var source =
            TestMethod(
                """
                if (source.LengthEqual(0)) goto first;
                return source;
                first: goto second;
                second: goto third;
                third:
                {
                """ +
                (throws ? """throw new System.InvalidOperationException("expected");""" : "return source;") +
                "\n}");

        var optimized = PineCSharpSourceSimplification.Format(source, new HashSet<string>());

        optimized.Should().NotContain("goto ").And.NotContain("first:").And.NotContain("second:").And.NotContain(
            "third:");

        var compilation =
            new PineCSharpCompilation(
                source,
                "",
                new(EnableCancellation: false),
                [],
                new(false, false, false),
                "Run");

        using var originalAssembly = Load(compilation);
        using var optimizedAssembly = Load(compilation with { MethodsSource = optimized });
        var nonempty = PineValueInProcess.Create(PineValue.Blob([1]));
        optimizedAssembly.Evaluate(nonempty).Should().BeSameAs(originalAssembly.Evaluate(nonempty));

        if (throws)
        {
            Action original = () => originalAssembly.Evaluate(PineValueInProcess.EmptyList);
            Action rewritten = () => optimizedAssembly.Evaluate(PineValueInProcess.EmptyList);
            original.Should().Throw<InvalidOperationException>().WithMessage("expected");
            rewritten.Should().Throw<InvalidOperationException>().WithMessage("expected");
        }
        else
            optimizedAssembly.Evaluate(PineValueInProcess.EmptyList).Should().BeSameAs(PineValueInProcess.EmptyList);
    }

    [Fact]
    public void Pine_CSharp_untargeted_return_labels_are_removed_on_fallthrough()
    {
        var source =
            TestMethod(
                """
                if (source.LengthEqual(0)) return source;
                done: return PineValueInProcess.EmptyList;
                """);

        var optimized = PineCSharpSourceSimplification.Format(source, new HashSet<string>());
        optimized.Should().NotContain("done:");
        AssertEquivalent(source, optimized, PineValueInProcess.Create(PineValue.Blob([1])));
    }

    [Fact]
    public void Pine_CSharp_exit_inlining_preserves_work_before_a_return()
    {
        var source =
            TestMethod(
                """
                long number = 0;
                if (source.LengthEqual(0)) goto done;
                return PineValueInProcess.CreateInteger(number);
                done:
                {
                    Bump(ref number);
                    return PineValueInProcess.CreateInteger(number);
                }
                """);

        var optimized = PineCSharpSourceSimplification.Format(source, new HashSet<string> { "number" });
        optimized.Should().Contain("Bump(ref number)");
        AssertEquivalent(source, optimized, PineValueInProcess.EmptyList);
        AssertEquivalent(source, optimized, PineValueInProcess.Create(PineValue.Blob([1])));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Pine_CSharp_forward_branches_use_else_and_share_the_continuation(bool sharedJoin)
    {
        var source =
            TestMethod(
                "long number = 0;\n" +
                (sharedJoin ? "switch (source.GetLength()) { case 2: goto join; }\n" : "") +
                """
                if (source.LengthEqual(0))
                {
                    Bump(ref number);
                    goto taken;
                }

                number = 9;
                goto join;
                taken:
                {
                    Bump(ref number);
                }
                join:
                {
                    Bump(ref number);
                    return PineValueInProcess.CreateInteger(number);
                }
                """);

        var optimized = PineCSharpSourceSimplification.Format(source, new HashSet<string> { "number" });
        optimized.Should().Contain("else").And.NotContain("taken:").And.NotContain("goto taken;");

        var jumps = SyntaxFactory.ParseCompilationUnit(optimized).DescendantNodes().OfType<GotoStatementSyntax>();

        if (sharedJoin)
            jumps.Should().ContainSingle().Which.Expression!.ToString().Should().Be("join");

        else
            jumps.Should().BeEmpty();

        AssertEquivalent(source, optimized, PineValueInProcess.EmptyList);
        AssertEquivalent(source, optimized, PineValueInProcess.Create(PineValue.Blob([1])));
        AssertEquivalent(source, optimized, PineValueInProcess.Create(PineValue.Blob([1, 2])));
    }

    [Fact]
    public void Pine_CSharp_branch_structuring_preserves_a_shared_alternate_entry()
    {
        var source =
            TestMethod(
                """
                long number = 1;
                if (source.LengthEqual(2)) goto taken;
                if (source.LengthEqual(0)) goto taken;
                number = 9;
                goto join;
                taken:
                {
                    Bump(ref number);
                }
                join:
                {
                    Bump(ref number);
                    return PineValueInProcess.CreateInteger(number);
                }
                """);

        var optimized = PineCSharpSourceSimplification.Format(source, new HashSet<string> { "number" });
        optimized.Should().Contain("taken:").And.Contain("goto taken;").And.NotContain("else");

        AssertEquivalent(source, optimized, PineValueInProcess.EmptyList);
        AssertEquivalent(source, optimized, PineValueInProcess.Create(PineValue.Blob([1])));
        AssertEquivalent(source, optimized, PineValueInProcess.Create(PineValue.Blob([1, 2])));
    }

    [Fact]
    public void Pine_CSharp_structures_a_branch_when_the_taken_arm_spans_several_fallthrough_blocks()
    {
        var source =
            TestMethod(
                """
                long number = 0;
                if (source.LengthEqual(0)) goto taken;
                number = 9;
                goto join;
                taken:
                {
                    Bump(ref number);
                }
                next:
                {
                    Bump(ref number);
                }
                join:
                {
                    Bump(ref number);
                    return PineValueInProcess.CreateInteger(number);
                }
                """);

        var optimized = PineCSharpSourceSimplification.Format(source, new HashSet<string>());
        optimized.Should().Contain("else").And.NotContain("goto ").And.NotContain("taken:");
        AssertEquivalent(source, optimized, PineValueInProcess.EmptyList);
        AssertEquivalent(source, optimized, PineValueInProcess.Create(PineValue.Blob([1])));
    }

    [Fact]
    public void Pine_CSharp_removes_dead_initializers_and_discards_without_dropping_evaluation()
    {
        var source =
            TestMethod(
                """
                long answer = 7;
                long local = 8;
                BigInteger unused = (BigInteger)42;
                _ = BigInteger.One;
                _ = (BigInteger)(-5);
                _ = source.GetLength();
                if (source.LengthEqual(0))
                {
                    local = source.GetLength();
                    Bump(ref local);
                    answer = local;
                }
                else
                {
                    answer = 9;
                }
                return PineValueInProcess.CreateInteger(answer);
                """);

        var optimized = PineCSharpSourceSimplification.Format(source, new HashSet<string>());

        optimized.Should().Contain("long answer;").And.Contain("long local = source.GetLength();")
            .And.Contain("_ = source.GetLength();").And.NotContain("unused")
            .And.NotContain("_ = BigInteger.One;").And.NotContain("_ = (BigInteger)(-5);");

        var thenBranch =
            SyntaxFactory.ParseCompilationUnit(optimized).DescendantNodes()
            .OfType<IfStatementSyntax>().Single().Statement;

        thenBranch.DescendantNodes().OfType<VariableDeclaratorSyntax>().Should().ContainSingle()
            .Which.Identifier.ValueText.Should().Be("local");

        AssertEquivalent(source, optimized, PineValueInProcess.EmptyList);
        AssertEquivalent(source, optimized, PineValueInProcess.Create(PineValue.Blob([1])));
    }

    [Fact]
    public void Pine_CSharp_does_not_move_a_live_initializer_into_a_loop()
    {
        var source =
            TestMethod(
                """
                long number = 2;
                while (true)
                {
                    if (number == 0) return source;
                    number--;
                }
                """);

        var optimized = PineCSharpSourceSimplification.Format(source, new HashSet<string>());

        var declaration =
            SyntaxFactory.ParseCompilationUnit(optimized).DescendantNodes()
            .OfType<LocalDeclarationStatementSyntax>().Should().ContainSingle().Subject;

        declaration.Ancestors().OfType<WhileStatementSyntax>().Should().BeEmpty();
        AssertEquivalent(source, optimized, PineValueInProcess.EmptyList);
    }

    [Fact]
    public void Pine_CSharp_branch_structuring_preserves_locals_used_after_the_join()
    {
        var source =
            TestMethod(
                """
                if (source.LengthEqual(0)) goto taken;
                long number = source.GetLength();
                goto join;
                taken:
                {
                    number = 9;
                }
                join:
                {
                    Bump(ref number);
                    return PineValueInProcess.CreateInteger(number);
                }
                """);

        var optimized = PineCSharpSourceSimplification.Format(source, new HashSet<string> { "number" });
        optimized.Should().Contain("goto taken;").And.NotContain("else");

        AssertEquivalent(source, optimized, PineValueInProcess.EmptyList);
        AssertEquivalent(source, optimized, PineValueInProcess.Create(PineValue.Blob([1])));
    }

    [Fact]
    public void Pine_CSharp_forward_branch_over_an_early_exit_becomes_a_guard()
    {
        var source =
            TestMethod(
                """
                long number = 0;
                if (source.LengthEqual(0)) goto emptyResult;
                return source;
                emptyResult:
                {
                    Bump(ref number);
                    return PineValueInProcess.CreateInteger(number);
                }
                """);

        var optimized = PineCSharpSourceSimplification.Format(source, new HashSet<string> { "number" });
        optimized.Should().Contain("if (!source.LengthEqual(0))").And.NotContain("goto ").And.NotContain("else");

        AssertEquivalent(source, optimized, PineValueInProcess.EmptyList);
        AssertEquivalent(source, optimized, PineValueInProcess.Create(PineValue.Blob([1])));
    }

    [Fact]
    public void Pine_CSharp_folds_a_Boolean_join_into_a_short_circuit_exit_guard()
    {
        var source =
            TestMethod(
                """
                bool result = default;
                long number = 0;
                if (source.LengthEqual(1))
                {
                    bool predicate = source.GetElementAt(0).IsList();
                    result = predicate;
                }
                else
                {
                    result = false;
                }
                if (result) goto success;
                return PineValueInProcess.EmptyList;
                success:
                {
                    Bump(ref number);
                    return PineValueInProcess.CreateInteger(number);
                }
                """);

        var optimized = PineCSharpSourceSimplification.Format(source, new HashSet<string>());

        optimized.Should().Contain("if (!(source.LengthEqual(1) && source.GetElementAt(0).IsList()))")
            .And.NotContain("bool result").And.NotContain("bool predicate").And.NotContain("goto ");

        AssertEquivalent(source, optimized, PineValueInProcess.EmptyList);
        AssertEquivalent(source, optimized, PineValueInProcess.Create(PineValue.List([PineValue.EmptyBlob])));
        AssertEquivalent(source, optimized, PineValueInProcess.Create(PineValue.List([PineValue.EmptyList])));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Pine_CSharp_folds_a_constant_true_arm_only_if_the_join_has_no_other_uses(bool shared)
    {
        var source =
            TestMethod(
                """
                bool result = default;
                if (source.LengthEqual(0))
                {
                    result = true;
                }
                else
                {
                    result = source.LengthEqual(2);
                }
                if (result) return source;
                """ +
                (shared ? "\nreturn PineValueInProcess.CreateBool(result);" : "\nreturn PineValueInProcess.EmptyList;"));

        var optimized = PineCSharpSourceSimplification.Format(source, new HashSet<string>());

        if (shared)
            optimized.Should().Contain("bool result").And.Contain("if (result)");

        else
        {
            optimized.Should().Contain("if (source.LengthEqual(0) || source.LengthEqual(2))").And.NotContain(
                "bool result");
        }

        AssertEquivalent(source, optimized, PineValueInProcess.EmptyList);
        AssertEquivalent(source, optimized, PineValueInProcess.Create(PineValue.Blob([1])));
        AssertEquivalent(source, optimized, PineValueInProcess.Create(PineValue.Blob([1, 2])));
    }

    [Fact]
    public void Pine_CSharp_does_not_hoist_a_loop_exit_whose_operand_changes_on_a_backedge()
    {
        var source =
            TestMethod(
                """
                BigInteger length = new BigInteger(source.GetLength());
                BigInteger current = length;
                start:
                {
                    if (current <= BigInteger.Zero)
                        return PineValueInProcess.CreateInteger(length);

                    current -= BigInteger.One;
                    goto start;
                }
                """);

        var optimized = PineCSharpSourceSimplification.Format(source, new HashSet<string> { "current" });

        var loop =
            SyntaxFactory.ParseCompilationUnit(optimized).DescendantNodes().OfType<WhileStatementSyntax>()
            .Should().ContainSingle().Subject;

        loop.Statement.DescendantNodes().OfType<IfStatementSyntax>().Should().ContainSingle();
        AssertEquivalent(source, optimized, PineValueInProcess.Create(PineValue.Blob([1, 2])));
    }

    [Fact]
    public void Pine_CSharp_common_subexpressions_share_numeric_and_memory_derivations()
    {
        var source =
            TestMethod(
                """
                PineValueInProcess first = source.GetElementAt(1);
                PineValueInProcess second = source.GetElementAt(1);
                BigInteger? firstNumber = first.AsInteger();
                BigInteger? secondNumber = first.AsInteger();
                BlobMemory bytes = ((PineValue.BlobValue)source.GetElementAt(0).Evaluate()).Bytes;
                BlobMemory sameBytes = ((PineValue.BlobValue)source.GetElementAt(0).Evaluate()).Bytes;
                long length = bytes.Length;
                long sameLength = bytes.Length;
                BigInteger offset = new BigInteger(length) * 4;
                BigInteger sameOffset = new BigInteger(length) * 4;
                return PineValueInProcess.CreateList(new PineValueInProcess[]
                {
                    first, second, PineValueInProcess.CreateBool(firstNumber == secondNumber),
                    PineValueInProcess.CreateInteger(offset + sameOffset + sameBytes.Length + sameLength)
                });
                """);

        var optimized = PineCSharpSourceSimplification.Format(source, new HashSet<string>());
        var tree = SyntaxFactory.ParseCompilationUnit(optimized);

        tree.DescendantNodes().OfType<InvocationExpressionSyntax>().Count(
            call =>
            call.Expression is MemberAccessExpressionSyntax { Name.Identifier.ValueText: "AsInteger" }).Should().Be(1);

        tree.DescendantNodes().OfType<CastExpressionSyntax>().Should().ContainSingle();

        tree.DescendantNodes().OfType<ObjectCreationExpressionSyntax>().Count(
            creation =>
            creation.Type.ToString() == "BigInteger").Should().Be(1);

        var input =
            PineValueInProcess.Create(
                PineValue.List(
                    [PineValue.Blob([17, 31, 47, 63, 79, 95, 111, 127]), IntegerEncoding.EncodeSignedInteger(20001)]));

        AssertEquivalent(source, optimized, input);
    }

    [Theory]
    [InlineData("""
        BigInteger number = 0;
        BigInteger before = number + 1;
        if (source.LengthEqual(0)) { number = 2; }
        BigInteger after = number + 1;
        return PineValueInProcess.CreateInteger(before + after);
        """)]
    [InlineData("""
        BigInteger number = 0;
        BigInteger total = 0;
        while (number < 3)
        {
            BigInteger before = number + 1;
            number += 1;
            BigInteger after = number + 1;
            total += before + after;
        }
        return PineValueInProcess.CreateInteger(total);
        """)]
    [InlineData("""
        long number = 1;
        long before = number + 1;
        Bump(ref number);
        long after = number + 1;
        return PineValueInProcess.CreateInteger(before + after);
        """)]
    [InlineData("""
        long number = 1;
        long before = number + 1;
        number++;
        long after = number + 1;
        return PineValueInProcess.CreateInteger(before + after);
        """)]
    [InlineData("""
        BigInteger number = 1;
        BigInteger increment = 2;
        number += increment;
        BigInteger after = number + increment;
        return PineValueInProcess.CreateInteger(after);
        """)]
    [InlineData("""
        long number = 1;
        long before = number + 1;
        long other = 0;
        (number, other) = (4, 2);
        long after = number + 1;
        return PineValueInProcess.CreateInteger(before + after + other);
        """)]
    [InlineData("""
        BigInteger number = 0;
        BigInteger before = number + 1;
        goto branch;
        skipped: { number = 2; goto end; }
        branch: { if (source.LengthEqual(0)) goto skipped; }
        end: { BigInteger after = number + 1; return PineValueInProcess.CreateInteger(before + after); }
        """)]
    [InlineData("""
        BigInteger wide = source.GetLength();
        long narrow = source.GetLength();
        return PineValueInProcess.CreateInteger(wide + narrow);
        """)]
    [InlineData("""
        long narrow = long.MaxValue;
        BigInteger wide = narrow;
        return PineValueInProcess.CreateInteger(wide + wide);
        """)]
    [InlineData("""
        long before = source.GetLength();
        source = source.GetElementAt(0);
        if (source.LengthEqual(0)) return PineValueInProcess.CreateInteger(before);
        return PineValueInProcess.EmptyList;
        """)]
    public void Pine_CSharp_common_subexpressions_respect_mutation_control_flow_and_representation_types(string body)
    {
        var source = TestMethod(body);
        var optimized = PineCSharpSourceSimplification.Format(source, new HashSet<string> { "number", "total" });
        AssertEquivalent(source, optimized, PineValueInProcess.EmptyList);
        AssertEquivalent(source, optimized, PineValueInProcess.Create(PineValue.Blob([1, 2])));
        AssertEquivalent(source, optimized, PineValueInProcess.Create(PineValue.List([PineValue.EmptyList])));
    }

    private static string TestMethod(string body) =>
        """
        using System.Numerics;
        using PineValue = Pine.Core.PineLanguage.PineValue;
        using PineValueInProcess = Pine.Core.Internal.PineValueInProcess;
        using BlobMemory = System.ReadOnlyMemory<byte>;
        public static class CompiledPine
        {
            private static void Bump(ref long number) { number++; }
            public static PineValueInProcess Run(PineValueInProcess source)
            {
        """ + body + "\n}\n}";

    private static void AssertEquivalent(string source, string optimized, PineValueInProcess input)
    {
        var compilation =
            new PineCSharpCompilation(
                source,
                "",
                new(EnableCancellation: false),
                [],
                new(false, false, false),
                "Run");

        using var originalAssembly = Load(compilation);
        using var optimizedAssembly = Load(compilation with { MethodsSource = optimized });

        optimizedAssembly.Evaluate(input)!.Evaluate().Should().Be(
            originalAssembly.Evaluate(input)!.Evaluate(),
            "optimized source must preserve the original result:\n" + optimized);
    }

    [Fact]
    public void Pine_CSharp_native_loop_has_constant_wrapping_allocations_and_preserves_zero_iteration_identity()
    {
        var compilation = Compile("self-tail");
        compilation.MethodsSource.Should().Contain("while (true)").And.NotContain("goto ");
        using var assembly = Load(compilation);

        var worker =
            assembly.CreateWorkerDelegate<Func<PineValueInProcess, PineValueInProcess, PineValueInProcess>>(
                compilation.Methods.Last());

        var count = PineValueInProcess.CreateInteger(100000);
        var accumulator = PineValueInProcess.CreateInteger(10);
        worker(count, accumulator).AsInteger().Should().Be(new BigInteger(100010));
        var before = GC.GetAllocatedBytesForCurrentThread();
        var result = worker(count, accumulator);
        var allocated = GC.GetAllocatedBytesForCurrentThread() - before;
        result.AsInteger().Should().Be(new BigInteger(100010));
        allocated.Should().BeLessThan(4096, "iteration state must not construct 200,000 Pine wrappers");
        var original = PineValueInProcess.Create(PineValue.Blob([4, 0, 1]));
        worker(PineValueInProcess.CreateInteger(0), original).Should().BeSameAs(original);
        worker(PineValueInProcess.CreateInteger(-1), original).Should().BeSameAs(original);

        worker(PineValueInProcess.CreateInteger(2), PineValueInProcess.EmptyList).Should().BeSameAs(
            PineValueInProcess.EmptyList);
    }

    [Fact]
    public void Pine_CSharp_typed_arithmetic_preserves_arbitrary_precision_and_invalid_results()
    {
        var compilation = Compile("arithmetic");
        compilation.MethodsSource.Should().Contain("BigInteger?");
        using var assembly = Load(compilation);

        var worker =
            assembly.CreateWorkerDelegate<Func<PineValueInProcess, PineValueInProcess, PineValueInProcess>>(
                compilation.Methods.Last());

        var huge = BigInteger.One << 80;

        worker(PineValueInProcess.CreateInteger(huge), PineValueInProcess.CreateInteger(long.MaxValue))
            .AsInteger().Should().Be(huge + long.MaxValue);

        var original = PineValueInProcess.Create(PineValue.Blob([4, 0, 1]));

        worker(original, PineValueInProcess.CreateInteger(0)).Evaluate()
            .Should().Be(IntegerEncoding.EncodeSignedInteger(1));

        worker(PineValueInProcess.EmptyList, PineValueInProcess.CreateList([null!]))
            .Should().BeSameAs(PineValueInProcess.EmptyList);
    }

    [Fact]
    public void Pine_CSharp_mutual_tail_loop_does_not_wrap_integers_on_each_backedge()
    {
        using var assembly = Load(Compile("mutual-tail"));

        var environment =
            PineValueInProcess.CreateList(
                [PineValueInProcess.CreateInteger(100000), PineValueInProcess.CreateInteger(10)]);

        assembly.Evaluate(environment)!.AsInteger().Should().Be(new BigInteger(150010));
        var before = GC.GetAllocatedBytesForCurrentThread();
        var result = assembly.Evaluate(environment);
        var allocated = GC.GetAllocatedBytesForCurrentThread() - before;

        result!.AsInteger().Should().Be(new BigInteger(150010));
        allocated.Should().BeLessThan(4096, "conversions must not wrap loop-carried integers on each mutual tail call");
    }

    [Fact]
    public void Pine_CSharp_literal_parents_share_inprocess_children_and_materialized_roots()
    {
        var compilation = Compile("literal-reuse");
        using var assembly = Load(compilation);
        var type = assembly.Assembly.GetType(compilation.Options.LiteralsTypeName)!;

        var values =
            type.GetProperties(BindingFlags.Public | BindingFlags.Static)
            .Select(property => (PineValueInProcess)property.GetValue(null)!).ToArray();

        var parent = values.Single(value => value.IsList());

        foreach (var child in values.Where(value => !value.IsList()))
        {
            new[] { parent.GetElementAt(0), parent.GetElementAt(1) }.Should().Contain(
                value => ReferenceEquals(value, child));
        }

        assembly.Evaluate(PineValueInProcess.EmptyList).Should().BeSameAs(parent);
        compilation.MethodsSource.Should().NotContain("var result_0");
    }

    [Fact]
    public void Pine_CSharp_worker_delegates_validate_owner_and_signature_and_accept_tokens()
    {
        var compilation = Compile("spread", "without-cancellation");
        using var assembly = Load(compilation);

        var worker =
            assembly.CreateWorkerDelegate<Func<PineValueInProcess, PineValueInProcess,
            (PineValueInProcess item0, PineValueInProcess item1)>>(compilation.Methods.Single());

        var a = PineValueInProcess.CreateInteger(2);
        var b = PineValueInProcess.CreateInteger(3);
        var result = worker(a, b);
        result.item0.Should().BeSameAs(a);
        result.item1.Should().BeSameAs(b);
        Action wrongSignature = () => assembly.CreateWorkerDelegate<Action>(compilation.Methods.Single());
        wrongSignature.Should().Throw<ArgumentException>();
        Action wrongOwner = () => assembly.CreateWorkerDelegate<Action>(Compile("identity").Methods.Single());
        wrongOwner.Should().Throw<ArgumentException>();
        var checkedCompilation = Compile("arithmetic", "with-cancellation");
        using var checkedAssembly = Load(checkedCompilation);

        var checkedWorker =
            checkedAssembly.CreateWorkerDelegate<
            Func<PineValueInProcess, PineValueInProcess, CancellationToken, PineValueInProcess>>(
                checkedCompilation.Methods.Single());

        using var cancellation = new CancellationTokenSource();
        cancellation.Cancel();
        Action run = () => checkedWorker(a, b, cancellation.Token);
        run.Should().Throw<OperationCanceledException>();
    }

    [Fact]
    public void Pine_CSharp_host_recovers_when_an_unused_argument_fails()
    {
        var compilation = Compile("failing-unused-argument", "generic");
        compilation.Methods.Should().ContainSingle();
        compilation.MethodsSource.Should().NotContain("value_0_2");
        compilation.MethodsSource.Should().NotContain("DirectInterpreter");
        using var assembly = Load(compilation);

        var leaf = assembly.CreateLeaf();
        Action invokeCompiled = () => leaf(PineValueInProcess.EmptyList);
        invokeCompiled.Should().Throw<Core.CodeAnalysis.ParseExpressionException>();

        assembly.Evaluate(PineValueInProcess.EmptyList)!.Evaluate().Should().Be(
            IntegerEncoding.EncodeSignedInteger(42));
    }

    [Fact]
    public void Pine_CSharp_host_preserves_source_context_for_a_demanded_failure()
    {
        var compilation = Compile("invalid-constant", "generic");
        using var assembly = Load(compilation);
        Action run = () => assembly.Evaluate(PineValueInProcess.EmptyList);
        var exception = run.Should().Throw<Core.CodeAnalysis.ParseExpressionException>().Which;
        var generatedSource = compilation.Options.MethodsTypeName + ".g.cs";

        var eagerFailure =
            exception.InnerException.Should().BeOfType<Core.CodeAnalysis.ParseExpressionException>().Which;

        new StackTrace(eagerFailure, fNeedFileInfo: true).GetFrames().Should().Contain(
            frame => frame.GetFileName() == generatedSource && frame.GetFileLineNumber() > 0);
    }

    [Fact]
    public void Pine_CSharp_slice_offset_view_reuses_counts_and_preserves_clamping_and_overflow()
    {
        var offset = new PineCSharpSliceOffset();
        offset.Get(2, 4).Should().Be(8);
        offset.Get(2, 4).Should().Be(8);
        offset.Get(3, 4).Should().Be(12);
        offset.Get(-2, 4).Should().Be(0);
        offset.Get(null, 4).Should().BeNull();
        Action overflow = () => offset.Get(BigInteger.One << 80, 4);
        overflow.Should().Throw<OverflowException>();
        offset.Get(3, 4).Should().Be(12);
    }

    [Fact]
    public void Pine_CSharp_fused_concatenation_matches_right_association_for_blobs_lists_and_mixed_values()
    {
        PineValueInProcess[] choices =
            [
                PineValueInProcess.EmptyList,
                PineValueInProcess.Create(PineValue.EmptyBlob),
                PineValueInProcess.Create(PineValue.Blob([1, 2])),
                PineValueInProcess.CreateList([PineValueInProcess.CreateInteger(1)])
            ];

        foreach (var a in choices)
        {
            foreach (var b in choices)
            {
                foreach (var c in choices)
                {
                    var expected = PineValueInProcess.ConcatBinary(a, PineValueInProcess.ConcatBinary(b, c)).Evaluate();
                    PineValueInProcess.ConcatManyRight([a, b, c]).Evaluate().Should().Be(expected);
                }
            }
        }

        var item = PineValueInProcess.CreateInteger(2);
        var list = PineValueInProcess.CreateList([PineValueInProcess.CreateInteger(3)]);

        PineValueInProcess.PrependItem(item, list).Evaluate()
            .Should().Be(PineValueInProcess.ConcatBinary(PineValueInProcess.CreateList([item]), list).Evaluate());
    }

    private static PineCSharpCompilation Compile(string name, string variant = "without-cancellation")
    {
        var scenario = PineCSharpScenarios.Load(name);
        var configuration = scenario.Variant(variant);

        return
            PineCSharpCompiler.Compile(scenario.Entry, configuration.Specializations, configuration.Options)
            .Extract(error => throw new Exception(error.Describe()));
    }

    private static PineCSharpAssembly Load(PineCSharpCompilation compilation) =>
        PineCSharpAssembly.Load(compilation).Extract(errors => throw new Exception(string.Join("\n", errors)));

    [Fact]
    public void Pine_CSharp_prepend_preserves_linear_growth_for_deferred_large_lists()
    {
        var original =
            PineValueInProcess.Create(
                PineValue.List(
                    [.. Enumerable.Range(0, 100).Select(value => IntegerEncoding.EncodeSignedInteger(value))]));

        var item = PineValueInProcess.CreateInteger(1);
        Measure(50);
        var first = Measure(1000);
        var second = Measure(2000);

        second.Should().BeLessThan(
            first * 3 + 262144,
            "opaque large tails must retain lazy concatenation rather than copying each prefix");

        long Measure(int count)
        {
            var value = original;
            var before = GC.GetAllocatedBytesForCurrentThread();

            for (var index = 0; index < count; index++)
                value = PineValueInProcess.PrependItem(item, value);

            var allocated = GC.GetAllocatedBytesForCurrentThread() - before;
            value.GetLength().Should().Be(count + 100);
            return allocated;
        }
    }
}
