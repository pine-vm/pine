using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.Encodings;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Tests.Elm.ElmCompilerTests;
using System;
using System.Linq;
using Xunit;

using Retained = Pine.Core.Runtime.InternalExpression;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet.Symmetry;

public class ListMapFindTests
{
    private const string CustomModule =
        """
        module Collect exposing (..)

        type ChoiceType a = Alfa | Beta a

        first list =
            case list of
                [] -> Alfa
                x :: _ -> Beta x

        choose project list =
            case list of
                x :: xs ->
                    case project x of
                        Alfa -> choose project xs
                        Beta value -> value :: choose project xs

                [] -> []

        gather project list =
            walk [] project list

        walk output project list =
            case list of
                [] -> List.reverse output
                x :: xs ->
                    case project x of
                        Beta value -> walk (value :: output) project xs
                        Alfa -> walk output project xs

        local project list =
            let
                collect remaining output =
                    case remaining of
                        [] -> List.reverse output
                        x :: xs ->
                            case project x of
                                Alfa -> collect xs output
                                Beta value -> collect xs (value :: output)
            in
            collect list []

        fold project list =
            List.foldr
                (\x acc ->
                    case project x of
                        Beta value -> value :: acc
                        Alfa -> acc
                )
                []
                list

        folded project =
            List.foldr (insert project) []

        insert project x acc =
            case project x of
                Beta value -> value :: acc
                Alfa -> acc

        retain predicate list =
            case list of
                [] -> []
                x :: xs ->
                    if predicate x then x :: retain predicate xs else retain predicate xs
        """;

    private static string SearchLoop(string step, string exhausted = "[]") =>
        $$"""
        test f xs =
            case xs of
                [] -> {{exhausted}}
                x :: tail ->
                    {{step.Replace("\n", "\n            ")}}
        """;

    [Fact]
    public void Minimum_one_passes_the_callback_directly_to_the_search()
    {
        var source = SearchLoop("case f x of\n    [] -> test f tail\n    answer -> answer");
        var defaults = ElmCompiler.SyntaxOptimizationConfigDefault;
        var cache = new Canonicalization.DeclarationCache();
        var actual = Compile(source, defaults, cache);

        var record =
            FunctionRecord.ParseFunctionRecordTagged(actual, new PineVMParseCache())
            .Extract(error => throw new InvalidOperationException(error));

        var body = Retained.ExpressionConversion.FromCanonical(record.InnerFunction);

        Retained.RecognizedCall.TryRecognize(body).Should().Be(
            new Retained.RecognizedCall.ListMapFind(
                new Retained.Expression.HeadSkip(2, Retained.Expression.Environment.Instance),
                new Retained.Expression.HeadSkip(1, Retained.Expression.Environment.Instance)));

        Compile(
            SearchLoop("let answer = f x in if List.length answer > 0 then answer else test f tail"),
            defaults,
            cache)
            .Should().Be(actual);

        HasSearch(Compile(source, defaults with { EnableListMapFind = false }, cache)).Should().BeFalse();
    }

    [Fact]
    public void Two_item_exit_condition_is_part_of_the_callback_only()
    {
        var source = SearchLoop("case f x of\n    (_ :: _ :: _) as answer -> answer\n    _ -> test f tail");
        var value = Compile(source, ElmCompiler.SyntaxOptimizationConfigDefault, new());
        var cache = new PineVMParseCache();

        var record =
            FunctionRecord.ParseFunctionRecordTagged(value, cache)
            .Extract(error => throw new InvalidOperationException(error));

        var body = Retained.ExpressionConversion.FromCanonical(record.InnerFunction);

        var call =
            Retained.RecognizedCall.TryRecognize(body).Should().BeOfType<Retained.RecognizedCall.ListMapFind>().Which;

        call.Sequence.Should().Be(new Retained.Expression.HeadSkip(2, Retained.Expression.Environment.Instance));

        // Evaluate the adapter independently of traversal, using identity as the supplied callback.
        var interpreter = ExpressionInterpreter.WithoutEvalCaching(cache);
        var identity = ExpressionEncoding.EncodeExpressionAsValue(Expression.EnvironmentInstance);
        var environment = PineValue.List([PineValue.EmptyList, identity, PineValue.EmptyList]);

        var encoded =
            interpreter.EvaluateExpression(Retained.ExpressionConversion.ToCanonical(call.Callback), environment)
            .Extract(error => throw new InvalidOperationException(error));

        var callback = cache.ParseExpression(encoded).Extract(error => throw new InvalidOperationException(error));

        for (var count = 0; count <= 3; count++)
        {
            var result =
                PineValue.List([.. Enumerable.Range(0, count).Select(i => IntegerEncoding.EncodeSignedInteger(i))]);

            interpreter.EvaluateExpression(callback, result)
                .Extract(error => throw new InvalidOperationException(error))
                .Should().Be(count < 2 ? PineValue.EmptyList : result);
        }
    }

    [Theory]
    [InlineData("case f x of\n    [] -> test f tail\n    [_] -> test f tail\n    answer -> answer")]
    [InlineData("let answer = f x in if List.length answer >= 2 then answer else test f tail")]
    [InlineData("let answer = f x in if List.length answer > 1 then answer else test f tail")]
    [InlineData("let answer = f x in if List.length answer < 2 then test f tail else answer")]
    [InlineData("let answer = f x in if List.length answer <= 1 then test f tail else answer")]
    public void Equivalent_two_item_exit_conditions_emit_identical_searches(string step)
    {
        var defaults = ElmCompiler.SyntaxOptimizationConfigDefault;
        var cache = new Canonicalization.DeclarationCache();
        var pattern = SearchLoop("case f x of\n    (_ :: _ :: _) as answer -> answer\n    _ -> test f tail");
        var expected = Compile(pattern, defaults, cache);
        HasSearch(expected).Should().BeTrue();

        var source = SearchLoop(step);
        Compile(source, defaults, cache).Should().Be(expected);
        HasSearch(Compile(source, defaults with { EnableListMapFind = false }, cache)).Should().BeFalse();
    }

    [Theory]
    [InlineData("case f x of\n    [a,b] -> [a,b]\n    _ -> test f tail")]
    [InlineData("case f x of\n    0 :: b :: _ -> [b]\n    _ -> test f tail")]
    [InlineData("case f x of\n    [] -> test f tail\n    [_] -> []\n    answer -> answer")]
    [InlineData("case f x of\n    [] -> test f xs\n    answer -> answer")]
    [InlineData("case f x of\n    [] -> test f tail\n    _ -> tail")]
    [InlineData("case f x of\n    [] -> test f tail\n    _ -> [x]")]
    [InlineData("case f x of\n    [] -> test f tail\n    answer -> answer", "xs")]
    [InlineData("let answer = f x in if List.length answer >= 0 then answer else test f tail")]
    [InlineData("let answer = f x in if List.length tail >= 2 then answer else test f tail")]
    public void Other_exit_conditions_and_position_dependent_results_keep_recursion(
        string step,
        string exhausted = "[]")
    {
        var defaults = ElmCompiler.SyntaxOptimizationConfigDefault;
        var cache = new Canonicalization.DeclarationCache();
        var source = SearchLoop(step, exhausted);
        var actual = Compile(source, defaults, cache);
        HasSearch(actual).Should().BeFalse();
        actual.Should().Be(Compile(source, defaults with { EnableListMapFind = false }, cache));
    }

    [Theory]
    [InlineData("choose")]
    [InlineData("gather")]
    [InlineData("local")]
    [InlineData("fold")]
    [InlineData("folded")]
    public void Custom_projections_emit_the_same_search_as_library_filterMap(string function)
    {
        var cache = new Canonicalization.DeclarationCache();
        var defaults = ElmCompiler.SyntaxOptimizationConfigDefault;

        var expected =
            Compile(
                "test key xs = xs |> List.filterMap (\\x -> if x == key then Just (x + 1) else Nothing) |> List.head",
                defaults,
                cache);

        var source =
            $$"""
            import Collect as C exposing (ChoiceType(..))

            test key xs =
                xs |> C.{{function}} (\x -> if x == key then Beta (x + 1) else Alfa) |> List.head
            """;

        var actual = Compile(source, defaults, cache, CustomModule);
        HasSearch(actual).Should().BeTrue();
        actual.Should().Be(expected);
        HasSearch(Compile(source, defaults with { EnableListMapFind = false }, cache, CustomModule)).Should().BeFalse();
    }

    [Fact]
    public void Custom_consumer_and_filter_agree_with_an_explicit_choice_projection()
    {
        var defaults = ElmCompiler.SyntaxOptimizationConfigDefault;
        var cache = new Canonicalization.DeclarationCache();
        const string prefix = "import Collect exposing (..)\n\ntest key xs = ";
        var expected = Compile(prefix + "first (retain (\\x -> x == key) xs)", defaults, cache, CustomModule);
        HasSearch(expected).Should().BeTrue();

        Compile(prefix + "first (choose (\\x -> if x == key then Beta x else Alfa) xs)", defaults, cache, CustomModule)
            .Should().Be(expected);
    }

    [Theory]
    [InlineData("gather", "List.reverse output", "output")]
    [InlineData("gather", "walk (value :: output) project xs", "walk (x :: output) project xs")]
    [InlineData("choose", "Alfa -> choose project xs", "Alfa -> []")]
    [InlineData("choose", "value :: choose project xs", "value :: choose project list")]
    [InlineData("choose", "x :: _ -> Beta x", "x :: _ -> Alfa")]
    [InlineData("fold", "List.foldr", "List.foldl")]
    public void Structural_near_misses_keep_the_original_calls(string function, string original, string replacement)
    {
        var source = $"import Collect as C\n\ntest f xs = C.first (C.{function} f xs)";
        var altered = CustomModule.Replace(original, replacement);
        var cache = new Canonicalization.DeclarationCache();
        var defaults = ElmCompiler.SyntaxOptimizationConfigDefault;
        var actual = Compile(source, defaults, cache, altered);
        HasSearch(actual).Should().BeFalse();
        actual.Should().Be(Compile(source, defaults with { EnableListMapFind = false }, cache, altered));
    }

    [Theory]
    [InlineData("filterMap", "\\x -> if x == key then Just (x + 1) else Nothing")]
    [InlineData("filter", "\\x -> x == key")]
    public void Direct_and_piped_calls_emit_identical_searches_and_respect_configuration(
        string filter,
        string callback)
    {
        var cache = new Canonicalization.DeclarationCache();
        var defaults = ElmCompiler.SyntaxOptimizationConfigDefault;
        var apply = $"List.{filter} ({callback})";
        var direct = $"test key items = List.head ({apply} items)";
        var expected = Compile(direct, defaults, cache);
        HasSearch(expected).Should().BeTrue();
        Compile($"test key items = items |> {apply} |> List.head", defaults, cache).Should().Be(expected);
        Compile($"test key items = List.head <| {apply} items", defaults, cache).Should().Be(expected);

        var eager = Compile(direct, defaults with { EnableListMapFind = false }, cache);
        HasSearch(eager).Should().BeFalse();
        Compile(direct, defaults, cache).Should().Be(expected);
    }

    [Fact]
    public void Filter_and_explicit_Maybe_projection_emit_the_same_search()
    {
        var cache = new Canonicalization.DeclarationCache();
        var defaults = ElmCompiler.SyntaxOptimizationConfigDefault;
        var filter = Compile("test key items = items |> List.filter (\\x -> x == key) |> List.head", defaults, cache);

        var mapped =
            Compile(
                "test key items = items |> List.filterMap (\\x -> if x == key then Just x else Nothing) |> List.head",
                defaults,
                cache);

        HasSearch(filter).Should().BeTrue();
        mapped.Should().Be(filter);
    }

    [Theory]
    [InlineData("test items = List.filterMap identity items")]
    [InlineData("test items = List.head (List.map identity items)")]
    [InlineData("test items = List.head (List.reverse (List.filterMap identity items))")]
    [InlineData("test items = List.head (List.filterMap (\\x -> if x == 1 then Just x else Debug.todo \"suffix\") items)")]
    public void Other_consumers_and_debug_effects_remain_eager(string source)
    {
        var defaults = ElmCompiler.SyntaxOptimizationConfigDefault with { RemoveDebugLogApplications = false };
        var cache = new Canonicalization.DeclarationCache();
        var result = Compile(source, defaults, cache);
        HasSearch(result).Should().BeFalse();
        result.Should().Be(Compile(source, defaults with { EnableListMapFind = false }, cache));
    }

    [Fact]
    public void Retained_debug_logging_keeps_the_eager_filter()
    {
        const string source =
            """
            module Main exposing (test)

            test items =
                List.head (List.filter (\x -> Debug.log "test" (x == 1)) items)
            """;

        var code = TestCase.DefaultAppWithoutPackages([source]).AsFileTree();
        var root = DeclQualifiedName.FromString("Main.test");

        var defaults = ElmCompiler.SyntaxOptimizationConfigDefault with { RemoveDebugLogApplications = false };

        var enabled =
            ElmCompiler.LowerToCompilerModel(code, [root], defaults).Extract(error => throw new Exception(error));

        var eager =
            ElmCompiler.LowerToCompilerModel(code, [root], defaults with { EnableListMapFind = false })
            .Extract(error => throw new Exception(error));

        enabled.CompilerProgram.Functions[enabled.SourceFunctionIds[root]].Should().Be(
            eager.CompilerProgram.Functions[eager.SourceFunctionIds[root]]);
    }

    [Fact]
    public void A_different_List_module_cannot_opt_in_by_name()
    {
        const string source =
            """
            import Other.List as L

            test f items =
                L.head (L.filterMap f items)
            """;

        const string other =
            """
            module Other.List exposing (head, filterMap)

            head xs = Nothing

            filterMap f xs = xs
            """;

        HasSearch(Compile(source, ElmCompiler.SyntaxOptimizationConfigDefault, new(), other)).Should().BeFalse();
    }

    private static bool HasSearch(PineValue function)
    {
        var record =
            FunctionRecord.ParseFunctionRecordTagged(function, new PineVMParseCache())
            .Extract(error => throw new InvalidOperationException(error));

        return
            Retained.Expression
            .EnumerateSelfAndDescendants(Retained.ExpressionConversion.FromCanonical(record.InnerFunction))
            .Any(node => Retained.RecognizedCall.TryRecognize(node) is Retained.RecognizedCall.ListMapFind);
    }

    private static PineValue Compile(
        string source,
        ElmSyntaxOptimizationConfig configuration,
        Canonicalization.DeclarationCache cache,
        params string[] otherModules)
    {
        var code =
            TestCase.DefaultAppWithoutPackages(["module Main exposing (test)\n\n" + source, .. otherModules])
            .AsFileTree();

        var (environment, _) =
            ElmCompiler.CompileInteractiveEnvironment(
                code,
                [DeclQualifiedName.FromString("Main.test")],
                syntaxOptimization: configuration,
                canonicalizationCache: cache)
            .Extract(error => throw new InvalidOperationException(error));

        return
            ElmInteractiveEnvironment.ParseInteractiveEnvironment(environment)
            .Extract(error => throw new InvalidOperationException(error))
            .Modules.Single().moduleContent.FunctionDeclarations["test"];
    }
}
