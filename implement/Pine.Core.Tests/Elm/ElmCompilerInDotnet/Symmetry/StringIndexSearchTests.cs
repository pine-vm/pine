using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.PineLanguage;
using Pine.Core.Tests.Elm.ElmCompilerTests;
using System;
using System.Linq;
using Xunit;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet.Symmetry;

public class StringIndexSearchTests
{
    [Fact]
    public void First_index_has_the_same_encoding_with_pipes_and_a_user_defined_head() =>
        EmissionSymmetry.AssertSymmetry(
            null,
            false,
            "test text = List.head (String.indexes \"__\" text)",
            "test text = List.head (String.indices \"__\" text)",
            "test text = String.indexes \"__\" text |> List.head",
            "test text = List.head <| String.indexes \"__\" text",
            "test text = text |> String.indexes \"__\" |> List.head",
            """
            first items =
                case items of
                    [] -> Nothing
                    x :: _ -> Just x

            test text = first (String.indexes "__" text)
            """);

    [Fact]
    public void Runtime_patterns_have_the_same_encoding_in_both_orders_of_application() =>
        EmissionSymmetry.AssertSymmetry(
            null,
            false,
            "test key text = List.head (String.indexes key text)",
            "test key text = text |> String.indexes key |> List.head");

    [Theory]
    [InlineData("test text = List.head (String.indexes \"__\" text)")]
    [InlineData("test key text = List.head (String.indexes key text)")]
    public void Search_can_be_enabled_independently_of_filter_fusion(string source)
    {
        var defaults = ElmCompiler.SyntaxOptimizationConfigDefault;
        var cache = new Canonicalization.DeclarationCache();
        var optimized = Compile(source, defaults, cache);
        Compile(source, defaults with { EnableStringIndexesHead = false }, cache).Should().NotBe(optimized);
        Compile(source, defaults with { EnableListMapFind = false }, cache).Should().Be(optimized);
    }

    [Theory]
    [InlineData("test text = String.indexes \"__\" text")]
    [InlineData("test text = List.head (List.reverse (String.indexes \"__\" text))")]
    [InlineData("indexes key text = [ 12 ]\n\ntest text = List.head (indexes \"__\" text)")]
    [InlineData("head list = Just 17\n\ntest text = head (String.indexes \"__\" text)")]
    public void Different_consumers_and_unrelated_names_are_unchanged(string source)
    {
        var defaults = ElmCompiler.SyntaxOptimizationConfigDefault;
        var cache = new Canonicalization.DeclarationCache();

        Compile(source, defaults, cache).Should().Be(
            Compile(source, defaults with { EnableStringIndexesHead = false }, cache));
    }

    private static PineValue Compile(
        string source,
        ElmSyntaxOptimizationConfig configuration,
        Canonicalization.DeclarationCache cache)
    {
        var code = TestCase.DefaultAppWithoutPackages(["module Main exposing (test)\n\n" + source]).AsFileTree();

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
