using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.PineLanguage;
using Pine.Core.Tests.Elm.ElmCompilerTests;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Text.RegularExpressions;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet.Symmetry;

internal static class EmissionSymmetry
{
    internal static void AssertSymmetry(int? privateArity, bool flatResult, params string[] sources)
    {
        var cache = new Canonicalization.DeclarationCache();
        PineValue? expected = null;

        foreach (var source in sources)
        {
            var program = Compile(source, cache: cache);
            expected ??= program;
            program.Should().Be(expected);

            // Move the helpers and any shared types together. Reverse the helper
            // declarations and invert the lexical order of the mutually recursive names.
            var declarations = Regex.Split(source, @"\n{2,}(?=\w)");
            var test = declarations.Single(part => part.StartsWith("test ", StringComparison.Ordinal));
            var helpers = declarations.Where(part => part != test).Reverse();

            if (helpers.Any())
            {
                var otherModule = string.Join("\n\n", helpers);
                Compile(Rename(test), Rename(otherModule), cache).Should().Be(expected);
            }

            if (privateArity is { } arity)
            {
                var parseCache = new PineVMParseCache();

                var body =
                    FunctionRecord.ParseFunctionRecordTagged(program, parseCache)
                    .Extract(error => throw new InvalidOperationException(error)).InnerFunction;

                var calls =
                    Expression.EnumerateSelfAndDescendants(body).OfType<Expression.Eval>()
                    .Where(
                        call => call.Encoded is Expression.Litral &&
                            call.Environment is Expression.List args && args.Items.Count == arity + 1)
                    .Distinct().ToArray();

                calls.Should().ContainSingle();
                var encoded = (Expression.Litral)calls.Single().Encoded;

                var callee =
                    parseCache.ParseExpression(encoded.Value)
                    .Extract(error => throw new InvalidOperationException(error));

                if (flatResult)
                {
                    Expression.EnumerateSelfAndDescendants(callee)
                        .OfType<Expression.List>().Should().Contain(list => list.Items.Count == 3);
                }
            }
        }
    }

    private static string Rename(string source) =>
        Regex.Replace(
            source,
            @"(?<!\.)\b(module_|lookup|name|maybeModule|definition|arguments|arity|a|b|c|x|y|z|value|remaining|decl_0|produce|summarize|step|ascend|descend|andThen|map|mapError)\b",
            match => match.Value == "ascend" ? "zz" : "renamed_" + match.Value);

    internal static PineValue Compile(
        string source, string? helper = null, Canonicalization.DeclarationCache? cache = null) =>
        CompileModule(source, helper, cache, "test")["test"];

    internal static IReadOnlyDictionary<string, PineValue> CompileModule(
        string source, string? helper, Canonicalization.DeclarationCache? cache, params string[] roots)
    {
        var code =
            TestCase.DefaultAppWithoutPackages(
                helper is null
                ?
                ["module Main exposing (..)\n\n" + source]
                :
                [
                "module Client exposing (..)\n\nimport Library exposing (..)\n\n" + source,
                "module Library exposing (..)\n\n" + helper
                ]).AsFileTree();

        var (environment, _) =
            ElmCompiler.CompileInteractiveEnvironment(
                code,
                [.. roots.Select(name => DeclQualifiedName.FromString((helper is null ? "Main." : "Client.") + name))],
                canonicalizationCache: cache)
            .Extract(error => throw new InvalidOperationException(error));

        return
            ElmInteractiveEnvironment.ParseInteractiveEnvironment(environment)
            .Extract(error => throw new InvalidOperationException(error))
            .Modules.Single().moduleContent.FunctionDeclarations;
    }
}
