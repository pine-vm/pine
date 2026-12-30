using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.Elm.Syntax;
using Pine.Core.Encodings;
using Pine.Core.Files;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Tests.Elm.ElmCompilerTests;
using System;
using System.Collections.Generic;
using System.Linq;
using Xunit;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet;

public class DeclarationDemandTests
{
    private static FileTree Sources(params string[] modules) =>
        TestCase.DefaultAppWithoutPackages(modules).AsFileTree();

    private static DeclQualifiedName Name(string module, string declaration) =>
        DeclQualifiedName.Create(module.Split('.'), declaration);

    [Fact]
    public void IR_declaration_emission_preserves_module_and_export_order_without_exporting_dependencies()
    {
        var sources =
            Sources(
                """
                module Zeta exposing (..)
                import Supporting
                zulu person = Supporting.read person
                alpha person = person.name
                """,
                """
                module Supporting exposing (..)
                read person = hidden person
                hidden person = person.name
                """);

        var roots = new[] { Name("Zeta", "alpha"), Name("Supporting", "read"), Name("Zeta", "zulu") };

        var result =
            ElmCompiler.CompileInteractiveEnvironment(
                sources,
                roots,
                syntaxOptimization: ElmCompilerTestHelper.SyntaxOptimizationFromDisableInlining(true))
            .Extract(error => throw new Exception(error));

        var environment =
            ElmInteractiveEnvironment.ParseInteractiveEnvironment(result.compiledEnvValue)
            .Extract(error => throw new Exception(error));

        var expectedExports =
            roots.Order().GroupBy(name => string.Join(".", name.Namespaces))
            .Select(group => (Module: group.Key, Names: group.Select(name => name.DeclName).ToArray()))
            .ToArray();

        environment.Modules.Select(module => module.moduleName)
            .Should().Equal(expectedExports.Select(module => module.Module));

        foreach (var (module, names) in expectedExports)
        {
            var encodedModule = environment.Modules.Single(entry => entry.moduleName == module).moduleValue;
            var entries = encodedModule.Should().BeOfType<PineValue.ListValue>().Subject.Items.ToArray();

            var exportedNames =
                entries.Select(
                    entry => StringEncoding.StringFromValue(
                        entry.Should().BeOfType<PineValue.ListValue>().Subject.Items.Span[0])
                    .Extract(error => throw new Exception(error)));

            exportedNames.Should().Equal(names);
        }

        result.pipelineStageResults.CompilerProgram.Functions.Should().ContainKey(
            result.pipelineStageResults.SourceFunctionIds[Name("Supporting", "hidden")]);

        environment.Modules.SelectMany(module => module.moduleContent.FunctionDeclarations.Keys).Should().NotContain(
            "hidden");
    }

    [Fact]
    public void Declaration_demand_ignores_unrelated_naming_errors_and_missing_imports()
    {
        var sources =
            Sources(
                """
                module Main exposing (..)
                import Supporting
                import Platform
                root = Supporting.used
                main = Platform.worker misspelled
                """,
                """
                module Supporting exposing (..)
                used = 42
                unused = misspelled
                """);

        var result =
            ElmCompiler.CompileInteractiveEnvironment(sources, [Name("Main", "root")])
            .Extract(error => throw new Exception(error));

        var environment =
            ElmInteractiveEnvironment.ParseInteractiveEnvironment(result.compiledEnvValue)
            .Extract(error => throw new Exception(error));

        environment.Modules.Should().ContainSingle();
        var rootModule = environment.Modules.Single();
        rootModule.moduleName.Should().Be("Main");

        rootModule.moduleContent.FunctionDeclarations.Should().ContainSingle()
            .Which.Key.Should().Be("root");

        result.pipelineStageResults.CanonicalDeclarations.Keys.Should()
            .NotContain(name => name.Equals(Name("Supporting", "unused")));

        var parseCache = new PineVMParseCache();

        var executable =
            parseCache.ParseExpression(rootModule.moduleContent.FunctionDeclarations["root"])
            .Extract(error => throw new Exception(error));

        var value =
            ExpressionInterpreter.WithSharedEvalCache(
                parseCache,
                new Dictionary<ExpressionInterpreter.EvalCacheEntryKey, PineValue>())
            .EvaluateExpression(executable, PineValue.EmptyList)
            .Extract(error => throw new Exception(error));

        value.Should().Be(IntegerEncoding.EncodeSignedInteger(42));
    }

    [Fact]
    public void Declaration_demand_resolves_available_names_despite_missing_wildcard_import()
    {
        var sources =
            Sources(
                """
                module Main exposing (root)
                import Good exposing (answer)
                import Missing exposing (..)
                root = answer
                """,
                """
                module Good exposing (answer)
                answer = 42
                """);

        ElmCompiler.CompileInteractiveEnvironment(sources, [Name("Main", "root")]).IsOkOrNullable().Should().NotBeNull();

        ElmCompiler.AnalyzeApplication(sources).Should()
            .Contain(diagnostic => diagnostic.Message.Contains("Missing", StringComparison.Ordinal));
    }

    [Fact]
    public void Declaration_demand_includes_signatures_aliases_and_constructor_patterns()
    {
        var sources =
            Sources(
                """
                module Main exposing (root)
                import Supporting
                root : Supporting.Status -> Int
                root (Supporting.Ready payload) = payload
                """,
                """
                module Supporting exposing (Status(..))
                type alias Payload = Int
                type Status = Ready Payload
                type alias Unused = Missing.Type
                """);

        var result =
            ElmCompiler.LowerToCompilerModel(sources, [Name("Main", "root")])
            .Extract(error => throw new Exception(error));

        var names = result.UnitExports.Keys;
        names.Should().Contain(Name("Supporting", "Status"));
        names.Should().Contain(Name("Supporting", "Payload"));
        names.Should().NotContain(Name("Supporting", "Unused"));
    }

    [Fact]
    public void Declaration_demand_checks_complete_bodies_including_unused_local_bindings()
    {
        var sources =
            Sources(
                """
                module Main exposing (root)
                root =
                    let
                        unused = misspelledName
                    in
                    42
                """);

        var error = ElmCompiler.CompileInteractiveEnvironment(sources, [Name("Main", "root")]).IsErrOrNull();
        error.Should().NotBeNull();
        error.Should().Contain("misspelledName");
    }

    [Fact]
    public void Declaration_demand_missing_root_fails_and_empty_roots_do_not_analyze_sources()
    {
        var sources = Sources("module Main exposing (..)\nroot = misspelled");

        var error =
            ElmCompiler.CompileInteractiveEnvironment(
                sources,
                [Name("Main", "root"), Name("Main", "missing")]).IsErrOrNull();

        error.Should().NotBeNull();
        error.Should().Contain("missing");

        var empty =
            ElmCompiler.CompileInteractiveEnvironment(sources, [])
            .Extract(error => throw new Exception(error));

        empty.pipelineStageResults.Canonicalized.Should().BeEmpty();
        empty.compiledEnvValue.Should().Be(PineValue.EmptyList);
    }

    [Fact]
    public void Declaration_demand_compilation_does_not_evaluate_zero_parameter_roots()
    {
        var sources = Sources("module Main exposing (root)\nroot = root");

        ElmCompiler.CompileInteractiveEnvironment(
            sources,
            [Name("Main", "root")],
            syntaxOptimization: new ElmSyntaxOptimizationConfig.SyntaxOptimizationDisabled())
            .IsOkOrNullable().Should().NotBeNull();
    }

    [Fact]
    public void Declaration_demand_application_analysis_and_queries_report_independent_errors()
    {
        var sources =
            Sources(
                """
                module Main exposing (..)
                import Missing
                unused = misspelled
                wrong : String
                wrong = 42
                """,
                """
                module Disconnected exposing (..)
                unused = anotherMisspelling
                """);

        var diagnostics = ElmCompiler.AnalyzeApplication(sources);
        diagnostics.Should().Contain(diagnostic => diagnostic.Message.Contains("Missing", StringComparison.Ordinal));
        diagnostics.Should().Contain(diagnostic => diagnostic.Message.Contains("misspelled", StringComparison.Ordinal));

        diagnostics.Should().Contain(
            diagnostic => diagnostic.FilePath.EndsWith("Disconnected.elm", StringComparison.Ordinal));

        diagnostics.Should().Contain(
            diagnostic => diagnostic.Code == "elm-type" && diagnostic.Declaration == Name("Main", "wrong"));

        var query =
            ElmCompiler.QueryDeclaration(sources, Name("Main", "wrong"))
            .Extract(error => throw new Exception(error));

        query.Declaration.Range.Start.Row.Should().Be(4);
        query.Diagnostics.Should().Contain(diagnostic => diagnostic.Code == "elm-type");
    }

    [Fact]
    public void Declaration_demand_application_analysis_reports_nearest_naming_error_through_cycles()
    {
        var sources =
            Sources(
                """
                module Main exposing (..)
                import A
                import Z
                nearest = ( A.cycle, Z.broken )
                tied = ( Z.broken, A.broken )
                blocked : String
                blocked = if True then 42 else A.cycle
                """,
                """
                module A exposing (..)
                cycle = broken
                broken = if True then cycle else missingA
                """,
                """
                module Z exposing (..)
                broken = missingZ
                """);

        var diagnostics = ElmCompiler.AnalyzeApplication(sources);

        AssertDependency("nearest", "Z.broken", "Z.elm", 2);
        AssertDependency("tied", "A.broken", "A.elm", 3);
        AssertDependency("blocked", "A.broken", "A.elm", 3);

        void AssertDependency(string declaration, string cause, string causeFile, int row)
        {
            var diagnostic =
                diagnostics.Should().ContainSingle(item => item.Declaration == Name("Main", declaration)).Which;

            diagnostic.Code.Should().Be("elm-dependency");
            diagnostic.Message.Should().Contain($"required declaration '{cause}'");
            var related = diagnostic.RelatedLocations.Should().ContainSingle().Which;
            related.FilePath.Should().EndWith(causeFile);
            related.Range.Start.Row.Should().Be(row);
        }
    }

    [Fact]
    public void Declaration_demand_type_diagnostics_keep_the_current_parenthesized_body_range()
    {
        const string main =
            """
            module Main exposing (wrong)
            import Support as S

            wrong : String
            wrong = (S.answer)
            """;

        const string support =
            """
            module Support exposing (answer)
            answer : Int
            answer = 42
            """;

        var cache = new Canonicalization.DeclarationCache();

        foreach (var (source, row) in new[] { (main, 5), (main.Replace("wrong :", "\nwrong :"), 6) })
        {
            var sources = Sources(source, support);

            var diagnostic =
                ElmCompiler.AnalyzeApplication(sources, canonicalizationCache: cache)
                .Should().ContainSingle().Which;

            diagnostic.Code.Should().Be("elm-type");
            diagnostic.Range.Start.Should().Be(new Core.Elm.Syntax.Concrete.Location(row, 9));
            diagnostic.Range.End.Should().Be(new Core.Elm.Syntax.Concrete.Location(row, 19));

            var query =
                ElmCompiler.QueryDeclaration(sources, Name("Main", "wrong"), canonicalizationCache: cache)
                .Extract(error => throw new Exception(error));

            query.Diagnostics.Should().ContainSingle().Which.Should().BeEquivalentTo(diagnostic);
        }
    }

    [Theory]
    [InlineData("type alias Payload = { value : Int }", "Payload", "{ value = 0 }")]
    [InlineData("", "List Int", "[ 1 ]")]
    public void Declaration_demand_analysis_normalizes_referenced_function_types(
        string aliasDeclaration,
        string type,
        string value)
    {
        var sources =
            Sources(
                $$"""
                module Main exposing (..)

                {{aliasDeclaration}}

                original : {{type}}
                original = {{value}}

                copy : {{type}}
                copy = original

                identity : {{type}} -> {{type}}
                identity input = input

                applied : {{type}}
                applied = identity original

                localCopy : {{type}}
                localCopy =
                    let
                        local : {{type}}
                        local = {{value}}
                    in
                    local
                """);

        ElmCompiler.AnalyzeApplication(sources).Should().BeEmpty();
    }

    [Theory]
    [InlineData("type alias Payload = { value : String }", "Payload", "{ value = 0 }")]
    [InlineData("", "List String", "[ 1 ]")]
    [InlineData("type String = CustomString", "String", "\"hello\"")]
    [InlineData("type String = String Int", "String", "\"hello\"")]
    public void Declaration_demand_analysis_preserves_real_type_mismatches(
        string typeDeclaration,
        string type,
        string value)
    {
        var sources =
            Sources(
                $$"""
                module Main exposing (..)
                {{typeDeclaration}}
                wrong : {{type}}
                wrong = {{value}}
                """);

        ElmCompiler.AnalyzeApplication(sources).Should().ContainSingle()
            .Which.Code.Should().Be("elm-type");
    }

    [Theory]
    [InlineData("String", "\"hello\"")]
    [InlineData("Int", "42")]
    public void Declaration_demand_analysis_consumes_arguments_returned_by_point_free_functions(
        string type,
        string value)
    {
        var sources =
            Sources(
                $$"""
                module Main exposing (..)

                identity : a -> a
                identity input = input

                pointFree : {{type}} -> {{type}}
                pointFree = identity

                partiallyApplied : Int -> {{type}} -> {{type}}
                partiallyApplied ignored = identity

                applied : {{type}}
                applied = pointFree {{value}}

                fullyApplied : {{type}}
                fullyApplied = partiallyApplied 0 {{value}}
                """);

        ElmCompiler.AnalyzeApplication(sources).Should().BeEmpty();

        foreach (var name in new[] { "applied", "fullyApplied" })
        {
            ElmCompiler.QueryDeclaration(sources, Name("Main", name))
                .Extract(error => throw new Exception(error))
                .Diagnostics.Should().BeEmpty();
        }
    }

    [Fact]
    public void Declaration_demand_analysis_checks_bundled_compiler_sources_without_false_type_errors()
    {
        var diagnostics =
            ElmCompiler.AnalyzeApplication(
                Core.Elm.ElmInElm.BundledFiles.CompilerSourceContainerFilesDefault.Value);

        var typeErrors = diagnostics.Where(diagnostic => diagnostic.Code is "elm-type").ToArray();

        typeErrors.Should().BeEmpty(
            "bundled compiler sources are valid: {0}",
            string.Join("\n", typeErrors.Select(error => error.Declaration + ": " + error.Message)));
    }

    [Theory]
    [InlineData("ParserFast")]
    [InlineData("Elm.Parser.Tokens")]
    public void Declaration_demand_analysis_preserves_custom_strings_in_compiler_module_names(string moduleName)
    {
        var sources =
            Sources(
                $$"""
                module {{moduleName}} exposing (..)
                type String = CustomString
                wrong : String
                wrong = "hello"
                """);

        ElmCompiler.AnalyzeApplication(sources).Should().ContainSingle()
            .Which.Code.Should().Be("elm-type");
    }

    [Fact]
    public void Declaration_demand_analysis_preserves_mismatches_after_applying_point_free_functions()
    {
        var sources =
            Sources(
                """
                module Main exposing (..)
                identity : a -> a
                identity input = input
                pointFree : String -> String
                pointFree = identity
                wrong : Int
                wrong = pointFree "hello"
                """);

        ElmCompiler.AnalyzeApplication(sources).Should().ContainSingle()
            .Which.Declaration.Should().Be(Name("Main", "wrong"));
    }

    [Fact]
    public void Declaration_demand_distinguishes_type_and_value_namespaces()
    {
        var sources =
            Sources(
                """
                module Main exposing (..)
                type Payload = Thunk Int
                type Tree = Payload Payload
                root : Tree -> Int
                root (Payload (Thunk value)) = value
                """);

        ElmCompiler.CompileInteractiveEnvironment(sources, [Name("Main", "root")])
            .IsOkOrNullable().Should().NotBeNull();

        ElmCompiler.AnalyzeApplication(sources).Should().BeEmpty();
    }

    [Fact]
    public void Declaration_demand_enforces_imports_and_qualified_export_visibility()
    {
        var sources =
            Sources(
                """
                module Main exposing (root)
                import Supporting
                root = Supporting.hidden
                """,
                """
                module Supporting exposing (visible)
                visible = 13
                hidden = 42
                """);

        ElmCompiler.CompileInteractiveEnvironment(sources, [Name("Main", "root")]).IsErrOrNull()
            .Should().Contain("Supporting.hidden");
    }

    [Fact]
    public void Declaration_demand_imported_types_are_not_shadowed_by_local_constructor_names()
    {
        var sources =
            Sources(
                """
                module Main exposing (root)
                import Supporting exposing (Payload)
                type Tree = Payload Int
                root : Payload -> Int
                root value = value
                """,
                """
                module Supporting exposing (Payload)
                type alias Payload = Int
                """);

        var result =
            ElmCompiler.LowerToCompilerModel(sources, [Name("Main", "root")])
            .Extract(error => throw new Exception(error));

        result.UnitExports.Keys.Should().Contain(Name("Supporting", "Payload"))
            .And.NotContain(Name("Main", "Tree"));
    }

    [Fact]
    public void Declaration_demand_closed_type_exports_do_not_expose_private_constructors()
    {
        var sources =
            Sources(
                """
                module Main exposing (root)
                import Supporting
                root = Supporting.Secret 42
                """,
                """
                module Supporting exposing (Secret)
                type Secret = Secret Int
                """);

        ElmCompiler.CompileInteractiveEnvironment(sources, [Name("Main", "root")]).IsErrOrNull()
            .Should().Contain("Supporting.Secret");
    }

    [Fact]
    public void Declaration_demand_cache_reuses_bodies_and_invalidates_failed_lookups()
    {
        var original =
            ElmSyntaxParser.ParseModuleText(
                "module Main exposing (..)\nroot = missing\nother = 42")
            .Extract(error => throw new Exception(error.ToString()));

        var cache = new Canonicalization.DeclarationCache();

        var first =
            Canonicalization.CanonicalizeDeclarations([original], [Name("Main", "root")], cache: cache)
            .Extract(error => throw new Exception(error));

        var second =
            Canonicalization.CanonicalizeDeclarations(
                [original],
                [Name("Main", "root"), Name("Main", "other")],
                cache: cache)
            .Extract(error => throw new Exception(error));

        second.Transformations[Name("Main", "root")].Should().BeSameAs(first.Transformations[Name("Main", "root")]);

        var fixedSource =
            ElmSyntaxParser.ParseModuleText(
                "module Main exposing (..)\nroot = missing\nother = 42\nmissing = 7")
            .Extract(error => throw new Exception(error.ToString()));

        var corrected =
            Canonicalization.CanonicalizeDeclarations([fixedSource], [Name("Main", "root")], cache: cache)
            .Extract(error => throw new Exception(error));

        corrected.Declarations[Name("Main", "root")].Errors.Should().BeEmpty();
        corrected.Declarations.Keys.Should().Contain(Name("Main", "missing"));
    }
}
