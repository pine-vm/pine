using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Tests.Elm.ElmCompilerTests;
using System;
using System.Collections.Generic;
using Xunit;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet;

public class DirectInterpreterCompilationCacheTests
{
    [Fact]
    public void Evaluating_a_constant_root_does_not_force_an_environment_to_fill_the_eval_cache()
    {
        var appCodeTree =
            TestCase.FileTreeFromElmModulesWithoutPackages(
                [
                """
                module Main exposing (value)

                value =
                    42
                """
                ]);

        var evalCache = new Dictionary<DirectInterpreter.EvalCacheEntryKey, PineValue>();

        var firstCompilation =
            ElmCompiler.CompileInteractiveEnvironment(
                appCodeTree,
                rootDeclarations: [DeclQualifiedName.Create(["Main"], "value")]);

        var firstCompiled =
            firstCompilation.Extract(error => throw new Exception(error)).compiledEnvValue;

        var firstEvaluated =
            ElmSourceCompilation.EvaluateZeroParameterRoots(
                firstCompiled,
                DirectInterpreter.WithSharedEvalCache(new PineVMParseCache(), evalCache))
            .Extract(error => throw new Exception(error));

        evalCache.Should().BeEmpty();

        var secondCompilation =
            ElmCompiler.CompileInteractiveEnvironment(
                appCodeTree,
                rootDeclarations: [DeclQualifiedName.Create(["Main"], "value")]);

        var secondCompiled =
            secondCompilation.Extract(error => throw new Exception(error)).compiledEnvValue;

        secondCompiled.Should().Be(firstCompiled);

        var secondEvaluated =
            ElmSourceCompilation.EvaluateZeroParameterRoots(
                secondCompiled,
                DirectInterpreter.WithSharedEvalCache(new PineVMParseCache(), evalCache))
            .Extract(error => throw new Exception(error));

        secondEvaluated.Should().Be(firstEvaluated);
        evalCache.Should().BeEmpty();
    }
}
