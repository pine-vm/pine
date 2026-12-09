using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.Syntax.Interpreter;
using Pine.Core.Functional;
using System.Linq;
using Xunit;

using ElmInterpreter = Pine.Core.Elm.Syntax.Interpreter.ElmSyntaxInterpreter;
using FunctionStepCountingInvocationLogger = Pine.Core.Elm.Syntax.Interpreter.FunctionStepCountingInvocationLogger;
using PineValueInProcess = Pine.Core.Internal.PineValueInProcess;

namespace Pine.Core.Tests.Elm.Syntax.Interpreter;

/// <summary>
/// Exercises the ambient instrumentation hook
/// (<see cref="ElmInterpreter.BeginInstrumentationScope(IInvocationLogger)"/>)
/// together with <see cref="FunctionStepCountingInvocationLogger"/>. The scope makes it
/// possible to attribute interpreter steps to individual functions even for entry points that
/// don't otherwise thread a logger through their signature — which is how the hottest
/// functions of a workload are identified for promotion to direct C# builtins.
/// </summary>
public class InstrumentationScopeTests
{
    [Fact]
    public void Ambient_logger_attributes_direct_applications_per_function()
    {
        var prepared =
            InterpreterTestHelper.PrepareModulesFromSources(
                [
                    """
                    module Instrumentation exposing (root)

                    root value =
                        pair value

                    pair value =
                        ( value, value )
                    """
                ]);

        var logger = new FunctionStepCountingInvocationLogger();

        using (ElmInterpreter.BeginInstrumentationScope(logger))
        {
            ElmInterpreter.AmbientInvocationLogger.Should().BeSameAs(logger);

            // Uses the direct-call Interpret path, which does not accept a logger argument and
            // therefore relies on the ambient logger installed by the scope.
            var result =
                ElmInterpreter.Interpret(
                    DeclQualifiedName.Create(["Instrumentation"], "root"),
                    [PineValueInProcess.CreateInteger(5)],
                    prepared);

            result.IsOkOrNull().Should().NotBeNull();
        }

        // The scope has been disposed, so no ambient logger remains installed.
        ElmInterpreter.AmbientInvocationLogger.Should().BeNull();

        // The evaluation dispatched at least one direct application, and the aggregate matches
        // the sum of the per-function tallies.
        logger.Counters.DirectFunctionApplicationCount.Should().BeGreaterThan(0);

        logger.DirectApplicationCounts.Values.Sum()
            .Should().Be(logger.Counters.DirectFunctionApplicationCount);

        // The helper is dispatched from the body, so it must appear in
        // the per-function breakdown. (The root call itself enters via the direct-call path and
        // is not re-counted as a nested application.)
        logger.DirectApplicationCounts.Keys
            .Select(name => name.FullName)
            .Should().Contain("Instrumentation.pair");

        // The "top functions" view is ordered by descending step count.
        var top = logger.TopFunctionsByStepCount();

        top.Should().BeInDescendingOrder(kv => kv.Value);
    }

    [Fact]
    public void Instrumentation_scopes_nest_and_restore_the_previous_logger()
    {
        ElmInterpreter.AmbientInvocationLogger.Should().BeNull();

        var outer = new FunctionStepCountingInvocationLogger();
        var inner = new FunctionStepCountingInvocationLogger();

        using (ElmInterpreter.BeginInstrumentationScope(outer))
        {
            ElmInterpreter.AmbientInvocationLogger.Should().BeSameAs(outer);

            using (ElmInterpreter.BeginInstrumentationScope(inner))
            {
                ElmInterpreter.AmbientInvocationLogger.Should().BeSameAs(inner);
            }

            ElmInterpreter.AmbientInvocationLogger.Should().BeSameAs(outer);
        }

        ElmInterpreter.AmbientInvocationLogger.Should().BeNull();
    }
}
