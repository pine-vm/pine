using AwesomeAssertions;
using Pine.Core.Elm;
using Pine.Core.PineLanguage;
using Xunit;

using ElmInterpreter = Pine.Core.Elm.Syntax.Interpreter.ElmSyntaxInterpreter;

namespace Pine.Core.Tests.Elm.Syntax.Interpreter;

/// <summary>
/// Covers the class of scenarios where the interpreter only needs the <c>Pine_builtin</c> /
/// <c>Pine_kernel</c> resolver to evaluate an expression composed of literals forwarded to
/// <see cref="BuiltinFunction"/> operations and converted back to <see cref="ElmValue"/>.
/// </summary>
public class PineBuiltinLiteralsTests
{
    [Fact]
    public void Int_add_on_integer_literals()
    {
        var elmModuleText =
            """
            module Test exposing (..)


            main =
                Pine_builtin.int_add [ 3, 4 ]
            """;

        var declarations = InterpreterTestHelper.ParseDeclarationsRemovingModuleNames(elmModuleText);

        var result =
            ElmInterpreter.ParseAndInterpretAsElmValue("main", declarations)
            .Extract(err => throw new System.Exception(err.ToString()));

        result.Should().Be(ElmValue.Integer(7));
    }

    [Fact]
    public void Negate_on_integer_literal()
    {
        var elmModuleText =
            """
            module Test exposing (..)


            main =
                Pine_builtin.int_mul [ -1, 5 ]
            """;

        var declarations = InterpreterTestHelper.ParseDeclarationsRemovingModuleNames(elmModuleText);

        var result =
            ElmInterpreter.ParseAndInterpretAsElmValue("main", declarations)
            .Extract(err => throw new System.Exception(err.ToString()));

        result.Should().Be(ElmValue.Integer(-5));
    }

    [Fact]
    public void Int_mul_on_integer_literals()
    {
        var elmModuleText =
            """
            module Test exposing (..)


            main =
                Pine_builtin.int_mul [ 6, 7 ]
            """;

        var declarations = InterpreterTestHelper.ParseDeclarationsRemovingModuleNames(elmModuleText);

        var result =
            ElmInterpreter.ParseAndInterpretAsElmValue("main", declarations)
            .Extract(err => throw new System.Exception(err.ToString()));

        result.Should().Be(ElmValue.Integer(42));
    }

    [Fact]
    public void Length_on_list_literal()
    {
        var elmModuleText =
            """
            module Test exposing (..)


            main =
                Pine_builtin.length [ 10, 20, 30, 40 ]
            """;

        var declarations = InterpreterTestHelper.ParseDeclarationsRemovingModuleNames(elmModuleText);

        var result =
            ElmInterpreter.ParseAndInterpretAsElmValue("main", declarations)
            .Extract(err => throw new System.Exception(err.ToString()));

        result.Should().Be(ElmValue.Integer(4));
    }
}
