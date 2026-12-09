using AwesomeAssertions;
using System;
using Xunit;

using ElmInterpreter = Pine.Core.Elm.Syntax.Interpreter.ElmSyntaxInterpreter;

namespace Pine.Core.Tests.Elm.Syntax.Interpreter;

public class ListBuiltinTests
{
    private static readonly Lazy<ElmInterpreter.Prepared> s_prepared =
        new(
            () => InterpreterTestHelper.PrepareKernelModules(
                "List.elm",
                "Basics.elm",
                "Maybe.elm",
                "Tuple.elm",
                "Char.elm"));

    private static string Eval(string expression, bool enableDefaultBuiltins)
    {
        var (result, _) =
            ElmInterpreter.ParseAndInterpretWithCounters(
                expression,
                s_prepared.Value,
                ElmInterpreter.EvaluationConfig.Default,
                enableDefaultBuiltins: enableDefaultBuiltins);

        var value = result.Extract(err => throw new Exception(err.ToString()));
        return ElmInterpreter.RenderAsElmExpression(value).expressionString;
    }

    [Theory]
    [InlineData("List.singleton 42", "[ 42 ]")]
    [InlineData("List.repeat 0 \"a\"", "[]")]
    [InlineData("List.repeat -3 \"a\"", "[]")]
    [InlineData("List.repeat 4 7", "[ 7, 7, 7, 7 ]")]
    [InlineData("List.range 3 6", "[ 3, 4, 5, 6 ]")]
    [InlineData("List.range 5 5", "[ 5 ]")]
    [InlineData("List.range 6 3", "[]")]
    [InlineData("List.range -2 1", "[ -2, -1, 0, 1 ]")]
    [InlineData("List.cons 1 [ 2, 3 ]", "[ 1, 2, 3 ]")]
    [InlineData("1 :: 2 :: []", "[ 1, 2 ]")]
    [InlineData("List.append [ 1, 2 ] [ 3, 4 ]", "[ 1, 2, 3, 4 ]")]
    [InlineData("List.append [] [ 3 ]", "[ 3 ]")]
    [InlineData("List.append [ 1 ] []", "[ 1 ]")]
    [InlineData("List.concat [ [ 1, 2 ], [], [ 3 ], [ 4, 5 ] ]", "[ 1, 2, 3, 4, 5 ]")]
    [InlineData("List.concat []", "[]")]
    [InlineData("List.intersperse 0 []", "[]")]
    [InlineData("List.intersperse 0 [ 1 ]", "[ 1 ]")]
    [InlineData("List.intersperse 0 [ 1, 2, 3 ]", "[ 1, 0, 2, 0, 3 ]")]
    [InlineData("List.reverse [ 1, 2, 3, 4 ]", "[ 4, 3, 2, 1 ]")]
    [InlineData("List.length [ 10, 20, 30 ]", "3")]
    [InlineData("List.isEmpty []", "True")]
    [InlineData("List.isEmpty [ 1 ]", "False")]
    [InlineData("List.head []", "Nothing")]
    [InlineData("List.head [ 9, 8 ]", "Just 9")]
    [InlineData("List.tail []", "Nothing")]
    [InlineData("List.tail [ 9, 8, 7 ]", "Just [ 8, 7 ]")]
    [InlineData("List.take 2 [ 1, 2, 3, 4 ]", "[ 1, 2 ]")]
    [InlineData("List.take 0 [ 1, 2 ]", "[]")]
    [InlineData("List.take -1 [ 1, 2 ]", "[]")]
    [InlineData("List.take 99 [ 1, 2 ]", "[ 1, 2 ]")]
    [InlineData("List.drop 2 [ 1, 2, 3, 4 ]", "[ 3, 4 ]")]
    [InlineData("List.drop 0 [ 1, 2 ]", "[ 1, 2 ]")]
    [InlineData("List.drop -1 [ 1, 2 ]", "[ 1, 2 ]")]
    [InlineData("List.drop 99 [ 1, 2 ]", "[]")]
    [InlineData("List.member 3 [ 1, 2, 3 ]", "True")]
    [InlineData("List.member 4 [ 1, 2, 3 ]", "False")]
    [InlineData("List.unzip []", "[ [], [] ]")]
    [InlineData("List.unzip [ ( 1, \"a\" ), ( 2, \"b\" ) ]", "[ [ 1, 2 ], [ \"a\", \"b\" ] ]")]
    [InlineData("List.sum []", "0")]
    [InlineData("List.sum [ 1, 2, 3, 4 ]", "10")]
    [InlineData("List.product []", "1")]
    [InlineData("List.product [ 2, 3, 4 ]", "24")]
    [InlineData("List.minimum []", "Nothing")]
    [InlineData("List.minimum [ 3, 1, 4, 1, 5 ]", "Just 1")]
    [InlineData("List.maximum []", "Nothing")]
    [InlineData("List.maximum [ 3, 1, 4, 1, 5 ]", "Just 5")]
    [InlineData("List.sort [ 3, 1, 4, 1, 5, 9, 2 ]", "[ 1, 1, 2, 3, 4, 5, 9 ]")]
    [InlineData("List.sort [ ( 2, \"b\" ), ( 1, \"a\" ), ( 2, \"a\" ) ]", "[ (1, \"a\"), (2, \"a\"), (2, \"b\") ]")]
    [InlineData("List.map (\\x -> x * 2) [ 1, 2, 3 ]", "[ 2, 4, 6 ]")]
    [InlineData("List.map Just [ 1, 2 ]", "[ Just 1, Just 2 ]")]
    [InlineData("List.map .x [ { x = 1 }, { x = 2 } ]", "[ 1, 2 ]")]
    [InlineData("List.indexedMap (\\i x -> ( i, x )) [ \"a\", \"b\", \"c\" ]", "[ (0, \"a\"), (1, \"b\"), (2, \"c\") ]")]
    [InlineData("List.foldl (\\x acc -> x :: acc) [] [ 1, 2, 3 ]", "[ 3, 2, 1 ]")]
    [InlineData("List.foldr (\\x acc -> x :: acc) [] [ 1, 2, 3 ]", "[ 1, 2, 3 ]")]
    [InlineData("List.filter (\\x -> x > 2) [ 1, 2, 3, 4, 1 ]", "[ 3, 4 ]")]
    [InlineData("List.filterMap (\\x -> if x > 1 then Just (x * 10) else Nothing) [ 1, 2, 3 ]", "[ 20, 30 ]")]
    [InlineData("List.concatMap (\\x -> [ x, x + 10 ]) [ 1, 2, 3 ]", "[ 1, 11, 2, 12, 3, 13 ]")]
    [InlineData("List.any (\\x -> x > 2) [ 1, 2, 3 ]", "True")]
    [InlineData("List.any (\\x -> x > 5) [ 1, 2, 3 ]", "False")]
    [InlineData("List.all (\\x -> x > 0) [ 1, 2, 3 ]", "True")]
    [InlineData("List.all (\\x -> x > 1) [ 1, 2, 3 ]", "False")]
    [InlineData("List.partition (\\x -> x > 2) [ 1, 4, 2, 3 ]", "[ [ 4, 3 ], [ 1, 2 ] ]")]
    [InlineData("List.map2 (\\a b -> a + b) [ 1, 2, 3 ] [ 10, 20 ]", "[ 11, 22 ]")]
    [InlineData("let f = List.map (\\x -> x + 1) in f [ 1, 2, 3 ]", "[ 2, 3, 4 ]")]
    [InlineData("let f = List.take 2 in f [ 10, 20, 30 ]", "[ 10, 20 ]")]
    [InlineData("let fns = List.append [ \\x -> x + 1 ] [ \\x -> x * 2 ] in List.map (\\f -> f 5) fns", "[ 6, 10 ]")]
    public void List_builtins_match_elm_implementation(string expression, string expected)
    {
        var withBuiltins = Eval(expression, enableDefaultBuiltins: true);
        var withoutBuiltins = Eval(expression, enableDefaultBuiltins: false);

        withBuiltins.Should().Be(expected);
        withBuiltins.Should().Be(withoutBuiltins);
    }
}
