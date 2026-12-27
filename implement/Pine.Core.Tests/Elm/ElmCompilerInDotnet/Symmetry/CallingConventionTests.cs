using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.PineLanguage;
using System;
using System.Linq;
using Xunit;

using static Pine.Core.Tests.Elm.ElmCompilerInDotnet.Symmetry.EmissionSymmetry;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet.Symmetry;

public class CallingConventionTests
{
    private const string FlatParameters =
        """
        test a b c =
            decl_0 (a + 7, b + 11, c)


        decl_0 (a, b, c) =
            if a * 13 < b * 17 then
                c * 19 - a
            else
                c * 21 - b
        """;

    [Fact]
    public void Parameter_Nested_Tuple() =>
        AssertSymmetry(
            3,
            flatResult: false,
            FlatParameters,
            """
            test a b c =
                decl_0 (a + 7, (b + 11, c))

            decl_0 (a, (b, c)) =
                if a * 13 < b * 17 then
                    c * 19 - a
                else
                    c * 21 - b
            """);

    [Fact]
    public void Parameter_Record_Single_Use_Closed() =>
        AssertSymmetry(
            3,
            flatResult: false,
            """
            test a b c =
                decl_0 (c, b + 11, a + 7)

            decl_0 (alpha, mid, zeta) =
                if zeta * 13 < mid * 17 then
                    alpha * 19 - zeta
                else
                    alpha * 21 - mid
            """,
            """
            test a b c =
                decl_0 { zeta = a + 7, alpha = c, mid = b + 11 }

            decl_0 r =
                if r.zeta * 13 < r.mid * 17 then
                    r.alpha * 19 - r.zeta
                else
                    r.alpha * 21 - r.mid
            """);

    [Fact]
    public void Parameter_Choice_Single_Tag_Three_Args() =>
        AssertSymmetry(
            3,
            flatResult: false,
            FlatParameters,
            """
            type Alfa = Alfa Int Int Int

            test a b c =
                decl_0 (Alfa (a + 7) (b + 11) c)

            decl_0 p0 =
                case p0 of
                    Alfa a b c ->
                        if a * 13 < b * 17 then
                            c * 19 - a
                        else
                            c * 21 - b
            """);

    [Fact]
    public void Parameter_Choice_Single_Tag_Three_Args_With_Nested_Record() =>
        AssertSymmetry(
            3,
            flatResult: false,
            FlatParameters,
            """
            type Alfa = Alfa Int { ra: Int, rb:  Int }

            test a b c =
                decl_0 (Alfa (a + 7) { ra = b + 11, rb = c })

            decl_0 p0 =
                case p0 of
                    Alfa a r ->
                        if a * 13 < r.ra * 17 then
                            r.rb * 19 - a
                        else
                            r.rb * 21 - r.ra
            """);

    [Fact]
    public void Return_Nested_Tuple() =>
        AssertSymmetry(
            2,
            flatResult: true,
            """
            test : Int -> Int -> Int
            test a b =
                let
                    ( x, ( y, z ) ) =
                        produce a b
                in
                x * 19 + y * 23 - z * 29

            produce a b =
                if a < b then
                    ( a + 7, ( b - 11, a - b ) )
                else
                    ( b + 13, ( a - 17, a + b ) )
            """,
            """
            test : Int -> Int -> Int
            test a b =
                let
                    ( x, y, z ) =
                        produce a b
                in
                x * 19 + y * 23 - z * 29

            produce a b =
                if a < b then
                    ( a + 7, b - 11, a - b )
                else
                    ( b + 13, a - 17, a + b )
            """);

    [Fact]
    public void Return_Closed_Record_or_Single_Tag_Choice() =>
        AssertSymmetry(
            2,
            flatResult: true,
            """
            test : Int -> Int -> Int
            test a b =
                let
                    result =
                        produce a b
                in
                result.zeta * 19 + result.alpha * 23 - result.mid * 29

            produce a b =
                { zeta = a + 7, alpha = b - 3, mid = a + b * 5 }
            """,
            """
            type Output
                = Parts Int Int Int

            test : Int -> Int -> Int
            test a b =
                case produce a b of
                    Parts x y z ->
                        z * 19 + x * 23 - y * 29

            produce a b =
                Parts (b - 3) (a + b * 5) (a + 7)
            """,
            """
            test : Int -> Int -> Int
            test a b =
                let
                    ( x, y, z ) =
                        produce a b
                in
                z * 19 + x * 23 - y * 29

            produce a b =
                ( b - 3, a + b * 5, a + 7 )
            """);

    [Fact]
    public void Tail_Recursion_with_Argument_and_Result() =>
        AssertSymmetry(
            4,
            flatResult: true,
            """
            test : Int -> Int -> Int -> Int -> Int
            test count a b c =
                let
                    ( x, ( y, z ) ) =
                        step count { zeta = a, alpha = b, mid = c }
                in
                x * 19 + y * 23 - z * 29

            step remaining state =
                if remaining <= 0 then
                    ( state.zeta, ( state.alpha, state.mid ) )
                else
                    step (remaining - 1)
                        { zeta = state.mid + 1
                        , alpha = state.zeta - 2
                        , mid = state.alpha + 3
                        }
            """,
            """
            test : Int -> Int -> Int -> Int -> Int
            test count a b c =
                let
                    ( x, y, z ) =
                        step count ( b, c, a )
                in
                x * 19 + y * 23 - z * 29

            step remaining ( alpha, mid, zeta ) =
                if remaining <= 0 then
                    ( zeta, alpha, mid )
                else
                    step (remaining - 1) ( zeta - 2, alpha + 3, mid + 1 )
            """);

    [Fact]
    public void Non_Tail_Recursion_with_Result() =>
        AssertSymmetry(
            1,
            flatResult: true,
            """
            test : List Int -> Int
            test values =
                let
                    ( x, ( y, z ) ) =
                        summarize values
                in
                x * 19 + y * 23 - z * 29

            summarize values =
                case values of
                    [] ->
                        ( 2, ( 3, 5 ) )

                    value :: rest ->
                        let
                            ( x, ( y, z ) ) =
                                summarize rest
                        in
                        ( x + value, ( y - value, z + value * value ) )
            """,
            """
            test : List Int -> Int
            test values =
                let
                    ( x, y, z ) =
                        summarize values
                in
                x * 19 + y * 23 - z * 29

            summarize values =
                case values of
                    [] ->
                        ( 2, 3, 5 )

                    value :: rest ->
                        let
                            ( x, y, z ) =
                                summarize rest
                        in
                        ( x + value, y - value, z + value * value )
            """);

    [Fact]
    public void Mutual_Recursion_with_Result() =>
        AssertSymmetry(
            3,
            flatResult: true,
            """
            test : Int -> Int -> Int -> Int
            test count a b =
                let
                    result =
                        descend count a b
                in
                result.zeta * 19 + result.alpha * 23 - result.mid * 29

            descend remaining x y =
                if remaining <= 0 then
                    { zeta = x + 1, alpha = y, mid = x - y }
                else
                    ascend (remaining - 1) (y + 2) x

            ascend remaining x y =
                if remaining <= 0 then
                    { mid = x + y, zeta = x, alpha = y - 3 }
                else
                    descend (remaining - 1) y (x - 5)
            """,
            """
            test : Int -> Int -> Int -> Int
            test count a b =
                let
                    ( x, y, z ) =
                        descend count a b
                in
                z * 19 + x * 23 - y * 29

            descend remaining x y =
                if remaining <= 0 then
                    ( y, x - y, x + 1 )
                else
                    ascend (remaining - 1) (y + 2) x

            ascend remaining x y =
                if remaining <= 0 then
                    ( y - 3, x + y, x )
                else
                    descend (remaining - 1) y (x - 5)
            """);

    [Fact]
    public void Exporting_a_helper_keeps_both_calling_conventions()
    {
        const string source =
            """
            test a b c =
                compute { third = c, first = a, second = b }

            compute record =
                record.first * record.second + record.third
            """;

        var both = CompileModule(source, null, null, "test", "compute");

        both["test"].Should().Be(Compile(source));
        both["compute"].Should().Be(CompileModule(source, null, null, "compute")["compute"]);

        var cache = new PineVMParseCache();

        var canonical =
            FunctionRecord.ParseFunctionRecordTagged(both["compute"], cache)
            .Extract(error => throw new InvalidOperationException(error));

        canonical.ParameterCount.Should().Be(1);

        var root =
            FunctionRecord.ParseFunctionRecordTagged(both["test"], cache)
            .Extract(error => throw new InvalidOperationException(error));

        Expression.EnumerateSelfAndDescendants(root.InnerFunction).OfType<Expression.Eval>()
            .Should().Contain(
            call => call.Environment is Expression.List && ((Expression.List)call.Environment).Items.Count == 4);
    }

    [Fact]
    public void Another_record_shape_cannot_displace_the_private_instance()
    {
        const string source =
            """
            test a b =
                combine { y = b, x = a }

            other a b c =
                combine { x = a, y = b, extra = c }

            combine record =
                record.x * record.y
            """;

        var both = CompileModule(source, null, null, "test", "other", "combine");
        both["test"].Should().Be(Compile(source));
        both["other"].Should().Be(CompileModule(source, null, null, "other")["other"]);
    }

    [Fact]
    public void Passing_the_whole_record_preserves_the_canonical_result()
    {
        const string source =
            """
            test a b =
                produce b a

            produce a b =
                if a < b then
                    { y = b - 3, x = a + 7 }
                else
                    { x = b + 13, y = a - 17 }
            """;

        var both = CompileModule(source, null, null, "test", "produce");
        var cache = new PineVMParseCache();

        var callee =
            FunctionRecord.ParseFunctionRecordTagged(both["produce"], cache)
            .Extract(error => throw new InvalidOperationException(error)).InnerFunction;

        var root =
            FunctionRecord.ParseFunctionRecordTagged(both["test"], cache)
            .Extract(error => throw new InvalidOperationException(error)).InnerFunction;

        var call = Expression.EnumerateSelfAndDescendants(root).OfType<Expression.Eval>().Single();
        var encoded = (Expression.Litral)call.Encoded;

        cache.ParseExpression(encoded.Value).Extract(error => throw new InvalidOperationException(error))
            .Should().Be(callee);
    }
}
