using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.PineLanguage;
using Pine.Core.Tests.Elm.ElmCompilerTests;
using System;
using System.Linq;
using Xunit;

using Retained = Pine.Core.Runtime.InternalExpression;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet.Symmetry;

public class MembershipTests
{
    private const string Tail =
        """
        contains : a -> List a -> Bool
        contains needle values =
            case values of
                [] ->
                    False

                candidate :: remaining ->
                    if needle == candidate then
                        True
                    else
                        contains needle remaining
        """;

    private const string TailReversed =
        """
        seek : a -> List a -> Bool
        seek value candidates =
            case candidates of
                one :: rest ->
                    if one == value then
                        True
                    else
                        seek value rest

                [] ->
                    False
        """;

    private const string Indexed =
        """
        contains : a -> List a -> Bool
        contains item list =
            searchFrom 0 item list

        searchFrom : Int -> a -> List a -> Bool
        searchFrom index item list =
            if Pine_builtin.head (Pine_builtin.int_add [ Pine_builtin.int_mul [ index, -1 ], Pine_builtin.length list, -1 ]) then
                if Pine_builtin.head (Pine_builtin.skip [ index, list ]) == item then
                    True
                else
                    searchFrom (index + 1) item list
            else
                False
        """;

    private const string IndexedElmLength =
        """
        inspect : Int -> a -> List a -> Bool
        inspect index needle list =
            if index < List.length list then
                if Pine_builtin.head (Pine_builtin.skip [ index, list ]) == needle then
                    True
                else
                    inspect (index + 1) needle list
            else
                False
        """;

    private const string ClosedList = "(List.range 8 11 |> List.map ((*) 2 >> (+) 1))";

    private static Retained.RecognizedCall.EqualAny InspectMembership(PineValue function)
    {
        var record =
            FunctionRecord.ParseFunctionRecordTagged(function, new PineVMParseCache())
            .Extract(error => throw new InvalidOperationException(error));

        var body = Retained.ExpressionConversion.FromCanonical(record.InnerFunction);

        return
            Retained.Expression.EnumerateSelfAndDescendants(body)
            .Select(Retained.RecognizedCall.TryRecognize)
            .OfType<Retained.RecognizedCall.EqualAny>().Single();
    }

    [Fact]
    public void List_member_and_tail_recursion_emit_the_same_dynamic_membership()
    {
        const string Signature = "test : Int -> List Int -> Bool\ntest key keys = ";
        var member = Compile(Signature + "List.member key keys");
        var tail = Compile(Signature + "contains key keys\n\n" + Tail);
        var call = InspectMembership(member);
        call.Sequence.ReferencesEnvironment.Should().BeTrue();
        InspectMembership(tail).Should().Be(call);
    }

    [Fact]
    public void Membership_literal_emission_symmetry()
    {
        var expected =
            Compile(
                """
                test : Int -> Bool
                test item =
                    case item of
                        13 -> True
                        17 -> True
                        19 -> True
                        21 -> True
                        23 -> True
                        _ -> False
                """);

        var call = InspectMembership(expected);
        var keys = call.Sequence.Should().BeOfType<Retained.Expression.Literal>().Subject;
        keys.Value.Should().BeOfType<PineValue.ListValue>().Which.Items.Length.Should().Be(5);

        const string Values = "[ 13, 17, 19, 21, 23 ]";
        Compile("test : Int -> Bool\ntest item = contains item " + Values + "\n\n" + Tail).Should().Be(expected);
        Compile("test : Int -> Bool\ntest item = seek item " + Values + "\n\n" + TailReversed).Should().Be(expected);
        Compile("test : Int -> Bool\ntest item = List.member item " + Values).Should().Be(expected);
    }

    [Fact]
    public void Membership_closed_emission_symmetry_and_limits()
    {
        var cache = new Canonicalization.DeclarationCache();

        var expected =
            Compile(
                """
                test : Int -> Bool
                test item =
                    case item of
                        17 -> True
                        19 -> True
                        21 -> True
                        23 -> True
                        _ -> False
                """,
                cache: cache);

        var tailSource = "test : Int -> Bool\ntest item = contains item " + ClosedList + "\n\n" + Tail;
        Compile(tailSource, cache: cache).Should().Be(expected);

        Compile("test : Int -> Bool\ntest item = contains item " + ClosedList + "\n\n" + Indexed, cache: cache)
            .Should().Be(expected);

        Compile(
            "test : Int -> Bool\ntest item = inspect 0 item " + ClosedList + "\n\n" + IndexedElmLength,
            cache: cache)
            .Should().Be(expected);

        var defaults = ElmCompiler.SyntaxOptimizationConfigDefault;
        var settings = defaults.ListMembership!;

        Compile(tailSource, defaults with { ListMembership = settings with { MaxExpandedListLength = 3 } }, cache)
            .Should().NotBe(expected);

        Compile(tailSource, defaults with { ListMembership = settings with { MaxClosedEvaluationWork = 1 } }, cache)
            .Should().NotBe(expected);

        Compile(tailSource, defaults with { ListMembership = settings with { MaxSubstitutedValueSize = 4 } }, cache)
            .Should().NotBe(expected);
    }

    private static PineValue Compile(
        string source,
        ElmSyntaxOptimizationConfig? configuration = null,
        Canonicalization.DeclarationCache? cache = null)
    {
        var code = TestCase.DefaultAppWithoutPackages(["module Main exposing (test)\n\n" + source]).AsFileTree();

        var (environment, _) =
            ElmCompiler.CompileInteractiveEnvironment(
                code,
                [
                DeclQualifiedName.FromString("Main.test")
                ],
                syntaxOptimization: configuration,
                canonicalizationCache: cache)
            .Extract(error => throw new InvalidOperationException(error));

        return
            ElmInteractiveEnvironment.ParseInteractiveEnvironment(environment)
            .Extract(error => throw new InvalidOperationException(error))
            .Modules.Single().moduleContent.FunctionDeclarations["test"];
    }
}
