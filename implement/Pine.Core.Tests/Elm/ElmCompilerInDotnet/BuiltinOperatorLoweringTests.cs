using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.Elm.Syntax;
using Pine.Core.Elm.Syntax.Abstract;
using Pine.Core.Tests.Elm.ElmCompilerInDotnet.Inlining;
using System;
using System.Linq;
using Xunit;

using Stil4mElmSyntax = Pine.Core.Elm.Syntax.Compatibility.Stil4mElmSyntax7;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet;

public class BuiltinOperatorLoweringTests
{
    private const string DictTypeModule =
        """
        module Dict exposing (Dict)

        type NColor = Red | Black

        type Dict key value
            = RBNode_elm_builtin NColor key value (Dict key value) (Dict key value)
            | RBEmpty_elm_builtin
        """;

    [Fact]
    public void Rewrites_only_selected_functions()
    {
        var parsed =
            ElmSyntaxParser.ParseModuleText(
                """
                module Test exposing (..)

                add : Int -> Int -> Int
                add left right = left + right

                sub : Int -> Int -> Int
                sub left right = left - right
                """).Extract(error => throw new Exception("Failed parsing: " + error));

        var canonicalized =
            Canonicalization.CanonicalizeOrThrow([parsed])
            .Extract(error => throw new Exception("Failed canonicalization: " + error))
            .Single().Value.Extract(error => throw new Exception("Module has errors: " + error));

        var declarations =
            ElmCompiler.FlattenModulesToDeclarationDictionary(
                [ConvertFromConcrete.FromFile(canonicalized)]);

        var selected = DeclQualifiedName.FromString("Test.add");
        var unselected = DeclQualifiedName.FromString("Test.sub");

        var lowered =
            BuiltinOperatorLowering.Apply(
                declarations,
                new(LowerBuiltinOperators: true, LowerElmCoreBasics: false),
                selectedFunctions: new System.Collections.Generic.HashSet<DeclQualifiedName> { selected })
            .Extract(error => throw new Exception("Failed lowering: " + error));

        lowered[selected].Should().NotBe(declarations[selected]);
        lowered[unselected].Should().BeSameAs(declarations[unselected]);
    }

    [Fact]
    public void Lowers_int_add_operator_application()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                add : Int -> Int -> Int
                add left right =
                    left + right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.add : Int -> Int -> Int
            Test.add left right =
                Pine_builtin.int_add
                    [ left, right ]
            """.Trim());
    }

    [Fact]
    public void Lowers_int_sub_operator_application()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                sub : Int -> Int -> Int
                sub left right =
                    left - right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.sub : Int -> Int -> Int
            Test.sub left right =
                Pine_builtin.int_add
                    [ left
                    , Pine_builtin.int_mul
                        [ -1, right ]
                    ]
            """.Trim());
    }

    [Fact]
    public void Lowers_int_mul_operator_application()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                mul : Int -> Int -> Int
                mul left right =
                    left * right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.mul : Int -> Int -> Int
            Test.mul left right =
                Pine_builtin.int_mul
                    [ left, right ]
            """.Trim());
    }

    [Fact]
    public void Keeps_float_multiplication_after_toFloat_generic()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                searchRatio : Int -> Float -> Float
                searchRatio denominator value =
                    toFloat denominator * value
                """);

        var rendered = RenderCanonicalized(loweredModule);

        rendered.Should().Contain("Basics.mul");
        rendered.Should().NotContain("Pine_builtin.int_mul");
    }

    [Fact]
    public void Lowers_string_append_operator_application()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                append : String -> String -> String
                append left right =
                    left ++ right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.append : String -> String -> String
            Test.append left right =
                String.String
                    (Pine_builtin.concat
                        [ Pine_builtin.head
                            (Pine_builtin.skip
                                [ 2, left ]
                            )
                        , Pine_builtin.head
                            (Pine_builtin.skip
                                [ 2, right ]
                            )
                        ]
                    )
            """.Trim());
    }

    [Fact]
    public void Lowers_list_append_operator_application()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                append : List Int -> List Int -> List Int
                append left right =
                    left ++ right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.append : List.List Int -> List.List Int -> List.List Int
            Test.append left right =
                Pine_builtin.concat
                    [ left, right ]
            """.Trim());
    }

    [Fact]
    public void Lowers_append_from_type_inferred_from_string_literal()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                appendSuffix value =
                    value ++ "!"
                """);

        var rendered = RenderCanonicalized(loweredModule);

        rendered.Should().Be(
            """
            Test.appendSuffix value =
                String.String
                    (Pine_builtin.concat
                        [ Pine_builtin.head
                            (Pine_builtin.skip
                                [ 2, value ]
                            )
                        , Pine_builtin.head
                            (Pine_builtin.skip
                                [ 2, "!" ]
                            )
                        ]
                    )
            """.Trim());
    }

    [Fact]
    public void Keeps_generic_append_when_operands_could_be_strings_or_lists()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                append left right =
                    left ++ right
                """);

        var rendered = RenderCanonicalized(loweredModule);

        rendered.Should().Be(
            """
            Test.append left right =
                Basics.append
                    left
                    right
            """.Trim());
    }

    [Fact]
    public void Lowers_eq_operator_application_for_Int_arguments()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                eqInt : Int -> Int -> Bool
                eqInt left right =
                    left == right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.eqInt : Int -> Int -> Bool
            Test.eqInt left right =
                Pine_builtin.equal
                    [ left, right ]
            """.Trim());
    }

    [Fact]
    public void Lowers_eq_operator_application_for_String_arguments()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                eqString : String -> String -> Bool
                eqString left right =
                    left == right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.eqString : String -> String -> Bool
            Test.eqString left right =
                Pine_builtin.equal
                    [ left, right ]
            """.Trim());
    }

    [Fact]
    public void Lowers_Basics_eq_application_for_String_arguments()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                eqString : String -> String -> Bool
                eqString left right =
                    Basics.eq left right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.eqString : String -> String -> Bool
            Test.eqString left right =
                Pine_builtin.equal
                    [ left, right ]
            """.Trim());
    }

    [Fact]
    public void Lowers_Basics_eq_application_for_let_bound_Int_from_function_result()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                charOrEnd : Int -> String -> Int
                charOrEnd offset stringBytes =
                    offset


                isSentinel : Int -> String -> Bool
                isSentinel sOffsetBytes sSrcBytes =
                    let
                        sOffsetBytesInt : Int
                        sOffsetBytesInt =
                            sOffsetBytes

                        newOffset : Int
                        newOffset =
                            charOrEnd sOffsetBytesInt sSrcBytes
                    in
                    if Basics.eq newOffset -1 then
                        True

                    else if Basics.eq newOffset -2 then
                        False

                    else
                        True
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.charOrEnd : Int -> String -> Int
            Test.charOrEnd offset stringBytes =
                offset


            Test.isSentinel : Int -> String -> Bool
            Test.isSentinel sOffsetBytes sSrcBytes =
                let
                    sOffsetBytesInt : Int
                    sOffsetBytesInt =
                        sOffsetBytes

                    newOffset : Int
                    newOffset =
                        Test.charOrEnd
                            sOffsetBytesInt
                            sSrcBytes
                in
                if
                    Pine_builtin.equal
                        [ newOffset, -1 ]
                then
                    Basics.True

                else if
                    Pine_builtin.equal
                        [ newOffset, -2 ]
                then
                    Basics.False

                else
                    Basics.True
            """.Trim());
    }

    [Fact]
    public void Lowers_Basics_add_and_sub_inside_lambda_from_expected_parameter_types()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                mapNode : (Int -> Int -> Int -> Int -> ( Int, Int )) -> ( Int, Int )
                mapNode nodeBuilder =
                    nodeBuilder 11 13 17 19


                buildBounds : ( Int, Int )
                buildBounds =
                    mapNode
                        (\startRow startColumn endRow endColumn ->
                            ( Basics.sub startColumn 1
                            , Basics.add endColumn 1
                            )
                        )
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.buildBounds : ( Int, Int )
            Test.buildBounds =
                Test.mapNode
                    (\startRow startColumn endRow endColumn ->
                        ( Pine_builtin.int_add
                            [ startColumn
                            , Pine_builtin.int_mul
                                [ -1, 1 ]
                            ]
                        , Pine_builtin.int_add
                            [ endColumn, 1 ]
                        )
                    )


            Test.mapNode : (Int -> Int -> Int -> Int -> ( Int, Int )) -> ( Int, Int )
            Test.mapNode nodeBuilder =
                nodeBuilder
                    11
                    13
                    17
                    19
            """.Trim());
    }

    [Fact]
    public void Lowers_nested_arithmetic_using_int_from_function_result_tuple_destructuring()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                type RunEnd
                    = EndOfInput


                findRunEnd : String -> Int -> ( Int, RunEnd )
                findRunEnd source offset =
                    ( offset, EndOfInput )


                advanceColumn : String -> Int -> Int -> Int
                advanceColumn source offset column =
                    let
                        ( runEndOffset, _ ) =
                            findRunEnd source offset

                        columnAfterRun =
                            column + (runEndOffset - offset)
                    in
                    columnAfterRun + 2
                """);

        var rendered = RenderCanonicalized(loweredModule);

        rendered.Should().Be(
            """
            type Test.RunEnd
                = EndOfInput


            Test.advanceColumn : String -> Int -> Int -> Int
            Test.advanceColumn source offset column =
                let
                    ( runEndOffset, _ ) =
                        Test.findRunEnd
                            source
                            offset

                    columnAfterRun =
                        Pine_builtin.int_add
                            [ column
                            , Pine_builtin.int_add
                                [ runEndOffset
                                , Pine_builtin.int_mul
                                    [ -1, offset ]
                                ]
                            ]
                in
                Pine_builtin.int_add
                    [ columnAfterRun, 2 ]


            Test.findRunEnd : String -> Int -> ( Int, Test.RunEnd )
            Test.findRunEnd source offset =
                ( offset, Test.EndOfInput )
            """.Trim());
    }

    [Fact]
    public void Lowers_integer_comparison_through_let_bound_record_projection()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)

                type alias Location =
                    { column : Int }

                type alias Range =
                    { end : Location }

                afterEnd : Location -> Range -> Bool
                afterEnd location range =
                    let
                        end = range.end
                    in
                    location.column > end.column
                """);

        var rendered = RenderCanonicalized(loweredModule);
        rendered.Should().Contain("Pine_builtin.head").And.Contain("Pine_builtin.int_add");
        rendered.Should().NotContain("Basics.gt");
    }

    [Fact]
    public void Lowers_int_le_operator_application()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                isLe : Int -> Int -> Bool
                isLe left right =
                    left <= right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.isLe : Int -> Int -> Bool
            Test.isLe left right =
                Pine_builtin.head
                    (Pine_builtin.int_add
                        [ Pine_builtin.int_mul
                            [ left, -1 ]
                        , right
                        ]
                    )
            """.Trim());
    }

    [Fact]
    public void Lowers_int_ge_operator_application()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                isGe : Int -> Int -> Bool
                isGe left right =
                    left >= right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.isGe : Int -> Int -> Bool
            Test.isGe left right =
                Pine_builtin.head
                    (Pine_builtin.int_add
                        [ Pine_builtin.int_mul
                            [ right, -1 ]
                        , left
                        ]
                    )
            """.Trim());
    }

    [Fact]
    public void Lowers_int_lt_operator_application()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                isLt : Int -> Int -> Bool
                isLt left right =
                    left < right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.isLt : Int -> Int -> Bool
            Test.isLt left right =
                Pine_builtin.head
                    (Pine_builtin.int_add
                        [ Pine_builtin.int_mul
                            [ left, -1 ]
                        , right
                        , -1
                        ]
                    )
            """.Trim());
    }

    [Fact]
    public void Lowers_int_lt_with_literal_left_operand()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                isLtLiteralLeft : Int -> Bool
                isLtLiteralLeft right =
                    3 < right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.isLtLiteralLeft : Int -> Bool
            Test.isLtLiteralLeft right =
                Pine_builtin.head
                    (Pine_builtin.int_add
                        [ Pine_builtin.int_mul
                            [ 3, -1 ]
                        , right
                        , -1
                        ]
                    )
            """.Trim());
    }

    [Fact]
    public void Lowers_int_lt_with_literal_right_operand()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                isLtLiteralRight : Int -> Bool
                isLtLiteralRight left =
                    left < 5
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.isLtLiteralRight : Int -> Bool
            Test.isLtLiteralRight left =
                Pine_builtin.head
                    (Pine_builtin.int_add
                        [ Pine_builtin.int_mul
                            [ left, -1 ]
                        , 5
                        , -1
                        ]
                    )
            """.Trim());
    }

    [Fact]
    public void Lowers_int_gt_operator_application()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                isGt : Int -> Int -> Bool
                isGt left right =
                    left > right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.isGt : Int -> Int -> Bool
            Test.isGt left right =
                Pine_builtin.head
                    (Pine_builtin.int_add
                        [ Pine_builtin.int_mul
                            [ right, -1 ]
                        , left
                        , -1
                        ]
                    )
            """.Trim());
    }

    [Fact]
    public void Lowers_int_gt_with_literal_left_operand()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                isGtLiteralLeft : Int -> Bool
                isGtLiteralLeft right =
                    5 > right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.isGtLiteralLeft : Int -> Bool
            Test.isGtLiteralLeft right =
                Pine_builtin.head
                    (Pine_builtin.int_add
                        [ Pine_builtin.int_mul
                            [ right, -1 ]
                        , 5
                        , -1
                        ]
                    )
            """.Trim());
    }

    [Fact]
    public void Lowers_int_gt_with_literal_right_operand()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                isGtLiteralRight : Int -> Bool
                isGtLiteralRight left =
                    left > 3
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.isGtLiteralRight : Int -> Bool
            Test.isGtLiteralRight left =
                Pine_builtin.head
                    (Pine_builtin.int_add
                        [ Pine_builtin.int_mul
                            [ 3, -1 ]
                        , left
                        , -1
                        ]
                    )
            """.Trim());
    }

    [Fact]
    public void Lowers_chained_int_le_with_short_circuiting()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                isChainedLe : Int -> Int -> Int -> Bool
                isChainedLe alfa beta gamma =
                    alfa <= beta && beta <= gamma
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.isChainedLe : Int -> Int -> Int -> Bool
            Test.isChainedLe alfa beta gamma =
                if
                    Pine_builtin.head
                        (Pine_builtin.int_add
                            [ Pine_builtin.int_mul
                                [ alfa, -1 ]
                            , beta
                            ]
                        )
                then
                    Pine_builtin.head
                        (Pine_builtin.int_add
                            [ Pine_builtin.int_mul
                                [ beta, -1 ]
                            , gamma
                            ]
                        )

                else
                    Basics.False
            """.Trim());
    }

    [Fact]
    public void Lowers_chained_int_lt_with_short_circuiting()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                isChainedLt : Int -> Int -> Int -> Bool
                isChainedLt alfa beta gamma =
                    alfa < beta && beta < gamma
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.isChainedLt : Int -> Int -> Int -> Bool
            Test.isChainedLt alfa beta gamma =
                if
                    Pine_builtin.head
                        (Pine_builtin.int_add
                            [ Pine_builtin.int_mul
                                [ alfa, -1 ]
                            , beta
                            , -1
                            ]
                        )
                then
                    Pine_builtin.head
                        (Pine_builtin.int_add
                            [ Pine_builtin.int_mul
                                [ beta, -1 ]
                            , gamma
                            , -1
                            ]
                        )

                else
                    Basics.False
            """.Trim());
    }

    [Fact]
    public void Lowers_eq_operator_application_for_Char_arguments()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                eqChar : Char -> Char -> Bool
                eqChar left right =
                    left == right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.eqChar : Char -> Char -> Bool
            Test.eqChar left right =
                Pine_builtin.equal
                    [ left, right ]
            """.Trim());
    }

    [Fact]
    public void Lowers_eq_operator_application_for_Bool_arguments()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                eqBool : Bool -> Bool -> Bool
                eqBool left right =
                    left == right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.eqBool : Bool -> Bool -> Bool
            Test.eqBool left right =
                Pine_builtin.equal
                    [ left, right ]
            """.Trim());
    }

    [Fact]
    public void Does_not_lower_eq_for_number_inferred_from_literal()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                isZero value =
                    value == 0
                """);

        var rendered = RenderCanonicalized(loweredModule);

        rendered.Should().NotContain("Pine_builtin.equal");
        rendered.Should().Contain("Basics.eq");
    }

    [Fact]
    public void Does_not_lower_eq_for_record_containing_Float()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                eqRecord : { value : Float } -> { value : Float } -> Bool
                eqRecord left right =
                    left == right
                """);

        var rendered = RenderCanonicalized(loweredModule);

        rendered.Should().NotContain("Pine_builtin.equal");
        rendered.Should().Contain("Basics.eq");
    }

    [Fact]
    public void Lowers_eq_for_closed_record_without_Dict_or_Set()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                eqRecord : { name : String } -> { name : String } -> Bool
                eqRecord left right =
                    left == right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.eqRecord : { name : String } -> { name : String } -> Bool
            Test.eqRecord left right =
                Pine_builtin.equal
                    [ left, right ]
            """.Trim());
    }

    [Fact]
    public void Lowers_eq_for_inferred_choice_type_constructor()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                type Direction
                    = Left
                    | Right


                isLeft direction =
                    direction == Left
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            type Test.Direction
                = Left
                | Right


            Test.isLeft direction =
                Pine_builtin.equal
                    [ direction, Test.Left ]
            """.Trim());
    }

    [Fact]
    public void Lowers_eq_for_user_defined_choice_field_reached_through_imported_record_alias()
    {
        var loweredModule =
            LowerOperators(
                """
                module Model exposing (ExposedType, Optional(..), Range)


                type alias Range =
                    { start : Int
                    , end : Int
                    }


                type Optional a
                    = Present a
                    | Absent


                type alias ExposedType =
                    { open : Optional Range }
                """,
                """
                module Test exposing (..)

                import Model as ConcreteExposing


                isSameOpen : ConcreteExposing.ExposedType -> ConcreteExposing.Optional ConcreteExposing.Range -> Bool
                isSameOpen exposedType expected =
                    exposedType.open == expected
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.isSameOpen : Model.ExposedType -> Model.Optional Model.Range -> Bool
            Test.isSameOpen exposedType expected =
                Pine_builtin.equal
                    [ exposedType.open, expected ]
            """.Trim());
    }

    [Fact]
    public void Lowers_eq_when_user_defined_payload_free_tag_proves_value_contains_no_Dict_or_Set()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                type Optional a
                    = Present a
                    | Absent


                isAbsent value =
                    value == Absent
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            type Test.Optional a
                = Present a
                | Absent


            Test.isAbsent value =
                Pine_builtin.equal
                    [ value, Test.Absent ]
            """.Trim());
    }

    [Fact]
    public void Does_not_lower_eq_for_user_defined_choice_containing_Dict()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)

                import Dict exposing (Dict)


                type Optional a
                    = Present a
                    | Absent


                equal : Optional d -> Optional d -> Bool
                equal left right =
                    left == right
                """);

        var rendered = RenderCanonicalized(loweredModule);

        rendered.Trim().Should().Be(
            """
            type Test.Optional a
                = Present a
                | Absent


            Test.equal : Test.Optional d -> Test.Optional d -> Bool
            Test.equal left right =
                Basics.eq
                    left
                    right

            """.Trim());
    }

    [Fact]
    public void Does_not_lower_eq_for_recursive_choice_with_differently_instantiated_Dict_payload()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)

                import Dict exposing (Dict)


                type Recursive a
                    = More (Recursive (Dict Int a))
                    | End


                equal : Recursive Int -> Recursive Int -> Bool
                equal left right =
                    left == right
                """,
                DictTypeModule);

        var rendered = RenderCanonicalized(loweredModule);

        rendered.Should().NotContain("Pine_builtin.equal");
        rendered.Should().Contain("Basics.eq");
    }

    [Fact]
    public void Lowers_eq_for_recursive_user_defined_choice_with_safe_payload()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                type Recursive a
                    = More a (Recursive a)
                    | End


                equal : Recursive Int -> Recursive Int -> Bool
                equal left right =
                    left == right
                """);

        RenderCanonicalized(loweredModule).Should().Contain("Pine_builtin.equal");
    }

    [Fact]
    public void Choice_type_arguments_follow_declared_parameter_order()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)

                import Dict exposing (Dict)


                type OnlySecond ignored payload
                    = OnlySecond payload


                equal : OnlySecond (Dict Int Int) Int -> OnlySecond (Dict Int Int) Int -> Bool
                equal left right =
                    left == right
                """,
                DictTypeModule);

        RenderCanonicalized(loweredModule).Should().Contain("Pine_builtin.equal");
    }

    // ============================================================
    // Lowering of `/=` / `Basics.neq` to a negated `Pine_builtin.equal`
    // expressed as `if Pine_builtin.equal [ a, b ] then Basics.False else Basics.True`.
    //
    // This mirrors the `Basics.eq` / `==` lowering above, which is
    // gated on the same primitive-equality type check
    // (`ProvesPrimitiveEqualityBuiltin`). Production code paths
    // exercising the `Char` form include
    // `Elm.Parser.Comments.multiLineCommentNoCheck__lifted__lambda1/2`
    // and `Elm.Parser.Tokens.skipWhile*Help__specialized__2`, all of
    // which compare a parsed character against a `Char` literal via
    // `c /= '\n'` (or similar).
    // ============================================================

    [Fact]
    public void Lowers_neq_operator_application_for_Char_arguments()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                neqChar : Char -> Char -> Bool
                neqChar left right =
                    left /= right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.neqChar : Char -> Char -> Bool
            Test.neqChar left right =
                if
                    Pine_builtin.equal
                        [ left, right ]
                then
                    Basics.False

                else
                    Basics.True
            """.Trim());
    }

    [Fact]
    public void Lowers_neq_operator_application_for_Int_arguments()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                neqInt : Int -> Int -> Bool
                neqInt left right =
                    left /= right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.neqInt : Int -> Int -> Bool
            Test.neqInt left right =
                if
                    Pine_builtin.equal
                        [ left, right ]
                then
                    Basics.False

                else
                    Basics.True
            """.Trim());
    }

    [Fact]
    public void Lowers_Basics_neq_application_for_String_arguments()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                neqString : String -> String -> Bool
                neqString left right =
                    Basics.neq left right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.neqString : String -> String -> Bool
            Test.neqString left right =
                if
                    Pine_builtin.equal
                        [ left, right ]
                then
                    Basics.False

                else
                    Basics.True
            """.Trim());
    }

    [Fact]
    public void Does_not_lower_neq_for_unknown_type()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                neqGeneric : a -> a -> Bool
                neqGeneric left right =
                    left /= right
                """);

        // Should NOT be lowered because type variable 'a' could contain Dict/Set.
        var rendered = RenderCanonicalized(loweredModule);
        rendered.Should().NotContain("Pine_builtin.equal");
    }

    [Fact]
    public void Lowers_eq_operator_application_for_tuple_of_Int()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                eqTuple : ( Int, Int ) -> ( Int, Int ) -> Bool
                eqTuple left right =
                    left == right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.eqTuple : ( Int, Int ) -> ( Int, Int ) -> Bool
            Test.eqTuple left right =
                Pine_builtin.equal
                    [ left, right ]
            """.Trim());
    }

    [Fact]
    public void Lowers_eq_operator_application_for_nested_tuple_in_tuple()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                eqNestedTuple : ( ( Int, String ), ( Bool, Char ) ) -> ( ( Int, String ), ( Bool, Char ) ) -> Bool
                eqNestedTuple left right =
                    left == right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.eqNestedTuple : ( ( Int, String ), ( Bool, Char ) ) -> ( ( Int, String ), ( Bool, Char ) ) -> Bool
            Test.eqNestedTuple left right =
                Pine_builtin.equal
                    [ left, right ]
            """.Trim());
    }

    [Fact]
    public void Lowers_eq_operator_application_for_List_of_Int()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                eqListInt : List Int -> List Int -> Bool
                eqListInt left right =
                    left == right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.eqListInt : List.List Int -> List.List Int -> Bool
            Test.eqListInt left right =
                Pine_builtin.equal
                    [ left, right ]
            """.Trim());
    }

    [Fact]
    public void Lowers_eq_operator_application_for_choice_type_with_primitive_args()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                type Shape
                    = Circle Int
                    | Rectangle Int Int
                    | Empty


                eqShape : Shape -> Shape -> Bool
                eqShape left right =
                    left == right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            type Test.Shape
                = Circle Int
                | Rectangle Int Int
                | Empty


            Test.eqShape : Test.Shape -> Test.Shape -> Bool
            Test.eqShape left right =
                Pine_builtin.equal
                    [ left, right ]
            """.Trim());
    }

    [Fact]
    public void Does_not_lower_eq_operator_application_for_choice_type_with_Float_arg()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                type NumericSyntax
                    = Floatable Float


                eqNumericSyntax : NumericSyntax -> NumericSyntax -> Bool
                eqNumericSyntax left right =
                    left == right
                """);

        var rendered = RenderCanonicalized(loweredModule);

        rendered.Should().NotContain("Pine_builtin.equal");
        rendered.Should().Contain("Basics.eq");
    }

    [Fact]
    public void Does_not_lower_eq_for_unknown_type()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                eqGeneric : a -> a -> Bool
                eqGeneric left right =
                    left == right
                """);

        // Should NOT be lowered because type variable 'a' could contain Dict/Set
        var rendered = RenderCanonicalized(loweredModule);
        rendered.Should().NotContain("Pine_builtin.equal");
    }

    [Fact]
    public void Does_not_lower_eq_for_List_of_unknown_type()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                eqListGeneric : List a -> List a -> Bool
                eqListGeneric left right =
                    left == right
                """);

        // Should NOT be lowered because list element type 'a' could contain Dict/Set
        var rendered = RenderCanonicalized(loweredModule);
        rendered.Should().NotContain("Pine_builtin.equal");
    }

    // ============================================================
    // Lowering of `&&` / `||` / `Basics.and` / `Basics.or` to
    // short-circuiting `if-then-else` expressions.
    //
    // In Elm:
    //   `a && b`  ≡  `if a then b else False`
    //   `a || b`  ≡  `if a then True else b`
    //
    // Lowering them to `if-then-else` makes the short-circuiting evaluation
    // semantics explicit at the syntax level, removes a redundant builtin
    // dispatch, and gives downstream stages a single canonical form to
    // optimize (e.g. constant folding when the condition reduces to a literal
    // Bool).
    // ============================================================

    [Fact]
    public void Lowers_bool_and_operator_to_if_then_else()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                andBool : Bool -> Bool -> Bool
                andBool left right =
                    left && right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.andBool : Bool -> Bool -> Bool
            Test.andBool left right =
                if left then
                    right

                else
                    Basics.False
            """.Trim());
    }

    [Fact]
    public void Lowers_Basics_and_application_to_if_then_else()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                andBool : Bool -> Bool -> Bool
                andBool left right =
                    Basics.and left right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.andBool : Bool -> Bool -> Bool
            Test.andBool left right =
                if left then
                    right

                else
                    Basics.False
            """.Trim());
    }

    [Fact]
    public void Lowers_bool_or_operator_to_if_then_else()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                orBool : Bool -> Bool -> Bool
                orBool left right =
                    left || right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.orBool : Bool -> Bool -> Bool
            Test.orBool left right =
                if left then
                    Basics.True

                else
                    right
            """.Trim());
    }

    [Fact]
    public void Lowers_Basics_or_application_to_if_then_else()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                orBool : Bool -> Bool -> Bool
                orBool left right =
                    Basics.or left right
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.orBool : Bool -> Bool -> Bool
            Test.orBool left right =
                if left then
                    Basics.True

                else
                    right
            """.Trim());
    }

    [Fact]
    public void Lowers_forward_pipe_to_application()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                apply value =
                    value |> Other.apply
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.apply value =
                Other.apply
                    value
            """.Trim());
    }

    [Fact]
    public void Lowers_backward_pipe_to_application()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                apply value =
                    Other.apply <| value
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.apply value =
                Other.apply
                    value
            """.Trim());
    }

    [Fact]
    public void Lowers_forward_pipe_into_partially_applied_function()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                combine first second third =
                    first


                apply first second third =
                    third |> combine first second
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.apply first second third =
                Test.combine
                    first
                    second
                    third


            Test.combine first second third =
                first
            """.Trim());
    }

    [Fact]
    public void Lowers_nested_forward_pipeline()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                first value =
                    value


                second prefix value =
                    value


                apply prefix value =
                    value
                        |> first
                        |> second prefix
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.apply prefix value =
                Test.second
                    prefix
                    (Test.first
                        value
                    )


            Test.first value =
                value


            Test.second prefix value =
                value
            """.Trim());
    }

    [Fact]
    public void Lowers_builtin_operator_exposed_by_pipeline_lowering()
    {
        var loweredModule =
            LowerOperators(
                """
                module Test exposing (..)


                addOne : Int -> Int
                addOne value =
                    value |> (+) 1
                """);

        RenderCanonicalized(loweredModule).Should().Be(
            """
            Test.addOne : Int -> Int
            Test.addOne value =
                Pine_builtin.int_add
                    [ 1, value ]
            """.Trim());
    }

    private static Stil4mElmSyntax.File LowerOperators(params string[] moduleTexts)
    {
        var parsedModules =
            moduleTexts
            .Select(
                moduleText =>
                ElmSyntaxParser.ParseModuleText(moduleText)
                .Extract(err => throw new Exception("Failed parsing: " + err)))
            .ToList();

        var parsedModulesAbstract =
            parsedModules
            .Select(Stil4mElmSyntax.FromFullSyntaxModel.Convert)
            .ToList();

        var canonicalizedModules =
            Canonicalization.CanonicalizeOrThrow(parsedModules)
            .Extract(err => throw new Exception("Failed canonicalization: " + err));

        var orderedCanonicalizedModules =
            parsedModulesAbstract
            .Select(
                module =>
                canonicalizedModules[Stil4mElmSyntax.Module.GetModuleName(module.ModuleDefinition.Value).Value]
                .Extract(err => throw new Exception("Module has errors: " + err)))
            .ToList();

        var orderedCanonicalizedModulesAbstract =
            orderedCanonicalizedModules
            .Select(ConvertFromConcrete.FromFile)
            .ToList();

        var flatDecls = ElmCompiler.FlattenModulesToDeclarationDictionary(orderedCanonicalizedModulesAbstract);

        var loweredDecls =
            BuiltinOperatorLowering.Apply(flatDecls)
            .Extract(err => throw new Exception("Failed builtin operator lowering: " + err));

        var moduleAbstract =
            orderedCanonicalizedModulesAbstract
            .Single(
                m =>
                Module.GetModuleName(m.ModuleDefinition).SequenceEqual(["Test"]))
            with
            {
                Declarations =
                [
                .. loweredDecls
                .Where(entry => entry.Key.Namespaces.SequenceEqual(["Test"]))
                .OrderBy(entry => entry.Key).Select(entry => entry.Value)
                ]
            };

        return
            Stil4mElmSyntax.FromFullSyntaxModel.Convert(
                ConvertToConcrete.FromFile(moduleAbstract));
    }

    private static string RenderCanonicalized(Stil4mElmSyntax.File module) =>
        InliningTestHelper.RenderModuleForSnapshotTests(module).Trim();
}
