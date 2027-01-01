using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using Pine.Core.Testing;
using System.IO;
using System.Linq;
using Xunit;

namespace Pine.IntegrationTests.CodeAnalysis;

public class CodeAnalysisTests
{
    [Fact]
    public void Parse_Fibonacci()
    {
        var elmModuleText =
            """"
            module Test exposing (..)

            fibonacci : Int -> Int
            fibonacci n =
                if Pine_kernel.head (Pine_kernel.int_add [ Pine_kernel.int_mul [ n, -1 ], 2 ]) then
                    n

                else
                    Pine_kernel.int_add
                        [ fibonacci (Pine_kernel.int_add [ n, -2 ])
                        , fibonacci (Pine_kernel.int_add [ n, -1 ])
                        ]

            """";

        var parseCache = new PineVMParseCache();

        var (parsedEnv, staticProgram, functionMetadata) =
            CodeAnalysisTestHelper.StaticProgramFromElmModules(
                [elmModuleText],
                includeDeclaration:
                declName =>
                {
                    return declName.Namespaces.SequenceEqual(["Test"]);
                },
                parseCache);

        var wholeProgramText = StaticExpressionDisplay.RenderStaticProgram(staticProgram, functionMetadata);

        wholeProgramText.Trim().Should().Be(
            """"
            Test.fibonacci param_1 =
                if
                    Pine_kernel.head
                        (Pine_kernel.int_add
                            [ Pine_kernel.int_mul
                                [ param_1
                                , -1
                                ]
                            , 2
                            ]
                        )
                then
                    param_1

                else
                    Pine_kernel.int_add
                        [ Test.fibonacci
                            (Pine_kernel.int_add
                                [ param_1
                                , -2
                                ]
                            )
                        , Test.fibonacci
                            (Pine_kernel.int_add
                                [ param_1
                                , -1
                                ]
                            )
                        ]
            """"
            .Trim());
    }

    [Fact]
    public void Parse_Factorial()
    {
        var elmModuleText =
            """"
            module Test exposing (..)

            factorial : Int -> Int
            factorial n =
                if Pine_kernel.head (Pine_kernel.int_add [ Pine_kernel.int_mul [ n, -1 ], 1 ]) then
                    1

                else
                    Pine_kernel.int_mul
                        [ factorial (Pine_kernel.int_add [ n, -1 ])
                        , n
                        ]

            """";

        var parseCache = new PineVMParseCache();

        var (parsedEnv, staticProgram, functionMetadata) =
            CodeAnalysisTestHelper.StaticProgramFromElmModules(
                [elmModuleText],
                includeDeclaration:
                declName =>
                {
                    return declName.Namespaces.SequenceEqual(["Test"]);
                },
                parseCache);

        var wholeProgramText = StaticExpressionDisplay.RenderStaticProgram(staticProgram, functionMetadata);

        wholeProgramText.Trim().Should().Be(
            """"
            Test.factorial param_1 =
                if
                    Pine_kernel.head
                        (Pine_kernel.int_add
                            [ Pine_kernel.int_mul
                                [ param_1
                                , -1
                                ]
                            , 1
                            ]
                        )
                then
                    1

                else
                    Pine_kernel.int_mul
                        [ Test.factorial
                            (Pine_kernel.int_add
                                [ param_1
                                , -1
                                ]
                            )
                        , param_1
                        ]
            """".Trim());
    }

    [Fact]
    public void Parse_Test_dictToShuffledList()
    {
        /*
         * Use a form that us unlikely to occur also in the standard libraries,
         * to avoid code analysis picking up the name of the same function in the standard library.
         * */

        var elmModuleText =
            """"
            module Test exposing (..)

            type Dict k v
                = RBEmpty_elm_builtin
                | RBNode_elm_builtin Int k v (Dict k v) (Dict k v)


            dictToShuffledList : Dict k v -> List ( k, v )
            dictToShuffledList dict =
                case dict of
                    RBEmpty_elm_builtin ->
                        []

                    RBNode_elm_builtin _ key value left right ->
                        Pine_kernel.concat [ dictToShuffledList left, dictToShuffledList right, [ ( key, value ) ] ]
            """";

        var parseCache = new PineVMParseCache();

        var (parsedEnv, staticProgram, functionMetadata) =
            CodeAnalysisTestHelper.StaticProgramFromElmModules(
                [elmModuleText],
                includeDeclaration:
                declName =>
                {
                    return declName.Namespaces.SequenceEqual(["Test"]);
                },
                parseCache);

        var wholeProgramText = StaticExpressionDisplay.RenderStaticProgram(staticProgram, functionMetadata);

        wholeProgramText.Trim().Should().Be(
            """"
            Test.dictToShuffledList param_1_3 param_1_4 param_1_5 param_1_6 =
                if
                    Pine_kernel.equal
                        [ []
                        , Dict.empty
                        ]
                then
                    []

                else
                    Pine_kernel.concat
                        [ Test.dictToShuffledList
                            param_1_5[3]
                            param_1_5[4]
                            param_1_5[5]
                            param_1_5[6]
                        , Test.dictToShuffledList
                            param_1_6[3]
                            param_1_6[4]
                            param_1_6[5]
                            param_1_6[6]
                        , [ [ param_1_3
                            , param_1_4
                            ]
                          ]
                        ]

            """"
            .Trim());
    }

    [Fact]
    public void Parse_Test_convert0OrMore_base3()
    {
        /*
         * Use a form that us unlikely to occur also in the standard libraries,
         * to avoid code analysis picking up the name of the same function in the standard library.
         * */

        var elmModuleText =
            """"
            module Test exposing (..)

            
            convert0OrMore_base3 : Int -> Int -> Int -> ( Int, Int )
            convert0OrMore_base3 soFar offset srcBytes =
                let
                    nextChar =
                        Pine_kernel.take [ 4, Pine_kernel.skip [ offset, srcBytes ] ]
                in
                if Pine_kernel.equal [ Pine_kernel.length nextChar, 0 ] then
                    -- We ran out of characters, return what we have so far
                    ( soFar, offset )

                else
                    case nextChar of
                        '0' ->
                            convert0OrMore_base3 (soFar * 3) (offset + 4) srcBytes

                        '1' ->
                            convert0OrMore_base3 (soFar * 3 + 1) (offset + 4) srcBytes

                        '2' ->
                            convert0OrMore_base3 (soFar * 3 + 2) (offset + 4) srcBytes

                        _ ->
                            ( 0, -1 )
            """";

        var parseCache = new PineVMParseCache();

        var (parsedEnv, staticProgram, functionMetadata) =
            CodeAnalysisTestHelper.StaticProgramFromElmModules(
                [elmModuleText],
                includeDeclaration:
                declName =>
                {
                    return declName.Namespaces.SequenceEqual(["Test"]);
                },
                parseCache);

        var wholeProgramText = StaticExpressionDisplay.RenderStaticProgram(staticProgram, functionMetadata);

        wholeProgramText.Trim().Should().Be(
            """"
            Test.convert0OrMore_base3 param_1 param_2 param_3 =
                if
                    Pine_kernel.equal
                        [ Pine_kernel.length
                            (Pine_kernel.take
                                [ 4
                                , Pine_kernel.skip
                                    [ param_2
                                    , param_3
                                    ]
                                ]
                            )
                        , 0
                        ]
                then
                    [ param_1
                    , param_2
                    ]

                else if
                    Pine_kernel.equal
                        [ Pine_kernel.take
                            [ 4
                            , Pine_kernel.skip
                                [ param_2
                                , param_3
                                ]
                            ]
                        , '0'
                        ]
                then
                    Test.convert0OrMore_base3
                        (Pine_kernel.int_mul
                            [ param_1
                            , 3
                            ]
                        )
                        (Pine_kernel.int_add
                            [ param_2
                            , 4
                            ]
                        )
                        param_3

                else if
                    Pine_kernel.equal
                        [ Pine_kernel.take
                            [ 4
                            , Pine_kernel.skip
                                [ param_2
                                , param_3
                                ]
                            ]
                        , '1'
                        ]
                then
                    Test.convert0OrMore_base3
                        (Pine_kernel.int_add
                            [ Pine_kernel.int_mul
                                [ param_1
                                , 3
                                ]
                            , 1
                            ]
                        )
                        (Pine_kernel.int_add
                            [ param_2
                            , 4
                            ]
                        )
                        param_3

                else if
                    Pine_kernel.equal
                        [ Pine_kernel.take
                            [ 4
                            , Pine_kernel.skip
                                [ param_2
                                , param_3
                                ]
                            ]
                        , '2'
                        ]
                then
                    Test.convert0OrMore_base3
                        (Pine_kernel.int_add
                            [ Pine_kernel.int_mul
                                [ param_1
                                , 3
                                ]
                            , 2
                            ]
                        )
                        (Pine_kernel.int_add
                            [ param_2
                            , 4
                            ]
                        )
                        param_3

                else
                    [ 0, -1 ]
            """"
            .Trim());
    }

    [Fact]
    public void Parse_Basics_compare() =>
        AssertStaticProgram(
            """
            module Test exposing (..)

            compare a b = Basics.compare a b
            """,
            "compare");

    [Fact]
    public void Parse_Test_idiv()
    {
        /*
         * Using a modified form of idiv to avoid matching compiled value from Elm core library.
         * */

        var elmModuleText =
            """"
            module Test exposing (..)

            idiv : Int -> Int -> Int
            idiv dividend divisor =
                if Pine_kernel.equal [ divisor, 0 ] then
                    0

                else
                    let
                        ( dividendNegative, absDividend ) =
                            if Pine_kernel.equal [ Pine_kernel.take [ 1, dividend ], Pine_kernel.take [ 1, 0 ] ] then
                                ( False
                                , dividend
                                )

                            else
                                ( True
                                , Pine_kernel.int_mul [ dividend, -1 ]
                                )

                        ( divisorNegative, absDivisor ) =
                            if Pine_kernel.equal [ Pine_kernel.take [ 1, divisor ], Pine_kernel.take [ 1, 0 ] ] then
                                ( False
                                , divisor
                                )

                            else
                                ( True
                                , Pine_kernel.int_mul [ divisor, -1 ]
                                )

                        absQuotient : Int
                        absQuotient =
                            idivHelper absDividend absDivisor 0
                    in
                    if Pine_kernel.equal [ dividendNegative, divisorNegative ] then
                        absQuotient

                    else
                        Pine_kernel.int_mul [ absQuotient, -1 ]


            idivHelper : Int -> Int -> Int -> Int
            idivHelper dividend divisor quotient =
                let
                    scaledDivisor =
                        Pine_kernel.int_mul [ divisor, 17 ]
                in
                if Pine_kernel.head (Pine_kernel.int_add [ Pine_kernel.int_mul [ scaledDivisor, -1 ], dividend ]) then
                    let
                        scaledQuotient =
                            idivHelper
                                dividend
                                scaledDivisor
                                0

                        scaledQuotientSum =
                            Pine_kernel.int_mul [ scaledQuotient, 17 ]

                        remainder =
                            Pine_kernel.int_add
                                [ dividend
                                , Pine_kernel.int_mul [ scaledQuotient, scaledDivisor, -1 ]
                                ]

                        remainderQuotient =
                            idivHelper remainder divisor 0
                    in
                    Pine_kernel.int_add [ scaledQuotientSum, remainderQuotient ]

                else if Pine_kernel.head (Pine_kernel.int_add [ Pine_kernel.int_mul [ divisor, -1 ], dividend ]) then
                    idivHelper
                        (Pine_kernel.int_add
                            [ dividend
                            , Pine_kernel.int_mul [ divisor, -1 ]
                            ]
                        )
                        divisor
                        (Pine_kernel.int_add [ quotient, 1 ])

                else
                    quotient
            """";

        var parseCache = new PineVMParseCache();

        var (parsedEnv, staticProgram, functionMetadata) =
            CodeAnalysisTestHelper.StaticProgramFromElmModules(
                [elmModuleText],
                includeDeclaration:
                declName =>
                {
                    return declName.FullName == "Test.idiv";
                },
                parseCache);

        var wholeProgramText = StaticExpressionDisplay.RenderStaticProgram(staticProgram, functionMetadata);

        wholeProgramText.Trim().Should().Be(
            """"
            Test.idiv param_1 param_2 =
                if
                    Pine_kernel.equal
                        [ param_2
                        , 0
                        ]
                then
                    0

                else if
                    Pine_kernel.equal
                        [ if
                            Pine_kernel.equal
                                [ Pine_kernel.take
                                    [ 1
                                    , param_1
                                    ]
                                , True
                                ]
                          then
                            False

                          else
                            True
                        , if
                            Pine_kernel.equal
                                [ Pine_kernel.take
                                    [ 1
                                    , param_2
                                    ]
                                , True
                                ]
                          then
                            False

                          else
                            True
                        ]
                then
                    Test.idivHelper
                        if
                            Pine_kernel.equal
                                [ Pine_kernel.take
                                    [ 1
                                    , param_1
                                    ]
                                , True
                                ]
                        then
                            param_1

                        else
                            Pine_kernel.int_mul
                                [ param_1
                                , -1
                                ]
                        if
                            Pine_kernel.equal
                                [ Pine_kernel.take
                                    [ 1
                                    , param_2
                                    ]
                                , True
                                ]
                        then
                            param_2

                        else
                            Pine_kernel.int_mul
                                [ param_2
                                , -1
                                ]
                        0

                else
                    Pine_kernel.int_mul
                        [ Test.idivHelper
                            if
                                Pine_kernel.equal
                                    [ Pine_kernel.take
                                        [ 1
                                        , param_1
                                        ]
                                    , True
                                    ]
                            then
                                param_1

                            else
                                Pine_kernel.int_mul
                                    [ param_1
                                    , -1
                                    ]
                            if
                                Pine_kernel.equal
                                    [ Pine_kernel.take
                                        [ 1
                                        , param_2
                                        ]
                                    , True
                                    ]
                            then
                                param_2

                            else
                                Pine_kernel.int_mul
                                    [ param_2
                                    , -1
                                    ]
                            0
                        , -1
                        ]


            Test.idivHelper param_1 param_2 param_3 =
                if
                    Pine_kernel.head
                        (Pine_kernel.int_add
                            [ Pine_kernel.int_mul
                                [ Pine_kernel.int_mul
                                    [ param_2
                                    , 17
                                    ]
                                , -1
                                ]
                            , param_1
                            ]
                        )
                then
                    Pine_kernel.int_add
                        [ Pine_kernel.int_mul
                            [ Test.idivHelper
                                param_1
                                (Pine_kernel.int_mul
                                    [ param_2
                                    , 17
                                    ]
                                )
                                0
                            , 17
                            ]
                        , Test.idivHelper
                            (Pine_kernel.int_add
                                [ param_1
                                , Pine_kernel.int_mul
                                    [ -17
                                    , Test.idivHelper
                                        param_1
                                        (Pine_kernel.int_mul
                                            [ param_2
                                            , 17
                                            ]
                                        )
                                        0
                                    , param_2
                                    ]
                                ]
                            )
                            param_2
                            0
                        ]

                else if
                    Pine_kernel.head
                        (Pine_kernel.int_add
                            [ Pine_kernel.int_mul
                                [ param_2
                                , -1
                                ]
                            , param_1
                            ]
                        )
                then
                    Test.idivHelper
                        (Pine_kernel.int_add
                            [ param_1
                            , Pine_kernel.int_mul
                                [ param_2
                                , -1
                                ]
                            ]
                        )
                        param_2
                        (Pine_kernel.int_add
                            [ param_3
                            , 1
                            ]
                        )

                else
                    param_3
            """"
            .Trim());
    }

    [Fact]
    public void Parse_Dict_insert() =>
        AssertStaticProgram(
            """
            module Test exposing (..)
            import Dict

            insert key value dict = Dict.insert key value dict
            """,
            "insert");

    // Compile a source call to the current core library. The historical
    // compiler bundle captured a different set of Pine builtins.
    private static void AssertStaticProgram(string source, string declaration)
    {
        var (_, program, metadata) =
            CodeAnalysisTestHelper.StaticProgramFromElmModules(
                [source],
                name => name.FullName == "Test." + declaration,
                new PineVMParseCache());

        var expected =
            File.ReadAllText(
                Path.Combine(TestResultSummary.FindTestDataDirectory("StaticPrograms"), declaration + ".txt"));

        StaticExpressionDisplay.RenderStaticProgram(program, metadata).Trim().ReplaceLineEndings()
            .Should().Be(expected.Trim().ReplaceLineEndings());
    }

    [Fact]
    public void Parse_Test_hexStringToInt()
    {
        var elmModuleText =
            """"
            module Test exposing (..)


            type String
                = String Int


            hexStringToInt : String -> Int
            hexStringToInt (String stringBytes) =
                hexStringBytesToInt 0 0 stringBytes


            hexStringBytesToInt : Int -> Int -> Int -> Int
            hexStringBytesToInt offset sum srcBytes =
                let
                    nextChar : Char
                    nextChar =
                        Pine_kernel.take [ 4, Pine_kernel.skip [ offset, srcBytes ] ]
                in
                if Pine_kernel.equal [ Pine_kernel.length nextChar, 0 ] then
                    sum

                else
                    hexStringBytesToInt
                        (Pine_kernel.int_add [ offset, 4 ])
                        (Pine_kernel.int_add
                            [ Pine_kernel.int_mul [ 16, sum ]
                            , charToHex nextChar
                            ]
                        )
                        srcBytes


            charToHex : Char -> Int
            charToHex c =
                case c of
                    '0' ->
                        0

                    '1' ->
                        1

                    '2' ->
                        2

                    '3' ->
                        3

                    '4' ->
                        4

                    '5' ->
                        5

                    '6' ->
                        6

                    '7' ->
                        7

                    '8' ->
                        8

                    '9' ->
                        9

                    'a' ->
                        10

                    'b' ->
                        11

                    'c' ->
                        12

                    'd' ->
                        13

                    'e' ->
                        14

                    'f' ->
                        15

                    'A' ->
                        10

                    'B' ->
                        11

                    'C' ->
                        12

                    'D' ->
                        13

                    'E' ->
                        14

                    -- 'F'
                    _ ->
                        15
            """";

        var parseCache = new PineVMParseCache();

        var (parsedEnv, staticProgram, functionMetadata) =
            CodeAnalysisTestHelper.StaticProgramFromElmModules(
                [elmModuleText],
                includeDeclaration:
                declName =>
                {
                    return declName.FullName == "Test.hexStringToInt";
                },
                parseCache);

        var wholeProgramText = StaticExpressionDisplay.RenderStaticProgram(staticProgram, functionMetadata);

        wholeProgramText.Trim().Should().Be(
            """"
            Test.hexStringBytesToInt param_1 param_2 param_3 =
                if
                    Pine_kernel.equal
                        [ Pine_kernel.length
                            (Pine_kernel.take
                                [ 4
                                , Pine_kernel.skip
                                    [ param_1
                                    , param_3
                                    ]
                                ]
                            )
                        , 0
                        ]
                then
                    param_2

                else
                    Test.hexStringBytesToInt
                        (Pine_kernel.int_add
                            [ param_1
                            , 4
                            ]
                        )
                        (Pine_kernel.int_add
                            [ Pine_kernel.int_mul
                                [ 16
                                , param_2
                                ]
                            , if
                                Pine_kernel.equal
                                    [ Pine_kernel.take
                                        [ 4
                                        , Pine_kernel.skip
                                            [ param_1
                                            , param_3
                                            ]
                                        ]
                                    , '0'
                                    ]
                              then
                                0

                              else if
                                Pine_kernel.equal
                                    [ Pine_kernel.take
                                        [ 4
                                        , Pine_kernel.skip
                                            [ param_1
                                            , param_3
                                            ]
                                        ]
                                    , '1'
                                    ]
                              then
                                1

                              else if
                                Pine_kernel.equal
                                    [ Pine_kernel.take
                                        [ 4
                                        , Pine_kernel.skip
                                            [ param_1
                                            , param_3
                                            ]
                                        ]
                                    , '2'
                                    ]
                              then
                                2

                              else if
                                Pine_kernel.equal
                                    [ Pine_kernel.take
                                        [ 4
                                        , Pine_kernel.skip
                                            [ param_1
                                            , param_3
                                            ]
                                        ]
                                    , '3'
                                    ]
                              then
                                3

                              else if
                                Pine_kernel.equal
                                    [ Pine_kernel.take
                                        [ 4
                                        , Pine_kernel.skip
                                            [ param_1
                                            , param_3
                                            ]
                                        ]
                                    , '4'
                                    ]
                              then
                                4

                              else if
                                Pine_kernel.equal
                                    [ Pine_kernel.take
                                        [ 4
                                        , Pine_kernel.skip
                                            [ param_1
                                            , param_3
                                            ]
                                        ]
                                    , '5'
                                    ]
                              then
                                5

                              else if
                                Pine_kernel.equal
                                    [ Pine_kernel.take
                                        [ 4
                                        , Pine_kernel.skip
                                            [ param_1
                                            , param_3
                                            ]
                                        ]
                                    , '6'
                                    ]
                              then
                                6

                              else if
                                Pine_kernel.equal
                                    [ Pine_kernel.take
                                        [ 4
                                        , Pine_kernel.skip
                                            [ param_1
                                            , param_3
                                            ]
                                        ]
                                    , '7'
                                    ]
                              then
                                7

                              else if
                                Pine_kernel.equal
                                    [ Pine_kernel.take
                                        [ 4
                                        , Pine_kernel.skip
                                            [ param_1
                                            , param_3
                                            ]
                                        ]
                                    , '8'
                                    ]
                              then
                                8

                              else if
                                Pine_kernel.equal
                                    [ Pine_kernel.take
                                        [ 4
                                        , Pine_kernel.skip
                                            [ param_1
                                            , param_3
                                            ]
                                        ]
                                    , '9'
                                    ]
                              then
                                9

                              else if
                                Pine_kernel.equal
                                    [ Pine_kernel.take
                                        [ 4
                                        , Pine_kernel.skip
                                            [ param_1
                                            , param_3
                                            ]
                                        ]
                                    , 'a'
                                    ]
                              then
                                10

                              else if
                                Pine_kernel.equal
                                    [ Pine_kernel.take
                                        [ 4
                                        , Pine_kernel.skip
                                            [ param_1
                                            , param_3
                                            ]
                                        ]
                                    , 'b'
                                    ]
                              then
                                11

                              else if
                                Pine_kernel.equal
                                    [ Pine_kernel.take
                                        [ 4
                                        , Pine_kernel.skip
                                            [ param_1
                                            , param_3
                                            ]
                                        ]
                                    , 'c'
                                    ]
                              then
                                12

                              else if
                                Pine_kernel.equal
                                    [ Pine_kernel.take
                                        [ 4
                                        , Pine_kernel.skip
                                            [ param_1
                                            , param_3
                                            ]
                                        ]
                                    , 'd'
                                    ]
                              then
                                13

                              else if
                                Pine_kernel.equal
                                    [ Pine_kernel.take
                                        [ 4
                                        , Pine_kernel.skip
                                            [ param_1
                                            , param_3
                                            ]
                                        ]
                                    , 'e'
                                    ]
                              then
                                14

                              else if
                                Pine_kernel.equal
                                    [ Pine_kernel.take
                                        [ 4
                                        , Pine_kernel.skip
                                            [ param_1
                                            , param_3
                                            ]
                                        ]
                                    , 'f'
                                    ]
                              then
                                15

                              else if
                                Pine_kernel.equal
                                    [ Pine_kernel.take
                                        [ 4
                                        , Pine_kernel.skip
                                            [ param_1
                                            , param_3
                                            ]
                                        ]
                                    , 'A'
                                    ]
                              then
                                10

                              else if
                                Pine_kernel.equal
                                    [ Pine_kernel.take
                                        [ 4
                                        , Pine_kernel.skip
                                            [ param_1
                                            , param_3
                                            ]
                                        ]
                                    , 'B'
                                    ]
                              then
                                11

                              else if
                                Pine_kernel.equal
                                    [ Pine_kernel.take
                                        [ 4
                                        , Pine_kernel.skip
                                            [ param_1
                                            , param_3
                                            ]
                                        ]
                                    , 'C'
                                    ]
                              then
                                12

                              else if
                                Pine_kernel.equal
                                    [ Pine_kernel.take
                                        [ 4
                                        , Pine_kernel.skip
                                            [ param_1
                                            , param_3
                                            ]
                                        ]
                                    , 'D'
                                    ]
                              then
                                13

                              else if
                                Pine_kernel.equal
                                    [ Pine_kernel.take
                                        [ 4
                                        , Pine_kernel.skip
                                            [ param_1
                                            , param_3
                                            ]
                                        ]
                                    , 'E'
                                    ]
                              then
                                14

                              else
                                15
                            ]
                        )
                        param_3


            Test.hexStringToInt param_1_2 =
                Test.hexStringBytesToInt
                    0
                    0
                    param_1_2
            """"
            .Trim());
    }

    [Fact]
    public void Parse_Test_apply_function_from_other_module()
    {
        var elmModuleTestListText =
            """"
            module TestList exposing (..)


            repeat : Int -> a -> List a
            repeat n value =
                repeatHelp [] n value


            repeatHelp : List a -> Int -> a -> List a
            repeatHelp result n value =
                if Pine_kernel.head (Pine_kernel.int_add [ Pine_kernel.int_mul [ n, -1 ], 0 ]) then
                    result

                else
                    repeatHelp (Pine_kernel.concat [ [ value ], result ]) (n - 1) value

            """";

        var elmModuleTestText =
            """"
            module Test exposing (..)

            import TestList

                        
            listRepeatMultiply : Int -> a -> List a
            listRepeatMultiply n item =
                TestList.repeat
                    (Pine_kernel.int_mul [ n, 7 ])
                    item

            """";

        var parseCache = new PineVMParseCache();

        var (parsedEnv, staticProgram, functionMetadata) =
            CodeAnalysisTestHelper.StaticProgramFromElmModules(
                [elmModuleTestListText, elmModuleTestText],
                includeDeclaration:
                declName =>
                {
                    return declName.FullName is "Test.listRepeatMultiply";
                },
                parseCache);

        var wholeProgramText = StaticExpressionDisplay.RenderStaticProgram(staticProgram, functionMetadata);

        wholeProgramText.Trim().Should().Be(
            """"
            Test.listRepeatMultiply param_1 param_2 =
                TestList.repeat
                    (Pine_kernel.int_mul
                        [ param_1
                        , 7
                        ]
                    )
                    param_2


            TestList.repeat param_1 param_2 =
                TestList.repeatHelp
                    []
                    param_1
                    param_2


            TestList.repeatHelp param_1 param_2 param_3 =
                if
                    Pine_kernel.head
                        (Pine_kernel.int_add
                            [ Pine_kernel.int_mul
                                [ param_2
                                , -1
                                ]
                            , 0
                            ]
                        )
                then
                    param_1

                else
                    TestList.repeatHelp
                        (Pine_kernel.concat
                            [ [ param_3
                              ]
                            , param_1
                            ]
                        )
                        (Pine_kernel.int_add
                            [ param_2
                            , -1
                            ]
                        )
                        param_3
            """"
            .Trim());
    }

    [Fact]
    public void Build_environment_class_for_static_program()
    {
        var testCases =
            new[]
            {
                new
                {
                    Name = "Empty",

                    expression =
                    (Expression)
                    Expression.LitralInst(PineValue.EmptyBlob),

                    environment =
                    PineValue.EmptyList,

                    expectedResult =
                    Result<string, PineValueClass>.ok(PineValueClass.Create([])),
                },

                new
                {
                    Name = "Everything observed",

                    expression =
                    (Expression)
                    new Expression.Eval(
                        encoded: Expression.EnvironmentInstance,
                        environment: Expression.ListInst([])),

                    environment =
                    PineValue.List(
                        [
                        PineValue.EmptyBlob,
                        StringEncoding.ValueFromString("Testing"),
                        ]),

                    expectedResult =
                    Result<string, PineValueClass>.ok(
                        PineValueClass.CreateEquals(
                            PineValue.List(
                            [
                            PineValue.EmptyBlob,
                            StringEncoding.ValueFromString("Testing"),
                            ])))
                }
            };

        for (var testCaseIndex = 0; testCaseIndex < testCases.Length; ++testCaseIndex)
        {
            var testCase = testCases[testCaseIndex];

            try
            {
                var envClassResult =
                    Core.CodeAnalysis.CodeAnalysis.MinimalValueClassForStaticProgram(
                        expression: testCase.expression,
                        availableEnvironment: PineValueClass.CreateEquals(testCase.environment));

                if (envClassResult.IsErrOrNull() is { } err)
                {
                    if (testCase.expectedResult.IsErrOrNull() is { } expectedErr)
                    {
                        err.Should().Be(
                            expectedErr,
                            because: "Error message should equal expected error message.");
                    }
                    else
                    {
                        throw new System.Exception(
                            $"Expected success, but got error: {err}");
                    }
                }

                if (envClassResult.IsOkOrNull() is not { } envClass)
                {
                    throw new System.NotImplementedException(
                        "Unexpected result type: " + envClassResult.GetType());
                }

                {
                    if (testCase.expectedResult.IsErrOrNull() is { } expectedErr)
                    {
                        throw new System.Exception(
                            $"Expected error, but got success: {envClass}");
                    }
                }

                if (testCase.expectedResult.IsOkOrNull() is not { } expectedEnvClass)
                {
                    throw new System.NotImplementedException(
                        "Unexpected result type: " + testCase.expectedResult.GetType());
                }

                envClass.Should().Be(expectedEnvClass);
            }
            catch (System.Exception e)
            {
                throw new System.Exception(
                    "Failed for test case '" + testCase.Name + "' at index " + testCaseIndex,
                    innerException: e);
            }
        }
    }
}
