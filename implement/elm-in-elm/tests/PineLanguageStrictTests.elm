module PineLanguageStrictTests exposing (tests)

import BigInt
import Expect
import PineLanguageStrict exposing (Expression(..), Value(..))
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "PineLanguageStrict"
        [ encodingTests
        , decodingTests
        , evaluationTests
        , builtinTests
        , valueEncodingTests
        ]


encodingTests : Test
encodingTests =
    let
        literal =
            LitralExpression (BlobValue [ 1, 2, 255 ])

        encodedLiteral =
            tagged "Litral" [ BlobValue [ 1, 2, 255 ] ]

        encodedEnvironment =
            tagged "Environment" []

        label =
            ListValue [ BlobValue [ 0, 255 ], ListValue [] ]
    in
    describe "Encoding"
        [ describe "Exact wire shapes"
            (List.map
                (\( name, expression, expected ) ->
                    test name <|
                        \_ ->
                            Expect.all
                                [ \_ -> Expect.equal expected (PineLanguageStrict.encodeExpressionAsValue expression)
                                , \_ -> Expect.equal expression (PineLanguageStrict.parseExpressionFromValue expected)
                                ]
                                ()
                )
                [ ( "Litral embeds raw data", literal, encodedLiteral )
                , ( "empty List has no payload wrapper", ListExpression [], tagged "List" [] )
                , ( "List is flat"
                  , ListExpression [ literal, EnvironmentExpression ]
                  , tagged "List" [ encodedLiteral, encodedEnvironment ]
                  )
                , ( "Builtin"
                  , BuiltinExpression "length" literal
                  , tagged "Builtin" [ PineLanguageStrict.valueFromString "length", encodedLiteral ]
                  )
                , ( "Conditional stores false before true"
                  , ConditionalExpression EnvironmentExpression literal (ListExpression [])
                  , tagged "Conditional" [ encodedEnvironment, encodedLiteral, tagged "List" [] ]
                  )
                , ( "Environment", EnvironmentExpression, encodedEnvironment )
                , ( "Eval stores code before environment"
                  , EvalExpression literal EnvironmentExpression
                  , tagged "Eval" [ encodedLiteral, encodedEnvironment ]
                  )
                , ( "Label preserves an arbitrary raw value"
                  , LabelExpression label literal
                  , tagged "Label" [ label, encodedLiteral ]
                  )
                ]
            )
        , describe "Expression and canonical wire roundtrips"
            (List.map
                (\( name, expression ) ->
                    test name <|
                        \_ ->
                            let
                                encoded =
                                    PineLanguageStrict.encodeExpressionAsValue expression

                                parsed =
                                    PineLanguageStrict.parseExpressionFromValue encoded
                            in
                            Expect.all
                                [ \_ -> Expect.equal expression parsed
                                , \_ -> Expect.equal encoded (PineLanguageStrict.encodeExpressionAsValue parsed)
                                ]
                                ()
                )
                expressionExamples
            )
        , describe "Encoding preserves evaluation"
            (List.map
                (\( name, expression ) ->
                    describe name
                        (List.map
                            (\( environmentName, environment ) ->
                                test ("environment " ++ environmentName) <|
                                    \_ ->
                                        Expect.equal (PineLanguageStrict.evalExpression expression environment)
                                            (PineLanguageStrict.parseExpressionFromValue (PineLanguageStrict.encodeExpressionAsValue expression)
                                                |> (\parsed -> PineLanguageStrict.evalExpression parsed environment)
                                            )
                            )
                            valueExamples
                        )
                )
                expressionExamples
            )
        ]


decodingTests : Test
decodingTests =
    let
        environment =
            tagged "Environment" []

        literal =
            tagged "Litral" [ BlobValue [ 7 ] ]

        malformed =
            BlobValue []

        check value =
            let
                parsed =
                    PineLanguageStrict.parseExpressionFromValue value
            in
            Expect.all
                [ \_ -> Expect.equal value (PineLanguageStrict.encodeExpressionAsValue parsed)
                , \_ -> Expect.equal (MalformedExpression value) parsed
                , \_ -> Expect.equal (ListValue []) (PineLanguageStrict.evalExpression parsed (BlobValue [ 7 ]))
                ]
                ()
    in
    describe "Decoding"
        [ describe "Malformed roots roundtrip and denote the empty list"
            (List.indexedMap
                (\index value -> test (String.fromInt index) (\_ -> check value))
                [ malformed
                , ListValue []
                , ListValue [ BlobValue [ 0 ] ]
                , tagged "Unknown" []
                , tagged "Literal" [ ListValue [] ]
                , tagged "Condition" [ literal, environment, environment ]
                , tagged "KernelApplication" [ PineLanguageStrict.valueFromString "head", environment ]
                , tagged "ParseAndEval" [ literal, environment ]
                , tagged "StringTag" [ literal, environment ]
                , tagged "Builtin" [ ListValue [], environment ]
                , tagged "Builtin" [ PineLanguageStrict.valueFromString "or", literal ]
                ]
            )
        , describe "Exact arity for every fixed-size variant"
            (List.concatMap
                (\( name, arguments ) ->
                    [ test (name ++ " extra argument") (\_ -> check (tagged name (arguments ++ [ malformed ]))) ]
                        ++ (if List.isEmpty arguments then
                                []

                            else
                                [ test (name ++ " missing argument") (\_ -> check (tagged name (List.drop 1 arguments))) ]
                           )
                )
                [ ( "Litral", [ ListValue [] ] )
                , ( "Builtin", [ PineLanguageStrict.valueFromString "head", environment ] )
                , ( "Conditional", [ literal, environment, environment ] )
                , ( "Environment", [] )
                , ( "Eval", [ literal, environment ] )
                , ( "Label", [ malformed, environment ] )
                ]
            )
        , test "malformed children preserve their parents and raw label and literal data" <|
            \_ ->
                let
                    code =
                        tagged "Label" [ malformed, tagged "Conditional" [ malformed, literal, environment ] ]

                    parsed =
                        PineLanguageStrict.parseExpressionFromValue code
                in
                Expect.all
                    [ \_ -> Expect.equal code (PineLanguageStrict.encodeExpressionAsValue parsed)
                    , \_ -> Expect.equal (BlobValue [ 7 ]) (PineLanguageStrict.evalExpression parsed (ListValue []))
                    ]
                    ()
        ]


evaluationTests : Test
evaluationTests =
    let
        environment =
            ListValue [ BlobValue [ 7, 8 ], BlobValue [ 9 ] ]

        run expression =
            PineLanguageStrict.evalExpression expression environment

        invalidEval =
            EvalExpression (LitralExpression (BlobValue [])) EnvironmentExpression

        head =
            BuiltinExpression "head" EnvironmentExpression

        number =
            BuiltinExpression "head"
                (BuiltinExpression "skip"
                    (ListExpression [ LitralExpression (PineLanguageStrict.valueFromInt 1), EnvironmentExpression ])
                )

        recursiveBody =
            ConditionalExpression
                (BuiltinExpression "equal"
                    (ListExpression [ number, LitralExpression (PineLanguageStrict.valueFromInt 0) ])
                )
                (EvalExpression head
                    (ListExpression
                        [ head
                        , BuiltinExpression "int_add"
                            (ListExpression [ number, LitralExpression (PineLanguageStrict.valueFromInt -1) ])
                        ]
                    )
                )
                number
    in
    describe "Evaluation"
        [ describe "Literal is independent of the environment"
            (List.map
                (\( name, literal ) ->
                    describe name
                        (List.map
                            (\( environmentName, env ) ->
                                test ("environment " ++ environmentName) <|
                                    \_ ->
                                        Expect.equal literal (PineLanguageStrict.evalExpression (LitralExpression literal) env)
                            )
                            valueExamples
                        )
                )
                valueExamples
            )
        , describe "Environment returns the entire value, including blobs"
            (List.map
                (\( name, env ) ->
                    test name <|
                        \_ ->
                            Expect.equal env (PineLanguageStrict.evalExpression EnvironmentExpression env)
                )
                valueExamples
            )
        , test "empty list" <|
            \_ -> Expect.equal (ListValue []) (run (ListExpression []))
        , test "wide lists encode, decode and evaluate without consuming the call stack" <|
            \_ ->
                ListExpression (List.repeat 10000 EnvironmentExpression)
                    |> PineLanguageStrict.encodeExpressionAsValue
                    |> PineLanguageStrict.parseExpressionFromValue
                    |> run
                    |> Expect.equal (ListValue (List.repeat 10000 environment))
        , test "list evaluation preserves order and environment" <|
            \_ ->
                Expect.equal (ListValue [ BlobValue [ 3 ], environment, BlobValue [ 7, 8 ] ])
                    (run (ListExpression [ LitralExpression (BlobValue [ 3 ]), EnvironmentExpression, head ]))
        , test "Builtin evaluates its input expression" <|
            \_ ->
                Expect.equal (PineLanguageStrict.valueFromInt 2) (run (BuiltinExpression "length" EnvironmentExpression))
        , describe "Label leaves evaluation unchanged"
            (List.map
                (\( name, label ) ->
                    test name <|
                        \_ ->
                            Expect.equal (BlobValue [ 7, 8 ]) (run (LabelExpression label head))
                )
                valueExamples
            )
        , test "Label preserves the substituted result" <|
            \_ -> Expect.equal (run invalidEval) (run (LabelExpression (BlobValue []) invalidEval))
        , test "true selects only the true branch" <|
            \_ ->
                Expect.equal environment
                    (run (ConditionalExpression (LitralExpression PineLanguageStrict.trueValue) invalidEval EnvironmentExpression))
        , describe "Anything other than exactly blob [4] selects the false branch"
            (List.indexedMap
                (\index condition ->
                    test (String.fromInt index) <|
                        \_ ->
                            Expect.equal environment
                                (run (ConditionalExpression (LitralExpression condition) EnvironmentExpression invalidEval))
                )
                [ PineLanguageStrict.falseValue, BlobValue [], BlobValue [ 4, 0 ], ListValue [], PineLanguageStrict.valueFromInt 1 ]
            )
        , test "malformed condition selects the false branch" <|
            \_ ->
                run (ConditionalExpression invalidEval EnvironmentExpression invalidEval)
                    |> Expect.equal environment
        , test "malformed list elements keep their position" <|
            \_ ->
                run (ListExpression [ EnvironmentExpression, invalidEval ])
                    |> Expect.equal (ListValue [ environment, ListValue [] ])
        , test "builtin receives the substituted input" <|
            \_ ->
                run (BuiltinExpression "length" invalidEval)
                    |> Expect.equal (PineLanguageStrict.valueFromInt 0)
        , test "Eval decodes 2026 code and rebinds the environment" <|
            \_ ->
                Expect.equal (BlobValue [ 42 ])
                    (run
                        (EvalExpression
                            (LitralExpression (PineLanguageStrict.encodeExpressionAsValue EnvironmentExpression))
                            (LitralExpression (BlobValue [ 42 ]))
                        )
                    )
        , test "both Eval operands are evaluated in the outer environment" <|
            \_ ->
                let
                    encodedHead =
                        PineLanguageStrict.encodeExpressionAsValue head

                    expression =
                        EvalExpression
                            (BuiltinExpression "head" EnvironmentExpression)
                            (BuiltinExpression "head"
                                (BuiltinExpression "skip"
                                    (ListExpression [ LitralExpression (PineLanguageStrict.valueFromInt 1), EnvironmentExpression ])
                                )
                            )
                in
                Expect.equal (BlobValue [ 99 ])
                    (PineLanguageStrict.evalExpression expression
                        (ListValue [ encodedHead, ListValue [ BlobValue [ 99 ] ] ])
                    )
        , test "nested Eval has its own environment" <|
            \_ ->
                let
                    inner =
                        EvalExpression
                            (LitralExpression (PineLanguageStrict.encodeExpressionAsValue EnvironmentExpression))
                            EnvironmentExpression
                in
                Expect.equal (BlobValue [ 10 ])
                    (run
                        (EvalExpression (LitralExpression (PineLanguageStrict.encodeExpressionAsValue inner))
                            (LitralExpression (BlobValue [ 10 ]))
                        )
                    )
        , test "Eval of invalid encoded values" <|
            \_ -> run invalidEval |> Expect.equal (ListValue [])
        , test "Eval receives the substituted environment" <|
            \_ ->
                run (EvalExpression (LitralExpression (tagged "Environment" [])) invalidEval)
                    |> Expect.equal (ListValue [])
        , test "Eval of a literal ignores the substituted environment" <|
            \_ ->
                run (EvalExpression (LitralExpression (tagged "Litral" [ BlobValue [ 7 ] ])) invalidEval)
                    |> Expect.equal (BlobValue [ 7 ])
        , test "Eval interprets the substituted code operand" <|
            \_ ->
                run (EvalExpression invalidEval EnvironmentExpression)
                    |> Expect.equal (ListValue [])
        , test "Eval supports recursion through finite environment values" <|
            \_ ->
                Expect.equal (PineLanguageStrict.valueFromInt 0)
                    (PineLanguageStrict.evalExpression recursiveBody
                        (ListValue [ PineLanguageStrict.encodeExpressionAsValue recursiveBody, PineLanguageStrict.valueFromInt 20 ])
                    )
        , test "literal-wrapped invalid code in an unselected branch stays lazy" <|
            \_ ->
                ConditionalExpression (LitralExpression PineLanguageStrict.trueValue) invalidEval EnvironmentExpression
                    |> PineLanguageStrict.encodeExpressionAsValue
                    |> PineLanguageStrict.parseExpressionFromValue
                    |> run
                    |> Expect.equal environment
        , test "Eval ignores a malformed child in an unselected branch without an Eval wrapper" <|
            \_ ->
                EvalExpression
                    (LitralExpression
                        (tagged "Conditional"
                            [ tagged "Litral" [ PineLanguageStrict.trueValue ]
                            , BlobValue []
                            , tagged "Environment" []
                            ]
                        )
                    )
                    EnvironmentExpression
                    |> run
                    |> Expect.equal environment
        , test "A malformed encoded item contributes one empty list" <|
            \_ ->
                let
                    list =
                        EvalExpression
                            (LitralExpression (tagged "List" [ BlobValue [], tagged "Environment" [] ]))
                            EnvironmentExpression
                in
                Expect.all
                    [ \_ -> run (BuiltinExpression "length" list) |> Expect.equal (PineLanguageStrict.valueFromInt 2)
                    , \_ -> run list |> Expect.equal (ListValue [ ListValue [], environment ])
                    ]
                    ()
        ]


builtinTests : Test
builtinTests =
    let
        int =
            PineLanguageStrict.valueFromInt

        ints values =
            ListValue (List.map int values)

        empty =
            ListValue []

        examples =
            [ ( "equal", BlobValue [ 5, 5 ], PineLanguageStrict.trueValue )
            , ( "equal", BlobValue [ 5, 6 ], PineLanguageStrict.falseValue )
            , ( "equal", empty, PineLanguageStrict.trueValue )
            , ( "equal", ListValue [ empty, empty ], PineLanguageStrict.trueValue )
            , ( "equal", ListValue [ empty, BlobValue [] ], PineLanguageStrict.falseValue )
            , ( "negate", BlobValue [ 4 ], PineLanguageStrict.falseValue )
            , ( "negate", int -258, int 258 )
            , ( "negate", BlobValue [ 0 ], empty )
            , ( "length", BlobValue [ 1, 2, 3 ], int 3 )
            , ( "length", ListValue [ empty, empty ], int 2 )
            , ( "head", BlobValue [ 1, 2 ], BlobValue [ 1 ] )
            , ( "head", BlobValue [], BlobValue [] )
            , ( "head", ints [ 4, 5 ], int 4 )
            , ( "head", empty, empty )
            , ( "skip", ListValue [ int 1, BlobValue [ 8, 9 ] ], BlobValue [ 9 ] )
            , ( "skip", ListValue [ int -1, BlobValue [ 8, 9 ] ], BlobValue [ 8, 9 ] )
            , ( "skip", ListValue [ int 8, BlobValue [ 8, 9 ] ], BlobValue [] )
            , ( "skip", ListValue [ int 1, ints [ 8, 9 ] ], ints [ 9 ] )
            , ( "skip", empty, empty )
            , ( "take", ListValue [ int 1, BlobValue [ 8, 9 ] ], BlobValue [ 8 ] )
            , ( "take", ListValue [ int -1, BlobValue [ 8, 9 ] ], BlobValue [] )
            , ( "take", ListValue [ int 8, ints [ 8, 9 ] ], ints [ 8, 9 ] )
            , ( "take", ListValue [ int 1, ints [ 8, 9 ] ], ints [ 8 ] )
            , ( "take", ListValue [ PineLanguageStrict.trueValue, empty ], empty )
            , ( "reverse", BlobValue [ 1, 2, 3 ], BlobValue [ 3, 2, 1 ] )
            , ( "reverse", ints [ 1, 2 ], ints [ 2, 1 ] )
            , ( "concat", ListValue [ BlobValue [ 1 ], BlobValue [ 2, 3 ] ], BlobValue [ 1, 2, 3 ] )
            , ( "concat", ListValue [ empty, BlobValue [ 1 ], empty, BlobValue [ 2 ] ], BlobValue [ 1, 2 ] )
            , ( "concat", ListValue [ ints [ 1 ], ints [ 2, 3 ] ], ints [ 1, 2, 3 ] )
            , ( "concat", ListValue [ ints [ 1 ], BlobValue [ 2 ] ], empty )
            , ( "concat", ListValue [ BlobValue [], ints [ 1 ] ], empty )
            , ( "concat", empty, empty )
            , ( "int_add", ints [ 257, -2, 1 ], int 256 )
            , ( "int_add", empty, int 0 )
            , ( "int_add", ListValue [ PineLanguageStrict.trueValue ], empty )
            , ( "int_add", ListValue [ BlobValue [ 4, 0, 1 ], BlobValue [ 2, 0, 1 ] ], int 0 )
            , ( "int_mul", ints [ -3, 257 ], int -771 )
            , ( "int_mul", empty, int 1 )
            , ( "int_mul", ListValue [ BlobValue [ 9, 1 ] ], empty )
            , ( "int_is_sorted_asc", ints [ -3, -3, 0, 2 ], PineLanguageStrict.trueValue )
            , ( "int_is_sorted_asc", ints [ 2, 1 ], PineLanguageStrict.falseValue )
            , ( "int_is_sorted_asc", empty, PineLanguageStrict.trueValue )
            , ( "int_is_sorted_asc", ListValue [ PineLanguageStrict.trueValue ], empty )
            , ( "bit_and", ListValue [ BlobValue [ 255, 170 ], BlobValue [ 15 ] ], BlobValue [ 10 ] )
            , ( "bit_and", ListValue [ BlobValue [], BlobValue [ 1 ] ], BlobValue [] )
            , ( "bit_or", ListValue [ BlobValue [ 16, 128 ], BlobValue [ 1 ] ], BlobValue [ 16, 129 ] )
            , ( "bit_xor", ListValue [ BlobValue [ 16, 128 ], BlobValue [ 255 ] ], BlobValue [ 16, 127 ] )
            , ( "bit_not", BlobValue [ 0, 15, 255 ], BlobValue [ 255, 240, 0 ] )
            , ( "bit_not", empty, empty )
            , ( "bit_shift_left", ListValue [ int 4, BlobValue [ 18, 52 ] ], BlobValue [ 35, 64 ] )
            , ( "bit_shift_left", ListValue [ int 8, BlobValue [ 18, 52 ] ], BlobValue [ 52, 0 ] )
            , ( "bit_shift_right", ListValue [ int 4, BlobValue [ 18, 52 ] ], BlobValue [ 1, 35 ] )
            , ( "bit_shift_right", ListValue [ int 8, BlobValue [ 18, 52 ] ], BlobValue [ 0, 18 ] )
            , ( "bit_shift_right", ListValue [ int 16, BlobValue [ 18, 52 ] ], BlobValue [ 0, 0 ] )
            ]
    in
    describe "Builtins"
        [ describe "Reference examples for all 17 functions"
            (List.indexedMap
                (\index ( name, input, expected ) ->
                    test (name ++ " " ++ String.fromInt index) <|
                        \_ ->
                            Expect.equal expected
                                (PineLanguageStrict.evalExpression (BuiltinExpression name (LitralExpression input)) empty)
                )
                examples
            )
        , describe "Malformed inputs use the specified empty-list result"
            (List.map
                (\name ->
                    test name <|
                        \_ -> Expect.equal empty (PineLanguageStrict.applyBuiltinFunction name (BlobValue []))
                )
                [ "skip", "take", "concat", "int_add", "int_mul", "int_is_sorted_asc", "bit_and", "bit_or", "bit_xor", "bit_shift_left", "bit_shift_right" ]
            )
        , describe "Bitwise folds validate all operands"
            (List.map
                (\name ->
                    test name <|
                        \_ ->
                            Expect.all
                                [ \_ -> Expect.equal empty (PineLanguageStrict.applyBuiltinFunction name empty)
                                , \_ -> Expect.equal empty (PineLanguageStrict.applyBuiltinFunction name (ListValue [ BlobValue [ 1 ], ints [ 2 ] ]))
                                , \_ -> Expect.equal (BlobValue [ 3 ]) (PineLanguageStrict.applyBuiltinFunction name (ListValue [ BlobValue [ 3 ] ]))
                                ]
                                ()
                )
                [ "bit_and", "bit_or", "bit_xor" ]
            )
        , describe "Reverse is an involution for both value kinds"
            (List.map
                (\( name, value ) ->
                    test name <|
                        \_ ->
                            Expect.equal value
                                (PineLanguageStrict.applyBuiltinFunction "reverse" value
                                    |> PineLanguageStrict.applyBuiltinFunction "reverse"
                                )
                )
                valueExamples
            )
        , describe "Take and skip partition either sequence kind"
            (List.concatMap
                (\( name, value ) ->
                    List.map
                        (\count ->
                            test (name ++ ", count " ++ String.fromInt count) <|
                                \_ ->
                                    ListValue
                                        [ PineLanguageStrict.applyBuiltinFunction "take" (ListValue [ int count, value ])
                                        , PineLanguageStrict.applyBuiltinFunction "skip" (ListValue [ int count, value ])
                                        ]
                                        |> PineLanguageStrict.applyBuiltinFunction "concat"
                                        |> Expect.equal value
                        )
                        [ -10, -1, 0, 1, 2, 3, 4, 100 ]
                )
                valueExamples
            )
        , describe "Bit shifts preserve width at bit, byte and blob boundaries"
            (List.map
                (\( count, left, right ) ->
                    test ("count " ++ String.fromInt count) <|
                        \_ ->
                            Expect.all
                                [ \_ ->
                                    Expect.equal (BlobValue left)
                                        (PineLanguageStrict.applyBuiltinFunction "bit_shift_left" (ListValue [ int count, BlobValue [ 129, 165 ] ]))
                                , \_ ->
                                    Expect.equal (BlobValue right)
                                        (PineLanguageStrict.applyBuiltinFunction "bit_shift_right" (ListValue [ int count, BlobValue [ 129, 165 ] ]))
                                ]
                                ()
                )
                [ ( 0, [ 129, 165 ], [ 129, 165 ] )
                , ( 1, [ 3, 74 ], [ 64, 210 ] )
                , ( 7, [ 210, 128 ], [ 1, 3 ] )
                , ( 8, [ 165, 0 ], [ 0, 129 ] )
                , ( 9, [ 74, 0 ], [ 0, 64 ] )
                , ( 15, [ 128, 0 ], [ 0, 1 ] )
                , ( 16, [ 0, 0 ], [ 0, 0 ] )
                , ( 17, [ 0, 0 ], [ 0, 0 ] )
                , ( 24, [ 0, 0 ], [ 0, 0 ] )
                ]
            )
        , describe "Bit shifts of zero and all-set blobs"
            (List.concatMap
                (\bytes ->
                    List.map
                        (\count ->
                            test (Debug.toString bytes ++ ", count " ++ String.fromInt count) <|
                                \_ ->
                                    let
                                        number =
                                            List.foldl (\byte aggregate -> aggregate * 256 + byte) 0 bytes

                                        fromNumber n =
                                            BlobValue [ n // 256, modBy 256 n ]
                                    in
                                    Expect.all
                                        [ \_ ->
                                            Expect.equal (fromNumber (modBy 65536 (number * 2 ^ min 16 count)))
                                                (PineLanguageStrict.applyBuiltinFunction "bit_shift_left" (ListValue [ int count, BlobValue bytes ]))
                                        , \_ ->
                                            Expect.equal (fromNumber (number // 2 ^ min 16 count))
                                                (PineLanguageStrict.applyBuiltinFunction "bit_shift_right" (ListValue [ int count, BlobValue bytes ]))
                                        ]
                                        ()
                        )
                        [ 0, 1, 8, 15, 16, 24 ]
                )
                [ [ 0, 0 ], [ 255, 255 ] ]
            )
        , test "unknown builtin denotes the empty list" <|
            \_ -> PineLanguageStrict.applyBuiltinFunction "not_a_builtin" empty |> Expect.equal empty
        , test "integer arithmetic and comparisons preserve precision beyond native integers" <|
            \_ ->
                let
                    positive =
                        BlobValue (4 :: 1 :: List.repeat 16 0)

                    negative =
                        BlobValue (2 :: 1 :: List.repeat 16 0)

                    doubled =
                        BlobValue (4 :: 2 :: List.repeat 16 0)
                in
                Expect.all
                    [ \_ ->
                        Expect.equal (int 0)
                            (PineLanguageStrict.applyBuiltinFunction "int_add" (ListValue [ positive, negative ]))
                    , \_ ->
                        Expect.equal doubled
                            (PineLanguageStrict.applyBuiltinFunction "int_mul" (ListValue [ positive, int 2 ]))
                    , \_ ->
                        Expect.equal PineLanguageStrict.trueValue
                            (PineLanguageStrict.applyBuiltinFunction "int_is_sorted_asc" (ListValue [ negative, int 0, positive ]))
                    ]
                    ()
        , test "arbitrarily large slice and shift counts are bounded before conversion" <|
            \_ ->
                let
                    huge =
                        BlobValue (4 :: List.repeat 40 255)
                in
                Expect.all
                    [ \_ ->
                        Expect.equal (BlobValue [])
                            (PineLanguageStrict.applyBuiltinFunction "skip" (ListValue [ huge, BlobValue [ 1, 2 ] ]))
                    , \_ ->
                        Expect.equal (BlobValue [ 1, 2 ])
                            (PineLanguageStrict.applyBuiltinFunction "take" (ListValue [ huge, BlobValue [ 1, 2 ] ]))
                    , \_ ->
                        Expect.equal (BlobValue [ 0, 0 ])
                            (PineLanguageStrict.applyBuiltinFunction "bit_shift_left" (ListValue [ huge, BlobValue [ 1, 2 ] ]))
                    ]
                    ()
        ]


valueEncodingTests : Test
valueEncodingTests =
    describe "Value encodings"
        [ describe "UTF-32 reference encodings and roundtrips"
            (List.map
                (\( name, text, bytes ) ->
                    test name <|
                        \_ ->
                            let
                                encoded =
                                    BlobValue bytes
                            in
                            Expect.all
                                [ \_ -> Expect.equal encoded (PineLanguageStrict.valueFromString text)
                                , \_ -> Expect.equal (Ok text) (PineLanguageStrict.stringFromValue encoded)
                                ]
                                ()
                )
                [ ( "empty", "", [] )
                , ( "ASCII", "Az", [ 0, 0, 0, 65, 0, 0, 0, 122 ] )
                , ( "control characters", "\u{0000}\n\t", [ 0, 0, 0, 0, 0, 0, 0, 10, 0, 0, 0, 9 ] )
                , ( "ASCII boundary", "\u{007F}\u{0080}", [ 0, 0, 0, 127, 0, 0, 0, 128 ] )
                , ( "surrogate boundaries", "\u{D7FF}\u{E000}", [ 0, 0, 215, 255, 0, 0, 224, 0 ] )
                , ( "plane boundary", String.fromList [ Char.fromCode 65535, Char.fromCode 65536 ], [ 0, 0, 255, 255, 0, 1, 0, 0 ] )
                , ( "maximum scalar", "\u{10FFFF}", [ 0, 16, 255, 255 ] )
                ]
            )
        , test "strings use four big-endian bytes per Unicode scalar" <|
            \_ ->
                Expect.equal (BlobValue [ 0, 0, 0, 65, 0, 1, 246, 0 ])
                    (PineLanguageStrict.valueFromString "A😀")
        , describe "Invalid string encodings are errors"
            (List.indexedMap
                (\index value ->
                    test (String.fromInt index) (\_ -> expectError (PineLanguageStrict.stringFromValue value))
                )
                [ ListValue []
                , BlobValue [ 0 ]
                , BlobValue [ 0, 0, 0 ]
                , BlobValue [ 0, 0, 216, 0 ]
                , BlobValue [ 0, 17, 0, 0 ]
                , BlobValue [ 256, 0, 0, 0 ]
                , BlobValue [ 0, 0, 0, -1 ]
                ]
            )
        , describe "Signed integer reference encodings and roundtrips"
            (List.map
                (\( integer, bytes ) ->
                    test (String.fromInt integer) <|
                        \_ ->
                            let
                                encoded =
                                    BlobValue bytes
                            in
                            Expect.all
                                [ \_ -> Expect.equal encoded (PineLanguageStrict.valueFromInt integer)
                                , \_ ->
                                    Expect.equal (Ok (String.fromInt integer))
                                        (PineLanguageStrict.bigIntFromValue encoded |> Result.map BigInt.toString)
                                ]
                                ()
                )
                [ ( -2147483648, [ 2, 128, 0, 0, 0 ] )
                , ( -65536, [ 2, 1, 0, 0 ] )
                , ( -256, [ 2, 1, 0 ] )
                , ( -255, [ 2, 255 ] )
                , ( -1, [ 2, 1 ] )
                , ( 0, [ 4, 0 ] )
                , ( 1, [ 4, 1 ] )
                , ( 255, [ 4, 255 ] )
                , ( 256, [ 4, 1, 0 ] )
                , ( 65535, [ 4, 255, 255 ] )
                , ( 65536, [ 4, 1, 0, 0 ] )
                , ( 2147483647, [ 4, 127, 255, 255, 255 ] )
                ]
            )
        , describe "Arbitrary-precision integer reference encodings and roundtrips"
            (List.map
                (\( decimal, bytes ) ->
                    test decimal <|
                        \_ ->
                            let
                                encoded =
                                    BlobValue bytes

                                decoded =
                                    PineLanguageStrict.bigIntFromValue encoded
                            in
                            Expect.all
                                [ \_ -> Expect.equal (Ok decimal) (Result.map BigInt.toString decoded)
                                , \_ -> Expect.equal (Ok encoded) (Result.map PineLanguageStrict.valueFromBigInt decoded)
                                ]
                                ()
                )
                [ ( "18446744073709551615", 4 :: List.repeat 8 255 )
                , ( "-18446744073709551615", 2 :: List.repeat 8 255 )
                , ( "18446744073709551616", 4 :: 1 :: List.repeat 8 0 )
                , ( "-18446744073709551616", 2 :: 1 :: List.repeat 8 0 )
                , ( "340282366920938463463374607431768211456", 4 :: 1 :: List.repeat 16 0 )
                , ( "-340282366920938463463374607431768211456", 2 :: 1 :: List.repeat 16 0 )
                ]
            )
        , test "zero and signed multibyte integers have canonical encodings" <|
            \_ ->
                Expect.equal
                    [ BlobValue [ 4, 0 ], BlobValue [ 4, 1, 0 ], BlobValue [ 2, 1, 0 ] ]
                    (List.map PineLanguageStrict.valueFromInt [ 0, 256, -256 ])
        , describe "Invalid integer encodings are errors"
            (List.indexedMap
                (\index value ->
                    test (String.fromInt index) (\_ -> expectError (PineLanguageStrict.bigIntFromValue value))
                )
                [ ListValue [], BlobValue [], PineLanguageStrict.trueValue, PineLanguageStrict.falseValue, BlobValue [ 0, 1 ], BlobValue [ 4, 256 ] ]
            )
        ]


tagged : String -> List Value -> Value
tagged name arguments =
    ListValue (PineLanguageStrict.valueFromString name :: arguments)


valueExamples : List ( String, Value )
valueExamples =
    [ ( "empty blob", BlobValue [] )
    , ( "zero byte", BlobValue [ 0 ] )
    , ( "byte boundaries", BlobValue [ 0, 1, 127, 128, 255 ] )
    , ( "true", PineLanguageStrict.trueValue )
    , ( "false", PineLanguageStrict.falseValue )
    , ( "empty list", ListValue [] )
    , ( "singleton list", ListValue [ BlobValue [ 255 ] ] )
    , ( "mixed nested list", ListValue [ BlobValue [], ListValue [ ListValue [], BlobValue [ 0, 255 ] ], BlobValue [ 42 ] ] )
    , ( "encoded expression", tagged "Environment" [] )
    , ( "malformed expression", tagged "Eval" [ BlobValue [] ] )
    ]


expressionExamples : List ( String, Expression )
expressionExamples =
    let
        literal =
            LitralExpression (BlobValue [ 0, 255 ])

        invalidEval =
            EvalExpression (LitralExpression (BlobValue [])) EnvironmentExpression
    in
    List.map (\( name, value ) -> ( "literal " ++ name, LitralExpression value )) valueExamples
        ++ [ ( "environment", EnvironmentExpression )
           , ( "empty list", ListExpression [] )
           , ( "nested list", ListExpression [ literal, ListExpression [ EnvironmentExpression, ListExpression [] ] ] )
           , ( "builtin", BuiltinExpression "length" EnvironmentExpression )
           , ( "true conditional with an invalid unselected branch", ConditionalExpression (LitralExpression PineLanguageStrict.trueValue) invalidEval literal )
           , ( "false conditional with an invalid unselected branch", ConditionalExpression (LitralExpression PineLanguageStrict.falseValue) literal invalidEval )
           , ( "conditional depending on the environment", ConditionalExpression EnvironmentExpression literal (ListExpression []) )
           , ( "eval with a rebound environment", EvalExpression (LitralExpression (tagged "Environment" [])) literal )
           , ( "invalid eval", invalidEval )
           , ( "builtin input error", BuiltinExpression "head" invalidEval )
           , ( "list item error", ListExpression [ literal, invalidEval ] )
           , ( "label with raw data", LabelExpression (tagged "Unknown" [ BlobValue [ 0, 255 ] ]) EnvironmentExpression )
           , ( "nested labels", LabelExpression (ListValue []) (LabelExpression (BlobValue []) literal) )
           ]


expectError : Result String a -> Expect.Expectation
expectError result =
    case result of
        Err message ->
            Expect.notEqual "" message

        Ok _ ->
            Expect.fail "Expected an error, but decoding succeeded."
