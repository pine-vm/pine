module PineLanguageStrict exposing
    ( Expression(..)
    , applyBuiltinFunction
    , bigIntFromValue
    , encodeExpressionAsValue
    , evalExpression
    , falseValue
    , parseExpressionFromValue
    , stringFromValue
    , trueValue
    , valueFromBigInt
    , valueFromBool
    , valueFromInt
    , valueFromString
    )

{-| Pine expressions, their 2026 encoding, and a strict reference interpreter.

Malformed nodes retain their encoding but evaluate to the empty list.

Labels are arbitrary Pine values and have no effect on evaluation.

-}

import BigInt
import Bitwise
import Bytes
import PineLanguage exposing (Value(..), bytesFromList, bytesToList)


type Expression
    = LitralExpression Value
    | ListExpression (List Expression)
    | EvalExpression Expression Expression
    | BuiltinExpression String Expression
    | ConditionalExpression Expression Expression Expression
    | EnvironmentExpression
    | LabelExpression Value Expression
    | MalformedExpression Value


encodeExpressionAsValue : Expression -> Value
encodeExpressionAsValue expression =
    let
        node name fields =
            ListValue (valueFromString name :: fields)
    in
    case expression of
        LitralExpression value ->
            node "Litral" [ value ]

        ListExpression items ->
            node "List" (List.map encodeExpressionAsValue items)

        EvalExpression encoded environment ->
            node "Eval" [ encodeExpressionAsValue encoded, encodeExpressionAsValue environment ]

        BuiltinExpression function input ->
            node "Builtin" [ valueFromString function, encodeExpressionAsValue input ]

        ConditionalExpression condition falseBranch trueBranch ->
            node "Conditional" (List.map encodeExpressionAsValue [ condition, falseBranch, trueBranch ])

        EnvironmentExpression ->
            node "Environment" []

        LabelExpression label tagged ->
            node "Label" [ label, encodeExpressionAsValue tagged ]

        MalformedExpression encoded ->
            encoded


parseExpressionFromValue : Value -> Expression
parseExpressionFromValue value =
    case value of
        ListValue (tag :: arguments) ->
            case ( stringFromValue tag, arguments ) of
                ( Ok "Litral", [ literal ] ) ->
                    LitralExpression literal

                ( Ok "List", items ) ->
                    ListExpression (List.map parseExpressionFromValue items)

                ( Ok "Eval", [ encoded, environment ] ) ->
                    EvalExpression (parseExpressionFromValue encoded) (parseExpressionFromValue environment)

                ( Ok "Builtin", [ function, input ] ) ->
                    case stringFromValue function of
                        Ok name ->
                            case builtinFunction name of
                                Just _ ->
                                    BuiltinExpression name (parseExpressionFromValue input)

                                Nothing ->
                                    MalformedExpression value

                        Err _ ->
                            MalformedExpression value

                ( Ok "Conditional", [ condition, falseBranch, trueBranch ] ) ->
                    ConditionalExpression
                        (parseExpressionFromValue condition)
                        (parseExpressionFromValue falseBranch)
                        (parseExpressionFromValue trueBranch)

                ( Ok "Environment", [] ) ->
                    EnvironmentExpression

                ( Ok "Label", [ label, tagged ] ) ->
                    LabelExpression label (parseExpressionFromValue tagged)

                _ ->
                    MalformedExpression value

        _ ->
            MalformedExpression value


evalExpression : Expression -> Value -> Value
evalExpression expression environment =
    let
        evaluate child =
            evalExpression child environment
    in
    case expression of
        LitralExpression value ->
            value

        ListExpression items ->
            ListValue (List.map evaluate items)

        EvalExpression encoded innerEnvironment ->
            evalExpression (parseExpressionFromValue (evaluate encoded)) (evaluate innerEnvironment)

        EnvironmentExpression ->
            environment

        BuiltinExpression function input ->
            applyBuiltinFunction function (evaluate input)

        ConditionalExpression condition falseBranch trueBranch ->
            if evaluate condition == trueValue then
                evaluate trueBranch

            else
                evaluate falseBranch

        LabelExpression _ tagged ->
            evaluate tagged

        MalformedExpression _ ->
            ListValue []


applyBuiltinFunction : String -> Value -> Value
applyBuiltinFunction name input =
    case builtinFunction name of
        Just apply ->
            apply input

        Nothing ->
            ListValue []


builtinFunction : String -> Maybe (Value -> Value)
builtinFunction name =
    case name of
        "equal" ->
            Just
                (\input ->
                    case input of
                        BlobValue bytes ->
                            valueFromBool (allEqual (bytesToList bytes))

                        ListValue items ->
                            valueFromBool (allEqual items)
                )

        "negate" ->
            Just
                (\input ->
                    case input of
                        BlobValue bytes ->
                            case bytesToList bytes of
                                4 :: rest ->
                                    blob (2 :: rest)

                                2 :: rest ->
                                    blob (4 :: rest)

                                _ ->
                                    ListValue []

                        ListValue _ ->
                            ListValue []
                )

        "length" ->
            Just (sequenceLength >> valueFromInt)

        "head" ->
            Just
                (\input ->
                    case input of
                        ListValue items ->
                            Maybe.withDefault (ListValue []) (List.head items)

                        BlobValue bytes ->
                            blob (List.take 1 (bytesToList bytes))
                )

        "skip" ->
            Just (sliceSequence True)

        "take" ->
            Just (sliceSequence False)

        "reverse" ->
            Just (mapSequence List.reverse List.reverse)

        "concat" ->
            Just concatSequences

        "int_add" ->
            Just (aggregateIntegers BigInt.add (BigInt.fromInt 0))

        "int_mul" ->
            Just (aggregateIntegers BigInt.mul (BigInt.fromInt 1))

        "int_is_sorted_asc" ->
            Just integersAreSorted

        "bit_and" ->
            Just (combineBlobs False Bitwise.and)

        "bit_or" ->
            Just (combineBlobs True Bitwise.or)

        "bit_xor" ->
            Just (combineBlobs True Bitwise.xor)

        "bit_not" ->
            Just
                (\input ->
                    case input of
                        BlobValue bytes ->
                            blob (List.map (Bitwise.xor 255) (bytesToList bytes))

                        ListValue _ ->
                            ListValue []
                )

        "bit_shift_left" ->
            Just (shiftBlob True)

        "bit_shift_right" ->
            Just (shiftBlob False)

        _ ->
            Nothing


allEqual : List a -> Bool
allEqual items =
    case items of
        [] ->
            True

        first :: rest ->
            List.all ((==) first) rest


sequenceLength : Value -> Int
sequenceLength value =
    case value of
        BlobValue bytes ->
            Bytes.width bytes

        ListValue items ->
            List.length items


mapSequence : (List Int -> List Int) -> (List Value -> List Value) -> Value -> Value
mapSequence mapBlob mapList value =
    case value of
        BlobValue bytes ->
            blob (mapBlob (bytesToList bytes))

        ListValue items ->
            ListValue (mapList items)


sliceSequence : Bool -> Value -> Value
sliceSequence drop input =
    case input of
        ListValue [ countValue, sequence ] ->
            case boundedCount (sequenceLength sequence) countValue of
                Ok count ->
                    if drop then
                        mapSequence (List.drop count) (List.drop count) sequence

                    else
                        mapSequence (List.take count) (List.take count) sequence

                Err _ ->
                    ListValue []

        _ ->
            ListValue []


boundedCount : Int -> Value -> Result String Int
boundedCount limit value =
    bigIntFromValue value
        |> Result.map (clampCount limit)


clampCount : Int -> BigInt.BigInt -> Int
clampCount limit integer =
    if BigInt.lt integer (BigInt.fromInt 0) then
        0

    else if BigInt.gte integer (BigInt.fromInt limit) then
        limit

    else
        -- The comparison above guarantees this is a small nonnegative integer.
        decimalDigitsToInt (BigInt.toString integer)


concatSequences : Value -> Value
concatSequences input =
    case input of
        ListValue items ->
            case List.filter ((/=) (ListValue [])) items of
                [] ->
                    ListValue []

                (BlobValue _) :: _ ->
                    collectBlobs [] items
                        |> Maybe.map (List.concat >> blob)
                        |> Maybe.withDefault (ListValue [])

                _ ->
                    collectLists [] items
                        |> Maybe.map (List.concat >> ListValue)
                        |> Maybe.withDefault (ListValue [])

        BlobValue _ ->
            ListValue []


collectBlobs : List (List Int) -> List Value -> Maybe (List (List Int))
collectBlobs reversed remaining =
    case remaining of
        [] ->
            Just (List.reverse reversed)

        (BlobValue bytes) :: rest ->
            collectBlobs (bytesToList bytes :: reversed) rest

        (ListValue []) :: rest ->
            collectBlobs reversed rest

        _ ->
            Nothing


collectLists : List (List Value) -> List Value -> Maybe (List (List Value))
collectLists reversed remaining =
    case remaining of
        [] ->
            Just (List.reverse reversed)

        (ListValue items) :: rest ->
            collectLists (items :: reversed) rest

        _ ->
            Nothing


aggregateIntegers : (BigInt.BigInt -> BigInt.BigInt -> BigInt.BigInt) -> BigInt.BigInt -> Value -> Value
aggregateIntegers combine seed input =
    case input of
        ListValue items ->
            aggregateIntegerList combine seed items

        BlobValue _ ->
            ListValue []


aggregateIntegerList : (BigInt.BigInt -> BigInt.BigInt -> BigInt.BigInt) -> BigInt.BigInt -> List Value -> Value
aggregateIntegerList combine aggregate remaining =
    case remaining of
        [] ->
            valueFromBigInt aggregate

        item :: rest ->
            case bigIntFromValue item of
                Ok integer ->
                    aggregateIntegerList combine (combine aggregate integer) rest

                Err _ ->
                    ListValue []


integersAreSorted : Value -> Value
integersAreSorted input =
    case input of
        ListValue [] ->
            trueValue

        ListValue (first :: rest) ->
            case bigIntFromValue first of
                Ok integer ->
                    integerListIsSorted integer rest

                Err _ ->
                    ListValue []

        BlobValue _ ->
            ListValue []


integerListIsSorted : BigInt.BigInt -> List Value -> Value
integerListIsSorted previous remaining =
    case remaining of
        [] ->
            trueValue

        item :: rest ->
            case bigIntFromValue item of
                Ok integer ->
                    if BigInt.lt integer previous then
                        falseValue

                    else
                        integerListIsSorted integer rest

                Err _ ->
                    ListValue []


combineBlobs : Bool -> (Int -> Int -> Int) -> Value -> Value
combineBlobs pad combine input =
    case input of
        ListValue ((BlobValue first) :: rest) ->
            combineBlobList pad combine (bytesToList first) rest

        _ ->
            ListValue []


combineBlobList : Bool -> (Int -> Int -> Int) -> List Int -> List Value -> Value
combineBlobList pad combine aggregate remaining =
    case remaining of
        [] ->
            blob aggregate

        (BlobValue next) :: rest ->
            let
                bytes =
                    bytesToList next

                width =
                    if pad then
                        max (List.length aggregate) (List.length bytes)

                    else
                        min (List.length aggregate) (List.length bytes)

                align value =
                    List.repeat (max 0 (width - List.length value)) 0
                        ++ List.drop (max 0 (List.length value - width)) value
            in
            combineBlobList pad
                combine
                (List.map2 combine (align aggregate) (align bytes))
                rest

        _ ->
            ListValue []


shiftBlob : Bool -> Value -> Value
shiftBlob left input =
    case input of
        ListValue [ countValue, BlobValue inputBytes ] ->
            let
                bytes =
                    bytesToList inputBytes
            in
            case boundedCount (List.length bytes * 8) countValue of
                Ok count ->
                    let
                        byteOffset =
                            count // 8

                        bitOffset =
                            modBy 8 count

                        shifted =
                            if left then
                                shiftBytesLeft bitOffset 0 [] (List.reverse (List.drop byteOffset bytes))
                                    ++ List.repeat byteOffset 0

                            else
                                List.repeat byteOffset 0
                                    ++ List.reverse
                                        (shiftBytesRight bitOffset
                                            0
                                            []
                                            (List.take (List.length bytes - byteOffset) bytes)
                                        )
                    in
                    blob shifted

                Err _ ->
                    ListValue []

        _ ->
            ListValue []


shiftBytesLeft : Int -> Int -> List Int -> List Int -> List Int
shiftBytesLeft offset carry result remaining =
    case remaining of
        [] ->
            result

        byte :: rest ->
            shiftBytesLeft offset
                (Bitwise.shiftRightZfBy (8 - offset) byte)
                (Bitwise.and 255 (Bitwise.or carry (Bitwise.shiftLeftBy offset byte)) :: result)
                rest


shiftBytesRight : Int -> Int -> List Int -> List Int -> List Int
shiftBytesRight offset carry result remaining =
    case remaining of
        [] ->
            result

        byte :: rest ->
            shiftBytesRight offset
                (Bitwise.and 255 (Bitwise.shiftLeftBy (8 - offset) byte))
                (Bitwise.or carry (Bitwise.shiftRightZfBy offset byte) :: result)
                rest


trueValue : Value
trueValue =
    blob [ 4 ]


falseValue : Value
falseValue =
    blob [ 2 ]


blob : List Int -> Value
blob =
    BlobValue << bytesFromList


valueFromBool : Bool -> Value
valueFromBool value =
    if value then
        trueValue

    else
        falseValue


valueFromInt : Int -> Value
valueFromInt =
    PineLanguage.valueFromInt


valueFromBigInt : BigInt.BigInt -> Value
valueFromBigInt integer =
    let
        sign =
            if BigInt.lt integer (BigInt.fromInt 0) then
                2

            else
                4
    in
    blob (sign :: unsignedIntegerBytes (BigInt.abs integer))


unsignedIntegerBytes : BigInt.BigInt -> List Int
unsignedIntegerBytes integer =
    String.foldl
        (\digit bytes ->
            multiplyBytesByTen (Char.toCode digit - Char.toCode '0') [] (List.reverse bytes)
        )
        [ 0 ]
        (BigInt.toString integer)


multiplyBytesByTen : Int -> List Int -> List Int -> List Int
multiplyBytesByTen carry result remaining =
    case remaining of
        [] ->
            if carry == 0 then
                result

            else
                carry :: result

        byte :: rest ->
            let
                product =
                    byte * 10 + carry
            in
            multiplyBytesByTen (product // 256) (modBy 256 product :: result) rest


decimalDigitsToInt : String -> Int
decimalDigitsToInt digits =
    String.foldl
        (\digit aggregate -> aggregate * 10 + Char.toCode digit - Char.toCode '0')
        0
        digits


bigIntFromValue : Value -> Result String BigInt.BigInt
bigIntFromValue value =
    case value of
        BlobValue bytes ->
            case bytesToList bytes of
                sign :: first :: rest ->
                    if sign == 2 || sign == 4 then
                        let
                            magnitude =
                                unsignedIntegerFromBytes (first :: rest)
                        in
                        Ok
                            (if sign == 2 then
                                BigInt.negate magnitude

                             else
                                magnitude
                            )

                    else
                        Err "Invalid signed integer sign byte."

                _ ->
                    Err "A signed integer requires a sign byte and at least one magnitude byte."

        ListValue _ ->
            Err "A signed integer requires a sign byte and at least one magnitude byte."


unsignedIntegerFromBytes : List Int -> BigInt.BigInt
unsignedIntegerFromBytes bytes =
    List.foldl
        (\byte aggregate ->
            BigInt.add (BigInt.mul aggregate (BigInt.fromInt 256)) (BigInt.fromInt byte)
        )
        (BigInt.fromInt 0)
        bytes


valueFromString : String -> Value
valueFromString =
    PineLanguage.valueFromString


stringFromValue : Value -> Result String String
stringFromValue =
    PineLanguage.stringFromValue
