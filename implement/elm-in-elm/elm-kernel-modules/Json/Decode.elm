module Json.Decode exposing
    ( Decoder
    , Error(..)
    , Value
    , andThen
    , array
    , at
    , bool
    , decodeString
    , decodeValue
    , dict
    , errorToString
    , fail
    , field
    , float
    , index
    , int
    , keyValuePairs
    , lazy
    , list
    , map
    , map2
    , map3
    , map4
    , map5
    , map6
    , map7
    , map8
    , maybe
    , null
    , nullable
    , oneOf
    , oneOrMore
    , parseJsonStringToValue
    , skipWhitespace
    , string
    , succeed
    , value
    )

import Array
import Dict
import Json.Encode


{-| The same JSON value type used by `Json.Encode`.
-}
type alias Value =
    Json.Encode.Value


{-| A structured error describing exactly how the decoder failed. You can use
this to create more elaborate visualizations of a decoder problem. For example,
you could show the entire JSON object and show the part causing the failure in
red.
-}
type Error
    = Field String Error
    | Index Int Error
    | OneOf (List Error)
    | Failure String Value


type String
    = String Int
      -- We need another tag to prevent the compiler from assuming that the condition for tag 'String' is always true.
    | AnyOtherKind_String


type Elm_Float
    = Elm_Float Int Int
    | AnyOtherKind_Float


type alias Decoder a =
    Value -> Result Error a


decodeValue : Decoder a -> Value -> Result Error a
decodeValue decoder jsonValue =
    decoder jsonValue


{-| Do not do anything with a JSON value, just bring it into Elm as a `Value`.
This can be useful if you have particularly complex data that you would like to
deal with later. Or if you are going to send it out a port and do not care
about its structure.
-}
value : Decoder Value
value =
    Ok


{-| Decode a `null` value into some Elm value.

    decodeString (null False) "null" == Ok False
    decodeString (null 42) "null"    == Ok 42
    decodeString (null 42) "42"      == Err ..
    decodeString (null 42) "false"   == Err ..

So if you ever see a `null`, this will return whatever value you specified.

-}
null : a -> Decoder a
null ok jsonValue =
    if jsonValue == Json.Encode.NullValue then
        Ok ok

    else
        Err (Failure "Expecting null" jsonValue)


bool : Decoder Bool
bool jsonValue =
    case jsonValue of
        Json.Encode.BoolValue boolVal ->
            Ok boolVal

        _ ->
            Err (Failure "Expecting a BOOL" jsonValue)


int : Decoder Int
int jsonValue =
    case jsonValue of
        Json.Encode.IntValue intVal ->
            Ok intVal

        Json.Encode.FloatValue floatAsString ->
            case jsonNumberToFloat floatAsString of
                Just number ->
                    let
                        ( numerator, denominator ) =
                            jsonFloatComponents number

                        quotient =
                            numerator // denominator
                    in
                    if denominator /= 0 && Pine_builtin.equal [ Pine_builtin.int_mul [ quotient, denominator ], numerator ] then
                        Ok quotient

                    else
                        Err (Failure "Expecting an INT" jsonValue)

                Nothing ->
                    Err (Failure "Expecting an INT" jsonValue)

        _ ->
            Err (Failure "Expecting an INT" jsonValue)


string : Decoder String
string jsonValue =
    case jsonValue of
        Json.Encode.StringValue stringVal ->
            Ok stringVal

        _ ->
            Err (Failure "Expecting a STRING" jsonValue)


list : Decoder a -> Decoder (List a)
list decoder jsonValue =
    case jsonValue of
        Json.Encode.ArrayValue values ->
            decodeListRecursively [] decoder values

        _ ->
            Err (Failure "Expecting a LIST" jsonValue)


array : Decoder a -> Decoder (Array.Array a)
array decoder jsonValue =
    case jsonValue of
        Json.Encode.ArrayValue values ->
            case decodeListRecursively [] decoder values of
                Ok decodedList ->
                    Ok (Array.fromList decodedList)

                Err err ->
                    Err err

        _ ->
            Err (Failure "Expecting an ARRAY" jsonValue)


decodeListRecursively : List a -> Decoder a -> List Value -> Result Error (List a)
decodeListRecursively result decoder values =
    case values of
        [] ->
            Ok (List.reverse result)

        itemValue :: rest ->
            case decoder itemValue of
                Ok a ->
                    decodeListRecursively (a :: result) decoder rest

                Err err ->
                    Err (Index (List.length result) err)


field : String -> Decoder a -> Decoder a
field key decoder jsonValue =
    case jsonValue of
        Json.Encode.ObjectValue fields ->
            case findField key (List.reverse fields) of
                Just fieldValue ->
                    case decoder fieldValue of
                        Ok valueDecoded ->
                            Ok valueDecoded

                        Err err ->
                            Err (Field key err)

                Nothing ->
                    Err (Failure ("Expecting an OBJECT with a field named `" ++ key ++ "`") jsonValue)

        _ ->
            Err (Failure ("Expecting an OBJECT with a field named `" ++ key ++ "`") jsonValue)


{-| Search backwards so the last occurrence wins, even when its decoder fails.
-}
findField : String -> List ( String, Value ) -> Maybe Value
findField key reversedFields =
    case reversedFields of
        [] ->
            Nothing

        ( name, fieldValue ) :: rest ->
            if name == key then
                Just fieldValue

            else
                findField key rest


float : Decoder Float
float jsonValue =
    case jsonValue of
        Json.Encode.FloatValue floatAsString ->
            case jsonNumberToFloat floatAsString of
                Just floatVal ->
                    Ok floatVal

                Nothing ->
                    Err (Failure "Expecting a FLOAT" jsonValue)

        Json.Encode.IntValue intVal ->
            Ok (toFloat intVal)

        _ ->
            Err (Failure "Expecting a FLOAT" jsonValue)


jsonNumberToFloat : String -> Maybe Float
jsonNumberToFloat source =
    case source of
        "NaN" ->
            Just (Elm_Float 0 0)

        "Infinity" ->
            Just (Elm_Float 1 0)

        "-Infinity" ->
            Just (Elm_Float -1 0)

        _ ->
            jsonFiniteNumberToFloat source


jsonFiniteNumberToFloat : String -> Maybe Float
jsonFiniteNumberToFloat source =
    case String.split "e" (String.toLower source) of
        [ mantissa ] ->
            String.toFloat mantissa

        [ mantissa, exponent ] ->
            Maybe.map2
                (\number power ->
                    let
                        ( numerator, denominator ) =
                            jsonFloatComponents number
                    in
                    if power < 0 then
                        Elm_Float numerator (Pine_builtin.int_mul [ denominator, 10 ^ negate power ])

                    else
                        Elm_Float (Pine_builtin.int_mul [ numerator, 10 ^ power ]) denominator
                )
                (String.toFloat mantissa)
                (String.toInt exponent)

        _ ->
            Nothing


jsonFloatComponents : Float -> ( Int, Int )
jsonFloatComponents number =
    case number of
        Elm_Float numerator denominator ->
            ( numerator, denominator )

        _ ->
            ( number, 1 )


index : Int -> Decoder a -> Decoder a
index targetIndex decoder jsonValue =
    case jsonValue of
        Json.Encode.ArrayValue values ->
            if targetIndex < 0 || targetIndex >= List.length values then
                Err
                    (Failure
                        ("Expecting a LONGER array. Need index "
                            ++ String.fromInt targetIndex
                            ++ " but only see "
                            ++ String.fromInt (List.length values)
                            ++ " entries"
                        )
                        jsonValue
                    )

            else
                case List.drop targetIndex values of
                    indexedValue :: _ ->
                        case decoder indexedValue of
                            Ok valueDecoded ->
                                Ok valueDecoded

                            Err err ->
                                Err (Index targetIndex err)

                    [] ->
                        Err (Failure "Expecting an ARRAY" jsonValue)

        _ ->
            Err (Failure "Expecting an ARRAY" jsonValue)


map : (a -> b) -> Decoder a -> Decoder b
map func decoder jsonValue =
    case decoder jsonValue of
        Ok a ->
            Ok (func a)

        Err err ->
            Err err


map2 :
    (a -> b -> value)
    -> Decoder a
    -> Decoder b
    -> Decoder value
map2 func decoderA decoderB jsonValue =
    case decoderA jsonValue of
        Err err ->
            Err err

        Ok a ->
            case decoderB jsonValue of
                Err err ->
                    Err err

                Ok b ->
                    Ok (func a b)


map3 :
    (a -> b -> c -> value)
    -> Decoder a
    -> Decoder b
    -> Decoder c
    -> Decoder value
map3 func decoderA decoderB decoderC jsonValue =
    map2 (<|) (map2 func decoderA decoderB) decoderC jsonValue


map4 :
    (a -> b -> c -> d -> value)
    -> Decoder a
    -> Decoder b
    -> Decoder c
    -> Decoder d
    -> Decoder value
map4 func decoderA decoderB decoderC decoderD jsonValue =
    map2 (<|) (map3 func decoderA decoderB decoderC) decoderD jsonValue


map5 :
    (a -> b -> c -> d -> e -> value)
    -> Decoder a
    -> Decoder b
    -> Decoder c
    -> Decoder d
    -> Decoder e
    -> Decoder value
map5 func decoderA decoderB decoderC decoderD decoderE jsonValue =
    case decoderA jsonValue of
        Err err ->
            Err err

        Ok a ->
            case decoderB jsonValue of
                Err err ->
                    Err err

                Ok b ->
                    case decoderC jsonValue of
                        Err err ->
                            Err err

                        Ok c ->
                            case decoderD jsonValue of
                                Err err ->
                                    Err err

                                Ok d ->
                                    case decoderE jsonValue of
                                        Err err ->
                                            Err err

                                        Ok e ->
                                            Ok (func a b c d e)


map6 :
    (a -> b -> c -> d -> e -> f -> value)
    -> Decoder a
    -> Decoder b
    -> Decoder c
    -> Decoder d
    -> Decoder e
    -> Decoder f
    -> Decoder value
map6 func decoderA decoderB decoderC decoderD decoderE decoderF jsonValue =
    case decoderA jsonValue of
        Err err ->
            Err err

        Ok a ->
            case decoderB jsonValue of
                Err err ->
                    Err err

                Ok b ->
                    case decoderC jsonValue of
                        Err err ->
                            Err err

                        Ok c ->
                            case decoderD jsonValue of
                                Err err ->
                                    Err err

                                Ok d ->
                                    case decoderE jsonValue of
                                        Err err ->
                                            Err err

                                        Ok e ->
                                            case decoderF jsonValue of
                                                Err err ->
                                                    Err err

                                                Ok f ->
                                                    Ok (func a b c d e f)


map7 :
    (a -> b -> c -> d -> e -> f -> g -> value)
    -> Decoder a
    -> Decoder b
    -> Decoder c
    -> Decoder d
    -> Decoder e
    -> Decoder f
    -> Decoder g
    -> Decoder value
map7 func decoderA decoderB decoderC decoderD decoderE decoderF decoderG jsonValue =
    case decoderA jsonValue of
        Err err ->
            Err err

        Ok a ->
            case decoderB jsonValue of
                Err err ->
                    Err err

                Ok b ->
                    case decoderC jsonValue of
                        Err err ->
                            Err err

                        Ok c ->
                            case decoderD jsonValue of
                                Err err ->
                                    Err err

                                Ok d ->
                                    case decoderE jsonValue of
                                        Err err ->
                                            Err err

                                        Ok e ->
                                            case decoderF jsonValue of
                                                Err err ->
                                                    Err err

                                                Ok f ->
                                                    case decoderG jsonValue of
                                                        Err err ->
                                                            Err err

                                                        Ok g ->
                                                            Ok (func a b c d e f g)


map8 :
    (a -> b -> c -> d -> e -> f -> g -> h -> value)
    -> Decoder a
    -> Decoder b
    -> Decoder c
    -> Decoder d
    -> Decoder e
    -> Decoder f
    -> Decoder g
    -> Decoder h
    -> Decoder value
map8 func decoderA decoderB decoderC decoderD decoderE decoderF decoderG decoderH jsonValue =
    case decoderA jsonValue of
        Err err ->
            Err err

        Ok a ->
            case decoderB jsonValue of
                Err err ->
                    Err err

                Ok b ->
                    case decoderC jsonValue of
                        Err err ->
                            Err err

                        Ok c ->
                            case decoderD jsonValue of
                                Err err ->
                                    Err err

                                Ok d ->
                                    case decoderE jsonValue of
                                        Err err ->
                                            Err err

                                        Ok e ->
                                            case decoderF jsonValue of
                                                Err err ->
                                                    Err err

                                                Ok f ->
                                                    case decoderG jsonValue of
                                                        Err err ->
                                                            Err err

                                                        Ok g ->
                                                            case decoderH jsonValue of
                                                                Err err ->
                                                                    Err err

                                                                Ok h ->
                                                                    Ok (func a b c d e f g h)


andThen : (a -> Decoder b) -> Decoder a -> Decoder b
andThen callback decoder jsonValue =
    case decoder jsonValue of
        Ok a ->
            callback a jsonValue

        Err err ->
            Err err


oneOf : List (Decoder a) -> Decoder a
oneOf decoders jsonValue =
    oneOfRecursively [] decoders jsonValue


oneOfRecursively : List Error -> List (Decoder a) -> Value -> Result Error a
oneOfRecursively errors decoders jsonValue =
    case decoders of
        [] ->
            Err (OneOf (List.reverse errors))

        decoder :: rest ->
            case decoder jsonValue of
                Ok a ->
                    Ok a

                Err err ->
                    oneOfRecursively (err :: errors) rest jsonValue


nullable : Decoder a -> Decoder (Maybe a)
nullable decoder =
    oneOf [ null Nothing, map Just decoder ]


lazy : (() -> Decoder a) -> Decoder a
lazy callback jsonValue =
    callback () jsonValue


{-| Ignore the JSON and produce a certain Elm value.

    decodeString (succeed 42) "true"    == Ok 42
    decodeString (succeed 42) "[1,2,3]" == Ok 42
    decodeString (succeed 42) "hello"   == Err ... -- this is not a valid JSON string

This is handy when used with `oneOf` or `andThen`.

-}
succeed : a -> Decoder a
succeed success _ =
    Ok success


{-| Ignore the JSON and make the decoder fail. This is handy when used with
`oneOf` or `andThen` where you want to give a custom error message in some
case.

See the [`andThen`](#andThen) docs for an example.

-}
fail : String -> Decoder a
fail error jsonValue =
    Err (Failure error jsonValue)


{-| Parse the given string into a JSON value and then run the `Decoder` on it.
This will fail if the string is not well-formed JSON or if the `Decoder`
fails for some reason.

    decodeString int "4"     == Ok 4
    decodeString int "1 + 2" == Err ...

-}
decodeString : Decoder a -> String -> Result Error a
decodeString decoder jsonString =
    case parseJsonStringToValue jsonString of
        Err parseErr ->
            Err (Failure ("This is not valid JSON! " ++ parseErr) (Json.Encode.string jsonString))

        Ok jsonValue ->
            decodeValue decoder jsonValue


parseJsonStringToValue : String -> Result String Value
parseJsonStringToValue (String jsonStringBytes) =
    case parseValue jsonStringBytes 0 of
        ( Ok ok, consumedBytes ) ->
            let
                afterTrimOffsetBytes : Int
                afterTrimOffsetBytes =
                    skipWhitespace
                        jsonStringBytes
                        consumedBytes
            in
            if
                Pine_builtin.equal
                    [ afterTrimOffsetBytes
                    , Pine_builtin.length jsonStringBytes
                    ]
            then
                -- We successfully parsed the entire JSON string
                Ok ok

            else
                let
                    followingChar =
                        Pine_builtin.take
                            [ 4
                            , Pine_builtin.skip [ afterTrimOffsetBytes, jsonStringBytes ]
                            ]
                in
                -- There are still characters left after parsing, which is unexpected
                let
                    afterTrimOffsetChars : Int
                    afterTrimOffsetChars =
                        Pine_builtin.concat
                            [ Pine_builtin.take [ 1, 0 ]
                            , Pine_builtin.bit_shift_right [ 2, Pine_builtin.skip [ 1, afterTrimOffsetBytes ] ]
                            ]
                in
                Err
                    ("Unexpected character at end of JSON, at offset "
                        ++ String.fromInt afterTrimOffsetChars
                        ++ ": '"
                        ++ String.fromChar followingChar
                        ++ "'"
                    )

        ( Err err, consumed ) ->
            Err ("Error at character " ++ String.fromInt (consumed // 4) ++ ": " ++ err)


type alias Parser a =
    List Char -> Int -> ( Result String a, Int )


parseValue : Int -> Int -> ( Result String Value, Int )
parseValue srcBytes offset0 =
    let
        -- First, skip any whitespace from offset0 forward
        offset1 : Int
        offset1 =
            skipWhitespace srcBytes offset0

        -- Peek at the next character
        nextChar =
            Pine_builtin.take [ 4, Pine_builtin.skip [ offset1, srcBytes ] ]
    in
    if Pine_builtin.equal [ Pine_builtin.length nextChar, 0 ] then
        -- We ran out of input
        ( Err "Unexpected end of input while parsing value", offset1 )

    else
        -- We have at least one character to work with
        case nextChar of
            'n' ->
                -- Attempt to parse `null`
                parseNull srcBytes offset1

            't' ->
                -- Attempt to parse `true`
                parseTrue srcBytes offset1

            'f' ->
                -- Attempt to parse `false`
                parseFalse srcBytes offset1

            '"' ->
                -- Parse a JSON string (the leading quote is consumed here)
                case parseJsonStringLiteral srcBytes (Pine_builtin.int_add [ offset1, 4 ]) of
                    ( Ok str, offset2 ) ->
                        ( Ok (Json.Encode.StringValue str), offset2 )

                    ( Err err, offset2 ) ->
                        ( Err err, offset2 )

            '[' ->
                -- Parse an array (leading '[' is already consumed).
                case parseArray srcBytes (Pine_builtin.int_add [ offset1, 4 ]) of
                    ( Ok values, offset2 ) ->
                        ( Ok (Json.Encode.ArrayValue values), offset2 )

                    ( Err err, offset2 ) ->
                        ( Err err, offset2 )

            '{' ->
                -- Parse an object (leading '{' is already consumed).
                case parseObjectRec [] srcBytes (Pine_builtin.int_add [ offset1, 4 ]) of
                    ( Ok fields, offset2 ) ->
                        ( Ok (Json.Encode.ObjectValue fields), offset2 )

                    ( Err err, offset2 ) ->
                        ( Err err, offset2 )

            '-' ->
                -- Could be a negative number
                parseNumber srcBytes offset1

            _ ->
                if Char.isDigit nextChar then
                    -- It’s some digit, so parse a (positive) number
                    parseNumber srcBytes offset1

                else
                    ( Err ("Unexpected character while parsing value: '" ++ String.fromChar nextChar ++ "'")
                    , offset1
                    )


parseNull : Int -> Int -> ( Result String Value, Int )
parseNull srcBytes offset0 =
    let
        -- We expect the next 4 characters to be "null"
        nextChars =
            Pine_builtin.take [ 16, Pine_builtin.skip [ offset0, srcBytes ] ]
    in
    if Pine_builtin.equal [ nextChars, Pine_builtin.concat [ 'n', 'u', 'l', 'l' ] ] then
        ( Ok Json.Encode.NullValue, Pine_builtin.int_add [ offset0, 16 ] )

    else
        ( Err "Expecting 'null'", offset0 )


parseTrue : Int -> Int -> ( Result String Value, Int )
parseTrue srcBytes offset0 =
    let
        -- We expect the next 4 characters to be "true"
        nextChars =
            Pine_builtin.take [ 16, Pine_builtin.skip [ offset0, srcBytes ] ]
    in
    if Pine_builtin.equal [ nextChars, Pine_builtin.concat [ 't', 'r', 'u', 'e' ] ] then
        ( Ok (Json.Encode.BoolValue True), Pine_builtin.int_add [ offset0, 16 ] )

    else
        ( Err "Expecting 'true'", offset0 )


parseFalse : Int -> Int -> ( Result String Value, Int )
parseFalse srcBytes offset0 =
    let
        -- We expect the next 5 characters to be "false"
        nextChars =
            Pine_builtin.take [ 20, Pine_builtin.skip [ offset0, srcBytes ] ]
    in
    if Pine_builtin.equal [ nextChars, Pine_builtin.concat [ 'f', 'a', 'l', 's', 'e' ] ] then
        ( Ok (Json.Encode.BoolValue False), Pine_builtin.int_add [ offset0, 20 ] )

    else
        ( Err "Expecting 'false'", offset0 )


parseNumber : Int -> Int -> ( Result String Value, Int )
parseNumber srcBytes offset0 =
    case parseInt srcBytes offset0 of
        ( Ok intVal, offset1 ) ->
            let
                nextChar =
                    Pine_builtin.take [ 4, Pine_builtin.skip [ offset1, srcBytes ] ]
            in
            if Pine_builtin.equal [ nextChar, '.' ] then
                case parseDigits srcBytes (Pine_builtin.int_add [ offset1, 4 ]) of
                    ( Ok _, offset2 ) ->
                        parseNumberExponent srcBytes offset0 offset2 True intVal

                    ( Err err, offset2 ) ->
                        ( Err err, offset2 )

            else
                parseNumberExponent srcBytes offset0 offset1 False intVal

        ( Err err, offset1 ) ->
            ( Err err, offset1 )


parseNumberExponent : Int -> Int -> Int -> Bool -> Int -> ( Result String Value, Int )
parseNumberExponent srcBytes start offset hasFraction intVal =
    let
        nextChar =
            Pine_builtin.take [ 4, Pine_builtin.skip [ offset, srcBytes ] ]
    in
    if nextChar == 'e' || nextChar == 'E' then
        let
            afterE =
                Pine_builtin.int_add [ offset, 4 ]

            sign =
                Pine_builtin.take [ 4, Pine_builtin.skip [ afterE, srcBytes ] ]

            digitsStart =
                if sign == '+' || sign == '-' then
                    Pine_builtin.int_add [ afterE, 4 ]

                else
                    afterE
        in
        case parseDigits srcBytes digitsStart of
            ( Ok _, end ) ->
                parsedFloatValue srcBytes start end

            ( Err err, end ) ->
                ( Err err, end )

    else if hasFraction then
        parsedFloatValue srcBytes start offset

    else
        ( Ok (Json.Encode.IntValue intVal), offset )


parsedFloatValue : Int -> Int -> Int -> ( Result String Value, Int )
parsedFloatValue srcBytes start end =
    ( Ok
        (Json.Encode.FloatValue
            (String
                (Pine_builtin.take
                    [ Pine_builtin.int_add [ end, Pine_builtin.int_mul [ start, -1 ] ]
                    , Pine_builtin.skip [ start, srcBytes ]
                    ]
                )
            )
        )
    , end
    )


parseDigits : Int -> Int -> ( Result String Int, Int )
parseDigits srcBytes offset =
    if Char.isDigit (Pine_builtin.take [ 4, Pine_builtin.skip [ offset, srcBytes ] ]) then
        parseUnsignedIntRec 0 srcBytes offset

    else
        ( Err "Expecting a digit", offset )


{-|

    parseArray parses a JSON array starting at `offset` in the given `src` (a List Char).

    Examples:

        src = String.toList "[true, false, null]"
        parseArray src 0
        --> ( Ok [ Json.Encode.BoolValue True, Json.Encode.BoolValue False, Json.Encode.NullValue ], finalOffset )

-}
parseArray : Int -> Int -> ( Result String (List Value), Int )
parseArray srcBytes offset0 =
    -- First, skip any whitespace
    let
        offset1 =
            skipWhitespace srcBytes offset0

        -- Look at the next character
        nextChar =
            Pine_builtin.take [ 4, Pine_builtin.skip [ offset1, srcBytes ] ]
    in
    if Pine_builtin.equal [ Pine_builtin.length nextChar, 0 ] then
        -- We ran out of characters entirely
        ( Err "Unexpected end of input while parsing array", offset1 )

    else if Pine_builtin.equal [ nextChar, ']' ] then
        -- If it's a ']', that means an empty array: "[]"
        ( Ok [], Pine_builtin.int_add [ offset1, 4 ] )

    else
        -- Otherwise, parse one or more items
        parseArrayItems [] srcBytes offset1


parseArrayItems : List Value -> Int -> Int -> ( Result String (List Value), Int )
parseArrayItems itemsBefore srcBytes offset0 =
    let
        ( valResult, offsetAfterVal ) =
            parseValue srcBytes offset0
    in
    case valResult of
        Err msg ->
            -- If the item fails, we bubble up the error
            ( Err msg, offsetAfterVal )

        Ok val ->
            -- We successfully parsed one item: accumulate it, then look for comma or closing bracket
            let
                offset1 =
                    skipWhitespace srcBytes offsetAfterVal

                nextChar =
                    Pine_builtin.take [ 4, Pine_builtin.skip [ offset1, srcBytes ] ]

                items : List Value
                items =
                    Pine_builtin.concat [ itemsBefore, [ val ] ]
            in
            if Pine_builtin.equal [ Pine_builtin.length nextChar, 0 ] then
                -- We ran out unexpectedly, missing a ']' or another item
                ( Err "Unclosed array, expected ',' or ']'", offset1 )

            else
                case nextChar of
                    ',' ->
                        -- If we see a comma, skip it and parse the next item
                        parseArrayItems items srcBytes (Pine_builtin.int_add [ offset1, 4 ])

                    ']' ->
                        -- End of array
                        ( Ok items, Pine_builtin.int_add [ offset1, 4 ] )

                    _ ->
                        ( Err ("Expecting ',' or ']', got '" ++ String.fromChar nextChar ++ "'"), offset1 )


parseObjectRec : List ( String, Value ) -> Int -> Int -> ( Result String (List ( String, Value )), Int )
parseObjectRec fieldsBefore srcBytes offset0 =
    -- First, skip any whitespace
    let
        offset1 : Int
        offset1 =
            skipWhitespace srcBytes offset0

        -- Look at the next character
        nextChar =
            Pine_builtin.take [ 4, Pine_builtin.skip [ offset1, srcBytes ] ]
    in
    if Pine_builtin.equal [ Pine_builtin.length nextChar, 0 ] then
        -- We ran out of characters entirely
        ( Err "Unexpected end of input while parsing object", offset1 )

    else
        case nextChar of
            -- If it's a '}', that means an empty object: "{}"
            '}' ->
                if List.isEmpty fieldsBefore then
                    ( Ok fieldsBefore, Pine_builtin.int_add [ offset1, 4 ] )

                else
                    ( Err "Expecting an object key after ','", offset1 )

            -- Otherwise, parse one or more key-value pairs
            '"' ->
                let
                    ( keyResult, offsetAfterKey ) =
                        parseJsonStringLiteral srcBytes (Pine_builtin.int_add [ offset1, 4 ])
                in
                case keyResult of
                    Err msg ->
                        -- If the key fails, we bubble up the error
                        ( Err msg, offsetAfterKey )

                    Ok keyString ->
                        -- We successfully parsed one key: accumulate it, then look for colon and value
                        let
                            offset2 : Int
                            offset2 =
                                skipWhitespace srcBytes offsetAfterKey

                            nextChar2 =
                                Pine_builtin.take [ 4, Pine_builtin.skip [ offset2, srcBytes ] ]
                        in
                        case nextChar2 of
                            ':' ->
                                -- If we see a colon, skip it and parse the value
                                let
                                    offset3 =
                                        skipWhitespace srcBytes (Pine_builtin.int_add [ offset2, 4 ])

                                    ( valResult, offsetAfterVal ) =
                                        parseValue srcBytes offset3
                                in
                                case valResult of
                                    Err err ->
                                        -- If the value fails, we bubble up the error
                                        ( Err ("Error parsing object value: " ++ err), offsetAfterVal )

                                    Ok val ->
                                        -- We successfully parsed one value: accumulate it, then look for comma or closing brace
                                        let
                                            offset4 =
                                                skipWhitespace srcBytes offsetAfterVal

                                            nextChar3 =
                                                Pine_builtin.take [ 4, Pine_builtin.skip [ offset4, srcBytes ] ]

                                            fields : List ( String, Value )
                                            fields =
                                                Pine_builtin.concat [ fieldsBefore, [ ( keyString, val ) ] ]
                                        in
                                        if Pine_builtin.equal [ Pine_builtin.length nextChar3, 0 ] then
                                            -- We ran out of characters before finding a comma or closing brace
                                            ( Err "Unexpected end of input while reading JSON object", offset4 )

                                        else
                                            case nextChar3 of
                                                ',' ->
                                                    -- If we see a comma, skip it and parse the next item
                                                    parseObjectRec fields srcBytes (Pine_builtin.int_add [ offset4, 4 ])

                                                '}' ->
                                                    -- End of object
                                                    ( Ok fields, Pine_builtin.int_add [ offset4, 4 ] )

                                                _ ->
                                                    ( Err ("Expecting ',' or '}', got '" ++ String.fromChar nextChar3 ++ "'"), offset4 )

                            _ ->
                                ( Err ("Expecting ':' after object key '" ++ keyString ++ "'"), offset2 )

            _ ->
                ( Err ("Expecting '\"' to start object key, got '" ++ String.fromChar nextChar ++ "'"), offset1 )


errorToString : Error -> String
errorToString err =
    errorToStringHelp err []


errorToStringHelp : Error -> List String -> String
errorToStringHelp err context =
    case err of
        Field key subError ->
            let
                isSimple =
                    case String.uncons key of
                        Just ( first, rest ) ->
                            Char.isAlpha first && String.all Char.isAlphaNum rest

                        Nothing ->
                            False

                name =
                    if isSimple then
                        "." ++ key

                    else
                        "['" ++ key ++ "']"
            in
            errorToStringHelp subError (name :: context)

        Index offset subError ->
            errorToStringHelp subError (("[" ++ String.fromInt offset ++ "]") :: context)

        OneOf errors ->
            case errors of
                [] ->
                    "Ran into a Json.Decode.oneOf with no possibilities"
                        ++ (if List.isEmpty context then
                                "!"

                            else
                                " at json" ++ String.join "" (List.reverse context)
                           )

                [ single ] ->
                    errorToStringHelp single context

                _ ->
                    let
                        starter =
                            if List.isEmpty context then
                                "Json.Decode.oneOf"

                            else
                                "The Json.Decode.oneOf at json" ++ String.join "" (List.reverse context)
                    in
                    String.join "\n\n"
                        ((starter ++ " failed in the following " ++ String.fromInt (List.length errors) ++ " ways:")
                            :: List.indexedMap
                                (\i error -> "\n\n(" ++ String.fromInt (i + 1) ++ ") " ++ indentError (errorToString error))
                                errors
                        )

        Failure message failValue ->
            let
                introduction =
                    if List.isEmpty context then
                        "Problem with the given value:\n\n"

                    else
                        "Problem with the value at json" ++ String.join "" (List.reverse context) ++ ":\n\n    "
            in
            introduction ++ indentError (Json.Encode.encode 4 failValue) ++ "\n\n" ++ message


indentError : String -> String
indentError source =
    String.join "\n    " (String.split "\n" source)


parseJsonStringLiteral : Int -> Int -> ( Result String String, Int )
parseJsonStringLiteral sourceBytes offset =
    let
        ( result, newOffset ) =
            parseJsonStringSegments sourceBytes offset []
    in
    case result of
        Ok segments ->
            let
                allStringBytes =
                    Pine_builtin.concat segments
            in
            ( Ok (String allStringBytes), newOffset )

        Err message ->
            ( Err message, newOffset )


parseJsonStringSegments : Int -> Int -> List Int -> ( Result String (List Int), Int )
parseJsonStringSegments sourceBytes offset slicesSoFar =
    let
        simpleSegmentEndOffset : Int
        simpleSegmentEndOffset =
            parseJsonStringSimpleChars sourceBytes offset

        simpleSegmentSliceLength : Int
        simpleSegmentSliceLength =
            Pine_builtin.int_add [ simpleSegmentEndOffset, Pine_builtin.int_mul [ offset, -1 ] ]

        simpleSegmentSlice =
            Pine_builtin.take
                [ simpleSegmentSliceLength
                , Pine_builtin.skip [ offset, sourceBytes ]
                ]

        nextChar =
            Pine_builtin.take
                [ 4
                , Pine_builtin.skip [ simpleSegmentEndOffset, sourceBytes ]
                ]
    in
    if Pine_builtin.equal [ nextChar, '"' ] then
        ( Ok (Pine_builtin.concat [ slicesSoFar, [ simpleSegmentSlice ] ])
        , Pine_builtin.int_add [ simpleSegmentEndOffset, 4 ]
        )

    else if Pine_builtin.equal [ nextChar, '\\' ] then
        -- We have a backslash escape sequence
        case parseEscape sourceBytes simpleSegmentEndOffset of
            ( Ok escapedChar, newOffset ) ->
                parseJsonStringSegments
                    sourceBytes
                    newOffset
                    (Pine_builtin.concat [ slicesSoFar, [ simpleSegmentSlice, escapedChar ] ])

            ( Err message, newOffset ) ->
                ( Err message
                , newOffset
                )

    else
        ( Err
            (if Pine_builtin.equal [ Pine_builtin.length nextChar, 0 ] then
                "Unexpected end of input while reading JSON string"

             else
                "Unescaped control character in JSON string"
            )
        , simpleSegmentEndOffset
        )


{-| Advance the pointer up to the next char that needs special treatment, like a quote or start of an escape sequence
-}
parseJsonStringSimpleChars : Int -> Int -> Int
parseJsonStringSimpleChars sourceBytes offset =
    let
        nextChar =
            Pine_builtin.take
                [ 4
                , Pine_builtin.skip [ offset, sourceBytes ]
                ]
    in
    if Pine_builtin.equal [ Pine_builtin.length nextChar, 0 ] then
        -- We ran out of characters before finding a closing quote or escape
        offset

    else if List.member nextChar ([ '"', '\\' ] ++ Char.range '\u{0000}' '\u{001F}') then
        -- A quote, escape or unescaped control character ends the simple run.
        offset

    else
        parseJsonStringSimpleChars
            sourceBytes
            (Pine_builtin.int_add [ offset, 4 ])


parseEscape : Int -> Int -> ( Result String Int, Int )
parseEscape sourceBytes offset =
    -- We already know source !! offset == '\\'
    let
        nextChar =
            Pine_builtin.take
                [ 4
                , Pine_builtin.skip [ Pine_builtin.int_add [ offset, 4 ], sourceBytes ]
                ]
    in
    case nextChar of
        -- Standard JSON escapes
        'n' ->
            -- Append newline and continue
            ( Ok '\n', Pine_builtin.int_add [ offset, 8 ] )

        'r' ->
            ( Ok '\u{000D}', Pine_builtin.int_add [ offset, 8 ] )

        't' ->
            ( Ok '\t', Pine_builtin.int_add [ offset, 8 ] )

        '"' ->
            ( Ok '"', Pine_builtin.int_add [ offset, 8 ] )

        '\\' ->
            ( Ok '\\', Pine_builtin.int_add [ offset, 8 ] )

        '/' ->
            ( Ok '/', Pine_builtin.int_add [ offset, 8 ] )

        'b' ->
            -- Typically backspace is ASCII 8, but some folks map it differently.
            -- For now, let's do ASCII 8 (BS).
            ( Ok (Char.fromCode 8), Pine_builtin.int_add [ offset, 8 ] )

        'f' ->
            -- Typically form feed is ASCII 12.
            ( Ok (Char.fromCode 12), Pine_builtin.int_add [ offset, 8 ] )

        'u' ->
            -- JSON allows \\uXXXX (4 hex digits)
            parseUnicodeEscape
                sourceBytes
                (Pine_builtin.int_add [ offset, 8 ])

        -- Unrecognized escape
        _ ->
            ( Err ("Unrecognized escape sequence: " ++ String.fromChar nextChar)
            , Pine_builtin.int_add [ offset, 8 ]
            )


{-| Parse a JSON Unicode escape of the form "\\\\uXXXX" where XXXX are 4 hex digits.
If it is a high surrogate in [0xD800..0xDBFF], look for a following "\\\\uXXXX"
as a low surrogate in [0xDC00..0xDFFF]. If both are found, combine them into
a single codepoint (e.g. "\\\\uD83C\\\\uDF32" --> 🌲).
-}
parseUnicodeEscape : Int -> Int -> ( Result String Int, Int )
parseUnicodeEscape sourceBytes offset =
    let
        fourHexChars =
            Pine_builtin.take
                [ 16
                , Pine_builtin.skip [ offset, sourceBytes ]
                ]

        ( codeUnit, offsetAfterHex ) =
            convert1OrMoreHexadecimal 0 fourHexChars

        hi : Int
        hi =
            codeUnit

        followingTwoChars =
            Pine_builtin.take
                [ 8
                , Pine_builtin.skip [ Pine_builtin.int_add [ offset, 16 ], sourceBytes ]
                ]
    in
    if Pine_builtin.equal [ offsetAfterHex, 16 ] then
        -- We have a potential code unit, see if it's a high surrogate
        if Pine_builtin.equal [ Pine_builtin.bit_and [ hi, 0xFC00 ], 0xD800 ] then
            -- Possibly part of a surrogate pair; check the next 2 chars for "\u"
            if Pine_builtin.equal [ followingTwoChars, Pine_builtin.concat [ '\\', 'u' ] ] then
                -- Parse the next 4 hex digits (the low surrogate)
                let
                    fourHexChars2 =
                        Pine_builtin.take
                            [ 16
                            , Pine_builtin.skip [ Pine_builtin.int_add [ offset, 24 ], sourceBytes ]
                            ]

                    ( codeUnit2, offsetAfterHex2 ) =
                        convert1OrMoreHexadecimal 0 fourHexChars2

                    lo : Int
                    lo =
                        codeUnit2

                    offset2 : Int
                    offset2 =
                        offsetAfterHex2
                in
                if Pine_builtin.equal [ offset2, 16 ] then
                    if Pine_builtin.equal [ Pine_builtin.bit_and [ lo, 0xFC00 ], 0xDC00 ] then
                        -- Combine into a single code point
                        let
                            fullCodePoint =
                                Pine_builtin.int_add
                                    [ 0x00010000
                                    , Pine_builtin.int_mul
                                        [ Pine_builtin.int_add [ hi, -0xD800 ]
                                        , 0x0400
                                        ]
                                    , lo
                                    , -0xDC00
                                    ]
                        in
                        ( Ok (Char.fromCode fullCodePoint)
                        , Pine_builtin.int_add
                            [ offset
                            , 16
                            , 8
                            , 16
                            ]
                        )

                    else
                        -- We found "\\u" but it’s not in the low surrogate range.
                        -- Option A: treat `hi` as a normal code unit; ignore the extra "\\u"
                        -- Option B: throw an error.
                        -- This example will just treat the high code as a normal char:
                        ( Ok (Char.fromCode hi)
                        , Pine_builtin.int_add
                            [ offset
                            , 16
                            ]
                        )

                else
                    -- The next \u did not have 4 valid hex digits
                    ( Err "Unexpected end of input in second \\u of a surrogate pair"
                    , Pine_builtin.int_add
                        [ offset
                        , 16
                        , 8
                        , 24
                        ]
                    )

            else
                -- No second "\u"—so decode `hi` as-is.
                ( Ok (Char.fromCode hi)
                , Pine_builtin.int_add [ offset, 16 ]
                )

        else
            -- Not a high surrogate, just parse `\\uXXXX` as a single character
            ( Ok (Char.fromCode hi)
            , Pine_builtin.int_add [ offset, 16 ]
            )

    else
        -- We did not get 4 valid hex digits
        ( Err "Unexpected end of input in \\u escape (need 4 hex digits)"
        , Pine_builtin.int_add [ offset, 6 ]
        )


parseInt : Int -> Int -> ( Result String Int, Int )
parseInt srcBytes offset0 =
    let
        nextChar =
            Pine_builtin.take [ 4, Pine_builtin.skip [ offset0, srcBytes ] ]
    in
    if Pine_builtin.equal [ nextChar, '-' ] then
        -- If we see a minus sign, parse the rest as an unsigned integer
        let
            ( unsignedResult, offset1 ) =
                parseUnsignedInt
                    srcBytes
                    (Pine_builtin.int_add [ offset0, 4 ])
        in
        case unsignedResult of
            Ok unsignedVal ->
                ( Ok (Pine_builtin.int_mul [ -1, unsignedVal ])
                , offset1
                )

            Err err ->
                ( Err err
                , offset1
                )

    else
        -- If no minus sign, parse the rest as an unsigned integer
        parseUnsignedInt srcBytes offset0


parseUnsignedInt : Int -> Int -> ( Result String Int, Int )
parseUnsignedInt srcBytes offset0 =
    case Pine_builtin.take [ 4, Pine_builtin.skip [ offset0, srcBytes ] ] of
        '0' ->
            ( Ok 0, Pine_builtin.int_add [ offset0, 4 ] )

        '1' ->
            parseUnsignedIntRec 1 srcBytes (Pine_builtin.int_add [ offset0, 4 ])

        '2' ->
            parseUnsignedIntRec 2 srcBytes (Pine_builtin.int_add [ offset0, 4 ])

        '3' ->
            parseUnsignedIntRec 3 srcBytes (Pine_builtin.int_add [ offset0, 4 ])

        '4' ->
            parseUnsignedIntRec 4 srcBytes (Pine_builtin.int_add [ offset0, 4 ])

        '5' ->
            parseUnsignedIntRec 5 srcBytes (Pine_builtin.int_add [ offset0, 4 ])

        '6' ->
            parseUnsignedIntRec 6 srcBytes (Pine_builtin.int_add [ offset0, 4 ])

        '7' ->
            parseUnsignedIntRec 7 srcBytes (Pine_builtin.int_add [ offset0, 4 ])

        '8' ->
            parseUnsignedIntRec 8 srcBytes (Pine_builtin.int_add [ offset0, 4 ])

        '9' ->
            parseUnsignedIntRec 9 srcBytes (Pine_builtin.int_add [ offset0, 4 ])

        _ ->
            ( Err "Expecting a digit", offset0 )


parseUnsignedIntRec : Int -> Int -> Int -> ( Result String Int, Int )
parseUnsignedIntRec upper srcBytes offset0 =
    case Pine_builtin.take [ 4, Pine_builtin.skip [ offset0, srcBytes ] ] of
        '0' ->
            parseUnsignedIntRec
                (Pine_builtin.int_mul [ upper, 10 ])
                srcBytes
                (Pine_builtin.int_add [ offset0, 4 ])

        '1' ->
            parseUnsignedIntRec
                (Pine_builtin.int_add [ Pine_builtin.int_mul [ upper, 10 ], 1 ])
                srcBytes
                (Pine_builtin.int_add [ offset0, 4 ])

        '2' ->
            parseUnsignedIntRec
                (Pine_builtin.int_add [ Pine_builtin.int_mul [ upper, 10 ], 2 ])
                srcBytes
                (Pine_builtin.int_add [ offset0, 4 ])

        '3' ->
            parseUnsignedIntRec
                (Pine_builtin.int_add [ Pine_builtin.int_mul [ upper, 10 ], 3 ])
                srcBytes
                (Pine_builtin.int_add [ offset0, 4 ])

        '4' ->
            parseUnsignedIntRec
                (Pine_builtin.int_add [ Pine_builtin.int_mul [ upper, 10 ], 4 ])
                srcBytes
                (Pine_builtin.int_add [ offset0, 4 ])

        '5' ->
            parseUnsignedIntRec
                (Pine_builtin.int_add [ Pine_builtin.int_mul [ upper, 10 ], 5 ])
                srcBytes
                (Pine_builtin.int_add [ offset0, 4 ])

        '6' ->
            parseUnsignedIntRec
                (Pine_builtin.int_add [ Pine_builtin.int_mul [ upper, 10 ], 6 ])
                srcBytes
                (Pine_builtin.int_add [ offset0, 4 ])

        '7' ->
            parseUnsignedIntRec
                (Pine_builtin.int_add [ Pine_builtin.int_mul [ upper, 10 ], 7 ])
                srcBytes
                (Pine_builtin.int_add [ offset0, 4 ])

        '8' ->
            parseUnsignedIntRec
                (Pine_builtin.int_add [ Pine_builtin.int_mul [ upper, 10 ], 8 ])
                srcBytes
                (Pine_builtin.int_add [ offset0, 4 ])

        '9' ->
            parseUnsignedIntRec
                (Pine_builtin.int_add [ Pine_builtin.int_mul [ upper, 10 ], 9 ])
                srcBytes
                (Pine_builtin.int_add [ offset0, 4 ])

        _ ->
            ( Ok upper, offset0 )


convert1OrMoreHexadecimal : Int -> Int -> ( Int, Int )
convert1OrMoreHexadecimal offset srcBytes =
    case Pine_builtin.take [ 4, Pine_builtin.skip [ offset, srcBytes ] ] of
        '0' ->
            convert0OrMoreHexadecimal 0 (Pine_builtin.int_add [ offset, 4 ]) srcBytes

        '1' ->
            convert0OrMoreHexadecimal 1 (Pine_builtin.int_add [ offset, 4 ]) srcBytes

        '2' ->
            convert0OrMoreHexadecimal 2 (Pine_builtin.int_add [ offset, 4 ]) srcBytes

        '3' ->
            convert0OrMoreHexadecimal 3 (Pine_builtin.int_add [ offset, 4 ]) srcBytes

        '4' ->
            convert0OrMoreHexadecimal 4 (Pine_builtin.int_add [ offset, 4 ]) srcBytes

        '5' ->
            convert0OrMoreHexadecimal 5 (Pine_builtin.int_add [ offset, 4 ]) srcBytes

        '6' ->
            convert0OrMoreHexadecimal 6 (Pine_builtin.int_add [ offset, 4 ]) srcBytes

        '7' ->
            convert0OrMoreHexadecimal 7 (Pine_builtin.int_add [ offset, 4 ]) srcBytes

        '8' ->
            convert0OrMoreHexadecimal 8 (Pine_builtin.int_add [ offset, 4 ]) srcBytes

        '9' ->
            convert0OrMoreHexadecimal 9 (Pine_builtin.int_add [ offset, 4 ]) srcBytes

        'a' ->
            convert0OrMoreHexadecimal 10 (Pine_builtin.int_add [ offset, 4 ]) srcBytes

        'A' ->
            convert0OrMoreHexadecimal 10 (Pine_builtin.int_add [ offset, 4 ]) srcBytes

        'b' ->
            convert0OrMoreHexadecimal 11 (Pine_builtin.int_add [ offset, 4 ]) srcBytes

        'B' ->
            convert0OrMoreHexadecimal 11 (Pine_builtin.int_add [ offset, 4 ]) srcBytes

        'c' ->
            convert0OrMoreHexadecimal 12 (Pine_builtin.int_add [ offset, 4 ]) srcBytes

        'C' ->
            convert0OrMoreHexadecimal 12 (Pine_builtin.int_add [ offset, 4 ]) srcBytes

        'd' ->
            convert0OrMoreHexadecimal 13 (Pine_builtin.int_add [ offset, 4 ]) srcBytes

        'D' ->
            convert0OrMoreHexadecimal 13 (Pine_builtin.int_add [ offset, 4 ]) srcBytes

        'e' ->
            convert0OrMoreHexadecimal 14 (Pine_builtin.int_add [ offset, 4 ]) srcBytes

        'E' ->
            convert0OrMoreHexadecimal 14 (Pine_builtin.int_add [ offset, 4 ]) srcBytes

        'f' ->
            convert0OrMoreHexadecimal 15 (Pine_builtin.int_add [ offset, 4 ]) srcBytes

        'F' ->
            convert0OrMoreHexadecimal 15 (Pine_builtin.int_add [ offset, 4 ]) srcBytes

        _ ->
            ( 0, -1 )


convert0OrMoreHexadecimal : Int -> Int -> Int -> ( Int, Int )
convert0OrMoreHexadecimal soFar offset srcBytes =
    let
        nextChar =
            Pine_builtin.take [ 4, Pine_builtin.skip [ offset, srcBytes ] ]
    in
    if Pine_builtin.equal [ Pine_builtin.length nextChar, 0 ] then
        -- We ran out of characters, return what we have so far
        ( soFar, offset )

    else
        case nextChar of
            '0' ->
                convert0OrMoreHexadecimal
                    (Pine_builtin.int_mul [ soFar, 16 ])
                    (Pine_builtin.int_add [ offset, 4 ])
                    srcBytes

            '1' ->
                convert0OrMoreHexadecimal
                    (Pine_builtin.int_add [ Pine_builtin.int_mul [ soFar, 16 ], 1 ])
                    (Pine_builtin.int_add [ offset, 4 ])
                    srcBytes

            '2' ->
                convert0OrMoreHexadecimal
                    (Pine_builtin.int_add [ Pine_builtin.int_mul [ soFar, 16 ], 2 ])
                    (Pine_builtin.int_add [ offset, 4 ])
                    srcBytes

            '3' ->
                convert0OrMoreHexadecimal
                    (Pine_builtin.int_add [ Pine_builtin.int_mul [ soFar, 16 ], 3 ])
                    (Pine_builtin.int_add [ offset, 4 ])
                    srcBytes

            '4' ->
                convert0OrMoreHexadecimal
                    (Pine_builtin.int_add [ Pine_builtin.int_mul [ soFar, 16 ], 4 ])
                    (Pine_builtin.int_add [ offset, 4 ])
                    srcBytes

            '5' ->
                convert0OrMoreHexadecimal
                    (Pine_builtin.int_add [ Pine_builtin.int_mul [ soFar, 16 ], 5 ])
                    (Pine_builtin.int_add [ offset, 4 ])
                    srcBytes

            '6' ->
                convert0OrMoreHexadecimal
                    (Pine_builtin.int_add [ Pine_builtin.int_mul [ soFar, 16 ], 6 ])
                    (Pine_builtin.int_add [ offset, 4 ])
                    srcBytes

            '7' ->
                convert0OrMoreHexadecimal
                    (Pine_builtin.int_add [ Pine_builtin.int_mul [ soFar, 16 ], 7 ])
                    (Pine_builtin.int_add [ offset, 4 ])
                    srcBytes

            '8' ->
                convert0OrMoreHexadecimal
                    (Pine_builtin.int_add [ Pine_builtin.int_mul [ soFar, 16 ], 8 ])
                    (Pine_builtin.int_add [ offset, 4 ])
                    srcBytes

            '9' ->
                convert0OrMoreHexadecimal
                    (Pine_builtin.int_add [ Pine_builtin.int_mul [ soFar, 16 ], 9 ])
                    (Pine_builtin.int_add [ offset, 4 ])
                    srcBytes

            'a' ->
                convert0OrMoreHexadecimal
                    (Pine_builtin.int_add [ Pine_builtin.int_mul [ soFar, 16 ], 10 ])
                    (Pine_builtin.int_add [ offset, 4 ])
                    srcBytes

            'A' ->
                convert0OrMoreHexadecimal
                    (Pine_builtin.int_add [ Pine_builtin.int_mul [ soFar, 16 ], 10 ])
                    (Pine_builtin.int_add [ offset, 4 ])
                    srcBytes

            'b' ->
                convert0OrMoreHexadecimal
                    (Pine_builtin.int_add [ Pine_builtin.int_mul [ soFar, 16 ], 11 ])
                    (Pine_builtin.int_add [ offset, 4 ])
                    srcBytes

            'B' ->
                convert0OrMoreHexadecimal
                    (Pine_builtin.int_add [ Pine_builtin.int_mul [ soFar, 16 ], 11 ])
                    (Pine_builtin.int_add [ offset, 4 ])
                    srcBytes

            'c' ->
                convert0OrMoreHexadecimal
                    (Pine_builtin.int_add [ Pine_builtin.int_mul [ soFar, 16 ], 12 ])
                    (Pine_builtin.int_add [ offset, 4 ])
                    srcBytes

            'C' ->
                convert0OrMoreHexadecimal
                    (Pine_builtin.int_add [ Pine_builtin.int_mul [ soFar, 16 ], 12 ])
                    (Pine_builtin.int_add [ offset, 4 ])
                    srcBytes

            'd' ->
                convert0OrMoreHexadecimal
                    (Pine_builtin.int_add [ Pine_builtin.int_mul [ soFar, 16 ], 13 ])
                    (Pine_builtin.int_add [ offset, 4 ])
                    srcBytes

            'D' ->
                convert0OrMoreHexadecimal
                    (Pine_builtin.int_add [ Pine_builtin.int_mul [ soFar, 16 ], 13 ])
                    (Pine_builtin.int_add [ offset, 4 ])
                    srcBytes

            'e' ->
                convert0OrMoreHexadecimal
                    (Pine_builtin.int_add [ Pine_builtin.int_mul [ soFar, 16 ], 14 ])
                    (Pine_builtin.int_add [ offset, 4 ])
                    srcBytes

            'E' ->
                convert0OrMoreHexadecimal
                    (Pine_builtin.int_add [ Pine_builtin.int_mul [ soFar, 16 ], 14 ])
                    (Pine_builtin.int_add [ offset, 4 ])
                    srcBytes

            'f' ->
                convert0OrMoreHexadecimal
                    (Pine_builtin.int_add [ Pine_builtin.int_mul [ soFar, 16 ], 15 ])
                    (Pine_builtin.int_add [ offset, 4 ])
                    srcBytes

            'F' ->
                convert0OrMoreHexadecimal
                    (Pine_builtin.int_add [ Pine_builtin.int_mul [ soFar, 16 ], 15 ])
                    (Pine_builtin.int_add [ offset, 4 ])
                    srcBytes

            _ ->
                ( 0, -1 )


skipWhitespace : Int -> Int -> Int
skipWhitespace strBytes offset =
    let
        nextChar =
            Pine_builtin.take
                [ 4
                , Pine_builtin.skip [ offset, strBytes ]
                ]
    in
    case nextChar of
        ' ' ->
            skipWhitespace strBytes (Pine_builtin.int_add [ offset, 4 ])

        '\t' ->
            skipWhitespace strBytes (Pine_builtin.int_add [ offset, 4 ])

        '\n' ->
            skipWhitespace strBytes (Pine_builtin.int_add [ offset, 4 ])

        '\u{000D}' ->
            skipWhitespace strBytes (Pine_builtin.int_add [ offset, 4 ])

        _ ->
            offset


keyValuePairs : Decoder a -> Decoder (List ( String, a ))
keyValuePairs decoder jsonValue =
    case jsonValue of
        Json.Encode.ObjectValue fields ->
            decodeKeyValuePairsRecursively [] decoder (Json.Encode.normalizeObjectFields fields)

        _ ->
            Err (Failure "Expecting an OBJECT" jsonValue)


decodeKeyValuePairsRecursively : List ( String, a ) -> Decoder a -> List ( String, Value ) -> Result Error (List ( String, a ))
decodeKeyValuePairsRecursively result decoder fields =
    case fields of
        [] ->
            Ok (List.reverse result)

        ( key, fieldValue ) :: rest ->
            case decoder fieldValue of
                Ok a ->
                    decodeKeyValuePairsRecursively (( key, a ) :: result) decoder rest

                Err err ->
                    Err (Field key err)


dict : Decoder a -> Decoder (Dict.Dict String a)
dict decoder jsonValue =
    case keyValuePairs decoder jsonValue of
        Ok pairs ->
            Ok (Dict.fromList pairs)

        Err err ->
            Err err


at : List String -> Decoder a -> Decoder a
at fields decoder =
    List.foldr field decoder fields


oneOrMore : (a -> List a -> value) -> Decoder a -> Decoder value
oneOrMore toValue decoder =
    andThen (oneOrMoreHelp toValue) (list decoder)


oneOrMoreHelp : (a -> List a -> value) -> List a -> Decoder value
oneOrMoreHelp toValue xs =
    case xs of
        [] ->
            fail "a ARRAY with at least ONE element"

        y :: ys ->
            succeed (toValue y ys)


maybe : Decoder a -> Decoder (Maybe a)
maybe decoder =
    oneOf
        [ map Just decoder
        , succeed Nothing
        ]
