module PineLanguage exposing (Value(..), bytesFromList, bytesToList, intFromValue, stringFromValue, valueFromInt, valueFromString)

{-| The value model for Pine-native Elm programs. Do not use this module in
classic Elm-to-JavaScript builds, where equality on Bytes is not supported.
The conversions use the bundled Pine representations: a String carries a
UTF-32BE blob, and an Int is already a signed-magnitude blob.
-}

import Bytes exposing (Bytes)
import Bytes.Decode as Decode
import Bytes.Encode as Encode


type Value
    = BlobValue Bytes
    | ListValue (List Value)


bytesFromList : List Int -> Bytes
bytesFromList bytes =
    Encode.encode (Encode.sequence (List.map Encode.unsignedInt8 bytes))


bytesToList : Bytes -> List Int
bytesToList bytes =
    let
        step ( remaining, reversed ) =
            if remaining == 0 then
                Decode.succeed (Decode.Done (List.reverse reversed))

            else
                Decode.map (\byte -> Decode.Loop ( remaining - 1, byte :: reversed )) Decode.unsignedInt8
    in
    -- The decoder consumes exactly the width of the input.
    Maybe.withDefault [] (Decode.decode (Decode.loop ( Bytes.width bytes, [] ) step) bytes)


valueFromString : String -> Value
valueFromString (String chars) =
    BlobValue (Bytes.Elm_Bytes chars)


valueFromInt : Int -> Value
valueFromInt number =
    BlobValue (Bytes.Elm_Bytes number)


stringFromValue : Value -> Result String String
stringFromValue value =
    case value of
        BlobValue bytes ->
            case bytes of
                Bytes.Elm_Bytes chars ->
                    decodeUtf32 chars chars

        ListValue _ ->
            Err "A string must be a UTF-32 big-endian blob."


decodeUtf32 : Int -> Int -> Result String String
decodeUtf32 chars remaining =
    let
        next =
            Pine_builtin.take [ 4, remaining ]
    in
    case Pine_builtin.length next of
        0 ->
            Ok (String chars)

        4 ->
            let
                code =
                    Pine_builtin.concat [ Pine_builtin.take [ 1, 0 ], next ]
            in
            if
                Pine_builtin.head (Pine_builtin.int_add [ Pine_builtin.int_mul [ 0xD800, -1 ], code ])
                    && Pine_builtin.head (Pine_builtin.int_add [ Pine_builtin.int_mul [ code, -1 ], 0xDFFF ])
            then
                Err "Invalid Unicode scalar in UTF-32 string."

            else if Pine_builtin.head (Pine_builtin.int_add [ Pine_builtin.int_mul [ code, -1 ], 0x0010FFFF ]) then
                decodeUtf32 chars (Pine_builtin.skip [ 4, remaining ])

            else
                Err "Invalid Unicode scalar in UTF-32 string."

        _ ->
            Err "UTF-32 string length must be a multiple of four bytes."


{-| Read a canonical signed-magnitude blob, without rebuilding the integer.
-}
intFromValue : Value -> Result String Int
intFromValue value =
    case value of
        BlobValue bytes ->
            case bytes of
                Bytes.Elm_Bytes number ->
                    decodeInt number

        ListValue _ ->
            Err "A signed integer must be a blob."


decodeInt : Int -> Result String Int
decodeInt number =
    let
        width =
            Pine_builtin.length number

        sign =
            Pine_builtin.head number

        positive =
            Pine_builtin.equal [ sign, Pine_builtin.take [ 1, 0 ] ]

        negative =
            Pine_builtin.equal [ sign, Pine_builtin.take [ 1, -1 ] ]

        leadingZero =
            Pine_builtin.equal [ Pine_builtin.head (Pine_builtin.skip [ 1, number ]), Pine_builtin.skip [ 1, 0 ] ]
    in
    if width < 2 then
        Err "A signed integer requires a sign byte and at least one magnitude byte."

    else if positive || negative then
        if leadingZero && (2 < width || negative) then
            Err "Noncanonical signed integer magnitude."

        else
            Ok number

    else
        Err "Invalid signed integer sign byte."
