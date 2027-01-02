module ElmInteractiveKernelModules exposing (..)


elmKernelModulesTexts : List String
elmKernelModulesTexts =
    [ """
module Bytes exposing (..)


type Bytes
    = Elm_Bytes Int


width : Bytes -> Int
width bytes =
    case bytes of
      Elm_Bytes list ->
        Pine_builtin.length list


type Endianness
  = LE
  | BE

"""
    , """
module Bytes.Encode exposing (..)


import Bytes


type Encoder
    = I8 Int
    | I16 Endianness Int
    | I32 Endianness Int
    | U8 Int
    | U16 Endianness Int
    | U32 Endianness Int
    | SequenceEncoder (List Encoder)
    | BytesEncoder Bytes.Bytes


encode : Encoder -> Bytes.Bytes
encode builder =
    Bytes.Elm_Bytes (encodeBlob builder)


encodeBlob : Encoder -> Int
encodeBlob builder =
    case builder of
        I8 n ->
            if Pine_builtin.equal [ Pine_builtin.take [ 1, n ], Pine_builtin.take [ 1, 0 ] ] then
                Pine_builtin.take [ 1, Pine_builtin.reverse n ]

            else
                Pine_builtin.take
                    [ 1
                    , Pine_builtin.reverse
                        (Pine_builtin.bit_not (Pine_builtin.int_add [ n, 1 ]))
                    ]

        I16 e n ->
            let
                littleEndian =
                    if Pine_builtin.equal [ Pine_builtin.take [ 1, n ], Pine_builtin.take [ 1, 0 ] ] then
                        Pine_builtin.take
                            [ 2
                            , Pine_builtin.concat
                                [ Pine_builtin.reverse
                                    (Pine_builtin.skip [ 1, n ])
                                , Pine_builtin.skip [ 1, 0 ]
                                ]
                            ]

                    else
                        Pine_builtin.take
                            [ 2
                            , Pine_builtin.concat
                                [ Pine_builtin.reverse
                                    (Pine_builtin.skip
                                        [ 1
                                        , Pine_builtin.bit_not (Pine_builtin.int_add [ n, 1 ])
                                        ]
                                    )
                                , Pine_builtin.skip [ 1, 0xFF ]
                                ]
                            ]
            in
            if Pine_builtin.equal [ e, Bytes.LE ] then
                littleEndian

            else
                Pine_builtin.reverse littleEndian

        I32 e n ->
            let
                littleEndian =
                    if Pine_builtin.equal [ Pine_builtin.take [ 1, n ], Pine_builtin.take [ 1, 0 ] ] then
                        Pine_builtin.take
                            [ 4
                            , Pine_builtin.concat
                                [ Pine_builtin.reverse
                                    (Pine_builtin.skip [ 1, n ])
                                , Pine_builtin.skip [ 2, 0x01000000 ]
                                ]
                            ]

                    else
                        Pine_builtin.take
                            [ 4
                            , Pine_builtin.concat
                                [ Pine_builtin.reverse
                                    (Pine_builtin.skip
                                        [ 1
                                        , Pine_builtin.bit_not (Pine_builtin.int_add [ n, 1 ])
                                        ]
                                    )
                                , Pine_builtin.skip [ 1, 0x00FFFFFF ]
                                ]
                            ]
            in
            if Pine_builtin.equal [ e, Bytes.LE ] then
                littleEndian

            else
                Pine_builtin.reverse littleEndian

        U8 n ->
            Pine_builtin.take [ 1, Pine_builtin.reverse n ]

        U16 e n ->
            let
                littleEndian =
                    Pine_builtin.take
                        [ 2
                        , Pine_builtin.concat
                            [ Pine_builtin.reverse
                                (Pine_builtin.skip [ 1, n ])
                            , Pine_builtin.skip [ 1, 0 ]
                            ]
                        ]
            in
            if Pine_builtin.equal [ e, Bytes.LE ] then
                littleEndian

            else
                Pine_builtin.reverse littleEndian

        U32 e n ->
            let
                littleEndian =
                    Pine_builtin.take
                        [ 4
                        , Pine_builtin.concat
                            [ Pine_builtin.reverse
                                (Pine_builtin.skip [ 1, n ])
                            , Pine_builtin.skip [ 2, 0x01000000 ]
                            ]
                        ]
            in
            if Pine_builtin.equal [ e, Bytes.LE ] then
                littleEndian

            else
                Pine_builtin.reverse littleEndian

        SequenceEncoder bs ->
            if Pine_builtin.equal [ bs, [] ] then
                Pine_builtin.take [ 0, 0 ]

            else
                Pine_builtin.concat (List.map encodeBlob bs)

        BytesEncoder (Bytes.Elm_Bytes blob) ->
            blob


-- INTEGERS


{-| Encode integers from `0` to `255` in one byte.
-}
unsignedInt8 : Int -> Encoder
unsignedInt8 int =
    U8 int


signedInt8 : Int -> Encoder
signedInt8 int =
    I8 int


{-| Encode integers from `0` to `65535` in two bytes.
-}
unsignedInt16 : Endianness -> Int -> Encoder
unsignedInt16 int =
    U16 int


signedInt16 : Endianness -> Int -> Encoder
signedInt16 int =
    I16 int


{-| Encode integers from `0` to `4294967295` in four bytes.
-}
unsignedInt32 : Endianness -> Int -> Encoder
unsignedInt32 int =
    U32 int


signedInt32 : Endianness -> Int -> Encoder
signedInt32 int =
    I32 int


bytes : Bytes.Bytes -> Encoder
bytes bytes =
    BytesEncoder bytes


sequence : List Encoder -> Encoder
sequence builders =
    SequenceEncoder builders


string : String -> Encoder
string (String charsBytes) =
    BytesEncoder
        (Bytes.Elm_Bytes (encodeCharsAsBlob charsBytes))


encodeCharsAsBlob : Int -> Int
encodeCharsAsBlob charsBytes =
    encodeCharsAsBlobHelp emptyBlob 0 charsBytes


encodeCharsAsBlobHelp : Int -> Int -> Int -> Int
encodeCharsAsBlobHelp acc offset charsBytes =
    let
        nextChar =
            Pine_builtin.take [ 4, Pine_builtin.skip [ offset, charsBytes ] ]
    in
    if Pine_builtin.equal [ Pine_builtin.length nextChar, 0 ] then
        acc

    else
        encodeCharsAsBlobHelp
            (Pine_builtin.concat [ acc, encodeCharAsBlob nextChar ])
            (Pine_builtin.int_add [ offset, 4 ])
            charsBytes


encodeCharAsBlob : Char -> Int
encodeCharAsBlob char =
    let
        code =
            Char.toCode char
    in
    if Pine_builtin.head (Pine_builtin.int_add [ Pine_builtin.int_mul [ code, -1 ], 0x7F ]) then
        -- 1-byte encoding
        Pine_builtin.skip
            [ 1
            , code
            ]

    else if Pine_builtin.head (Pine_builtin.int_add [ Pine_builtin.int_mul [ code, -1 ], 0x07FF ]) then
        -- 2-byte encoding
        let
            byte1 =
                Pine_builtin.bit_or
                    [ 0xC0
                    , code // 64
                    ]

            byte2 =
                Pine_builtin.bit_or
                    [ maskSingleByteMSB
                    , Pine_builtin.bit_and [ 63, code ]
                    ]
        in
        Pine_builtin.concat
            [ Pine_builtin.bit_and [ byte1, maskSingleByte ]
            , Pine_builtin.bit_and [ byte2, maskSingleByte ]
            ]

    else if Pine_builtin.head (Pine_builtin.int_add [ Pine_builtin.int_mul [ code, -1 ], 0xFFFF ]) then
        -- 3-byte encoding
        let
            byte1 =
                Pine_builtin.bit_or
                    [ 0xE0
                    , code // 4096
                    ]

            byte2 =
                Pine_builtin.bit_or
                    [ maskSingleByteMSB
                    , Pine_builtin.bit_and [ 63, code // 64 ]
                    ]

            byte3 =
                Pine_builtin.bit_or
                    [ maskSingleByteMSB
                    , Pine_builtin.bit_and [ 63, code ]
                    ]
        in
        Pine_builtin.concat
            [ Pine_builtin.bit_and [ byte1, maskSingleByte ]
            , Pine_builtin.bit_and [ byte2, maskSingleByte ]
            , Pine_builtin.bit_and [ byte3, maskSingleByte ]
            ]

    else
        -- 4-byte encoding for code points >= 0x10000
        let
            byte1 =
                Pine_builtin.bit_or
                    [ Pine_builtin.bit_and [ 0xF0, maskSingleByte ]
                    , code // 262144
                    ]

            byte2 =
                Pine_builtin.bit_or
                    [ maskSingleByteMSB
                    , Pine_builtin.bit_and [ 63, code // 4096 ]
                    ]

            byte3 =
                Pine_builtin.bit_or
                    [ maskSingleByteMSB
                    , Pine_builtin.bit_and [ 63, code // 64 ]
                    ]

            byte4 =
                Pine_builtin.bit_or
                    [ maskSingleByteMSB
                    , Pine_builtin.bit_and [ 63, code ]
                    ]
        in
        Pine_builtin.concat
            [ Pine_builtin.bit_and [ byte1, maskSingleByte ]
            , Pine_builtin.bit_and [ byte2, maskSingleByte ]
            , Pine_builtin.bit_and [ byte3, maskSingleByte ]
            , Pine_builtin.bit_and [ byte4, maskSingleByte ]
            ]


getStringWidth : String -> Int
getStringWidth (String charsBytes) =
    Pine_builtin.length
        (encodeCharsAsBlob charsBytes)


maskSingleByte : Int
maskSingleByte =
    Pine_builtin.skip [ 1, 0xFF ]


maskSingleByteMSB : Int
maskSingleByteMSB =
    Pine_builtin.skip [ 1, 0x80 ]


emptyBlob : Int
emptyBlob =
    Pine_builtin.take [ 0, 0 ]


            in
            if Pine_builtin.equal [ e, Bytes.LE ] then
                littleEndian

            else
                Pine_builtin.reverse littleEndian

        U8 n ->
            Pine_builtin.take [ 1, Pine_builtin.reverse n ]

        U16 e n ->
            let
                littleEndian =
                    Pine_builtin.take
                        [ 2
                        , Pine_builtin.concat
                            [ Pine_builtin.reverse
                                (Pine_builtin.skip [ 1, n ])
                            , Pine_builtin.skip [ 1, 0 ]
                            ]
                        ]
            in
            if Pine_builtin.equal [ e, Bytes.LE ] then
                littleEndian

            else
                Pine_builtin.reverse littleEndian

        U32 e n ->
            let
                littleEndian =
                    Pine_builtin.take
                        [ 4
                        , Pine_builtin.concat
                            [ Pine_builtin.reverse
                                (Pine_builtin.skip [ 1, n ])
                            , Pine_builtin.skip [ 2, 0x01000000 ]
                            ]
                        ]
            in
            if Pine_builtin.equal [ e, Bytes.LE ] then
                littleEndian

            else
                Pine_builtin.reverse littleEndian

        SequenceEncoder bs ->
            if Pine_builtin.equal [ bs, [] ] then
                Pine_builtin.take [ 0, 0 ]

            else
                Pine_builtin.concat (List.map encodeBlob bs)

        BytesEncoder (Bytes.Elm_Bytes blob) ->
            blob


-- INTEGERS


{-| Encode integers from `0` to `255` in one byte.
-}
unsignedInt8 : Int -> Encoder
unsignedInt8 int =
  U8 int


signedInt8 : Int -> Encoder
signedInt8 int =
  I8 int


{-| Encode integers from `0` to `65535` in two bytes.
-}
unsignedInt16 : Endianness -> Int -> Encoder
unsignedInt16 int =
  U16 int


signedInt16 : Endianness -> Int -> Encoder
signedInt16 int =
  I16 int


{-| Encode integers from `0` to `4294967295` in four bytes.
-}
unsignedInt32 : Endianness -> Int -> Encoder
unsignedInt32 int =
  U32 int


signedInt32 : Endianness -> Int -> Encoder
signedInt32 int =
  I32 int


bytes : Bytes.Bytes -> Encoder
bytes bytes =
  BytesEncoder bytes


sequence : List Encoder -> Encoder
sequence builders =
    SequenceEncoder builders


string : String -> Encoder
string (String charsBytes) =
    BytesEncoder
        (Bytes.Elm_Bytes (encodeCharsAsBlob charsBytes))


encodeCharsAsBlob : Int -> Int
encodeCharsAsBlob charsBytes =
    encodeCharsAsBlobHelp emptyBlob 0 charsBytes


encodeCharsAsBlobHelp : Int -> Int -> Int -> Int
encodeCharsAsBlobHelp acc offset charsBytes =
    let
        nextChar =
            Pine_builtin.take [ 4, Pine_builtin.skip [ offset, charsBytes ] ]
    in
    if Pine_builtin.equal [ Pine_builtin.length nextChar, 0 ] then
        acc

    else
        encodeCharsAsBlobHelp
            (Pine_builtin.concat [ acc, encodeCharAsBlob nextChar ])
            (Pine_builtin.int_add [ offset, 4 ])
            charsBytes


encodeCharAsBlob : Char -> Int
encodeCharAsBlob char =
    let
        code =
            Char.toCode char
    in
    if Pine_builtin.head (Pine_builtin.int_add [ Pine_builtin.int_mul [ code, -1 ], 0x7F ]) then
        -- 1-byte encoding
        Pine_builtin.skip
            [ 1
            , code
            ]

    else if Pine_builtin.head (Pine_builtin.int_add [ Pine_builtin.int_mul [ code, -1 ], 0x07FF ]) then
        -- 2-byte encoding
        let
            byte1 =
                Pine_builtin.bit_or
                    [ 0xC0
                    , code // 64
                    ]

            byte2 =
                Pine_builtin.bit_or
                    [ maskSingleByteMSB
                    , Pine_builtin.bit_and [ 63, code ]
                    ]
        in
        Pine_builtin.concat
            [ Pine_builtin.bit_and [ byte1, maskSingleByte ]
            , Pine_builtin.bit_and [ byte2, maskSingleByte ]
            ]

    else if Pine_builtin.head (Pine_builtin.int_add [ Pine_builtin.int_mul [ code, -1 ], 0xFFFF ]) then
        -- 3-byte encoding
        let
            byte1 =
                Pine_builtin.bit_or
                    [ 0xE0
                    , code // 4096
                    ]

            byte2 =
                Pine_builtin.bit_or
                    [ maskSingleByteMSB
                    , Pine_builtin.bit_and [ 63, code // 64 ]
                    ]

            byte3 =
                Pine_builtin.bit_or
                    [ maskSingleByteMSB
                    , Pine_builtin.bit_and [ 63, code ]
                    ]
        in
        Pine_builtin.concat
            [ Pine_builtin.bit_and [ byte1, maskSingleByte ]
            , Pine_builtin.bit_and [ byte2, maskSingleByte ]
            , Pine_builtin.bit_and [ byte3, maskSingleByte ]
            ]

    else
        -- 4-byte encoding for code points >= 0x10000
        let
            byte1 =
                Pine_builtin.bit_or
                    [ Pine_builtin.bit_and [ 0xF0, maskSingleByte ]
                    , code // 262144
                    ]

            byte2 =
                Pine_builtin.bit_or
                    [ maskSingleByteMSB
                    , Pine_builtin.bit_and [ 63, code // 4096 ]
                    ]

            byte3 =
                Pine_builtin.bit_or
                    [ maskSingleByteMSB
                    , Pine_builtin.bit_and [ 63, code // 64 ]
                    ]

            byte4 =
                Pine_builtin.bit_or
                    [ maskSingleByteMSB
                    , Pine_builtin.bit_and [ 63, code ]
                    ]
        in
        Pine_builtin.concat
            [ Pine_builtin.bit_and [ byte1, maskSingleByte ]
            , Pine_builtin.bit_and [ byte2, maskSingleByte ]
            , Pine_builtin.bit_and [ byte3, maskSingleByte ]
            , Pine_builtin.bit_and [ byte4, maskSingleByte ]
            ]


getStringWidth : String -> Int
getStringWidth (String charsBytes) =
    Pine_builtin.length
        (encodeCharsAsBlob charsBytes)


maskSingleByte : Int
maskSingleByte =
    Pine_builtin.skip [ 1, 0xff ]


maskSingleByteMSB : Int
maskSingleByteMSB =
    Pine_builtin.skip [ 1, 0x80 ]


emptyBlob : Int
emptyBlob =
    Pine_builtin.take [ 0, 0 ]


"""
    , """
module Bytes.Decode exposing (..)

import Bytes



-- PARSER


{-| Describes how to turn a sequence of bytes into a nice Elm value.
-}
type Decoder a
    = Decoder (Bytes -> Int -> ( Int, a ))


{-| Turn a sequence of bytes into a nice Elm value.

    -- decode (unsignedInt16 BE) <0007> == Just 7
    -- decode (unsignedInt16 LE) <0700> == Just 7
    -- decode (unsignedInt16 BE) <0700> == Just 1792
    -- decode (unsignedInt32 BE) <0700> == Nothing



The `Decoder` specifies exactly how this should happen. This process may fail
if the sequence of bytes is corrupted or unexpected somehow. The examples above
show a case where there are not enough bytes.

-}
decode : Decoder a -> Bytes -> Maybe a
decode (Decoder decoder) bytes =
    let
        (Bytes.Elm_Bytes blob) =
            bytes

        ( offset, result ) =
            decoder bytes 0

        blobLength =
            Pine_builtin.length blob
    in
    if
        Pine_builtin.equal [ Pine_builtin.take [ 1, offset ], Pine_builtin.take [ 1, 0 ] ]
            && Pine_builtin.head (Pine_builtin.int_add [ Pine_builtin.int_mul [ offset, -1 ], blobLength ])
    then
        Just result

    else
        Nothing


bytes : Int -> Decoder Bytes
bytes length =
    Decoder
        (\\blob offset ->
            ( Pine_builtin.int_add [ offset, length ]
            , Bytes.Elm_Bytes (Pine_builtin.take [ length, Pine_builtin.skip [ offset, blob ] ])
            )
        )


{-| Decode one byte into an integer from `0` to `255`.
-}
unsignedInt8 : Decoder Int
unsignedInt8 =
    Decoder
        (\\(Bytes.Elm_Bytes blob) offset ->
            let
                byte =
                    Pine_builtin.take [ 1, Pine_builtin.skip [ offset, blob ] ]
            in
            ( Pine_builtin.int_add [ offset, 1 ]
            , Pine_builtin.concat [ Pine_builtin.take [ 1, 0 ], byte ]
            )
        )


signedInt8 : Decoder Int
signedInt8 =
    Decoder
        (\\(Bytes.Elm_Bytes blob) offset ->
            let
                byte =
                    Pine_builtin.take [ 1, Pine_builtin.skip [ offset, blob ] ]

                asInt =
                    if Pine_builtin.equal [ Pine_builtin.bit_and [ byte, 0x80 ], 0 ] then
                        Pine_builtin.concat [ Pine_builtin.take [ 1, 0 ], byte ]

                    else
                        Pine_builtin.int_add
                            [ -1
                            , Pine_builtin.concat
                                [ Pine_builtin.take [ 1, -1 ]
                                , Pine_builtin.bit_not byte
                                ]
                            ]
            in
            ( Pine_builtin.int_add [ offset, 1 ]
            , asInt
            )
        )


unsignedInt16 : Bytes.Endianness -> Decoder Int
unsignedInt16 endianness =
    Decoder
        (\\(Bytes.Elm_Bytes blob) offset ->
            let
                bytes =
                    Pine_builtin.take [ 2, Pine_builtin.skip [ offset, blob ] ]

                asInt =
                    if Pine_builtin.equal [ endianness, Bytes.LE ] then
                        Pine_builtin.concat
                            [ Pine_builtin.take [ 1, 0 ]
                            , Pine_builtin.reverse bytes
                            ]

                    else
                        Pine_builtin.concat
                            [ Pine_builtin.take [ 1, 0 ]
                            , bytes
                            ]
            in
            ( Pine_builtin.int_add [ offset, 2 ]
            , asInt
            )
        )


signedInt16 : Bytes.Endianness -> Decoder Int
signedInt16 endianness =
    Decoder
        (\\(Bytes.Elm_Bytes blob) offset ->
            let
                bytes =
                    Pine_builtin.take [ 2, Pine_builtin.skip [ offset, blob ] ]

                bytesOrdered =
                    if Pine_builtin.equal [ endianness, Bytes.LE ] then
                        Pine_builtin.reverse bytes

                    else
                        bytes

                asInt =
                    if
                        Pine_builtin.equal
                            [ Pine_builtin.bit_and [ bytesOrdered, 0x8000 ]
                            , Pine_builtin.skip [ 2, 0x00010000 ]
                            ]
                    then
                        Pine_builtin.concat [ Pine_builtin.take [ 1, 0 ], bytesOrdered ]

                    else
                        Pine_builtin.int_add
                            [ -1
                            , Pine_builtin.concat
                                [ Pine_builtin.take [ 1, -1 ]
                                , Pine_builtin.bit_not bytesOrdered
                                ]
                            ]
            in
            ( Pine_builtin.int_add [ offset, 2 ]
            , asInt
            )
        )


unsignedInt32 : Bytes.Endianness -> Decoder Int
unsignedInt32 endianness =
    Decoder
        (\\(Bytes.Elm_Bytes blob) offset ->
            let
                bytes =
                    Pine_builtin.take [ 4, Pine_builtin.skip [ offset, blob ] ]

                asInt =
                    if Pine_builtin.equal [ endianness, Bytes.LE ] then
                        Pine_builtin.concat
                            [ Pine_builtin.take [ 1, 0 ]
                            , Pine_builtin.reverse bytes
                            ]

                    else
                        Pine_builtin.concat [ Pine_builtin.take [ 1, 0 ], bytes ]
            in
            ( Pine_builtin.int_add [ offset, 4 ]
            , asInt
            )
        )


signedInt32 : Bytes.Endianness -> Decoder Int
signedInt32 endianness =
    Decoder
        (\\(Bytes.Elm_Bytes blob) offset ->
            let
                bytes =
                    Pine_builtin.take [ 4, Pine_builtin.skip [ offset, blob ] ]

                bytesOrdered =
                    if Pine_builtin.equal [ endianness, Bytes.LE ] then
                        Pine_builtin.reverse bytes

                    else
                        bytes

                asInt =
                    if
                        Pine_builtin.equal
                            [ Pine_builtin.bit_and [ bytesOrdered, 0x80000000 ]
                            , Pine_builtin.skip [ 2, 0x0000000100000000 ]
                            ]
                    then
                        Pine_builtin.concat [ Pine_builtin.take [ 1, 0 ], bytesOrdered ]

                    else
                        Pine_builtin.int_add
                            [ -1
                            , Pine_builtin.concat
                                [ Pine_builtin.take [ 1, -1 ]
                                , Pine_builtin.bit_not bytesOrdered
                                ]
                            ]
            in
            ( Pine_builtin.int_add [ offset, 4 ]
            , asInt
            )
        )


string : Int -> Decoder String
string length =
    Decoder
        (\\(Bytes.Elm_Bytes blob) offset ->
            let
                bytes =
                    Pine_builtin.take [ length, Pine_builtin.skip [ offset, blob ] ]
            in
            ( Pine_builtin.int_add [ offset, length ]
            , decodeBlobAsChars bytes
            )
        )


decodeBlobAsChars : Int -> String
decodeBlobAsChars blob =
    decodeBlobAsCharsRec 0 blob []


decodeBlobAsCharsRec : Int -> Int -> List Char -> String
decodeBlobAsCharsRec offset blob chars =
    if Pine_builtin.head (Pine_builtin.int_add [ Pine_builtin.int_mul [ Pine_builtin.length blob, -1 ], offset ]) then
        String.fromList (List.reverse chars)

    else
        let
            ( charCode, bytesConsumed ) =
                decodeUtf8Char blob offset
        in
        decodeBlobAsCharsRec
            (Pine_builtin.int_add [ offset, bytesConsumed ])
            blob
            (Char.fromCode charCode :: chars)


decodeUtf8Char : Int -> Int -> ( Int, Int )
decodeUtf8Char blob offset =
    let
        firstByte =
            Pine_builtin.take [ 1, Pine_builtin.skip [ offset, blob ] ]

        firstByteInt =
            Pine_builtin.concat [ Pine_builtin.take [ 1, 0 ], firstByte ]

        charCode =
            Pine_builtin.concat [ Pine_builtin.take [ 1, 0 ], firstByte ]
    in
    if Pine_builtin.head (Pine_builtin.int_add [ Pine_builtin.int_mul [ firstByteInt, -1 ], 0x7F ]) then
        -- 1-byte character (ASCII)
        ( charCode, 1 )

    else if Pine_builtin.equal [ Pine_builtin.bit_and [ firstByteInt, 0xE0 ], 0xC0 ] then
        -- 2-byte character
        let
            byte2 =
                Pine_builtin.take [ 1, Pine_builtin.skip [ Pine_builtin.int_add [ offset, 1 ], blob ] ]

            byte2Int =
                Pine_builtin.concat [ Pine_builtin.take [ 1, 0 ], byte2 ]

            firstFiveBits =
                Pine_builtin.bit_and [ firstByteInt, 0x1F ]

            secondSixBits =
                Pine_builtin.bit_and [ byte2Int, 0x3F ]

            charCode =
                Pine_builtin.int_add
                    [ Pine_builtin.int_mul [ firstFiveBits, 64 ] -- Multiply by 2^6
                    , secondSixBits
                    ]
        in
        ( charCode, 2 )

    else if Pine_builtin.equal [ Pine_builtin.bit_and [ firstByteInt, 0xF0 ], 0xE0 ] then
        -- 3-byte character
        let
            byte2 =
                Pine_builtin.take [ 1, Pine_builtin.skip [ Pine_builtin.int_add [ offset, 1 ], blob ] ]

            byte2Int =
                Pine_builtin.concat [ Pine_builtin.take [ 1, 0 ], byte2 ]

            byte3 =
                Pine_builtin.take [ 1, Pine_builtin.skip [ Pine_builtin.int_add [ offset, 2 ], blob ] ]

            byte3Int =
                Pine_builtin.concat [ Pine_builtin.take [ 1, 0 ], byte3 ]

            firstFourBits =
                Pine_builtin.bit_and [ firstByteInt, 0x0F ]

            secondSixBits =
                Pine_builtin.bit_and [ byte2Int, 0x3F ]

            thirdSixBits =
                Pine_builtin.bit_and [ byte3Int, 0x3F ]

            charCode =
                Pine_builtin.int_add
                    [ Pine_builtin.int_mul [ firstFourBits, 4096 ] -- Multiply by 2^12
                    , Pine_builtin.int_mul [ secondSixBits, 64 ] -- Multiply by 2^6
                    , thirdSixBits
                    ]
        in
        ( charCode, 3 )

    else if Pine_builtin.equal [ Pine_builtin.bit_and [ firstByteInt, 0xF8 ], 0xF0 ] then
        -- 4-byte character
        let
            byte2 =
                Pine_builtin.take [ 1, Pine_builtin.skip [ Pine_builtin.int_add [ offset, 1 ], blob ] ]

            byte2Int =
                Pine_builtin.concat [ Pine_builtin.take [ 1, 0 ], byte2 ]

            byte3 =
                Pine_builtin.take [ 1, Pine_builtin.skip [ Pine_builtin.int_add [ offset, 2 ], blob ] ]

            byte3Int =
                Pine_builtin.concat [ Pine_builtin.take [ 1, 0 ], byte3 ]

            byte4 =
                Pine_builtin.take [ 1, Pine_builtin.skip [ Pine_builtin.int_add [ offset, 3 ], blob ] ]

            byte4Int =
                Pine_builtin.concat [ Pine_builtin.take [ 1, 0 ], byte4 ]

            firstThreeBits =
                Pine_builtin.bit_and [ firstByteInt, 0x07 ]

            secondSixBits =
                Pine_builtin.bit_and [ byte2Int, 0x3F ]

            thirdSixBits =
                Pine_builtin.bit_and [ byte3Int, 0x3F ]

            fourthSixBits =
                Pine_builtin.bit_and [ byte4Int, 0x3F ]

            charCode =
                Pine_builtin.int_add
                    [ Pine_builtin.int_mul [ firstThreeBits, 262144 ] -- Multiply by 2^18
                    , Pine_builtin.int_mul [ secondSixBits, 4096 ] -- Multiply by 2^12
                    , Pine_builtin.int_mul [ thirdSixBits, 64 ] -- Multiply by 2^6
                    , fourthSixBits
                    ]
        in
        ( charCode, 4 )

    else
        -- Invalid UTF-8 sequence; use replacement character
        ( 0xFFFD, 1 )


succeed : a -> Decoder a
succeed a =
    Decoder (\\_ offset -> ( offset, a ))


fail : Decoder a
fail =
    Decoder (\\_ offset -> ( -1, [] ))


map : (a -> b) -> Decoder a -> Decoder b
map func (Decoder decodeA) =
    Decoder
        (\\bites offset ->
            let
                ( aOffset, a ) =
                    decodeA bites offset
            in
            ( aOffset, func a )
        )


type Step state a
    = Loop state
    | Done a


loop : state -> (state -> Decoder (Step state a)) -> Decoder a
loop state callback =
    Decoder (loopHelp state callback)


loopHelp : state -> (state -> Decoder (Step state a)) -> Bytes -> Int -> ( Int, a )
loopHelp state callback bites offset =
    let
        (Decoder decoder) =
            callback state

        ( newOffset, step ) =
            decoder bites offset
    in
    case step of
        Loop newState ->
            loopHelp newState callback bites newOffset

        Done result ->
            ( newOffset, result )


map2 : (a -> b -> value) -> Decoder a -> Decoder b -> Decoder value
map2 func (Decoder decodeA) (Decoder decodeB) =
    Decoder
        (\\bites offset ->
            let
                ( offsetA, a ) =
                    decodeA bites offset

                ( offsetB, b ) =
                    decodeB bites offsetA
            in
            ( offsetB, func a b )
        )


map3 : (a -> b -> c -> value) -> Decoder a -> Decoder b -> Decoder c -> Decoder value
map3 func (Decoder decodeA) (Decoder decodeB) (Decoder decodeC) =
    Decoder
        (\\bites offset ->
            let
                ( offsetA, a ) =
                    decodeA bites offset

                ( offsetB, b ) =
                    decodeB bites offsetA

                ( offsetC, c ) =
                    decodeC bites offsetB
            in
            ( offsetC, func a b c )
        )


map4 :
    (a -> b -> c -> d -> value)
    -> Decoder a
    -> Decoder b
    -> Decoder c
    -> Decoder d
    -> Decoder value
map4 func (Decoder decodeA) (Decoder decodeB) (Decoder decodeC) (Decoder decodeD) =
    Decoder
        (\\bites offset ->
            let
                ( offsetA, a ) =
                    decodeA bites offset

                ( offsetB, b ) =
                    decodeB bites offsetA

                ( offsetC, c ) =
                    decodeC bites offsetB

                ( offsetD, d ) =
                    decodeD bites offsetC
            in
            ( offsetD, func a b c d )
        )


map5 :
    (a -> b -> c -> d -> e -> value)
    -> Decoder a
    -> Decoder b
    -> Decoder c
    -> Decoder d
    -> Decoder e
    -> Decoder value
map5 func (Decoder decodeA) (Decoder decodeB) (Decoder decodeC) (Decoder decodeD) (Decoder decodeE) =
    Decoder
        (\\bites offset ->
            let
                ( offsetA, a ) =
                    decodeA bites offset

                ( offsetB, b ) =
                    decodeB bites offsetA

                ( offsetC, c ) =
                    decodeC bites offsetB

                ( offsetD, d ) =
                    decodeD bites offsetC

                ( offsetE, e ) =
                    decodeE bites offsetD
            in
            ( offsetE, func a b c d e )
        )


andThen : (a -> Decoder b) -> Decoder a -> Decoder b
andThen callback (Decoder decodeA) =
    Decoder
        (\\bites offset ->
            let
                ( offsetA, a ) =
                    decodeA bites offset

                (Decoder decodeB) =
                    callback a

                ( offsetB, b ) =
                    decodeB bites offsetA
            in
            ( offsetB, b )
        )


"""
    , """
module Json.Encode exposing (..)

import Array
import Dict
import Set


type String
    = String Int


type Value
    = NullValue
    | BoolValue Bool
    | IntValue Int
    | StringValue String
    | ArrayValue (List Value)
    | ObjectValue (List ( String, Value ))
    | FloatValue String


null : Value
null =
    NullValue


bool : Bool -> Value
bool =
    BoolValue


int : Int -> Value
int =
    IntValue


string : String -> Value
string =
    StringValue


list : (item -> Value) -> List item -> Value
list encodeItem items =
    ArrayValue (List.map encodeItem items)


array : (a -> Value) -> Array.Array a -> Value
array encodeItem items =
    ArrayValue (List.map encodeItem (Array.toList items))


set : (a -> Value) -> Set.Set a -> Value
set encodeItem items =
    list encodeItem (Set.toList items)


dict : (k -> String) -> (v -> Value) -> Dict.Dict k v -> Value
dict encodeKey encodeValue dictionary =
    object (List.map (\\( key, val ) -> ( encodeKey key, encodeValue val )) (Dict.toList dictionary))


object : List ( String, Value ) -> Value
object fields =
    ObjectValue (normalizeObjectFields fields)


{-| JavaScript objects keep the last value for a key, retaining its first position,
and enumerate array-index keys before other keys.
-}
normalizeObjectFields : List ( String, Value ) -> List ( String, Value )
normalizeObjectFields fields =
    List.sortWith compareObjectFields (List.foldl insertObjectField [] fields)


insertObjectField : ( String, Value ) -> List ( String, Value ) -> List ( String, Value )
insertObjectField (( key, _ ) as entry) fields =
    case fields of
        [] ->
            [ entry ]

        (( existingKey, _ ) as existing) :: rest ->
            if key == existingKey then
                entry :: rest

            else
                existing :: insertObjectField entry rest


objectKeyIndex : String -> Maybe Int
objectKeyIndex key =
    case String.toInt key of
        Just number ->
            if number >= 0 && number < 4294967295 && String.fromInt number == key then
                Just number

            else
                Nothing

        Nothing ->
            Nothing


compareObjectFields : ( String, Value ) -> ( String, Value ) -> Order
compareObjectFields ( keyA, _ ) ( keyB, _ ) =
    case ( objectKeyIndex keyA, objectKeyIndex keyB ) of
        ( Just a, Just b ) ->
            compare a b

        ( Just _, Nothing ) ->
            LT

        ( Nothing, Just _ ) ->
            GT

        ( Nothing, Nothing ) ->
            EQ


encode : Int -> Value -> String
encode indent value =
    if indent <= 0 then
        String (Pine_builtin.concat (encodeUtf32ChunksWithoutIndent value))

    else
        encodeWithIndent (min 10 indent) 0 value


encodeWithIndent : Int -> Int -> Value -> String
encodeWithIndent step depth value =
    case value of
        ArrayValue values ->
            encodeIndentedItems step
                depth
                "["
                "]"
                (List.map (encodeWithIndent step (depth + step)) values)

        ObjectValue fields ->
            encodeIndentedItems step
                depth
                "{"
                "}"
                (List.map
                    (\\( key, val ) ->
                        encode 0 (string key) ++ ": " ++ encodeWithIndent step (depth + step) val
                    )
                    (normalizeObjectFields fields)
                )

        _ ->
            String (Pine_builtin.concat (encodeUtf32ChunksWithoutIndent value))


encodeIndentedItems : Int -> Int -> String -> String -> List String -> String
encodeIndentedItems step depth opening closing items =
    case items of
        [] ->
            opening ++ closing

        _ ->
            let
                padding =
                    String.repeat (depth + step) " "
            in
            opening
                ++ "\\n"
                ++ padding
                ++ String.join (",\\n" ++ padding) items
                ++ "\\n"
                ++ String.repeat depth " "
                ++ closing


encodeUtf32ChunksWithoutIndent : Value -> List Int
encodeUtf32ChunksWithoutIndent value =
    case value of
        NullValue ->
            [ Pine_builtin.concat [ 'n', 'u', 'l', 'l' ] ]

        BoolValue True ->
            [ Pine_builtin.concat [ 't', 'r', 'u', 'e' ] ]

        BoolValue False ->
            [ Pine_builtin.concat [ 'f', 'a', 'l', 's', 'e' ] ]

        IntValue intVal ->
            String.toList (String.fromInt intVal)

        StringValue (String stringBytes) ->
            [ '"'
            , Pine_builtin.concat (encodeStringUtf32ChunksFromBytes 0 [] stringBytes)
            , '"'
            ]

        ArrayValue values ->
            [ '['
            , Pine_builtin.concat (encodeArrayItemsUtf32ChunksWithoutIndent 0 [] values)
            , ']'
            ]

        ObjectValue fields ->
            [ '{'
            , Pine_builtin.concat (encodeFieldsUtf32ChunksWithoutIndent 0 [] (normalizeObjectFields fields))
            , '}'
            ]

        FloatValue ((String utf32Bytes) as rendered) ->
            if rendered == "NaN" || rendered == "Infinity" || rendered == "-Infinity" then
                [ Pine_builtin.concat [ 'n', 'u', 'l', 'l' ] ]

            else
                [ utf32Bytes ]


encodeArrayItemsUtf32ChunksWithoutIndent : Int -> List Value -> List Int -> List Int
encodeArrayItemsUtf32ChunksWithoutIndent itemIndex encodedChunks items =
    if Pine_builtin.equal [ Pine_builtin.length items, itemIndex ] then
        encodedChunks

    else
        let
            nextItem =
                Pine_builtin.head
                    (Pine_builtin.take [ 1, Pine_builtin.skip [ itemIndex, items ] ])
        in
        encodeArrayItemsUtf32ChunksWithoutIndent
            (Pine_builtin.int_add [ itemIndex, 1 ])
            (Pine_builtin.concat
                [ encodedChunks
                , encodeUtf32ChunksWithoutIndent nextItem
                , if Pine_builtin.equal [ Pine_builtin.length items, Pine_builtin.int_add [ itemIndex, 1 ] ] then
                    []

                  else
                    [ ',' ]
                ]
            )
            items


encodeFieldsUtf32ChunksWithoutIndent : Int -> List Int -> List ( String, Value ) -> List Int
encodeFieldsUtf32ChunksWithoutIndent fieldIndex encodedChunks fields =
    if Pine_builtin.equal [ Pine_builtin.length fields, fieldIndex ] then
        encodedChunks

    else
        let
            nextField =
                Pine_builtin.head
                    (Pine_builtin.take [ 1, Pine_builtin.skip [ fieldIndex, fields ] ])
        in
        encodeFieldsUtf32ChunksWithoutIndent
            (Pine_builtin.int_add [ fieldIndex, 1 ])
            (Pine_builtin.concat
                [ encodedChunks
                , encodeFieldUtf32ChunksWithoutIndent nextField
                , if Pine_builtin.equal [ Pine_builtin.length fields, Pine_builtin.int_add [ fieldIndex, 1 ] ] then
                    []

                  else
                    [ ',' ]
                ]
            )
            fields


encodeFieldUtf32ChunksWithoutIndent : ( String, Value ) -> List Int
encodeFieldUtf32ChunksWithoutIndent ( String keyBytes, value ) =
    [ '"'
    , Pine_builtin.concat (encodeStringUtf32ChunksFromBytes 0 [] keyBytes)
    , Pine_builtin.concat [ '"', ':' ]
    , Pine_builtin.concat (encodeUtf32ChunksWithoutIndent value)
    ]


encodeStringUtf32ChunksFromBytes : Int -> List Int -> Int -> List Int
encodeStringUtf32ChunksFromBytes offset encodedChunks sourceBytes =
    let
        simpleEnd : Int
        simpleEnd =
            advanceUtf32OffsetForSimpleChars sourceBytes offset

        simpleLen : Int
        simpleLen =
            Pine_builtin.int_add [ simpleEnd, Pine_builtin.int_mul [ offset, -1 ] ]

        simpleSlice =
            Pine_builtin.take [ simpleLen, Pine_builtin.skip [ offset, sourceBytes ] ]

        chunksWithSimple : List Int
        chunksWithSimple =
            if Pine_builtin.equal [ simpleLen, 0 ] then
                encodedChunks

            else
                Pine_builtin.concat [ encodedChunks, [ simpleSlice ] ]

        nextChar =
            Pine_builtin.take [ 4, Pine_builtin.skip [ simpleEnd, sourceBytes ] ]
    in
    if Pine_builtin.equal [ Pine_builtin.length nextChar, 0 ] then
        chunksWithSimple

    else
        case nextChar of
            '\\u{0008}' ->
                encodeStringUtf32ChunksFromBytes
                    (Pine_builtin.int_add [ simpleEnd, 4 ])
                    (Pine_builtin.concat [ chunksWithSimple, [ '\\\\', 'b' ] ])
                    sourceBytes

            '\\t' ->
                encodeStringUtf32ChunksFromBytes
                    (Pine_builtin.int_add [ simpleEnd, 4 ])
                    (Pine_builtin.concat [ chunksWithSimple, [ '\\\\', 't' ] ])
                    sourceBytes

            '\\n' ->
                encodeStringUtf32ChunksFromBytes
                    (Pine_builtin.int_add [ simpleEnd, 4 ])
                    (Pine_builtin.concat [ chunksWithSimple, [ '\\\\', 'n' ] ])
                    sourceBytes

            '\\u{000C}' ->
                encodeStringUtf32ChunksFromBytes
                    (Pine_builtin.int_add [ simpleEnd, 4 ])
                    (Pine_builtin.concat [ chunksWithSimple, [ '\\\\', 'f' ] ])
                    sourceBytes

            '\\u{000D}' ->
                encodeStringUtf32ChunksFromBytes
                    (Pine_builtin.int_add [ simpleEnd, 4 ])
                    (Pine_builtin.concat [ chunksWithSimple, [ '\\\\', 'r' ] ])
                    sourceBytes

            '"' ->
                encodeStringUtf32ChunksFromBytes
                    (Pine_builtin.int_add [ simpleEnd, 4 ])
                    (Pine_builtin.concat [ chunksWithSimple, [ '\\\\', '"' ] ])
                    sourceBytes

            '\\\\' ->
                encodeStringUtf32ChunksFromBytes
                    (Pine_builtin.int_add [ simpleEnd, 4 ])
                    (Pine_builtin.concat [ chunksWithSimple, [ '\\\\', '\\\\' ] ])
                    sourceBytes

            _ ->
                let
                    code : Int
                    code =
                        Char.toCode nextChar

                    unicodeEscape : List Int
                    unicodeEscape =
                        if Pine_builtin.head (Pine_builtin.int_add [ Pine_builtin.int_mul [ code, -1 ], 0xFFFF ]) then
                            Pine_builtin.concat
                                [ [ '\\\\', 'u' ]
                                , hex4 code
                                ]

                        else
                            let
                                codePrime =
                                    Pine_builtin.int_add [ code, -0x00010000 ]

                                hi10 =
                                    Pine_builtin.bit_shift_right [ 10, codePrime ]

                                lo10 =
                                    Pine_builtin.bit_and [ 0x03FF, codePrime ]

                                hiUnit =
                                    Pine_builtin.int_add [ 0xD800, hi10 ]

                                loUnit =
                                    Pine_builtin.int_add [ 0xDC00, lo10 ]
                            in
                            Pine_builtin.concat
                                [ [ '\\\\', 'u' ]
                                , hex4 hiUnit
                                , [ '\\\\', 'u' ]
                                , hex4 loUnit
                                ]
                in
                encodeStringUtf32ChunksFromBytes
                    (Pine_builtin.int_add [ simpleEnd, 4 ])
                    (Pine_builtin.concat [ chunksWithSimple, unicodeEscape ])
                    sourceBytes


{-| Advance the pointer up to the next char that escaping is needed for.
This is an optimization to skip over simple characters quickly.
It assumes that the input is valid UTF-32.
<https://datatracker.ietf.org/doc/html/rfc8259#section-7>
-}
advanceUtf32OffsetForSimpleChars : Int -> Int -> Int
advanceUtf32OffsetForSimpleChars sourceBytes offset =
    let
        nextChar =
            Pine_builtin.take
                [ 4
                , Pine_builtin.skip [ offset, sourceBytes ]
                ]
    in
    if Pine_builtin.equal [ Pine_builtin.length nextChar, 0 ] then
        offset

    else if List.member nextChar ([ '"', '\\\\' ] ++ Char.range '\\u{0000}' '\\u{001F}') then
        offset

    else
        let
            code =
                Char.toCode nextChar
        in
        if
            -- Exclude out-of-range code points and the surrogate block D800-DFFF.
            -- Keep the upper bits so supplementary characters like U+1D800 remain valid.
            Pine_builtin.head (Pine_builtin.int_add [ Pine_builtin.int_mul [ code, -1 ], 0x0010FFFF ])
                && not (Pine_builtin.equal [ Pine_builtin.bit_and [ code, 0x00FFF800 ], 0xD800 ])
        then
            advanceUtf32OffsetForSimpleChars
                sourceBytes
                (Pine_builtin.int_add [ offset, 4 ])

        else
            offset


float : Float -> Value
float floatVal =
    if isNaN floatVal then
        FloatValue "NaN"

    else
        FloatValue (String.fromFloat floatVal)


hex4 : Int -> List Int
hex4 n =
    let
        uintBytes =
            Pine_builtin.skip [ 1, n ]

        n3 =
            Pine_builtin.bit_and
                [ Pine_builtin.skip [ 1, 15 ]
                , Pine_builtin.bit_shift_right [ 12, uintBytes ]
                ]

        n2 =
            Pine_builtin.bit_and
                [ Pine_builtin.skip [ 1, 15 ]
                , Pine_builtin.bit_shift_right [ 8, uintBytes ]
                ]

        n1 =
            Pine_builtin.bit_and
                [ Pine_builtin.skip [ 1, 15 ]
                , Pine_builtin.bit_shift_right [ 4, uintBytes ]
                ]

        n0 =
            Pine_builtin.bit_and
                [ Pine_builtin.skip [ 1, 15 ]
                , uintBytes
                ]
    in
    [ hexDigitCharFromNibble n3
    , hexDigitCharFromNibble n2
    , hexDigitCharFromNibble n1
    , hexDigitCharFromNibble n0
    ]


hexDigitCharFromNibble : Int -> Int
hexDigitCharFromNibble nibble =
    if
        Pine_builtin.equal
            [ nibble
            , Pine_builtin.skip [ 1, 0 ]
            ]
    then
        '0'

    else if
        Pine_builtin.equal
            [ nibble
            , Pine_builtin.skip [ 1, 1 ]
            ]
    then
        '1'

    else if
        Pine_builtin.equal
            [ nibble
            , Pine_builtin.skip [ 1, 2 ]
            ]
    then
        '2'

    else if
        Pine_builtin.equal
            [ nibble
            , Pine_builtin.skip [ 1, 3 ]
            ]
    then
        '3'

    else if
        Pine_builtin.equal
            [ nibble
            , Pine_builtin.skip [ 1, 4 ]
            ]
    then
        '4'

    else if
        Pine_builtin.equal
            [ nibble
            , Pine_builtin.skip [ 1, 5 ]
            ]
    then
        '5'

    else if
        Pine_builtin.equal
            [ nibble
            , Pine_builtin.skip [ 1, 6 ]
            ]
    then
        '6'

    else if
        Pine_builtin.equal
            [ nibble
            , Pine_builtin.skip [ 1, 7 ]
            ]
    then
        '7'

    else if
        Pine_builtin.equal
            [ nibble
            , Pine_builtin.skip [ 1, 8 ]
            ]
    then
        '8'

    else if
        Pine_builtin.equal
            [ nibble
            , Pine_builtin.skip [ 1, 9 ]
            ]
    then
        '9'

    else if
        Pine_builtin.equal
            [ nibble
            , Pine_builtin.skip [ 1, 10 ]
            ]
    then
        'A'

    else if
        Pine_builtin.equal
            [ nibble
            , Pine_builtin.skip [ 1, 11 ]
            ]
    then
        'B'

    else if
        Pine_builtin.equal
            [ nibble
            , Pine_builtin.skip [ 1, 12 ]
            ]
    then
        'C'

    else if
        Pine_builtin.equal
            [ nibble
            , Pine_builtin.skip [ 1, 13 ]
            ]
    then
        'D'

    else if
        Pine_builtin.equal
            [ nibble
            , Pine_builtin.skip [ 1, 14 ]
            ]
    then
        'E'

    else if
        Pine_builtin.equal
            [ nibble
            , Pine_builtin.skip [ 1, 15 ]
            ]
    then
        'F'

    else
        '?'

"""
    , """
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
                (\\number power ->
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
                ( Err ("Expecting '\\"' to start object key, got '" ++ String.fromChar nextChar ++ "'"), offset1 )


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
                    String.join "\\n\\n"
                        ((starter ++ " failed in the following " ++ String.fromInt (List.length errors) ++ " ways:")
                            :: List.indexedMap
                                (\\i error -> "\\n\\n(" ++ String.fromInt (i + 1) ++ ") " ++ indentError (errorToString error))
                                errors
                        )

        Failure message failValue ->
            let
                introduction =
                    if List.isEmpty context then
                        "Problem with the given value:\\n\\n"

                    else
                        "Problem with the value at json" ++ String.join "" (List.reverse context) ++ ":\\n\\n    "
            in
            introduction ++ indentError (Json.Encode.encode 4 failValue) ++ "\\n\\n" ++ message


indentError : String -> String
indentError source =
    String.join "\\n    " (String.split "\\n" source)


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

    else if Pine_builtin.equal [ nextChar, '\\\\' ] then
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

    else if List.member nextChar ([ '"', '\\\\' ] ++ Char.range '\\u{0000}' '\\u{001F}') then
        -- A quote, escape or unescaped control character ends the simple run.
        offset

    else
        parseJsonStringSimpleChars
            sourceBytes
            (Pine_builtin.int_add [ offset, 4 ])


parseEscape : Int -> Int -> ( Result String Int, Int )
parseEscape sourceBytes offset =
    -- We already know source !! offset == '\\\\'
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
            ( Ok '\\n', Pine_builtin.int_add [ offset, 8 ] )

        'r' ->
            ( Ok '\\u{000D}', Pine_builtin.int_add [ offset, 8 ] )

        't' ->
            ( Ok '\\t', Pine_builtin.int_add [ offset, 8 ] )

        '"' ->
            ( Ok '"', Pine_builtin.int_add [ offset, 8 ] )

        '\\\\' ->
            ( Ok '\\\\', Pine_builtin.int_add [ offset, 8 ] )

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
            -- JSON allows \\\\uXXXX (4 hex digits)
            parseUnicodeEscape
                sourceBytes
                (Pine_builtin.int_add [ offset, 8 ])

        -- Unrecognized escape
        _ ->
            ( Err ("Unrecognized escape sequence: " ++ String.fromChar nextChar)
            , Pine_builtin.int_add [ offset, 8 ]
            )


{-| Parse a JSON Unicode escape of the form "\\\\\\\\uXXXX" where XXXX are 4 hex digits.
If it is a high surrogate in [0xD800..0xDBFF], look for a following "\\\\\\\\uXXXX"
as a low surrogate in [0xDC00..0xDFFF]. If both are found, combine them into
a single codepoint (e.g. "\\\\\\\\uD83C\\\\\\\\uDF32" --> 🌲).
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
            -- Possibly part of a surrogate pair; check the next 2 chars for "\\u"
            if Pine_builtin.equal [ followingTwoChars, Pine_builtin.concat [ '\\\\', 'u' ] ] then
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
                        -- We found "\\\\u" but it’s not in the low surrogate range.
                        -- Option A: treat `hi` as a normal code unit; ignore the extra "\\\\u"
                        -- Option B: throw an error.
                        -- This example will just treat the high code as a normal char:
                        ( Ok (Char.fromCode hi)
                        , Pine_builtin.int_add
                            [ offset
                            , 16
                            ]
                        )

                else
                    -- The next \\u did not have 4 valid hex digits
                    ( Err "Unexpected end of input in second \\\\u of a surrogate pair"
                    , Pine_builtin.int_add
                        [ offset
                        , 16
                        , 8
                        , 24
                        ]
                    )

            else
                -- No second "\\u"—so decode `hi` as-is.
                ( Ok (Char.fromCode hi)
                , Pine_builtin.int_add [ offset, 16 ]
                )

        else
            -- Not a high surrogate, just parse `\\\\uXXXX` as a single character
            ( Ok (Char.fromCode hi)
            , Pine_builtin.int_add [ offset, 16 ]
            )

    else
        -- We did not get 4 valid hex digits
        ( Err "Unexpected end of input in \\\\u escape (need 4 hex digits)"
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

        '\\t' ->
            skipWhitespace strBytes (Pine_builtin.int_add [ offset, 4 ])

        '\\n' ->
            skipWhitespace strBytes (Pine_builtin.int_add [ offset, 4 ])

        '\\u{000D}' ->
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

"""
    , """
module Elm.Kernel.Parser exposing (..)

import Char
import List
import String


consumeBase : Int -> Int -> Int -> ( Int, Int )
consumeBase base offset charsBytes =
    consumeBaseHelper base offset charsBytes 0


consumeBaseHelper : Int -> Int -> Int -> Int -> ( Int, Int )
consumeBaseHelper base offset charsBytes total =
    let
        nextChar =
            Pine_builtin.take [ 4, Pine_builtin.skip [ offset, charsBytes ] ]
    in
    if Pine_builtin.equal [ Pine_builtin.length nextChar, 0 ] then
        ( offset, total )

    else
        let
            code =
                Char.toCode nextChar

            digit : Int
            digit =
                Pine_builtin.int_add [ code, -48 ]
        in
        if
            Pine_builtin.equal [ Pine_builtin.take [ 1, digit ], Pine_builtin.take [ 1, 0 ] ]
                && Pine_builtin.head (Pine_builtin.int_add [ Pine_builtin.int_mul [ digit, -1 ], base, -1 ])
        then
            consumeBaseHelper
                base
                (Pine_builtin.int_add [ offset, 4 ])
                charsBytes
                (Pine_builtin.int_add [ Pine_builtin.int_mul [ base, total ], digit ])

        else
            ( offset, total )


consumeBase16 : Int -> Int -> ( Int, Int )
consumeBase16 offset charsBytes =
    consumeBase16Helper offset charsBytes 0


consumeBase16Helper : Int -> Int -> Int -> ( Int, Int )
consumeBase16Helper offset charsBytes total =
    let
        char =
            Pine_builtin.take [ 4, Pine_builtin.skip [ offset, charsBytes ] ]
    in
    if Pine_builtin.equal [ Pine_builtin.length char, 0 ] then
        ( offset, total )

    else
        let
            code =
                Char.toCode char

            digit =
                if Char.isDigit char then
                    Just (Pine_builtin.int_add [ code, -48 ])

                else if List.member char (Char.range 'A' 'F') then
                    Just (Pine_builtin.int_add [ code, -55 ])

                else if List.member char (Char.range 'a' 'f') then
                    Just (Pine_builtin.int_add [ code, -87 ])

                else
                    Nothing
        in
        case digit of
            Just d ->
                consumeBase16Helper
                    (Pine_builtin.int_add [ offset, 4 ])
                    charsBytes
                    (Pine_builtin.int_add [ Pine_builtin.int_mul [ 16, total ], d ])

            Nothing ->
                ( offset, total )


chompBase10 : Int -> Int -> Int
chompBase10 offset charsBytes =
    chompBase10Helper offset charsBytes


chompBase10Helper : Int -> Int -> Int
chompBase10Helper offset charsBytes =
    let
        char =
            Pine_builtin.take [ 4, Pine_builtin.skip [ offset, charsBytes ] ]
    in
    if Char.isDigit char then
        chompBase10Helper
            (Pine_builtin.int_add [ offset, 4 ])
            charsBytes

    else
        offset


isSubString : String -> Int -> Int -> Int -> Int -> ( Int, Int, Int )
isSubString (String smallBytes) offset row col bigBytes =
    let
        sliceFromSource : Int
        sliceFromSource =
            Pine_builtin.take
                [ Pine_builtin.length smallBytes
                , Pine_builtin.skip [ offset, bigBytes ]
                ]
    in
    if Pine_builtin.equal [ sliceFromSource, smallBytes ] then
        let
            ( newlineCount, colShift ) =
                countOffsetsInString ( 0, 0, 0 ) ( smallBytes, Pine_builtin.length smallBytes )

            newOffset : Int
            newOffset =
                Pine_builtin.int_add [ offset, Pine_builtin.length smallBytes ]

            newRow : Int
            newRow =
                Pine_builtin.int_add [ row, newlineCount ]

            newCol : Int
            newCol =
                if Pine_builtin.equal [ newlineCount, 0 ] then
                    Pine_builtin.int_add [ col, colShift ]

                else
                    Pine_builtin.int_add [ 1, colShift ]
        in
        ( newOffset, newRow, newCol )

    else
        ( -1, row, col )


isSubChar : (Char -> Bool) -> Int -> Int -> Int
isSubChar predicate offset charsBytes =
    let
        nextChar =
            Pine_builtin.take [ 4, Pine_builtin.skip [ offset, charsBytes ] ]
    in
    if Pine_builtin.equal [ Pine_builtin.length nextChar, 0 ] then
        -1

    else if predicate nextChar then
        if Pine_builtin.equal [ nextChar, newlineChar ] then
            -2

        else
            Pine_builtin.int_add [ offset, 4 ]

    else
        -1


findSubString : String -> Int -> Int -> Int -> Int -> ( Int, Int, Int )
findSubString (String smallBytes) offset row col bigBytes =
    let
        newOffset : Int
        newOffset =
            indexOf smallBytes bigBytes offset

        ( newlineCount, colShift ) =
            countOffsetsInString ( offset, 0, 0 ) ( bigBytes, newOffset )

        newRow : Int
        newRow =
            Pine_builtin.int_add [ row, newlineCount ]

        newCol : Int
        newCol =
            if Pine_builtin.equal [ newlineCount, 0 ] then
                Pine_builtin.int_add [ col, colShift ]

            else
                Pine_builtin.int_add [ 1, colShift ]
    in
    ( newOffset, newRow, newCol )


indexOf : Int -> Int -> Int -> Int
indexOf smallBytes bigBytes offset =
    let
        expectedLength : Int
        expectedLength =
            Pine_builtin.length smallBytes

        sliceFromSource : Int
        sliceFromSource =
            Pine_builtin.take
                [ expectedLength
                , Pine_builtin.skip [ offset, bigBytes ]
                ]
    in
    if Pine_builtin.equal [ Pine_builtin.length sliceFromSource, expectedLength ] then
        if Pine_builtin.equal [ sliceFromSource, smallBytes ] then
            offset

        else
            indexOf smallBytes bigBytes (Pine_builtin.int_add [ offset, 4 ])

    else
        -1


chompWhileHelp : (Char -> Bool) -> ( Int, Int, Int ) -> Int -> ( Int, Int, Int )
chompWhileHelp isGood ( offset, row, col ) srcBytes =
    let
        nextChar =
            Pine_builtin.take [ 4, Pine_builtin.skip [ offset, srcBytes ] ]
    in
    if isGood nextChar then
        if Pine_builtin.equal [ nextChar, '\\n' ] then
            chompWhileHelp
                isGood
                ( Pine_builtin.int_add [ offset, 4 ]
                , Pine_builtin.int_add [ row, 1 ]
                , 1
                )
                srcBytes

        else
            chompWhileHelp
                isGood
                ( Pine_builtin.int_add [ offset, 4 ]
                , row
                , Pine_builtin.int_add [ col, 1 ]
                )
                srcBytes

    else
        ( offset
        , row
        , col
        )


countOffsetsInString : ( Int, Int, Int ) -> ( Int, Int ) -> ( Int, Int )
countOffsetsInString ( offset, newlines, col ) ( charsBytes, end ) =
    let
        currentChar =
            Pine_builtin.take
                [ 4
                , Pine_builtin.skip [ offset, charsBytes ]
                ]

        nextOffset =
            Pine_builtin.int_add [ offset, 4 ]
    in
    if Pine_builtin.equal [ Pine_builtin.length currentChar, 0 ] then
        ( newlines, col )

    else if Pine_builtin.head (Pine_builtin.int_add [ Pine_builtin.int_mul [ end, -1 ], offset ]) then
        ( newlines, col )

    else if Pine_builtin.equal [ currentChar, '
' ] then
        countOffsetsInString
            ( nextOffset, Pine_builtin.int_add [ newlines, 1 ], 0 )
            ( charsBytes, end )

    else
        countOffsetsInString
            ( nextOffset, newlines, Pine_builtin.int_add [ col, 1 ] )
            ( charsBytes, end )


newlineChar : Char
newlineChar =
    '
'


isAsciiCode : Int -> Int -> Int -> Bool
isAsciiCode code offset charsBytes =
    let
        nextChar =
            Pine_builtin.take
                [ 4
                , Pine_builtin.skip [ offset, charsBytes ]
                ]
    in
    Pine_builtin.equal [ nextChar, Char.fromCode code ]

"""
    , """
module Parser.Advanced exposing
    ( Parser, run, DeadEnd, inContext, Token(..)
    , int, float, number, symbol, keyword, variable, end
    , succeed, (|=), (|.), lazy, andThen, problem
    , oneOf, map, backtrackable, commit, token
    , sequence, Trailing(..), loop, Step(..)
    , spaces, lineComment, multiComment, Nestable(..)
    , getChompedString, chompIf, chompWhile, chompUntil, chompUntilEndOr, mapChompedString
    , withIndent, getIndent
    , getPosition, getRow, getCol, getOffset, getSource
    , changeIndent, ignorer, keeper
    )

{-|


# Parsers

@docs Parser, run, DeadEnd, inContext, Token


# Building Blocks

@docs int, float, number, symbol, keyword, variable, end


# Pipelines

@docs succeed, (|=), (|.), lazy, andThen, problem


# Branches

@docs oneOf, map, backtrackable, commit, token


# Loops

@docs sequence, Trailing, loop, Step


# Whitespace

@docs spaces, lineComment, multiComment, Nestable


# Chompers

@docs getChompedString, chompIf, chompWhile, chompUntil, chompUntilEndOr, mapChompedString


# Indentation

@docs withIndent, getIndent


# Positions

@docs getPosition, getRow, getCol, getOffset, getSource

-}

import Char
import Elm.Kernel.Parser
import Set



-- INFIX OPERATORS


infix left  5 (|=) = keeper
infix left  6 (|.) = ignorer



{- NOTE: the (|.) oporator binds tighter to slightly reduce the amount
   of recursion in pipelines. For example:

       func
         |. a
         |. b
         |= c
         |. d
         |. e

   With the same precedence:

       (ignorer (ignorer (keeper (ignorer (ignorer func a) b) c) d) e)

   With higher precedence:

       keeper (ignorer (ignorer func a) b) (ignorer (ignorer c d) e)

   So the maximum call depth goes from 5 to 3.
-}
-- PARSERS


{-| An advanced `Parser` gives two ways to improve your error messages:

  - `problem` &mdash; Instead of all errors being a `String`, you can create a
    custom type like `type Problem = BadIndent | BadKeyword String` and track
    problems much more precisely.
  - `context` &mdash; Error messages can be further improved when precise
    problems are paired with information about where you ran into trouble. By
    tracking the context, instead of saying “I found a bad keyword” you can say
    “I found a bad keyword when parsing a list” and give folks a better idea of
    what the parser thinks it is doing.

I recommend starting with the simpler [`Parser`][parser] module though, and
when you feel comfortable and want better error messages, you can create a type
alias like this:

    import Parser.Advanced

    type alias MyParser a =
        Parser.Advanced.Parser Context Problem a

    type Context
        = Definition String
        | List
        | Record

    type Problem
        = BadIndent
        | BadKeyword String

All of the functions from `Parser` should exist in `Parser.Advanced` in some
form, allowing you to switch over pretty easily.

[parser]: /packages/elm/parser/latest/Parser

-}
type Parser context problem value
    = Parser (State context -> PStep context problem value)


type String
    = String Int
      -- We need another tag to prevent the compiler from assuming that the condition for tag 'String' is always true.
    | AnyOtherKind_String


type PStep context problem value
    = Good Bool value (State context)
    | Bad Bool (Bag context problem)


type State context
    = PState Int Int Int (List (Located context)) Int Int


type alias Located context =
    { row : Int
    , col : Int
    , context : context
    }



-- RUN


{-| This works just like [`Parser.run`](/packages/elm/parser/latest/Parser#run).
The only difference is that when it fails, it has much more precise information
for each dead end.
-}
run : Parser c x a -> String -> Result (List (DeadEnd c x)) a
run (Parser parse) (String srcBytes) =
    case
        parse
            (PState
                srcBytes
                0
                1
                []
                1
                1
            )
    of
        Good _ value _ ->
            Ok value

        Bad _ bag ->
            Err (bagToList bag [])



-- PROBLEMS


{-| Say you are parsing a function named `viewHealthData` that contains a list.
You might get a `DeadEnd` like this:

    { row = 18
    , col = 22
    , problem = UnexpectedComma
    , contextStack =
        [ { row = 14
          , col = 1
          , context = Definition "viewHealthData"
          }
        , { row = 15
          , col = 4
          , context = List
          }
        ]
    }

We have a ton of information here! So in the error message, we can say that “I
ran into an issue when parsing a list in the definition of `viewHealthData`. It
looks like there is an extra comma.” Or maybe something even better!

Furthermore, many parsers just put a mark where the problem manifested. By
tracking the `row` and `col` of the context, we can show a much larger region
as a way of indicating “I thought I was parsing this thing that starts over
here.” Otherwise you can get very confusing error messages on a missing `]` or
`}` or `)` because “I need more indentation” on something unrelated.

**Note:** Rows and columns are counted like a text editor. The beginning is `row=1`
and `col=1`. The `col` increments as characters are chomped. When a `\\n` is chomped,
`row` is incremented and `col` starts over again at `1`.

-}
type alias DeadEnd context problem =
    { row : Int
    , col : Int
    , problem : problem
    , contextStack : List { row : Int, col : Int, context : context }
    }


type Bag c x
    = Empty
    | AddRight (Bag c x) (DeadEnd c x)
    | Append (Bag c x) (Bag c x)


fromState : State c -> x -> Bag c x
fromState (PState srcBytes offset indent context row col) x =
    AddRight Empty (DeadEnd row col x context)


fromInfo : Int -> Int -> x -> List (Located c) -> Bag c x
fromInfo row col x context =
    AddRight Empty (DeadEnd row col x context)


bagToList : Bag c x -> List (DeadEnd c x) -> List (DeadEnd c x)
bagToList bag list =
    case bag of
        Empty ->
            list

        AddRight bag1 x ->
            bagToList bag1 (x :: list)

        Append bag1 bag2 ->
            bagToList bag1 (bagToList bag2 list)



-- PRIMITIVES


{-| Just like [`Parser.succeed`](Parser#succeed)
-}
succeed : a -> Parser c x a
succeed a =
    Parser
        (\\s ->
            Good False a s
        )


{-| Just like [`Parser.problem`](Parser#problem) except you provide a custom
type for your problem.
-}
problem : x -> Parser c x a
problem x =
    Parser
        (\\s ->
            Bad False (fromState s x)
        )



-- MAPPING


{-| Just like [`Parser.map`](Parser#map)
-}
map : (a -> b) -> Parser c x a -> Parser c x b
map func (Parser parse) =
    Parser
        (\\s0 ->
            case parse s0 of
                Good p a s1 ->
                    Good p (func a) s1

                Bad p x ->
                    Bad p x
        )


map2 : (a -> b -> value) -> Parser c x a -> Parser c x b -> Parser c x value
map2 func (Parser parseA) (Parser parseB) =
    Parser
        (\\s0 ->
            case parseA s0 of
                Bad p x ->
                    Bad p x

                Good p1 a s1 ->
                    case parseB s1 of
                        Bad p2 x ->
                            Bad (p1 || p2) x

                        Good p2 b s2 ->
                            Good (p1 || p2) (func a b) s2
        )


{-| Just like the [`(|=)`](Parser#|=) from the `Parser` module.
-}
keeper : Parser c x (a -> b) -> Parser c x a -> Parser c x b
keeper parseFunc parseArg =
    map2 (<|) parseFunc parseArg


{-| Just like the [`(|.)`](Parser#|.) from the `Parser` module.
-}
ignorer : Parser c x keep -> Parser c x ignore -> Parser c x keep
ignorer keepParser ignoreParser =
    map2 always keepParser ignoreParser



-- AND THEN


{-| Just like [`Parser.andThen`](Parser#andThen)
-}
andThen : (a -> Parser c x b) -> Parser c x a -> Parser c x b
andThen callback (Parser parseA) =
    Parser
        (\\s0 ->
            case parseA s0 of
                Bad p x ->
                    Bad p x

                Good p1 a s1 ->
                    let
                        (Parser parseB) =
                            callback a
                    in
                    case parseB s1 of
                        Bad p2 x ->
                            Bad (p1 || p2) x

                        Good p2 b s2 ->
                            Good (p1 || p2) b s2
        )



-- LAZY


{-| Just like [`Parser.lazy`](Parser#lazy)
-}
lazy : (() -> Parser c x a) -> Parser c x a
lazy thunk =
    Parser
        (\\s ->
            let
                (Parser parse) =
                    thunk ()
            in
            parse s
        )



-- ONE OF


{-| Just like [`Parser.oneOf`](Parser#oneOf)
-}
oneOf : List (Parser c x a) -> Parser c x a
oneOf parsers =
    Parser
        (\\s -> oneOfHelp s Empty parsers)


oneOfHelp : State c -> Bag c x -> List (Parser c x a) -> PStep c x a
oneOfHelp s0 bag parsers =
    case parsers of
        [] ->
            Bad False bag

        (Parser parse) :: remainingParsers ->
            case parse s0 of
                (Good _ _ _) as step ->
                    step

                (Bad p x) as step ->
                    if p then
                        step

                    else
                        oneOfHelp s0 (Append bag x) remainingParsers



-- LOOP


{-| Just like [`Parser.Step`](Parser#Step)
-}
type Step state a
    = Loop state
    | Done a


{-| Just like [`Parser.loop`](Parser#loop)
-}
loop : state -> (state -> Parser c x (Step state a)) -> Parser c x a
loop state callback =
    Parser
        (\\s ->
            loopHelp False state callback s
        )


loopHelp : Bool -> state -> (state -> Parser c x (Step state a)) -> State c -> PStep c x a
loopHelp p state callback s0 =
    let
        (Parser parse) =
            callback state
    in
    case parse s0 of
        Good p1 step s1 ->
            case step of
                Loop newState ->
                    loopHelp (p || p1) newState callback s1

                Done result ->
                    Good (p || p1) result s1

        Bad p1 x ->
            Bad (p || p1) x



-- BACKTRACKABLE


{-| Just like [`Parser.backtrackable`](Parser#backtrackable)
-}
backtrackable : Parser c x a -> Parser c x a
backtrackable (Parser parse) =
    Parser
        (\\s0 ->
            case parse s0 of
                Bad _ x ->
                    Bad False x

                Good _ a s1 ->
                    Good False a s1
        )


{-| Just like [`Parser.commit`](Parser#commit)
-}
commit : a -> Parser c x a
commit a =
    Parser (\\s -> Good True a s)



-- SYMBOL


{-| Just like [`Parser.symbol`](Parser#symbol) except you provide a `Token` to
clearly indicate your custom type of problems:

    comma : Parser Context Problem ()
    comma =
        symbol (Token "," ExpectingComma)

-}
symbol : Token x -> Parser c x ()
symbol t =
    token t



-- KEYWORD


{-| Just like [`Parser.keyword`](Parser#keyword) except you provide a `Token`
to clearly indicate your custom type of problems:

    let_ : Parser Context Problem ()
    let_ =
        symbol (Token "let" ExpectingLet)

Note that this would fail to chomp `letter` because of the subsequent
characters. Use `token` if you do not want that last letter check.

-}
keyword : Token x -> Parser c x ()
keyword (Token kwd expecting) =
    let
        progress =
            kwd /= ""
    in
    Parser
        (\\s ->
            let
                (PState srcBytes sOffset sIndent sContext sRow sCol) =
                    s

                ( newOffset, newRow, newCol ) =
                    Elm.Kernel.Parser.isSubString kwd sOffset sRow sCol srcBytes
            in
            if Pine_builtin.equal [ newOffset, -1 ] then
                Bad False (fromState s expecting)

            else if
                Pine_builtin.equal
                    [ Pine_builtin.take
                        [ 1
                        , isSubChar
                            (\\c ->
                                Char.isAlphaNum c || Pine_builtin.equal [ c, '_' ]
                            )
                            newOffset
                            srcBytes
                        ]
                    , Pine_builtin.take [ 1, 0 ]
                    ]
            then
                Bad False (fromState s expecting)

            else
                Good progress
                    ()
                    (PState
                        srcBytes
                        newOffset
                        sIndent
                        sContext
                        newRow
                        newCol
                    )
        )



-- TOKEN


{-| With the simpler `Parser` module, you could just say `symbol ","` and
parse all the commas you wanted. But now that we have a custom type for our
problems, we actually have to specify that as well. So anywhere you just used
a `String` in the simpler module, you now use a `Token Problem` in the advanced
module:

    type Problem
        = ExpectingComma
        | ExpectingListEnd

    comma : Token Problem
    comma =
        Token "," ExpectingComma

    listEnd : Token Problem
    listEnd =
        Token "]" ExpectingListEnd

You can be creative with your custom type. Maybe you want a lot of detail.
Maybe you want looser categories. It is a custom type. Do what makes sense for
you!

-}
type Token x
    = Token String x


{-| Just like [`Parser.token`](Parser#token) except you provide a `Token`
specifying your custom type of problems.
-}
token : Token x -> Parser c x ()
token (Token str expecting) =
    let
        progress =
            str /= ""
    in
    Parser
        (\\s ->
            let
                (PState srcBytes sOffset sIndent sContext sRow sCol) =
                    s

                ( newOffset, newRow, newCol ) =
                    Elm.Kernel.Parser.isSubString str sOffset sRow sCol srcBytes
            in
            if Pine_builtin.equal [ newOffset, -1 ] then
                Bad False (fromState s expecting)

            else
                Good progress
                    ()
                    (PState
                        srcBytes
                        newOffset
                        sIndent
                        sContext
                        newRow
                        newCol
                    )
        )



-- INT


{-| Just like [`Parser.int`](Parser#int) where you have to handle negation
yourself. The only difference is that you provide a two potential problems:

    int : x -> x -> Parser c x Int
    int expecting invalid =
        number
            { int = Ok identity
            , hex = Err invalid
            , octal = Err invalid
            , binary = Err invalid
            , float = Err invalid
            , invalid = invalid
            , expecting = expecting
            }

You can use problems like `ExpectingInt` and `InvalidNumber`.

-}
int : x -> x -> Parser c x Int
int expecting invalid =
    number
        { int = Ok identity
        , hex = Err invalid
        , octal = Err invalid
        , binary = Err invalid
        , float = Err invalid
        , invalid = invalid
        , expecting = expecting
        }



-- FLOAT


{-| Just like [`Parser.float`](Parser#float) where you have to handle negation
yourself. The only difference is that you provide a two potential problems:

    float : x -> x -> Parser c x Float
    float expecting invalid =
        number
            { int = Ok toFloat
            , hex = Err invalid
            , octal = Err invalid
            , binary = Err invalid
            , float = Ok identity
            , invalid = invalid
            , expecting = expecting
            }

You can use problems like `ExpectingFloat` and `InvalidNumber`.

-}
float : x -> x -> Parser c x Float
float expecting invalid =
    number
        { int = Ok toFloat
        , hex = Err invalid
        , octal = Err invalid
        , binary = Err invalid
        , float = Ok identity
        , invalid = invalid
        , expecting = expecting
        }



-- NUMBER


{-| Just like [`Parser.number`](Parser#number) where you have to handle
negation yourself. The only difference is that you provide all the potential
problems.
-}
number :
    { int : Result x (Int -> a)
    , hex : Result x (Int -> a)
    , octal : Result x (Int -> a)
    , binary : Result x (Int -> a)
    , float : Result x (Float -> a)
    , invalid : x
    , expecting : x
    }
    -> Parser c x a
number c =
    Parser
        (\\s ->
            let
                (PState srcBytes sOffset sIndent sContext sRow sCol) =
                    s

                firstChar =
                    Pine_builtin.take [ 4, Pine_builtin.skip [ sOffset, srcBytes ] ]
            in
            if Pine_builtin.equal [ firstChar, '0' ] then
                let
                    zeroOffset =
                        Pine_builtin.int_add [ sOffset, 4 ]

                    secondChar =
                        Pine_builtin.take [ 4, Pine_builtin.skip [ zeroOffset, srcBytes ] ]

                    baseOffset =
                        Pine_builtin.int_add [ zeroOffset, 4 ]
                in
                if Pine_builtin.equal [ secondChar, 'x' ] then
                    finalizeInt c.invalid c.hex baseOffset (consumeBase16 baseOffset srcBytes) s

                else if Pine_builtin.equal [ secondChar, 'o' ] then
                    finalizeInt c.invalid c.octal baseOffset (consumeBase 8 baseOffset srcBytes) s

                else if Pine_builtin.equal [ secondChar, 'b' ] then
                    finalizeInt c.invalid c.binary baseOffset (consumeBase 2 baseOffset srcBytes) s

                else
                    finalizeFloat c.invalid c.expecting c.int c.float ( zeroOffset, 0 ) s

            else
                finalizeFloat c.invalid c.expecting c.int c.float (consumeBase 10 sOffset srcBytes) s
        )


consumeBase : Int -> Int -> Int -> ( Int, Int )
consumeBase base offset stringBytes =
    Elm.Kernel.Parser.consumeBase base offset stringBytes


consumeBase16 : Int -> Int -> ( Int, Int )
consumeBase16 offset stringBytes =
    Elm.Kernel.Parser.consumeBase16 offset stringBytes


finalizeInt : x -> Result x (Int -> a) -> Int -> ( Int, Int ) -> State c -> PStep c x a
finalizeInt invalid handler startOffset ( endOffset, n ) s =
    case handler of
        Err x ->
            Bad True (fromState s x)

        Ok toValue ->
            let
                (PState srcBytes sOffset sIndent sContext sRow sCol) =
                    s
            in
            if Pine_builtin.equal [ startOffset, endOffset ] then
                Bad
                    (Pine_builtin.head (Pine_builtin.int_add [ Pine_builtin.int_mul [ sOffset, -1 ], startOffset, -1 ]))
                    (fromState s invalid)

            else
                Good True (toValue n) (bumpOffset endOffset s)


bumpOffset : Int -> State c -> State c
bumpOffset newOffset (PState srcBytes offset indent context row col) =
    let
        bytesDelta : Int
        bytesDelta =
            Pine_builtin.int_add [ newOffset, Pine_builtin.int_mul [ -1, offset ] ]

        charsDelta : Int
        charsDelta =
            Pine_builtin.concat
                [ Pine_builtin.take [ 1, 0 ]
                , Pine_builtin.bit_shift_right
                    [ 2
                    , Pine_builtin.skip [ 1, bytesDelta ]
                    ]
                ]
    in
    PState
        srcBytes
        newOffset
        indent
        context
        row
        (Pine_builtin.int_add [ col, charsDelta ])


finalizeFloat : x -> x -> Result x (Int -> a) -> Result x (Float -> a) -> ( Int, Int ) -> State c -> PStep c x a
finalizeFloat invalid expecting intSettings floatSettings intPair s =
    let
        (PState srcBytes sOffset sIndent sContext sRow sCol) =
            s

        ( intOffset, _ ) =
            intPair

        floatOffset =
            consumeDotAndExp intOffset srcBytes
    in
    if Pine_builtin.equal [ Pine_builtin.take [ 1, floatOffset ], Pine_builtin.take [ 1, 0 ] ] then
        if Pine_builtin.equal [ sOffset, floatOffset ] then
            Bad False (fromState s expecting)

        else if Pine_builtin.equal [ intOffset, floatOffset ] then
            finalizeInt invalid intSettings sOffset intPair s

        else
            case floatSettings of
                Err x ->
                    Bad True (fromState s invalid)

                Ok toValue ->
                    let
                        sliceLength : Int
                        sliceLength =
                            Pine_builtin.int_add [ floatOffset, Pine_builtin.int_mul [ -1, sOffset ] ]

                        sliceBytes : Int
                        sliceBytes =
                            Pine_builtin.take
                                [ sliceLength
                                , Pine_builtin.skip [ sOffset, srcBytes ]
                                ]
                    in
                    case String.toFloat (String.String sliceBytes) of
                        Nothing ->
                            Bad True (fromState s invalid)

                        Just n ->
                            Good True (toValue n) (bumpOffset floatOffset s)

    else
        Bad True
            (fromInfo
                sRow
                (let
                    tempBytes =
                        Pine_builtin.int_add [ floatOffset, sOffset ]

                    tempChars =
                        Pine_builtin.concat
                            [ Pine_builtin.take [ 1, 0 ]
                            , Pine_builtin.bit_shift_right [ 2, Pine_builtin.skip [ 1, tempBytes ] ]
                            ]
                 in
                 Pine_builtin.int_add [ sCol, Pine_builtin.int_mul [ -1, tempChars ] ]
                )
                invalid
                sContext
            )



--
-- On a failure, returns negative index of problem.
--


consumeDotAndExp : Int -> Int -> Int
consumeDotAndExp offset charsBytes =
    if Pine_builtin.equal [ Pine_builtin.take [ 4, Pine_builtin.skip [ offset, charsBytes ] ], '.' ] then
        consumeExp
            (Elm.Kernel.Parser.chompBase10
                (Pine_builtin.int_add [ offset, 4 ])
                charsBytes
            )
            charsBytes

    else
        consumeExp offset charsBytes



--
-- On a failure, returns negative index of problem.
--


consumeExp : Int -> Int -> Int
consumeExp offset charsBytes =
    let
        nextChar =
            Pine_builtin.take [ 4, Pine_builtin.skip [ offset, charsBytes ] ]
    in
    if Pine_builtin.equal [ nextChar, 'e' ] || Pine_builtin.equal [ nextChar, 'E' ] then
        let
            eOffset : Int
            eOffset =
                Pine_builtin.int_add [ offset, 4 ]

            charAfterE =
                Pine_builtin.take [ 4, Pine_builtin.skip [ eOffset, charsBytes ] ]

            expOffset : Int
            expOffset =
                if Pine_builtin.equal [ charAfterE, '+' ] || Pine_builtin.equal [ charAfterE, '-' ] then
                    Pine_builtin.int_add [ eOffset, 4 ]

                else
                    eOffset

            newOffset : Int
            newOffset =
                Elm.Kernel.Parser.chompBase10 expOffset charsBytes
        in
        if Pine_builtin.equal [ expOffset, newOffset ] then
            Pine_builtin.int_mul [ -1, newOffset ]

        else
            newOffset

    else
        offset



-- END


{-| Just like [`Parser.end`](Parser#end) except you provide the problem that
arises when the parser is not at the end of the input.
-}
end : x -> Parser c x ()
end x =
    Parser
        (\\s ->
            let
                (PState srcBytes sOffset sIndent sContext sRow sCol) =
                    s
            in
            if Pine_builtin.equal [ Pine_builtin.length srcBytes, sOffset ] then
                Good False () s

            else
                Bad False (fromState s x)
        )



-- CHOMPED STRINGS


{-| Just like [`Parser.getChompedString`](Parser#getChompedString)
-}
getChompedString : Parser c x a -> Parser c x String
getChompedString parser =
    mapChompedString always parser


{-| Just like [`Parser.mapChompedString`](Parser#mapChompedString)
-}
mapChompedString : (String -> a -> b) -> Parser c x a -> Parser c x b
mapChompedString func (Parser parse) =
    Parser
        (\\s0 ->
            case parse s0 of
                Bad p x ->
                    Bad p x

                Good p a s1 ->
                    let
                        (PState srcBytes sOffset sIndent sContext sRow sCol) =
                            s0

                        (PState _ s1Offset _ _ _ _) =
                            s1

                        sliceLength : Int
                        sliceLength =
                            Pine_builtin.int_add [ s1Offset, Pine_builtin.int_mul [ -1, sOffset ] ]

                        sliceBytes : Int
                        sliceBytes =
                            Pine_builtin.take
                                [ sliceLength
                                , Pine_builtin.skip [ sOffset, srcBytes ]
                                ]
                    in
                    Good p (func (String sliceBytes) a) s1
        )



-- CHOMP IF


{-| Just like [`Parser.chompIf`](Parser#chompIf) except you provide a problem
in case a character cannot be chomped.
-}
chompIf : (Char -> Bool) -> x -> Parser c x ()
chompIf isGood expecting =
    Parser
        (\\s ->
            let
                (PState srcBytes sOffset sIndent sContext sRow sCol) =
                    s

                newOffset =
                    isSubChar isGood sOffset srcBytes
            in
            -- not found
            if Pine_builtin.equal [ newOffset, -1 ] then
                Bad False (fromState s expecting)
                -- newline

            else if Pine_builtin.equal [ newOffset, -2 ] then
                Good True
                    ()
                    (PState srcBytes (Pine_builtin.int_add [ sOffset, 4 ]) sIndent sContext (Pine_builtin.int_add [ sRow, 1 ]) 1)
                -- found

            else
                Good True
                    ()
                    (PState srcBytes newOffset sIndent sContext sRow (Pine_builtin.int_add [ sCol, 1 ]))
        )



-- CHOMP WHILE


{-| Just like [`Parser.chompWhile`](Parser#chompWhile)
-}
chompWhile : (Char -> Bool) -> Parser c x ()
chompWhile isGood =
    Parser
        (\\s ->
            let
                (PState srcBytes sOffset sIndent sContext sRow sCol) =
                    s

                ( newOffset, newRow, newCol ) =
                    Elm.Kernel.Parser.chompWhileHelp
                        isGood
                        ( sOffset, sRow, sCol )
                        srcBytes
            in
            Good
                (Pine_builtin.head (Pine_builtin.int_add [ Pine_builtin.int_mul [ sOffset, -1 ], newOffset, -1 ]))
                ()
                (PState srcBytes newOffset sIndent sContext newRow newCol)
        )


-- CHOMP UNTIL


{-| Just like [`Parser.chompUntil`](Parser#chompUntil) except you provide a
`Token` in case you chomp all the way to the end of the input without finding
what you need.
-}
chompUntil : Token x -> Parser c x ()
chompUntil (Token str expecting) =
    Parser
        (\\s ->
            let
                (PState srcBytes sOffset sIndent sContext sRow sCol) =
                    s

                ( newOffset, newRow, newCol ) =
                    Elm.Kernel.Parser.findSubString str sOffset sRow sCol srcBytes
            in
            if Pine_builtin.equal [ newOffset, -1 ] then
                Bad False (fromInfo newRow newCol expecting sContext)

            else
                Good
                    (Pine_builtin.head (Pine_builtin.int_add [ Pine_builtin.int_mul [ sOffset, -1 ], newOffset, -1 ]))
                    ()
                    (PState srcBytes newOffset sIndent sContext newRow newCol)
        )


{-| Just like [`Parser.chompUntilEndOr`](Parser#chompUntilEndOr)
-}
chompUntilEndOr : String -> Parser c x ()
chompUntilEndOr str =
    Parser
        (\\s ->
            let
                (PState srcBytes sOffset sIndent sContext sRow sCol) =
                    s

                ( newOffset, newRow, newCol ) =
                    Elm.Kernel.Parser.findSubString str sOffset sRow sCol srcBytes

                adjustedOffset : Int
                adjustedOffset =
                    if Pine_builtin.equal [ Pine_builtin.take [ 1, newOffset ], Pine_builtin.take [ 1, 0 ] ] then
                        newOffset

                    else
                        Pine_builtin.length srcBytes
            in
            Good (Pine_builtin.head (Pine_builtin.int_add [ Pine_builtin.int_mul [ sOffset, -1 ], adjustedOffset, -1 ]))
                ()
                (PState srcBytes adjustedOffset sIndent sContext newRow newCol)
        )



-- CONTEXT


{-| This is how you mark that you are in a certain context. For example, here
is a rough outline of some code that uses `inContext` to mark when you are
parsing a specific definition:

    import Char
    import Parser.Advanced exposing (..)
    import Set

    type Context
        = Definition String
        | List

    definition : Parser Context Problem Expr
    definition =
        functionName
            |> andThen definitionBody

    definitionBody : String -> Parser Context Problem Expr
    definitionBody name =
        inContext (Definition name) <|
            succeed (Function name)
                |= arguments
                |. symbol (Token "=" ExpectingEquals)
                |= expression

    functionName : Parser c Problem String
    functionName =
        variable
            { start = Char.isLower
            , inner = Char.isAlphaNum
            , reserved = Set.fromList [ "let", "in" ]
            , expecting = ExpectingFunctionName
            }

First we parse the function name, and then we parse the rest of the definition.
Importantly, we call `inContext` so that any dead end that occurs in
`definitionBody` will get this extra context information. That way you can say
things like, “I was expecting an equals sign in the `view` definition.” Context!

-}
inContext : context -> Parser context x a -> Parser context x a
inContext context (Parser parse) =
    Parser
        (\\s0 ->
            let
                (PState srcBytes offset indent sContext row col) =
                    s0
            in
            case parse (changeContext (Located row col context :: sContext) s0) of
                Good p a s1 ->
                    Good p a (changeContext sContext s1)

                (Bad _ _) as step ->
                    step
        )


changeContext : List (Located c) -> State c -> State c
changeContext newContext (PState srcBytes offset indent context row col) =
    PState srcBytes offset indent newContext row col



-- INDENTATION


{-| Just like [`Parser.getIndent`](Parser#getIndent)
-}
getIndent : Parser c x Int
getIndent =
    Parser
        (\\s ->
            let
                (PState _ _ indent _ _ _) =
                    s
            in
            Good False indent s
        )


{-| Just like [`Parser.withIndent`](Parser#withIndent)
-}
withIndent : Int -> Parser c x a -> Parser c x a
withIndent newIndent (Parser parse) =
    Parser
        (\\s0 ->
            let
                (PState srcBytes offset s0Indent context row col) =
                    s0
            in
            case parse (changeIndent newIndent s0) of
                Good p a s1 ->
                    Good p a (changeIndent s0Indent s1)

                Bad p x ->
                    Bad p x
        )


changeIndent : Int -> State c -> State c
changeIndent newIndent (PState srcBytes offset indent context row col) =
    PState srcBytes offset newIndent context row col



-- POSITION


{-| Just like [`Parser.getPosition`](Parser#getPosition)
-}
getPosition : Parser c x ( Int, Int )
getPosition =
    Parser
        (\\s ->
            let
                (PState srcBytes offset indent context row col) =
                    s
            in
            Good False ( row, col ) s
        )


{-| Just like [`Parser.getRow`](Parser#getRow)
-}
getRow : Parser c x Int
getRow =
    Parser
        (\\s ->
            let
                (PState srcBytes offset indent context row col) =
                    s
            in
            Good False row s
        )


{-| Just like [`Parser.getCol`](Parser#getCol)
-}
getCol : Parser c x Int
getCol =
    Parser
        (\\s ->
            let
                (PState srcBytes offset indent context row col) =
                    s
            in
            Good False col s
        )


{-| Just like [`Parser.getOffset`](Parser#getOffset)
-}
getOffset : Parser c x Int
getOffset =
    Parser
        (\\s ->
            let
                (PState srcBytes offset indent context row col) =
                    s
            in
            Good False offset s
        )


{-| Just like [`Parser.getSource`](Parser#getSource)
-}
getSource : Parser c x String
getSource =
    Parser
        (\\s ->
            let
                (PState srcBytes offset indent context row col) =
                    s
            in
            Good False (String srcBytes) s
        )


{-| Again, when parsing, you want to allocate as little as possible.
So this function lets you say:

    isSubChar isSpace offset "this is the source string"
        --==> newOffset

The `(Char -> Bool)` argument is called a predicate.
The `newOffset` value can be a few different things:

  - `-1` means that the predicate failed
  - `-2` means the predicate succeeded with a `\\n`
  - otherwise you will get `offset + 1` or `offset + 2`
    depending on whether the UTF16 character is one or two
    words wide.

-}
isSubChar : (Char -> Bool) -> Int -> Int -> Int
isSubChar =
    Elm.Kernel.Parser.isSubChar



-- VARIABLES


{-| Just like [`Parser.variable`](Parser#variable) except you specify the
problem yourself.
-}
variable :
    { start : Char -> Bool
    , inner : Char -> Bool
    , reserved : Set.Set String
    , expecting : x
    }
    -> Parser c x String
variable i =
    Parser
        (\\s ->
            let
                (PState srcBytes sOffset indent context row col) =
                    s

                firstChar =
                    Pine_builtin.take
                        [ 4
                        , Pine_builtin.skip [ sOffset, srcBytes ]
                        ]
            in
            {-
               First check if we have reached the end of the source string, to account for the possibility of
               a predicate for i.start crashing when given an empty list.
            -}
            if Pine_builtin.equal [ Pine_builtin.length firstChar, 0 ] then
                Bad False (fromState s i.expecting)

            else if i.start firstChar then
                let
                    s1 =
                        if Pine_builtin.equal [ firstChar, '\\n' ] then
                            varHelp
                                i.inner
                                (Pine_builtin.int_add [ sOffset, 4 ])
                                (Pine_builtin.int_add [ row, 1 ])
                                1
                                srcBytes
                                indent
                                context

                        else
                            varHelp
                                i.inner
                                (Pine_builtin.int_add [ sOffset, 4 ])
                                row
                                (Pine_builtin.int_add [ col, 1 ])
                                srcBytes
                                indent
                                context

                    (PState _ s1Offset _ _ _ _) =
                        s1

                    sliceLength : Int
                    sliceLength =
                        Pine_builtin.int_add
                            [ s1Offset
                            , Pine_builtin.int_mul [ -1, sOffset ]
                            ]

                    nameBytes : Int
                    nameBytes =
                        Pine_builtin.take
                            [ sliceLength
                            , Pine_builtin.skip [ sOffset, srcBytes ]
                            ]

                    name : String
                    name =
                        String nameBytes
                in
                if Set.member name i.reserved then
                    Bad False (fromState s i.expecting)

                else
                    Good True name s1

            else
                Bad False (fromState s i.expecting)
        )


varHelp : (Char -> Bool) -> Int -> Int -> Int -> Int -> Int -> List (Located c) -> State c
varHelp isGood offset row col srcBytes indent context =
    let
        ( newOffset, newRow, newCol ) =
            Elm.Kernel.Parser.chompWhileHelp isGood ( offset, row, col ) srcBytes
    in
    PState srcBytes newOffset indent context newRow newCol



-- SEQUENCES


{-| Just like [`Parser.sequence`](Parser#sequence) except with a `Token` for
the start, separator, and end. That way you can specify your custom type of
problem for when something is not found.
-}
sequence :
    { start : Token x
    , separator : Token x
    , end : Token x
    , spaces : Parser c x ()
    , item : Parser c x a
    , trailing : Trailing
    }
    -> Parser c x (List a)
sequence i =
    skip (token i.start)
        (skip i.spaces
            (sequenceEnd (token i.end) i.spaces i.item (token i.separator) i.trailing)
        )


{-| What’s the deal with trailing commas? Are they `Forbidden`?
Are they `Optional`? Are they `Mandatory`? Welcome to [shapes
club](https://poorlydrawnlines.com/comic/shapes-club/)!
-}
type Trailing
    = Forbidden
    | Optional
    | Mandatory


skip : Parser c x ignore -> Parser c x keep -> Parser c x keep
skip iParser kParser =
    map2 revAlways iParser kParser


revAlways : a -> b -> b
revAlways _ b =
    b


sequenceEnd :
    Parser c x ()
    -> Parser c x ()
    -> Parser c x a
    -> Parser c x ()
    -> Trailing
    -> Parser c x (List a)
sequenceEnd ender ws parseItem sep trailing =
    let
        chompRest item =
            case trailing of
                Forbidden ->
                    loop [ item ] (sequenceEndForbidden ender ws parseItem sep)

                Optional ->
                    loop [ item ] (sequenceEndOptional ender ws parseItem sep)

                Mandatory ->
                    ignorer
                        (skip ws
                            (skip sep
                                (skip ws
                                    (loop [ item ] (sequenceEndMandatory ws parseItem sep))
                                )
                            )
                        )
                        ender
    in
    oneOf
        [ parseItem |> andThen chompRest
        , ender |> map (\\_ -> [])
        ]


sequenceEndForbidden :
    Parser c x ()
    -> Parser c x ()
    -> Parser c x a
    -> Parser c x ()
    -> List a
    -> Parser c x (Step (List a) (List a))
sequenceEndForbidden ender ws parseItem sep revItems =
    let
        chompRest item =
            sequenceEndForbidden ender ws parseItem sep (item :: revItems)
    in
    skip ws <|
        oneOf
            [ skip sep <| skip ws <| map (\\item -> Loop (item :: revItems)) parseItem
            , ender |> map (\\_ -> Done (List.reverse revItems))
            ]


sequenceEndOptional :
    Parser c x ()
    -> Parser c x ()
    -> Parser c x a
    -> Parser c x ()
    -> List a
    -> Parser c x (Step (List a) (List a))
sequenceEndOptional ender ws parseItem sep revItems =
    let
        parseEnd =
            map (\\_ -> Done (List.reverse revItems)) ender
    in
    skip ws
        (oneOf
            [ skip sep
                (skip ws
                    (oneOf
                        [ parseItem |> map (\\item -> Loop (item :: revItems))
                        , parseEnd
                        ]
                    )
                )
            , parseEnd
            ]
        )


sequenceEndMandatory :
    Parser c x ()
    -> Parser c x a
    -> Parser c x ()
    -> List a
    -> Parser c x (Step (List a) (List a))
sequenceEndMandatory ws parseItem sep revItems =
    oneOf
        [ map (\\item -> Loop (item :: revItems)) <|
            ignorer parseItem (ignorer ws (ignorer sep ws))
        , map (\\_ -> Done (List.reverse revItems)) (succeed ())
        ]



-- WHITESPACE


{-| Just like [`Parser.spaces`](Parser#spaces)
-}
spaces : Parser c x ()
spaces =
    chompWhile
        (\\c ->
            if Pine_builtin.equal [ c, ' ' ] then
                True

            else if Pine_builtin.equal [ c, '\\n' ] then
                True

            else if Pine_builtin.equal [ c, '\\u{000D}' ] then
                True

            else
                False
        )


{-| Just like [`Parser.lineComment`](Parser#lineComment) except you provide a
`Token` describing the starting symbol.
-}
lineComment : Token x -> Parser c x ()
lineComment start =
    ignorer (token start) (chompUntilEndOr "\\n")


{-| Just like [`Parser.multiComment`](Parser#multiComment) except with a
`Token` for the open and close symbols.
-}
multiComment : Token x -> Token x -> Nestable -> Parser c x ()
multiComment open close nestable =
    case nestable of
        NotNestable ->
            ignorer (token open) (chompUntil close)

        Nestable ->
            nestableComment open close


{-| Works just like [`Parser.Nestable`](Parser#nestable) to help distinguish
between unnestable `/*` `*/` comments like in JS and nestable `{-` `-}`
comments like in Elm.
-}
type Nestable
    = NotNestable
    | Nestable


nestableComment : Token x -> Token x -> Parser c x ()
nestableComment ((Token (String openChars) oX) as open) ((Token (String closeChars) cX) as close) =
    let
        openChar =
            Pine_builtin.take [ 4, openChars ]

        closeChar =
            Pine_builtin.take [ 4, closeChars ]
    in
    if Pine_builtin.equal [ Pine_builtin.length openChars, 0 ] then
        problem oX

    else if Pine_builtin.equal [ Pine_builtin.length closeChars, 0 ] then
        problem cX

    else
        let
            chompOpen =
                token open
        in
        ignorer
            chompOpen
            (nestableHelp
                (nestableCommentPredicateNotRelevant openChar closeChar)
                chompOpen
                (token close)
                cX
                1
            )


nestableCommentPredicateNotRelevant : Char -> Char -> Char -> Bool
nestableCommentPredicateNotRelevant openChar closeChar char =
    if Pine_builtin.equal [ char, openChar ] then
        False

    else if Pine_builtin.equal [ char, closeChar ] then
        False

    else
        True


nestableHelp : (Char -> Bool) -> Parser c x () -> Parser c x () -> x -> Int -> Parser c x ()
nestableHelp isNotRelevant open close expectingClose nestLevel =
    skip
        (chompWhile isNotRelevant)
        (oneOf
            [ if Pine_builtin.equal [ nestLevel, 1 ] then
                close

              else
                close
                    |> andThen
                        (\\_ ->
                            nestableHelp
                                isNotRelevant
                                open
                                close
                                expectingClose
                                (Pine_builtin.int_add [ nestLevel, -1 ])
                        )
            , open
                |> andThen
                    (\\_ ->
                        nestableHelp
                            isNotRelevant
                            open
                            close
                            expectingClose
                            (Pine_builtin.int_add [ nestLevel, 1 ])
                    )
            , chompIf isChar expectingClose
                |> andThen
                    (\\_ ->
                        nestableHelp
                            isNotRelevant
                            open
                            close
                            expectingClose
                            nestLevel
                    )
            ]
        )


isChar : Char -> Bool
isChar char =
    True

"""
    , """
module Parser exposing
    ( (|.)
    , (|=)
    , DeadEnd
    , Nestable(..)
    , Parser
    , Problem(..)
    , Step(..)
    , Trailing(..)
    , andThen
    , backtrackable
    , chompIf
    , chompUntil
    , chompUntilEndOr
    , chompWhile
    , commit
    , deadEndsToString
    , end
    , float
    , getChompedString
    , getCol
    , getIndent
    , getOffset
    , getPosition
    , getRow
    , getSource
    , int
    , keyword
    , lazy
    , lineComment
    , loop
    , map
    , mapChompedString
    , multiComment
    , number
    , oneOf
    , problem
    , run
    , sequence
    , spaces
    , succeed
    , symbol
    , token
    , variable
    , withIndent
    )

import Char
import Parser.Advanced as A exposing ((|.), (|=))
import Set


infix left  5 (|=) = keeper
infix left  6 (|.) = ignorer


type alias Parser a =
    A.Parser Never Problem a


run : Parser a -> String -> Result (List DeadEnd) a
run parser source =
    case A.run parser source of
        Ok a ->
            Ok a

        Err problems ->
            Err (List.map problemToDeadEnd problems)


problemToDeadEnd : A.DeadEnd Never Problem -> DeadEnd
problemToDeadEnd p =
    DeadEnd p.row p.col p.problem


type alias DeadEnd =
    { row : Int
    , col : Int
    , problem : Problem
    }


{-| When you run into a `DeadEnd`, I record some information about why you
got stuck. This data is useful for producing helpful error messages. This is
how [`deadEndsToString`](#deadEndsToString) works!

**Note:** If you feel limited by this type (i.e. having to represent custom
problems as strings) I highly recommend switching to `Parser.Advanced`. It
lets you define your own `Problem` type. It can also track "context" which
can improve error messages a ton! This is how the Elm compiler produces
relatively nice parse errors, and I am excited to see those techniques applied
elsewhere!

-}
type Problem
    = Expecting String
    | ExpectingInt
    | ExpectingHex
    | ExpectingOctal
    | ExpectingBinary
    | ExpectingFloat
    | ExpectingNumber
    | ExpectingVariable
    | ExpectingSymbol String
    | ExpectingKeyword String
    | ExpectingEnd
    | UnexpectedChar
    | Problem String
    | BadRepeat


deadEndsToString : List DeadEnd -> String
deadEndsToString deadEnds =
    "TODO deadEndsToString"


succeed : a -> Parser a
succeed =
    A.succeed


keeper : Parser (a -> b) -> Parser a -> Parser b
keeper parseFunc =
    {-
       Since compiler currently fails to compile the original form, inline here as a workaround.
       (|=)
    -}
    A.keeper parseFunc


ignorer : Parser keep -> Parser ignore -> Parser keep
ignorer keepParser ignoreParser =
    {-
       Since compiler currently fails to compile the original form, inline here as a workaround.
       (|.)
    -}
    A.ignorer keepParser ignoreParser


lazy : (() -> Parser a) -> Parser a
lazy =
    A.lazy


andThen : (a -> Parser b) -> Parser a -> Parser b
andThen =
    A.andThen


problem : String -> Parser a
problem msg =
    A.problem (Problem msg)


oneOf : List (Parser a) -> Parser a
oneOf =
    A.oneOf


map : (a -> b) -> Parser a -> Parser b
map =
    A.map


backtrackable : Parser a -> Parser a
backtrackable =
    A.backtrackable


commit : a -> Parser a
commit =
    A.commit


token : String -> Parser ()
token str =
    A.token (toToken str)


toToken : String -> A.Token Problem
toToken str =
    A.Token str (Expecting str)


loop : state -> (state -> Parser (Step state a)) -> Parser a
loop state callback =
    A.loop state (\\s -> map toAdvancedStep (callback s))


type Step state a
    = Loop state
    | Done a


toAdvancedStep : Step s a -> A.Step s a
toAdvancedStep step =
    case step of
        Loop s ->
            A.Loop s

        Done a ->
            A.Done a


int : Parser Int
int =
    A.int ExpectingInt ExpectingInt


float : Parser Float
float =
    A.float ExpectingFloat ExpectingFloat


number :
    { int : Maybe (Int -> a)
    , hex : Maybe (Int -> a)
    , octal : Maybe (Int -> a)
    , binary : Maybe (Int -> a)
    , float : Maybe (Float -> a)
    }
    -> Parser a
number i =
    A.number
        { int = Result.fromMaybe ExpectingInt i.int
        , hex = Result.fromMaybe ExpectingHex i.hex
        , octal = Result.fromMaybe ExpectingOctal i.octal
        , binary = Result.fromMaybe ExpectingBinary i.binary
        , float = Result.fromMaybe ExpectingFloat i.float
        , invalid = ExpectingNumber
        , expecting = ExpectingNumber
        }


symbol : String -> Parser ()
symbol str =
    A.symbol (A.Token str (ExpectingSymbol str))


keyword : String -> Parser ()
keyword kwd =
    A.keyword (A.Token kwd (ExpectingKeyword kwd))


end : Parser ()
end =
    A.end ExpectingEnd


getChompedString : Parser a -> Parser String
getChompedString =
    A.getChompedString


mapChompedString : (String -> a -> b) -> Parser a -> Parser b
mapChompedString =
    A.mapChompedString


chompIf : (Char -> Bool) -> Parser ()
chompIf isGood =
    A.chompIf isGood UnexpectedChar


chompWhile : (Char -> Bool) -> Parser ()
chompWhile =
    A.chompWhile


chompUntil : String -> Parser ()
chompUntil str =
    A.chompUntil (toToken str)


chompUntilEndOr : String -> Parser ()
chompUntilEndOr =
    A.chompUntilEndOr


withIndent : Int -> Parser a -> Parser a
withIndent newIndent parser =
    A.withIndent newIndent parser


getIndent : Parser Int
getIndent =
    A.getIndent


getPosition : Parser ( Int, Int )
getPosition =
    A.getPosition


getRow : Parser Int
getRow =
    A.getRow


getCol : Parser Int
getCol =
    A.getCol


getOffset : Parser Int
getOffset =
    A.getOffset


getSource : Parser String
getSource =
    A.getSource


variable :
    { start : Char -> Bool
    , inner : Char -> Bool
    , reserved : Set.Set String
    }
    -> Parser String
variable i =
    A.variable
        { start = i.start
        , inner = i.inner
        , reserved = i.reserved
        , expecting = ExpectingVariable
        }


sequence :
    { start : String
    , separator : String
    , end : String
    , spaces : Parser ()
    , item : Parser a
    , trailing : Trailing
    }
    -> Parser (List a)
sequence i =
    A.sequence
        { start = toToken i.start
        , separator = toToken i.separator
        , end = toToken i.end
        , spaces = i.spaces
        , item = i.item
        , trailing = toAdvancedTrailing i.trailing
        }


{-| What’s the deal with trailing commas? Are they `Forbidden`?
Are they `Optional`? Are they `Mandatory`? Welcome to [shapes
club](https://poorlydrawnlines.com/comic/shapes-club/)!
-}
type Trailing
    = Forbidden
    | Optional
    | Mandatory


toAdvancedTrailing : Trailing -> A.Trailing
toAdvancedTrailing trailing =
    case trailing of
        Forbidden ->
            A.Forbidden

        Optional ->
            A.Optional

        Mandatory ->
            A.Mandatory


spaces : Parser ()
spaces =
    A.spaces


lineComment : String -> Parser ()
lineComment str =
    A.lineComment (toToken str)


multiComment : String -> String -> Nestable -> Parser ()
multiComment open close nestable =
    A.multiComment (toToken open) (toToken close) (toAdvancedNestable nestable)


type Nestable
    = NotNestable
    | Nestable


toAdvancedNestable : Nestable -> A.Nestable
toAdvancedNestable nestable =
    case nestable of
        NotNestable ->
            A.NotNestable

        Nestable ->
            A.Nestable

"""
    , """
module Time exposing
    ( Month(..)
    , Posix
    , Weekday(..)
    , Zone
    , millisToPosix
    , posixToMillis
    , toMillis
    , utc
    )

import Dict


type Posix
    = Posix Int


posixToMillis : Posix -> Int
posixToMillis (Posix millis) =
    millis


millisToPosix : Int -> Posix
millisToPosix =
    Posix


type Zone
    = Zone Int (List Era)


type alias Era =
    { start : Int
    , offset : Int
    }


utc : Zone
utc =
    Zone 0 []



-- DATES


toYear : Zone -> Posix -> Int
toYear zone time =
    (toCivil (toAdjustedMinutes zone time)).year


toMonth : Zone -> Posix -> Month
toMonth zone time =
    case (toCivil (toAdjustedMinutes zone time)).month of
        1 ->
            Jan

        2 ->
            Feb

        3 ->
            Mar

        4 ->
            Apr

        5 ->
            May

        6 ->
            Jun

        7 ->
            Jul

        8 ->
            Aug

        9 ->
            Sep

        10 ->
            Oct

        11 ->
            Nov

        _ ->
            Dec


toMillis : Zone -> Posix -> Int
toMillis _ time =
    modBy 1000 (posixToMillis time)


type Weekday
    = Mon
    | Tue
    | Wed
    | Thu
    | Fri
    | Sat
    | Sun


type Month
    = Jan
    | Feb
    | Mar
    | Apr
    | May
    | Jun
    | Jul
    | Aug
    | Sep
    | Oct
    | Nov
    | Dec

"""
    ]
