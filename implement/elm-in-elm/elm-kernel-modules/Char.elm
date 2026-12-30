module Char exposing (..)


type alias Char =
    Int


toCode : Char -> Int
toCode char =
    Pine_builtin.int_add
        [ -- Add the sign prefix byte
          Pine_builtin.concat [ Pine_builtin.take [ 1, 0 ], char ]

        -- Use kernel function 'int_add' to ensure canonical form
        , 0
        ]


fromCode : Int -> Char
fromCode code =
    -- Remove the sign prefix byte
    Pine_builtin.reverse
        (Pine_builtin.take
            [ 4
            , Pine_builtin.concat
                [ Pine_builtin.reverse (Pine_builtin.skip [ 1, code ])
                , Pine_builtin.skip [ 2, 0x0000000100000000 ]
                ]
            ]
        )


{-| List the characters from low through high in code point order.
Returns an empty list when low is greater than high.
-}
range : Char -> Char -> List Char
range low high =
    List.map fromCode (List.range (toCode low) (toCode high))


{-| Detect digits `0123456789`

    isDigit '0' == True

    isDigit '1'
        == True
        ... isDigit '9'
        == True

    isDigit 'a' == False

    isDigit 'b' == False

    isDigit 'A' == False

-}
isDigit : Char -> Bool
isDigit char =
    List.member char (range '0' '9')


{-| Detect octal digits `01234567`

    isOctDigit '0' == True

    isOctDigit '1'
        == True
        ... isOctDigit '7'
        == True

    isOctDigit '8' == False

    isOctDigit 'a' == False

    isOctDigit 'A' == False

-}
isOctDigit : Char -> Bool
isOctDigit char =
    List.member char (range '0' '7')


{-| Detect hexadecimal digits `0123456789abcdefABCDEF`
-}
isHexDigit : Char -> Bool
isHexDigit char =
    List.member char (range '0' '9' ++ range 'A' 'F' ++ range 'a' 'f')


isUpper : Char -> Bool
isUpper char =
    List.member char (range 'A' 'Z')


isLower : Char -> Bool
isLower char =
    List.member char (range 'a' 'z')


isAlpha : Char -> Bool
isAlpha char =
    List.member char (range 'A' 'Z' ++ range 'a' 'z')


isAlphaNum : Char -> Bool
isAlphaNum char =
    List.member char (range 'A' 'Z' ++ range 'a' 'z' ++ range '0' '9')


toUpper : Char -> Char
toUpper char =
    if isLower char then
        let
            code =
                Pine_builtin.concat [ Pine_builtin.take [ 1, 0 ], char ]
        in
        Pine_builtin.concat
            [ Pine_builtin.take [ 3, Pine_builtin.skip [ 2, 0x0000000100000000 ] ]
            , Pine_builtin.skip [ 1, Pine_builtin.int_add [ code, -0x20 ] ]
            ]

    else
        char


toLower : Char -> Char
toLower char =
    if isUpper char then
        let
            code =
                Pine_builtin.concat [ Pine_builtin.take [ 1, 0 ], char ]
        in
        Pine_builtin.concat
            [ Pine_builtin.take [ 3, Pine_builtin.skip [ 2, 0x0000000100000000 ] ]
            , Pine_builtin.skip [ 1, Pine_builtin.int_add [ code, 0x20 ] ]
            ]

    else
        char
