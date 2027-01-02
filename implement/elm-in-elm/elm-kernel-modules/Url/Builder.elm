module Url.Builder exposing
    ( QueryParameter
    , Root(..)
    , absolute
    , crossOrigin
    , custom
    , relative
    , int
    , string
    , toQuery
    )

import Url


type Root
    = Absolute
    | Relative
    | CrossOrigin String


type QueryParameter
    = QueryParameter String String


string : String -> String -> QueryParameter
string key value =
    QueryParameter (Url.percentEncode key) (Url.percentEncode value)


int : String -> Int -> QueryParameter
int key value =
    string key (String.fromInt value)


toQuery : List QueryParameter -> String
toQuery parameters =
    case parameters of
        [] ->
            ""

        _ ->
            let
                pair (QueryParameter key value) =
                    key ++ "=" ++ value
            in
            "?" ++ String.join "&" (List.map pair parameters)


relative : List String -> List QueryParameter -> String
relative segments parameters =
    String.join "/" segments ++ toQuery parameters


absolute : List String -> List QueryParameter -> String
absolute segments parameters =
    "/" ++ relative segments parameters


crossOrigin : String -> List String -> List QueryParameter -> String
crossOrigin origin segments parameters =
    origin ++ absolute segments parameters


custom : Root -> List String -> List QueryParameter -> Maybe String -> String
custom root segments parameters fragment =
    let
        url =
            case root of
                Relative ->
                    relative segments parameters

                Absolute ->
                    absolute segments parameters

                CrossOrigin origin ->
                    crossOrigin origin segments parameters
    in
    case fragment of
        Just value ->
            url ++ "#" ++ value

        Nothing ->
            url
