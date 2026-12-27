module Main exposing (main)

import Browser
import Html


type alias Settings =
    { enabled : Bool, values : List Float, pair : ( Int, String ) }


init : Maybe Settings -> ( String, Cmd msg )
init flags =
    ( Maybe.withDefault "-" (Maybe.map (.pair >> Tuple.second) flags), Cmd.none )


main =
    Browser.element
        { init = init
        , update = \_ model -> ( model, Cmd.none )
        , subscriptions = \_ -> Sub.none
        , view = Html.text
        }
