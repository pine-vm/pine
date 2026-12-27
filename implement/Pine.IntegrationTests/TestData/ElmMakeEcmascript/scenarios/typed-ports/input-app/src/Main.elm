port module Main exposing (main)

import Browser
import Html


type alias Item =
    { name : String, visible : Bool, score : Float, tags : List String }


port receive : (Item -> msg) -> Sub msg


port send : Maybe ( Item, Int ) -> Cmd msg


port clear : () -> Cmd msg


type Msg
    = Received Item


main : Program () Int Msg
main =
    Browser.element
        { init = \() -> ( 0, clear () )
        , view = \n -> Html.text (String.fromInt n)
        , update = \(Received item) n -> ( n + 1, send (Just ( item, n )) )
        , subscriptions = \_ -> receive Received
        }
