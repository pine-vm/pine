module Main exposing (main)

import Html

noise seed =
    let
        x =
            sin (toFloat (seed + 201) * 127.1) * 43758.5453123
    in
    x - toFloat (floor x)


slow samples =
    List.length (List.filter (\d -> d > 33.4) samples)


main =
    Html.text (String.fromFloat (noise 0) ++ "/" ++ String.fromInt (slow [ 16, 40 ]))
