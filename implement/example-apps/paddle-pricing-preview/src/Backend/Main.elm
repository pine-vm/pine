module Backend.Main exposing (State, webServiceMain)

import Bytes
import Bytes.Encode
import Platform.WebService exposing (Command(..), Commands, Environment, HttpRequestEventStruct, HttpRequestProperties, HttpResponse, OutgoingHttpResponse, WebServiceConfig)


type alias State =
    ()


webServiceMain : WebServiceConfig State
webServiceMain =
    { init = ( (), [] )
    , subscriptions = \_ -> { httpRequest = updateForHttpRequest, posixTimeIsPast = Nothing }
    , httpRequestEnvironmentVariables = [ paddleApiKeyVariable ]
    }


paddleApiKeyVariable : String
paddleApiKeyVariable =
    "PADDLE_API_KEY"


updateForHttpRequest : HttpRequestEventStruct -> State -> ( State, Commands State )
updateForHttpRequest event state =
    if event.request.method == "POST" then
        ( state
        , [ SendHttpRequest
                { request = paddlePricingRequest event.request.body
                , onResponse = updateForPaddleResponse event.httpRequestId
                }
          ]
        )

    else
        ( state
        , [ RespondToHttpRequest
                { httpRequestId = event.httpRequestId
                , response =
                    { statusCode = 405
                    , body = Nothing
                    , headersToAdd = [ { name = "Allow", values = [ "POST" ] } ]
                    }
                }
          ]
        )


paddlePricingRequest : Maybe Bytes.Bytes -> Environment -> HttpRequestProperties
paddlePricingRequest body environment =
    let
        authorizationHeaders =
            environment.environmentVariables
                |> List.filterMap
                    (\( name, value ) ->
                        if name == paddleApiKeyVariable then
                            Just { name = "Authorization", values = [ "Bearer " ++ value ] }

                        else
                            Nothing
                    )
    in
    { method = "POST"
    , uri = "https://sandbox-api.paddle.com/pricing-preview"
    , body = body
    , headers = { name = "Content-Type", values = [ "application/json" ] } :: authorizationHeaders
    }


updateForPaddleResponse : String -> Result String OutgoingHttpResponse -> State -> ( State, Commands State )
updateForPaddleResponse requestId result state =
    ( state, [ RespondToHttpRequest { httpRequestId = requestId, response = toHttpResponse result } ] )


toHttpResponse : Result String OutgoingHttpResponse -> HttpResponse
toHttpResponse result =
    case result of
        Ok response ->
            { statusCode = response.statusCode
            , body = response.body
            , headersToAdd =
                List.filter
                    (\header -> List.member (String.toLower header.name) [ "content-type", "retry-after" ])
                    response.headers
            }

        Err error ->
            { statusCode = 502
            , body = Just (Bytes.Encode.encode (Bytes.Encode.string error))
            , headersToAdd = [ { name = "Content-Type", values = [ "text/plain; charset=utf-8" ] } ]
            }
