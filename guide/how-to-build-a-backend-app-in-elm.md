# How to Build a Backend App in Elm

To support building Elm backend apps, Pine brings the following components:

+ Web service platform as a type of Elm application. Enables handling client requests and sending outgoing HTTP requests.
+ Database management system: Guarantees state changes in the backend Elm app are [ACID](https://en.wikipedia.org/wiki/ACID), and deployments are type-safe.
+ Volatile processes: A generic interface for hosting third-party components in containers and integrating them with the Elm app, similar to the 'ports' in frontend Elm apps.

Pine integrates and manages these aspects automatically to avoid distractions and lets us focus on business logic.

To implement backend applications in Elm, use the application type provided by the `WebService` platform.
A `WebService` application subscribes to HTTP requests, can subscribe to time, and can open ports to integrate foreign software components such as binaries.
To implement a web service, create an Elm module exposing a `webServiceMain` declaration like this:

```Elm
module Backend.Main exposing
    ( State
    , webServiceMain
    )

import Bytes
import Bytes.Encode
import Platform.WebService


type alias State =
    ()


webServiceMain : Platform.WebService.WebServiceConfig State
webServiceMain =
    { init = init
    , subscriptions = subscriptions
    }


init : ( State, Platform.WebService.Commands State )
init =
    ( (), [] )


subscriptions : State -> Platform.WebService.Subscriptions State
subscriptions _ =
    { httpRequest = updateForHttpRequestEvent
    , posixTimeIsPast = Nothing
    }


updateForHttpRequestEvent :
    Platform.WebService.HttpRequestEventStruct
    -> State
    -> ( State, Platform.WebService.Commands State )
updateForHttpRequestEvent httpRequestEvent state =
    let
        httpResponseBody : Bytes.Bytes
        httpResponseBody =
            "Hello, World!"
                |> Bytes.Encode.string
                |> Bytes.Encode.encode

        httpResponse : Platform.WebService.HttpResponse
        httpResponse =
            { statusCode = 200
            , body = Just httpResponseBody
            , headersToAdd = []
            }

        httpResponseCommand : Platform.WebService.RespondToHttpRequestStruct
        httpResponseCommand =
            { httpRequestId = httpRequestEvent.httpRequestId
            , response = httpResponse
            }
    in
    ( state
    , [ Platform.WebService.RespondToHttpRequest httpResponseCommand
      ]
    )

```

The example above shows a minimal web service implementation that only handles HTTP requests, without using other interfaces.

In the web service platform, we use the following event type for the arrival of an HTTP request:

```Elm

type alias HttpRequestEventStruct =
    { httpRequestId : String
    , posixTimeMilli : Int
    , requestContext : HttpRequestContext
    , request : HttpRequestProperties
    }


type alias HttpRequestContext =
    { clientAddress : Maybe String
    }


type alias HttpRequestProperties =
    { method : String
    , uri : String
    , body : Maybe Bytes.Bytes
    , headers : List HttpHeader
    }


type alias HttpHeader =
    { name : String
    , values : List String
    }

```

To respond to an HTTP request, we hand the runtime a command with this type:

```Elm

type alias RespondToHttpRequestStruct =
    { httpRequestId : String
    , response : HttpResponse
    }


type alias HttpResponse =
    { statusCode : Int
    , body : Maybe Bytes.Bytes
    , headersToAdd : List HttpHeader
    }

```

When we use long-polling or call a third-party service, the data we need to compose may not be available at the time we receive a client's HTTP request. In this case, we store the `httpRequestId` in the Elm application state until the necessary data for the HTTP response is available.

## Sending outgoing HTTP requests

Use the extended [`Platform.WebService` module](../implement/example-apps/paddle-pricing-preview/src/Platform/WebService.elm) to return a `SendHttpRequest` command. Its `request` function takes an `Environment` and returns an HTTP method, an absolute HTTP(S) URI, headers, and an optional byte body. Its `onResponse` callback receives `Result String OutgoingHttpResponse` and the current app state, and can return more commands. Capture the incoming `httpRequestId` in the callback if you need to respond to that client.

An HTTP response, including a redirect or an error status such as `429`, is `Ok` and contains the status, headers, and a `Maybe Bytes` body. The body is `Nothing` when HTTP forbids response content (for example, for `HEAD`, `204`, `205`, or `304`), and `Just` even when allowed content has zero bytes. Pine does not expose upgraded connections or CONNECT tunnels. Invalid requests, missing environment variables, transport failures, timeouts, and responses above the 16 MiB buffer limit return `Err`. Requests time out after 30 seconds; Pine does not automatically follow redirects or store cookies. The runtime sets message framing (`Content-Length` or `Transfer-Encoding`).

List required variable names in `WebServiceConfig.httpRequestEnvironmentVariables`, or use `[]` if none are needed. At send time Pine reads only those variables and supplies them to the request builder as `environment.environmentVariables`. The builder can transform the values or use them in headers or the body. If a variable is missing or empty, `onResponse` receives `Err` without sending a request.

Pine does not pass the builder's environment or constructed request to `onResponse` or record them in the process log. Deploy only trusted app code, use HTTPS and trusted destinations for credentials, and keep credentials out of URLs. If a callback changes persistent app state, its input (including any data the upstream echoed in its response) can be stored in the process log.

Pine recognizes the new command by its tag. The environment field is optional to the runtime, so existing apps can keep their original module and need no configuration changes. Outgoing requests are external side effects, not database transactions: do not assume exactly-once execution, and avoid placing billing mutations in startup commands, which can run when the app restarts.

See [the Paddle sandbox pricing-preview example](../implement/example-apps/paddle-pricing-preview) for an authenticated JSON `POST`.

To learn about web-service-specific configuration, deployments, and migrations, see the guide at [how-to-configure-and-deploy-an-elm-backend-app.md](./how-to-configure-and-deploy-an-elm-backend-app.md)

