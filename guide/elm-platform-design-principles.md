# Elm Platform Design Principles

The design of platform APIs follows the goal of making application development simpler, by delegating work to the machine.

To achieve this, we build on the strengths of Elm, guarantees about effects and type-safety.

## Elm Code Expresses Application Policy

Example:

```Elm
paddlePricingRequest : Maybe Bytes.Bytes -> Environment -> HttpRequestProperties
paddlePricingRequest body environment =
    let
        authorizationHeaders =
            environment.environmentVariables
                |> List.filterMap
                    (\( name, value ) ->
                        if name == "PADDLE_API_KEY" then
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
```

From the list of `environmentVariables`, this program only observes items with the `"PADDLE_API_KEY"` key.
It cannot observe any other of the list items.
Since the compiler can prove this, do not introduce redundant declarations of observed sets.
Instead, the tooling assists, by showing which items are observed by an application.

Security policies must not be mixed with application code, but are configured independently.
The implementation of a security policy limiting use of the `environmentVariables` items is not coupled to a deployment or its application code:

+ It might filter the environment variables.
+ It might reject an app deployment when it cannot prove the application never reads outside the allowed set.

## Preserve Meaningful Distinctions at External Boundaries

Model what the protocol means, not just what the host library returns. A byte buffer alone cannot distinguish a response that has no HTTP content from a response with zero bytes of content. Likewise, receiving a non-2xx HTTP response is not the same as failing to obtain a response.

These distinctions belong in the platform contract because the app uses them to decide what to do next. Avoid extra distinctions that are just artifacts of the runtime implementation.

## Examples

### Different Values for Sending and Previewing

The live builder can turn a sandbox API key into an `Authorization` header. The admin preview supplies `<redacted>` as the value of each environment variable, so a builder that prepends `Bearer ` produces `Bearer <redacted>`. The preview is a description of the request, not a copy of what was sent.

