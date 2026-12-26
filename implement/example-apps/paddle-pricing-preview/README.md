# Paddle sandbox pricing preview

This Elm web service sends the body of an incoming `POST` to Paddle Billing's [pricing preview endpoint](https://developer.paddle.com/api-reference/pricing-preview/preview-prices) using `SendHttpRequest`, without a volatile process. It returns Paddle's status and body, or `502` if Pine cannot obtain a response. A preview does not create a transaction or charge a customer.

Set `PADDLE_API_KEY` in the Pine server's environment using a **sandbox** API key with `transaction.read` permission. The Elm request builder receives the value at send time and adds the `Bearer ` prefix. Do not hardcode the key or send it to the example as a client.

From this directory, run the example locally with:

```sh
pine run-server --public-urls=http://127.0.0.1:5000 --admin-urls=http://127.0.0.1:4000 --deploy=.
```

Replace `pri_...` with a price ID from your Paddle sandbox:

```sh
curl -i http://127.0.0.1:5000/ \
  -H 'Content-Type: application/json' \
  -d '{"items":[{"price_id":"pri_...","quantity":1}],"address":{"country_code":"US"}}'
```

Keep this demo local. A production integration should authenticate and constrain callers and decide which upstream data and errors to expose.
