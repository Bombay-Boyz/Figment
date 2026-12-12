# figment-wai

Look inside a running service's configuration over HTTP. One plain WAI
`Application`, so it works with Warp, Servant (as a `Raw` endpoint) and any
other WAI framework.

```haskell
rt <- either (die . Text.unpack . renderErrors) pure =<< startRuntime fig extract

let endpoints = exposeSources . exposeErrors . allowReload . exposeSchema (schemaFor @Config)
              . authorise bearerToken
              $ statusOnly

Warp.run 8080 (mountAt ["_figment"] endpoints rt myApp)
```

| request | answers |
| --- | --- |
| `GET /_figment/status` | `{"version":3,"healthy":true}`. Always on. |
| `GET /_figment/sources` | where every key came from (provider, file, position, `APP_DB__PORT`): never the values |
| `GET /_figment/errors` | the last failed reload, if any |
| `GET /_figment/schema` | JSON Schema, draft 2020-12 (`application/schema+json`) |
| `GET /_figment/schema.md` | a Markdown settings reference |
| `POST /_figment/reload` | run the providers again: `200 {"version", "changed"}`, or `422` and the previous configuration stays in force |

## Safe by default

* Only `status` is on until you switch the others on. `sources`, `errors` and
  `schema` describe your deployment; `reload` changes it.
* Every request goes through your `authorise` hook before anything is
  served. A request for an endpoint that does not exist is `404` before the
  hook runs (nothing leaks about what is switched on); a wrong method is
  `405` with an `Allow` header; a denial is `403`.
* Values are never served: not by `sources`, not by the schema (secrets, and
  anything containing them, are withheld from defaults and examples there
  too). The tests look for a planted secret in every response.
* Put the endpoints on an internal port or behind the hook. Never on the
  open internet.

## Servant

```haskell
type API = "hello" :> Get '[PlainText] Text
      :<|> "_figment" :> Raw

server rt = hello :<|> Tagged (configApp endpoints rt)
```

Servant strips the segments it consumed, so `configApp` sees `/status`.
Complete, tested versions of both are in
[`examples/`](https://github.com/Bombay-Boyz/Figment/tree/main/examples).

## Testing your own service

`Figment.Wai.Test` calls an `Application` without a socket:

```haskell
r <- get app "/_figment/status"
replyStatus r @?= status200
```

## Compatibility

GHC 9.10 and 9.12; `wai` 3.2; `http-types` 0.12.
