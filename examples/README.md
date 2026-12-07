# Examples

Two small, complete services that use Figment the way a real one would. Both
are built and tested in CI, and a script starts each one and talks to it over
HTTP, so they cannot rot.

| | |
| --- | --- |
| [`warp-example`](warp-example) | TOML file plus `EXAMPLE_*` environment variables, a `Secret`, reload on `SIGHUP`, and the `/_figment` endpoints behind a bearer token |
| [`servant-example`](servant-example) | the same service as a Servant API; `/_figment` is a `Raw` endpoint |

```
cabal run warp-example --project-file=cabal.ecosystem.project -- examples/warp-example/example.toml
curl localhost:8080/hello
curl -H 'Authorization: Bearer change-me' localhost:8080/_figment/sources
curl -H 'Authorization: Bearer change-me' localhost:8080/_figment/schema.md
```

Edit `greeting` in the file, then `kill -HUP` the process (or
`POST /_figment/reload`): the next request sees it. Break the file and the
reload is refused; the service keeps serving the previous configuration and
says why on `/_figment/errors`.

The packages are built with `cabal.ecosystem.project`:

```
cabal build all --project-file=cabal.ecosystem.project
cabal test  all --project-file=cabal.ecosystem.project
bash scripts/smoke-examples.sh
```
