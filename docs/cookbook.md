# Cookbook

Complete setups for common situations. Like the [tutorial](tutorial.md), every
Haskell block here is copied from compiled and tested code
(`test/Docs/Service.hs`, `test/Docs/Extending.hs`).

The blocks assume the imports shown in the tutorial's first step.

## Kubernetes

A `ConfigMap` mounted as a file holds the settings that are the same for
everyone; a `Secret` mounted as a volume holds the ones that are not; and a
few environment variables may override either.

<!-- snippet: cookbook-kubernetes -->
```haskell
kubernetes :: FilePath -> FilePath -> F.Figment
kubernetes configMap secrets =
    F.new
        & F.merge (F.required (F.fileExact F.toml (configMap <> "/config.toml")))
        & F.merge (Directory.directory secrets & Directory.split "__")
        & F.merge (F.prefixed "APP_" & Env.split "__")
```

Mount the `ConfigMap` at `/etc/app` and the `Secret` at `/var/run/secrets/app`
and call `kubernetes "/etc/app" "/var/run/secrets/app"`.

Kubernetes projects a mounted `Secret` as `key -> ..data/key` symbolic links,
and swaps the `..data` link atomically when the secret changes. The directory
provider follows links that stay inside the mounted directory and skips names
that start with a dot, so this layout works as it is. To pick up a rotated
secret without restarting, call `Runtime.reload` on a timer: the old values
stay in force if the new ones are invalid.

## Docker and Swarm secrets

Docker mounts each secret as a file in `/run/secrets`:

<!-- snippet: cookbook-docker -->
```haskell
dockerSecrets :: F.Figment
dockerSecrets = F.from (Directory.directory "/run/secrets")
```

A directory that does not exist contributes nothing, so the same program runs
outside a container. Use `Directory.required` where its absence should be an
error.

## systemd credentials

A service started with `LoadCredential=` or `SetCredential=` finds its
credentials in the directory named by `$CREDENTIALS_DIRECTORY`:

<!-- snippet: cookbook-systemd -->
```haskell
systemd :: IO F.Figment
systemd = do
    dir <- lookupEnv "CREDENTIALS_DIRECTORY"
    pure (maybe mempty (F.from . Directory.directory) dir)
```

## A library with its own settings

A library publishes its defaults and environment variables as a `Figment`; the
application appends its own sources with `<>`. `Figment` is a lawful `Monoid`,
so the order of the list is the order of precedence.

<!-- snippet: cookbook-library -->
```haskell
libraryFigment :: F.Figment
libraryFigment =
    F.new
        & F.merge (F.defaults (Aeson.object ["workers" .= (4 :: Int)]))
        & F.merge (F.prefixed "MYLIB_")

applicationFigment :: F.Figment
applicationFigment = libraryFigment <> F.from (F.file F.toml "MyApp.toml")
```

## Your own file format

A format is a function from bytes to a value, and it plugs into everything a
format can do: `F.file`, `F.fileExact`, `F.fromText`, `F.required`, `F.nested`,
the parent-directory search, the size limit and the protection against named
pipes. This one reads lines of `key=value`.

<!-- snippet: format-imports -->
```haskell
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as Text
import Data.Text.Encoding qualified as TE

import Figment
import Figment.Error (configError)
import Figment.Provider.Format (Format (..))
import Figment.Value (stripTags)
```

<!-- snippet: format -->
```haskell
{- | Lines of @key=value@. A value is a number or a boolean when it looks
like one, and text otherwise.
-}
keyValue :: Format
keyValue = Format "key=value" parse
  where
    parse lim bytes = case TE.decodeUtf8' bytes of
        Left _ -> pure (Left (configError (SyntaxError "the source is not valid UTF-8")))
        Right text -> case traverse pair (filter (not . Text.null) (Text.lines text)) of
            Left msg -> pure (Left (configError (SyntaxError msg)))
            -- Hand the result to Figment's own JSON reader, which enforces
            -- every limit; the positions it would record are meaningless here.
            Right kvs -> fmap stripTags <$> formatParse json lim (LBS.toStrict (Aeson.encode (Aeson.object kvs)))

    pair line = case Text.breakOn "=" line of
        (key, rest)
            | not (Text.null key)
            , not (Text.null rest) ->
                Right (Key.fromText (Text.strip key) .= typed (Text.strip (Text.drop 1 rest)))
        _ -> Left "a line has no `key=value`"

    typed value = case Aeson.decodeStrict (TE.encodeUtf8 value) of
        Just n@(Aeson.Number _) -> n
        Just b@(Aeson.Bool _) -> b
        _ -> Aeson.String value
```

The parser builds a JSON document and gives it to figment's own JSON reader.
That is the easy way to honour the limits (`maxDepth`, `maxNodes`,
`maxBytes`), because the reader enforces them for you. It is also how
[`figment-dhall`](../figment-dhall) works. Do not put the source text in your
error messages, because configuration may contain secrets.

### Prove it behaves

Figment ships the rules every source follows (it never throws, answers the
same every time, tags every value with its source, stays within the limits,
and fails with an error that names the source) as a test suite for authors of
formats and providers. It is in the public sub-library `figment:conformance`;
add it to the `build-depends` of your test suite.

<!-- snippet: conformance -->
```haskell
import Figment.Provider.Conformance


tests :: TestTree
tests =
    conformanceTests
        (conformance "key=value")
            { cfValid = [valid "one key" (fromText keyValue "port=1") (Just (Aeson.object ["port" .= (1 :: Int)]))]
            , cfInvalid = [invalid "no equals sign" (fromText keyValue "oops")]
            , cfOversized = [oversized "too many keys" tinyLimits (fromText keyValue hugeInput)]
            }
```

A provider that needs fixtures (a directory of files, a local server) supplies
them with `Setup` instead of `plain`. Figment's own providers run through the
same suite.

## Dhall

[`figment-dhall`](../figment-dhall) reads configuration written in Dhall:
`F.file Dhall.dhall "config.dhall"`. Imports are refused, so evaluating a
file cannot read other files, the environment or the network; to share Dhall
code, flatten the file first with `dhall resolve`.

## A full command-line interface

`F.cli` understands `--key=value`, `--flag`, `--no-flag` and dotted keys, and
deliberately not `--key value`: without knowing which options take values, it
cannot tell that from a flag followed by a positional argument. For a full
command-line interface, parse with `optparse-applicative` and pass the result
in as a source with `F.defaults` or `F.globals`; any value with a `ToJSON`
instance will do.

## Inspect a running service

`figment-wai` serves `GET /status`, `/sources`, `/errors`, `/schema` and
`POST /reload` for Warp, Servant or any WAI framework, with your own
authorisation hook in front of every request and never a value in a
response. See [`examples/`](../examples).
