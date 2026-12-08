# Tutorial: configuring a service

In this tutorial you give a small service its configuration, one step at a
time: a file, then environment variables and command-line flags on top of
it, profiles for development and production, secrets, error messages you
can act on, tests, live reload, and a generated settings reference.

Everything on this page is compiled and run by figment's test suite: the
code is copied from `test/Docs/Service.hs`, and the files and outputs are
the ones under `docs/examples`. If this page and the code ever disagree,
the build fails.

You need `figment`, `aeson` and `text` in your `build-depends`, and
GHC 9.10 or later. Import figment **qualified**: it exports names such as
`merge`, `join` and `from` that you would not want unqualified.

<!-- snippet: service-imports -->
```haskell
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}


import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Function ((&))
import Data.Text (Text)
import GHC.Generics (Generic)

import Figment qualified as F
import Figment.Provider.Directory qualified as Directory
import Figment.Provider.Env qualified as Env
```

## 1. Describe your settings

Write the configuration as ordinary Haskell types and derive `FromConfig`.
Records are dictionaries, an enumeration is a string (matched without regard
to case), and `Secret` marks a value that must never be printed.

<!-- snippet: service-settings -->
```haskell
data Level = Debug | Info | Warn
    deriving stock (Show, Eq, Generic)
    deriving anyclass (F.FromConfig)

data Database = Database
    { url :: Text
    , pool :: Int
    }
    deriving stock (Show, Generic)
    deriving anyclass (F.FromConfig)

data Settings = Settings
    { host :: Text
    , port :: Int
    , level :: Level
    , db :: Database
    , token :: F.Secret Text
    }
    deriving stock (Show, Generic)
    deriving anyclass (F.FromConfig)
```

## 2. Read a file

<!-- file: docs/examples/service.toml -->
```toml
host = "127.0.0.1"
port = 8080
level = "info"

# Development only. Real deployments set APP_TOKEN or mount a secret.
token = "dev-token"

[db]
url = "postgres://localhost/app"
pool = 10
```

<!-- snippet: service-first -->
```haskell
fromFile :: F.Figment
fromFile = F.from (F.required (F.fileExact F.toml "service.toml"))

loadSettings :: F.Figment -> IO Settings
loadSettings = F.loadExtractOrThrow
```

`F.from` makes a one-source `Figment`, a plain description of where
configuration comes from; building it reads nothing. `F.fileExact` reads the
named file, and `F.required` turns a missing file into an error. Without it a
missing file simply contributes nothing, which is what you want for an
optional `local.toml`, and a relative path given to `F.file` is searched for
in the working directory and then in each parent directory.

`loadExtractOrThrow` reads every source and decodes the result, throwing
`ConfigErrors` (see step 6) if anything is wrong. `F.loadExtract` returns an
`Either` instead.

## 3. Layer environment variables and flags on top

Real services let the environment and the command line override the file.
List the sources in order; **later sources win**.

<!-- snippet: service-layered -->
```haskell
layered :: [Text] -> F.Figment
layered args =
    F.new
        & F.merge (F.defaults (Aeson.object ["port" .= (8080 :: Int), "level" .= ("info" :: Text)]))
        & F.merge (F.required (F.fileExact F.toml "service.toml"))
        & F.merge (F.prefixed "APP_" & Env.split "__")
        & F.merge (F.cli args)
```

The defaults are plain Haskell values (anything with a `ToJSON` instance),
the file overrides them, `APP_*` environment variables override the file, and
`--key=value` flags override everything. With `Env.split "__"`, a double
underscore means nesting: `APP_DB__POOL=20` sets `db.pool`, and
`APP_PORT=9000` sets `port`. On the command line a dot nests
(`--db.pool=20`), `--flag` is true, and `--no-flag` is false. In a real
program pass `F.cliFromProcess` (or `F.cli <$> getArgs`).

Environment values are typed (`9000` is a number, `true` a boolean) but keep
their original text, so a `Text` field set to `007` receives `"007"`, not
`7`.

Two sources that set the same key are combined by a *strategy*. `F.merge`,
used above, lets the incoming value win. `F.join` lets the existing value win,
so the new source only fills gaps; `F.admerge` and `F.adjoin` do the same but
concatenate arrays instead of replacing them. Dictionaries always combine key
by key.

## 4. Profiles: development and production

A profile is a named slice of configuration. With `F.nested`, the top-level
tables of a file are profiles:

<!-- file: docs/examples/profiles.toml -->
```toml
[default]
host = "127.0.0.1"
port = 8080
level = "debug"
token = "dev-token"

[default.db]
url = "postgres://localhost/app"
pool = 5

[production]
host = "0.0.0.0"
port = 80
level = "warn"

[production.db]
pool = 50
```

<!-- snippet: service-profiles -->
```haskell
profiled :: F.Profile -> F.Figment
profiled p =
    F.new
        & F.merge (F.nested (F.required (F.fileExact F.toml "profiles.toml")))
        & F.select p

chooseProfile :: IO F.Profile
chooseProfile = F.profileFromEnv "APP_PROFILE" F.Default
```

Extraction merges the `default` profile with the selected one, so
`production` only has to say what differs: it gets `db.url` from `default`
and its own `pool = 50`. `chooseProfile` lets `APP_PROFILE=production` choose
at run time.

## 5. Secrets

Never put a real secret in a file you commit. Kubernetes `Secret` volumes,
Docker and Swarm secrets and systemd credentials all give a service a
*directory with one file per value*, and figment reads that directly:

<!-- snippet: service-secrets -->
```haskell
withSecrets :: FilePath -> F.Figment -> F.Figment
withSecrets dir fig =
    fig & F.merge (Directory.directory dir & Directory.split "__")
```

A file `secrets/token` becomes the key `token` (one trailing newline is
removed), and with `Directory.split "__"` a file `secrets/db__url` becomes
`db.url`. A symbolic link that leaves the directory is an error, so an
untrusted mount cannot be used to read other files. Because `token` has type
`Secret Text`, `show` prints `Secret <redacted>` and a decode failure never
quotes the value.

See the [cookbook](cookbook.md) for the exact setups.

## 6. When something is wrong

Misconfiguration is the common failure, so figment reports **all** of it at
once, with each problem pointing at its key and its source. Here is a file
with three mistakes:

<!-- file: docs/examples/broken.toml -->
```toml
host = "0.0.0.0"
port = "eighty"
level = "verbose"

[db]
pool = 10
```

<!-- snippet: service-errors -->
```haskell
report :: Text -> IO Text
report toml = do
    loaded <- F.load (F.from (F.fromText F.toml toml)) >>= either (fail . Text.unpack . F.renderErrors) pure
    pure $ case F.extract @Settings loaded of
        Left errs -> F.renderErrors errs
        Right _ -> "no errors"
```

and the report:

<!-- file: docs/examples/errors.txt -->
```text
4 configuration errors:

error: invalid type: found string "eighty", expected an integer
  --> key `port` in TOML source string at line 2, column 8

error: unknown variant `verbose`, expected one of `Debug`, `Info`, `Warn`
  --> key `level` in TOML source string at line 3, column 9

error: missing field `url`
  --> key `db.url`
  = hint: no source sets it; it can be set as `db.url` in TOML source string

error: missing field `token`
  --> key `token`
  = hint: no source sets it; it can be set as `token` in TOML source string
```

The wrong type and the unknown variant name the line and column. The two
missing fields say which key is missing and how it could be set. When a value
came from an environment variable or a flag, the report names the variable
(`APP_PORT`) or the flag (`--port`), because that is what the person fixing
it has to type. Errors are also ordinary values: `F.errorList` gives each
error with its kind, path, source and hints.

## 7. Where did this setting come from?

When a service misbehaves, the first question is which source set which
value. `Figment.Report` answers it without ever printing a value, so the
output is safe to put in a log:

<!-- snippet: service-explain -->
```haskell
explain :: F.Figment -> IO Text
explain fig = do
    loaded <- F.load fig >>= either (fail . Text.unpack . F.renderErrors) pure
    pure (Report.renderSources loaded)
```

With `service.toml` as above, `APP_PORT=9000` and `APP_DB__POOL=20`:

<!-- file: docs/examples/sources.txt -->
```text
db.pool: number from environment variables (prefix APP_) as `APP_DB__POOL`
db.url: string from TOML source string at line 9, column 7
host: string from TOML source string at line 1, column 8
level: string from TOML source string at line 3, column 9
port: number from environment variables (prefix APP_) as `APP_PORT`
token: string from TOML source string at line 6, column 9
```

## 8. Test your configuration

`Jail.withJail` runs a test in a fresh temporary directory with a snapshot of
the environment, and restores both afterwards. Jails are serialised across
the process, so jailed tests are safe under a parallel test runner.

<!-- snippet: service-test -->
```haskell
overridesWork :: Assertion
overridesWork = Jail.withJail $ \j -> do
    _ <- Jail.createFile j "service.toml" "host = \"0.0.0.0\"\ntoken = \"t\"\n[db]\nurl = \"postgres://x/y\"\npool = 5\n"
    Jail.setEnv j "APP_PORT" "9000"
    settings <- F.loadExtractOrThrow (layered ["--level=debug"])
    port settings @?= 9000
    level settings @?= Debug
```

When a test does not need the real environment at all, give the environment
provider fixed variables with `Env.fromList`; there is no global state to
reset:

<!-- snippet: service-test-pure -->
```haskell
pureEnvironment :: Assertion
pureEnvironment = do
    let fig =
            F.from (F.fromText F.toml "port = 1\n")
                & F.merge (Env.fromList [("APP_PORT", "2")] (F.prefixed "APP_"))
    loaded <- F.load fig >>= either (assertFailure . Text.unpack . F.renderErrors) pure
    F.extractAt (F.keyPath "port") loaded @?= Right (2 :: Int)
```

## 9. Change it while it runs

`Figment.Runtime` keeps the last good configuration while the program runs.
`reload` reads every source again; if the new data is invalid the old
configuration stays in force and the errors come back to you. Figment does not
watch files: call `reload` from a signal handler, a timer or a file-system
event.

<!-- snippet: service-reload -->
```haskell
startSettings :: F.Figment -> IO (Runtime.Runtime Settings)
startSettings fig =
    either (fail . Text.unpack . F.renderErrors) pure =<< Runtime.startRuntime fig F.extract

refresh :: Runtime.Runtime Settings -> IO Text
refresh rt = do
    outcome <- Runtime.reload rt
    pure $ case outcome of
        Left errs -> "keeping the previous configuration:\n" <> F.renderErrors errs
        Right version -> "configuration is at version " <> Text.pack (show version)
```

`snapshot` never blocks and never fails, and its version only advances when
the data really changed. `awaitChange` blocks until a newer version exists.
The [Warp example](../examples/warp-example) reloads on `SIGHUP`.

## 10. Describe it

The same types can describe themselves, so the documentation cannot drift
from the code:

<!-- snippet: service-schema -->
```haskell
instance Schema.HasSchema Level
instance Schema.HasSchema Database
instance Schema.HasSchema Settings

settingsSchema :: Schema.Schema
settingsSchema =
    either (error . show) id $
        Schema.annotate
            [ ("port", Schema.doc "TCP port to listen on" <> Schema.range 1 65535)
            , ("db.url", Schema.doc "Database connection string")
            , ("token", Schema.doc "Bearer token for the admin endpoints")
            ]
            (Schema.schemaFor @Settings)
```

`Schema.renderMarkdown settingsSchema` is a settings reference for your
docs:

<!-- file: docs/examples/settings-reference.md -->
```text
| Key | Type | Required | Default | Description |
| --- | --- | --- | --- | --- |
| <code>host</code> | string | yes |  |  |
| <code>port</code> | integer, 1 to 65535 | yes |  | TCP port to listen on |
| <code>level</code> | one of Debug, Info, Warn | yes |  |  |
| <code>db</code> | object | yes |  |  |
| <code>db.url</code> | string | yes |  | Database connection string |
| <code>db.pool</code> | integer | yes |  |  |
| <code>token</code> | string (secret) | yes |  | Bearer token for the admin endpoints |
```

`Schema.renderJsonSchema` writes a JSON Schema (draft 2020-12). Save it as
`service.schema.json` and editors complete and check your config files.
`Schema.checkLoaded` validates a loaded configuration against the ranges and
allowed values that a Haskell type cannot express. A secret never gets a
default or an example in any of this output.

## 11. Serve it

`figment-wai` turns a running configuration into HTTP endpoints for a Warp or
Servant service: its status, where every setting came from, the last failed
reload, the schema, and `POST /reload`, all behind your own authorisation
check. [`examples/`](../examples) has a complete Warp service and the same
service as a Servant API, both built and exercised over real HTTP in CI.

## Where next

* The [cookbook](cookbook.md) has complete setups for Kubernetes, Docker,
  systemd, libraries, Dhall and your own file format.
* [Troubleshooting](troubleshooting.md) explains the errors people meet first.
* `Figment.Tutorial` on Hackage goes deeper on decoding, provenance, partial
  configurations and writing providers, and has a cheat sheet for Rust figment
  users.
