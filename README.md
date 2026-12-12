# figment

Layered configuration for Haskell, after Rust's
[`figment`](https://docs.rs/figment): combine files (JSON, TOML, YAML),
environment variables, command-line arguments and Haskell values; select
profiles; decode into your own types. Every value remembers where it came
from, so when something is wrong you get **every** problem at once, each
pointing at the key, the name you would actually type (`APP_PORT`,
`--port`), the file, and the line and column:

```text
4 configuration errors:

error: missing field `name`
  --> key `name`
  = hint: no source sets it; it can be set as `name` in TOML source string, or `APP_NAME` in environment variables (prefix APP_)

error: unknown field `hots`
  --> key `db.hots` in TOML source string at line 4, column 8
  = hint: did you mean `host`?

error: invalid value: found integer 70000, expected an integer in the range 0..65535
  --> key `db.port` in TOML source string at line 3, column 8

error: unknown variant `verbose`, expected one of `Debug`, `Info`
  --> key `level` (`APP_LEVEL`) in environment variables (prefix APP_)
```

(That exact output is pinned by a golden test.)

## Quick start

<!-- snippet: quickstart -->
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

data Config = Config
    { name :: Text
    , port :: Int
    , debug :: Bool
    }
    deriving stock (Show, Generic)
    deriving anyclass (F.FromConfig)

figment :: F.Figment
figment =
    F.new
        & F.merge (F.defaults (Aeson.object ["port" .= (8080 :: Int), "debug" .= False]))
        & F.merge (F.file F.toml "App.toml") -- optional; searched for upwards
        & F.merge (F.prefixed "APP_") -- APP_PORT=9000, APP_DEBUG=true

main :: IO ()
main = F.loadExtractOrThrow @Config figment >>= print
```

Import `Figment` qualified: it exports `merge`, `join` and `from`. The
README examples are compiled and run by the test suite.

**New to figment?** Start with the [tutorial](https://github.com/Bombay-Boyz/Figment/blob/main/docs/tutorial.md): a file, then
environment variables and flags on top of it, profiles, secrets, error
messages you can act on, tests, live reload and a generated settings
reference, building one small service. The [cookbook](https://github.com/Bombay-Boyz/Figment/blob/main/docs/cookbook.md) has
complete setups for Kubernetes, Docker, systemd, libraries, Dhall and your own
file format, and [troubleshooting](https://github.com/Bombay-Boyz/Figment/blob/main/docs/troubleshooting.md) explains the
errors people meet first. Every Haskell block in these documents is copied
from code that the test suite compiles and runs.

[`Figment.Tutorial`](https://hackage.haskell.org/package/figment/docs/Figment-Tutorial.html)
on Hackage goes deeper: decoding, provenance, partial configurations, custom
providers, a cheat sheet for Rust figment users and a guide for upgrading from
0.1.

## Concepts

**Providers** produce configuration, one dictionary per **profile**. A
**`Figment`** is a pure description: an ordered list of providers, each
combined with one of four strategies (the same as Rust figment):

| strategy  | on a conflicting key | arrays      |
|-----------|----------------------|-------------|
| `merge`   | incoming value wins  | replaced    |
| `join`    | existing value wins  | kept        |
| `admerge` | incoming value wins  | concatenated|
| `adjoin`  | existing value wins  | concatenated|

Dictionaries always merge key by key. Building a figment does no IO.
`load` runs every provider, collects **every** failure (an unreadable
file and a syntax error elsewhere are reported together), and combines
the results. `Figment` is a lawful `Monoid`, so a library can publish its
defaults as a `Figment` and an application can append overrides with
`<>`. (The value-level merge is *not* associative, so values have no
`Semigroup`; the laws are property-tested.)

**Profiles.** On extraction, the `Default` profile is merged with the
selected profile, and the `Global` profile is merged over both. Select
with `F.select "prod"`, or read the choice from the environment with
`F.profileFromEnv "APP_PROFILE" F.Default`. With `F.nested`, a file's
top-level keys are profiles:

```toml
[default]
workers = 4
[prod]
workers = 32
```

## Providers

| provider | notes |
|---|---|
| `F.file fmt path` | optional; a relative path is searched for in the working directory and its parents. `F.fileExact` does not search; `F.required` makes absence an error; `F.nested` maps top-level keys to profiles |
| `F.fromText fmt text` | configuration held in memory |
| formats `F.json`, `F.toml`, `F.yaml` | each parser enforces depth and size limits *while parsing*, rejects duplicate keys, and (TOML, YAML) records line and column for every value |
| `F.prefixed "APP_"` | environment variables, Rust semantics: no splitting unless `Env.split "__"`; values are typed (`8080`, `true`, `[1, 2]`, `{a = 1}`) while keeping the original text (so a `Text` field gets `007`, not `7`); conflicts are errors; see `Figment.Provider.Env` for `only`, `ignore`, `mapKeys`, `global`, ... |
| `Directory.directory path` | one file per key: Kubernetes `ConfigMap` and `Secret` volumes, Docker and Swarm secrets, systemd credentials. One trailing newline is removed, values are typed like environment variables, sub-directories nest, `Directory.split "__"` nests on a separator in file names, and a symbolic link that leaves the directory is an error, so an untrusted mount cannot be used to read other files. See `Figment.Provider.Directory` |
| `F.cli args` | `--key=value`, `--flag`, `--no-flag`, `--db.port=1`, `--` ends options; see `Figment.Provider.Cli` |
| `F.defaults x`, `F.globals x`, `F.keyed "db.port" x` | any `ToJSON` value; errors point at the Haskell source line |
| a `Figment` | figments nest, keeping the provenance of every inner value |
| your own | implement the `Provider` class, and prove it behaves with the conformance suite (below) |

Format details: TOML dates and times arrive as ISO 8601 strings and
decode straight into `Day`, `LocalTime`, `ZonedTime`, `UTCTime`; `inf`
and `nan` are kept as non-finite numbers. YAML uses the 1.2 core schema
(`no` and `on` stay strings, so there is no "Norway problem"), supports
anchors, aliases and merge keys (`<<`), and charges alias expansion to
the node limit, which defeats "billion laughs". Invalid UTF-8 is an
error, never silently replaced.

## Decoding

`FromConfig` is figment's own decoding class. It reads the value tree
directly, which is how errors know their source and position. Derive it
with `Generic`:

* records are dictionaries; `Maybe` fields are optional;
* enums are strings, matched case-insensitively; unknown variants list
  the valid ones;
* other sum types are externally tagged (`{ Circle = { radius = 1 } }`);
* newtypes unwrap and positional constructors are arrays.

`genericDecoder defaultOptions { fieldLabelModifier = snakeCase,
rejectUnknownFields = True }` changes the key names and reports unknown
keys with suggestions. Hand-written decoders use an **accumulating**
applicative (`field`, `optionalField`, `fieldOr`, `validate`, ...). It
deliberately has no `Monad` instance, so independent errors are never
hidden; `andThen` gives you sequencing when you need it.

Strict by default: a string is not a number. `F.extractLossy` accepts
`"8080"` for numbers and `"yes"` for booleans (Rust's `extract_lossy`).

Durations: `NominalDiffTime` decodes from a number of seconds or from
text such as `"250ms"`, `"30s"`, `"1.5h"` or `"1h30m"` (units `ms s m h d w`;
months and years are refused because they have no fixed length).
Maps keyed by an enumeration decode too: write
`instance FromConfigKey Colour where fromConfigKey = enumKey`.

Magic types: `Tagged a` carries the value's provider, profile, position
and path. `RelativePath` resolves a path written in a file against
*that file's* directory. `ViaAeson a` reuses an existing `FromJSON`
instance, and aeson's error path is translated so it still points at
the right key and line.

Queries on a loaded configuration: `findValue`, `contains`,
`findMetadata`, `extractAt` (Rust: `extract_inner`), `focus`,
`reselect`.

## Partial configurations: no missing field, by construction

Write the record once, parameterised by a functor:

<!-- snippet: partial -->
```haskell
data ServerF f = Server
    { host :: F.Field f Text
    , listen :: F.Field f Int
    , workers :: F.Field f Int
    }
    deriving stock (Generic)

instance F.Partial ServerF

type Server = ServerF F.Identity -- ordinary fields: host :: Text

serverDefaults :: ServerF Maybe
serverDefaults = (F.emptyPartial @ServerF){listen = Just 8080, workers = Just 4}

-- given a loaded configuration `loaded :: F.Loaded`, every missing field
-- is reported at once, each with the env var, CLI flag, or file key
-- that would have set it:
--
--   F.extractPartial serverDefaults loaded :: Either F.ConfigErrors Server
```

`F.extractTotal` takes *total* defaults (`ServerF Identity`). Its type
guarantees that a missing-field error cannot happen; only type errors in
the values that are present remain. Nested partial records are
supported, and `overlay`, `complete` and `total` are available for your
own layering.

## Safety

* **Limits** (`F.defaultLimits`: depth 64, 100 000 values, 8 MiB per
  source; override with `F.withLimits` and `F.withMaxBytes`) are enforced
  inside the JSON and YAML parsers and on structured environment and
  command-line values, so a hostile `[[[[...` megabyte is rejected at
  depth 65 without being built. TOML is the exception: its parser builds
  the whole document before figment sees a value, so TOML is guarded by a
  linear pre-scan (bracket depth and a token count) and the size limit
  rather than a per-value budget. Lower `maxBytes` if you read TOML you do
  not trust.
* **Secrets**: wrap a field in `F.Secret` (`password :: Secret Text`) and a
  decode failure never quotes the value; `show` prints
  `Secret <redacted>`. Other fields' errors do quote the offending value
  (truncated), so do not decode a password into an `Int`.
* **Reports are escaped**: control, bidirectional and zero-width characters
  in keys, file names, messages and hints are rendered as `\u{...}`, so a
  hostile name cannot forge extra lines in an error report.
* No exception escapes `load`: I/O and parse failures are errors, and a
  synchronous exception thrown by a third-party provider becomes an
  `IoError` (asynchronous exceptions are re-thrown, as they must be).
* `ConfigErrors` is an `Exception` whose `displayException` is the
  rendered report.

## Reloading and explaining configuration

`Figment.Runtime` keeps the last good configuration while a program runs.
`reload` re-reads every provider; if the new data is invalid the old value
stays in force and the errors are returned. Figment does not watch files:
call `reload` on a signal, timer or file-system event. The `figment` and `Config` below are the quick start\'s.

<!-- snippet: runtime -->
```haskell
import Figment.Runtime


rt <- either throwIO pure =<< startRuntime figment (F.extract @Config)
cfg <- snapshotValue <$> snapshot rt -- never blocks
_ <- reload rt -- Left errs: old config kept
s1 <- awaitChange rt 1 -- blocks until the version exceeds 1
```

`Figment.Report.renderSources` answers "where did this setting come from?"
for every key (provider, native name such as `APP_DB__PORT`, file and
position) without ever printing a value, so it is safe in logs.

## Describing your configuration

`Figment.Schema` derives a description of your configuration from the same
types you decode into, so documentation and editor support cannot drift out
of date.

<!-- snippet: schema -->
```haskell
import Figment.Schema

data Db = Db {url :: Text, poolSize :: Int} deriving stock (Generic)
data App = App {host :: Text, port :: Int, db :: Db} deriving stock (Generic)
instance HasSchema Db
instance HasSchema App

appSchema :: Schema
appSchema =
    either (error . show) id $
        annotate
            [ ("port", doc "TCP port to listen on" <> range 1 65535)
            , ("db.url", doc "Connection string")
            ]
            (schemaFor @App)
```

- `renderMarkdown appSchema` is a settings reference (key, type, required,
  default, description) for your docs.
- `renderJsonSchema appSchema` is a JSON Schema (draft 2020-12). Write it to
  `app.schema.json` and editors will complete and check your config files.
- `checkLoaded appSchema loaded` validates a loaded configuration, including
  the ranges and allowed values a Haskell type cannot express, and reports
  every problem at once with its path.

A path that matches nothing in `annotate` is an error, so a renamed field
cannot leave a stale annotation behind. `withDefaults` fills in defaults
from a defaults-only figment and marks those fields as optional. Secrets
(`Secret a`) and anything containing one never get a default or example in
the output, and their values never appear in validation messages. Pass the
same `Options` to `genericSchema` that you pass to `genericDecoder`.

## Testing your configuration

`Figment.Jail.withJail` runs a test in a fresh temporary working
directory with a snapshot of the environment, restores both afterwards,
and serialises jails process-wide, so jailed tests are safe under a
parallel runner. `Env.fromList` gives an environment provider fixed
variables, with no global state at all.

## Writing your own provider

A provider is a type with a `Provider` instance: `metadata` names it,
`provide` reads it (enforcing the `Limits` it is given) and returns one
dictionary per profile. The rules every built-in source follows (never
throw, answer the same every time, tag every value with its source,
stay within the limits, fail with an error that names the source) are
written down once, as a test suite you can point at your own provider.
It lives in the public sub-library `figment:conformance`:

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

The example tests a format that reads `key=value` lines; the
[cookbook](https://github.com/Bombay-Boyz/Figment/blob/main/docs/cookbook.md#your-own-file-format) has all of it.

A provider that needs fixtures (a directory of files, a local server)
supplies them with `Setup` instead of `plain`. Figment's own providers
run through the same suite; it found, among other things, that
environment variables and command-line arguments checked each value
against `maxNodes` and `maxDepth` but never the whole.

## Ecosystem

Packages that connect Figment to other libraries live in this repository
and are versioned separately, so the core library keeps its small
dependency footprint.

| package | what it does |
| --- | --- |
| [`figment-wai`](https://github.com/Bombay-Boyz/Figment/tree/main/figment-wai) | `/status`, `/sources`, `/errors`, `/schema`, `/schema.md` and `POST /reload` for a running service, as a plain WAI `Application`: use it with Warp, as a Servant `Raw` endpoint, or with any WAI framework. Only `status` is on by default, every request goes through your authorisation hook, and values are never served. |
| [`figment-dhall`](https://github.com/Bombay-Boyz/Figment/tree/main/figment-dhall) | Dhall as a configuration format: `F.file Dhall.dhall "config.dhall"`. Imports are refused, so evaluating a file cannot read other files, the environment or the network; evaluation is time-limited and every Figment limit applies. |
| [`examples/`](https://github.com/Bombay-Boyz/Figment/tree/main/examples) | a complete Warp service and the same service as a Servant API: TOML plus environment variables, a `Secret`, reload on `SIGHUP`, introspection behind a bearer token. Built, tested and run against real HTTP requests in CI. |

They are built with their own project file:
`cabal build all --project-file=cabal.ecosystem.project`.

## Compared with Rust figment

Feature parity: providers, the four strategies, profiles (default,
global, nested, selection), metadata with interpolated key names and the
code location where each provider was added, `Tagged`, `RelativePath`,
lossy extraction, `extract_inner`/`focus`/`find_value`/`contains`, a
test jail, and figments as providers.

Beyond it:

* all errors are reported at once, not one per run;
* TOML and YAML errors and values carry line and column;
* missing-field hints list the exact env var, flag and key to set;
* unknown fields come with "did you mean" suggestions;
* `extractTotal` guarantees, through its type, that no field is missing;
* resource limits are enforced inside the parsers, YAML alias bombs are
  defeated, and the YAML 1.2 core schema avoids the Norway problem;
* conflicting env vars or flags are errors, never silently resolved;
* the builder is a lawful monoid with property-tested laws.

## Building

```bash
cabal build all
cabal test
bash scripts/check-compile-fail.sh   # the compile-time guarantees
cabal bench
```

Supported compilers: GHC 9.10 and 9.12, tested in CI on Linux, macOS and
Windows. GHC 9.14 is tried in CI as an experimental job; it will be
supported once the dependencies (notably `scientific`) allow it.

Version 0.2.0.0 was a breaking redesign of 0.1; 0.3.0.0 is a hardening release (see the changelog). The
source distribution also contains the design record: `ADRs/` (decisions
016 onwards apply to 0.2) and `docs/audit-remediation.md` (each problem
found in 0.1, how it was fixed, and the test that pins it).

License: BSD-3-Clause.
