# Changelog

## 0.3.1.0 — 2026-12-12

Driven by an independent audit of 0.3.0.0 and by measuring the TOML parser.
New modules make this a minor version under the PVP.

### Added
- `Figment.Runtime`: reloadable configuration. `startRuntime`, `snapshot`,
  `reload`, `lastReloadError`, `awaitChange`. A failed reload keeps the last
  good configuration; the version only advances when the data changed.
- `Figment.Report`: `sources` and `renderSources` list every key with its
  provider, native name (such as `APP_DB__PORT`), file and position, and
  never a value, so the output is safe to log.
- `FromConfig NominalDiffTime`: a number of seconds, or text such as `30s`,
  `250ms`, `1.5h`, `1h30m`; `parseDuration` is exported.
- `enumKey`: a `FromConfigKey` for enumerations, so `Map Colour a` decodes.
- Stress, fuzz and differential tests (`Figment.Test.Stress`): hostile text in
  every format never throws, hangs or exceeds the limits; JSON is compared
  with aeson, YAML with JSON, TOML with a reference writer; paths and
  durations are property-tested. A nightly `fuzz.yml` workflow runs them
  with 200 000 cases per property.
- `Figment.Schema`: a schema derived from your types (`HasSchema`,
  `schemaFor`), annotated by path (`annotate`, `doc`, `range`, `allowed`),
  with defaults (`withDefaults`), validation (`checkSchema`, `checkLoaded`)
  and output as a Markdown settings reference (`renderMarkdown`) and a JSON
  Schema, draft 2020-12 (`renderJsonSchema`). Checked against the decoder on
  20 000 generated documents and against Python's `jsonschema` on 4 000
  valid and damaged ones.
- `Figment.Provider.Directory`: a directory of files, one file per key, for
  Kubernetes `ConfigMap` and `Secret` volumes (including the
  `key -> ..data/key` layout), Docker secrets and systemd credentials.
  Symbolic links that leave the directory, link cycles and named pipes are
  reported rather than followed; size, file count and nesting are bounded
  by the limits.
- `Figment.Provider.Conformance`, in the new public sub-library
  `figment:conformance`: the behaviour every provider must have, as a tasty
  suite for authors of their own providers. All built-in providers run
  through it.
- Ecosystem packages, in this repository and built with
  `cabal.ecosystem.project`: `figment-wai` (configuration introspection and
  reload over HTTP for Warp, Servant and any WAI framework), `figment-dhall`
  (Dhall as a format, with imports refused), and two complete, tested
  examples (Warp, Servant). A new workflow, `ecosystem.yml`, builds them on
  GHC 9.10 and 9.12 with warnings as errors and runs each example against
  real HTTP requests (`scripts/smoke-examples.sh`).
- Documentation that cannot drift from the code: a tutorial, a cookbook and
  a troubleshooting guide under `docs/`. Every Haskell block in them (and in
  the README) is copied from a module under `test/Docs` that the test suite
  compiles and runs, and the sample outputs (the error report, the
  provenance listing, the settings reference) are files that the suite
  compares with what the code prints. `python3 scripts/sync-docs.py` copies
  code into the documents and `cabal test` fails if they differ. Doing this
  found and fixed an error in the README's reload example.

### Fixed
- Environment variables, command-line arguments and files now enforce
  `maxNodes` and `maxDepth` on the whole source, not only on each value:
  1 000 small variables, or a key `a.b.c...` a hundred segments deep, were
  accepted whatever the limits. Found by the conformance suite.
- A named pipe (FIFO) passed to `file` is refused with an error instead of
  blocking start-up until a writer appears (POSIX; new dependency `unix`).
- 22 hlint findings in the library; the hlint, format and OS-matrix CI jobs
  are now blocking.
- Merging two arrays with `Adjoin` or `Admerge` now keeps the container's
  provenance according to the merge order, as dictionaries do.
- Structured environment and command-line values are rejected by a linear
  token pre-scan against `maxNodes` before they are built.
- `parsePath (renderPath p)` round-trips paths containing negative indexes.
- `Figment.Jail` refuses a path that leaves the jail through a symbolic link.

### Changed (behaviour)
- Default limits are lower: `maxNodes` 100 000 (was 1 000 000) and
  `maxBytes` 8 MiB (was 32 MiB). Measured with toml-parser 2.0.2.0, a TOML
  document costs about 900 bytes per key, so the old defaults let a single
  32 MiB file reach gigabytes of memory. Raise them with `withLimits` and
  `withMaxBytes` if you really load larger files.
- The TOML structural-token budget is `3 * maxNodes` (was `5 *`).
  Worst-case documents that pass the guard now peak at about 260 MiB of
  heap (measured), against 2.2 to 2.5 GiB before.

## 0.3.0.0 — 2026-11-28

Hardening release. It follows 0.2.0.0 and contains everything merged after
the `v0.2.0.0` tag. It is a major version under the PVP because the public
`ErrorKind` type gained a constructor (`TooManyBytes`), which breaks
exhaustive pattern matches in user code.

### Hardening (source)

- Error rendering now escapes control, bidirectional and zero-width characters
  in every message, hint and type description, not just keys and file names.
- A leading byte-order mark is ignored in JSON and TOML input.
- TOML: the linear pre-scan also counts structural tokens and rejects a
  document with more than `5 * maxNodes` of them as `TooManyNodes`, before
  toml-parser builds its whole syntax tree.

### Fixed (Windows)

- `Figment.Jail`: a rooted path such as `/x` (not "absolute" on Windows, but
  one that makes `</>` discard the jail directory) is now refused.

### Added
- `Secret a`: a wrapper whose decode errors never quote the value and whose
  `Show` prints `Secret <redacted>`. Use it for passwords and tokens.
- `FromConfigKey` instances for `Int` and `Integer`, so `Map Int a` decodes.
- Environment and CLI values: structured values obey `maxBytes` and
  `maxNodes`; duplicate keys in an inline table are reported; `\uXXXX`
  escapes decode and unknown escapes are no longer silently dropped.
- Date-time decoders accept a space between date and time (RFC 3339).
- The CLI provider names options as mapped by a custom `keyMap`.
- `base` upper bound widened to `< 4.23` (GHC 9.14). Dependencies may not
  support GHC 9.14 yet; it is tested in CI as an experimental job only.
- `TooManyBytes` error kind and a per-source size limit: `maxBytes`,
  `withMaxBytes`, `defaultMaxBytes` (32 MiB by default). Files larger than
  the limit are never opened for reading; other sources are checked before
  parsing.
- A linear pre-scan that rejects deeply bracketed TOML before the parser
  builds it.
- Error text escaping: control characters, line and paragraph separators
  and bidirectional overrides in keys, file names and messages can no
  longer forge report lines; reports show at most 100 errors.
- Handle guards in `Figment.Jail`: nested jails, use after the jail ends
  and paths that escape the jail are errors instead of hangs or silent
  misbehaviour.
- `SECURITY.md`, `CONTRIBUTING.md`, issue and pull request templates,
  `.hlint.yaml`, and ADR 026 (the `unsafePerformIO` in `Figment.Jail`).

### Changed
- `load` now evaluates each provider's result inside its exception
  handler, so an exception hidden in a lazily built value becomes an
  `IoError` instead of escaping later.
- A YAML mapping may contain at most one merge key (`<<`); a second is a
  `DuplicateKey` error.
- YAML parsing gives up as soon as the event stream exceeds the node or
  depth limit instead of buffering all of it.
- Unreadable locations during the upward search for a file are reported
  instead of being treated as an absent file.
- Suggestions for unknown fields are computed with bounded work.
- `ENGINEERING_STANDARD.md` is no longer shipped in the source
  distribution (it remains in the repository).

## 0.2.0.0 — 2026-10-22

A breaking redesign, following a forensic audit of 0.1
(`docs/audit-remediation.md` maps every finding to its fix and test).

### Fixed
- Environment and CLI providers dropped every value (`APP_HOST=x` became
  `{host: {}}`).
- Decode errors reported the alphabetically first key instead of the
  failing one.
- The compile-time "provider check" was disconnected from the layers it
  claimed to check.
- Missing JSON/YAML files threw `IOException`; TOML caught asynchronous
  exceptions.
- TOML dates became `null`, `inf`/`nan` became garbage numbers, invalid
  UTF-8 was silently replaced; duplicate YAML keys and env conflicts
  were resolved silently.
- The depth limit ran after parsing, so it never protected the parsers.
- The README example did not compile.

### Added
- `Figment.Tutorial`: a sixteen-section guided tour whose snippets are
  compiled and run by the test suite.
- Profiles (`Default`, `Global`, custom; `select`; nested files; profile
  hints) with Rust figment's semantics.
- A native, accumulating decoder (`FromConfig`, generic deriving with
  options, combinators): every error is reported at once with path,
  source, line/column, profile and the provider-native key name.
- Higher-kinded partial configurations (`Field`, `Partial`,
  `extractPartial`, `extractTotal`).
- `Tagged`, `RelativePath`, `ViaAeson`; `extractLossy`, `extractAt`,
  `findValue`, `contains`, `findMetadata`, `focus`, `reselect`.
- Providers: `fromText`, `file` (optional, searched upward), `fileExact`,
  `required`, `nested`; Rust-compatible `Env` with options; revised
  `Cli`; `Serialized` (`defaults`, `globals`, `keyed`); figments as
  providers.
- Metadata: structured source, the call site where each provider was
  added, and a key-name interpolater.
- Parser limits (`Limits`: depth and node count) enforced inside every
  parser; YAML alias-bomb protection.
- `Figment.Jail` for configuration tests.
- `Exception` instance and a human-readable renderer for `ConfigErrors`.

### Removed
- `composeChecked`, `composeUnchecked`, `Figment.Check`, `RawJSON`,
  `mkTagged`, `ProvMap`/`runExtractProv` (superseded), `SourceId`,
  `Depth` (now `Limits`), Safe Haskell pragmas, the `yaml` dependency.

### Changed
- `base >= 4.20` (GHC 9.10 and 9.12, as tested).

## 0.1.0.0
Initial pre-release.
