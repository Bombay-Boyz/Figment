# Troubleshooting

Start with the report: it names the key, the source (with line and column)
and, where it can, the exact variable or flag that would set the value.
Everything below is something people have met.

## A setting from the environment is ignored

* **The prefix.** `F.prefixed "APP_"` reads variables that start with `APP_`
  (in any case) and removes the prefix. `PORT` is not read at all.
* **Nesting.** Names do not nest unless you ask: add `Env.split "__"` and write
  `APP_DB__POOL=20` for `db.pool`. Without it, `APP_DB__POOL` sets the single
  key `db__pool`.
* **Two variables that cannot both hold**, such as `APP_DB=x` next to
  `APP_DB__HOST=y`, are reported as an error naming both.
* Which variable would set a key is shown in the "missing field" hint, so
  decode first and read the hint.

## `invalid type: found string "8080", expected an integer`

Decoding is strict: the string `"8080"` is not a number, and a quoted number
in a TOML or JSON file is a string. Remove the quotes. If you must accept
text for numbers and booleans, decode with `F.extractLossy`:

<!-- snippet: trouble-lossy -->
```haskell
lenient :: F.Figment -> IO (Either F.ConfigErrors Settings)
lenient fig = (>>= F.extractLossy) <$> F.load fig
```

Environment variables and flags are typed (`8080` is a number) so they do not
have this problem; `Env.unparsed` turns that off.

## A file is not found, or the wrong one is

`F.file` with a relative path searches the working directory and then each
parent directory, and a missing file contributes nothing, silently. That is
right for an optional `local.toml` and wrong for the one your service cannot
run without. Use `F.required` to make absence an error, and `F.fileExact` to
turn the search off, which is usually what a deployed service wants.

## My override did not win

Later sources win with `F.merge`; `F.join` is the opposite (the existing value
wins, so the new source only fills gaps). List the sources from lowest to
highest precedence. `Report.renderSources` prints which source supplied each
key, which settles the question.

A `null` is an ordinary value: merging a `null` over a key replaces it.

## A misspelt key is accepted

By default unknown keys are ignored, because other things may share the file.
Decode with `F.genericDecoder F.defaultOptions {F.rejectUnknownFields = True}`
to report them, with a suggestion when the key looks like a typo.

## The configuration does not change when I edit the file

Figment does not watch files. Build the configuration with
`Runtime.startRuntime` and call `Runtime.reload` from a signal handler, a timer
or a file-system event. A reload that fails keeps the previous configuration
and returns the errors.

## `Ambiguous occurrence ‘Tagged’` (or `join`)

`Figment` exports names that collide with other libraries: `Tagged` with
Servant's (and `Data.Tagged`'s), `join` with `Control.Monad`'s. Import it
qualified, `import qualified Figment as F`, or give an explicit import list,
`import Figment (extract, renderErrors)`.

## `symbolic link … leaves the directory`

The directory provider refuses links that point outside the directory it was
given, so an untrusted mount cannot be used to read other files. Kubernetes
`..data` links stay inside the directory and are fine. Mount the files you
need, or point the provider at the directory that really holds them.

## A value is `Secret <redacted>`

That is the point of `Secret`: `show` never prints it and a decode failure
never quotes it. Use `F.revealSecret` where the program really needs the
value, and nowhere else.
