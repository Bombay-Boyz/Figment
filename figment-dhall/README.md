# figment-dhall

[Dhall](https://dhall-lang.org) as a Figment configuration format: typed,
total, programmable (functions, `let`, imports of your own helpers resolved
before Figment sees the file).

```haskell
import qualified Figment as F
import qualified Figment.Dhall as Dhall

fig = F.new
  & F.merge (F.required (F.file Dhall.dhall "config.dhall"))
  & F.merge (F.prefixed "APP_")
```

```dhall
let base = 8000
in  { port = base + 80
    , host = "localhost"
    , tls = None Text
    , mode = < Dev | Prod >.Dev
    }
```

`Dhall.dhall` is an ordinary `Figment.Format`, so it works with `file`,
`fileExact`, `fromText`, `required` and `nested`, with parent-directory
search, size limits and named-pipe protection.

| Dhall | configuration |
| --- | --- |
| record, list | dictionary, array |
| `Natural`, `Integer`, `Double` | number (a non-finite `Double` is an error) |
| `Bool`, `Text` | boolean, string (interpolation is evaluated) |
| `Some x`, `None T` | `x`, null |
| union constructor `T.A`, `T.B 3` | `"A"`, `3` (as `dhall-to-json` does it) |
| a function, a type | error: not data |

## Safety

* **Imports are refused**: local, environment, remote and `missing`. A
  configuration therefore cannot read other files, look at the environment
  or reach the network. To use shared Dhall code, flatten the file first
  with `dhall resolve`, or inline it.
* Evaluation has a time limit (`dhallWithTimeout`, default 10 s). Dhall
  always terminates but can take very long to normalise a hostile
  expression. For Dhall you do not trust, also run with `+RTS -M`.
* The result is read by Figment's own JSON reader, so `maxDepth`,
  `maxNodes` and `maxBytes` apply.
* Errors give Dhall's one-line summary and the position, never the source
  text, because a configuration may contain secrets. Run the `dhall` tool on
  the same file for the full explanation.

## Why not `dhall-json`?

It does not build against the `bytestring`, `aeson` and `text` that ship with
GHC 9.10 and 9.12. This package depends on `dhall` alone and does the
conversion itself.

## Compatibility

GHC 9.10 and 9.12; `dhall` 1.41 to 1.42.
