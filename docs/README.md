# Documentation

| | |
| --- | --- |
| [Tutorial](tutorial.md) | Configure a service step by step: files, environment, flags, profiles, secrets, errors, tests, reload, schema. Start here. |
| [Cookbook](cookbook.md) | Kubernetes, Docker, systemd, libraries, your own format, Dhall. |
| [Troubleshooting](troubleshooting.md) | The errors people meet first, and what to do about them. |
| [Reference](https://hackage.haskell.org/package/figment) | Haddock for every module; `Figment.Tutorial` goes deeper on decoding and providers. |
| [Examples](../examples) | A complete Warp service and the same service as a Servant API. |
| [`audit-remediation.md`](audit-remediation.md) | Each problem found in 0.1, how it was fixed, and the test that pins it. |
| [`../ADRs`](../ADRs) | The design decisions. |

The Haskell in these documents is not typed by hand: it is copied from
modules under `test/Docs`, which the test suite compiles and runs, and the
sample outputs are files under `docs/examples` that the suite compares with
what the code prints. `python3 scripts/sync-docs.py` copies code into the
documents, and `cabal test` fails if a document and its code differ.
