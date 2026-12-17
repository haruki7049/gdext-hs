# gdext-hs

Haskell bindings to GDExtension.

## Supported versions

Every combination of the GHC and Godot versions below was built and tested
(`cabal test gdext-tests`, which builds `gdext` and `gdext-codegen`) on x86_64
Linux. The GHC versions are the ones which the `nixpkgs` of the flake provides
(GHC 9.2 and older are not available there, so they were not tested). The
examples were not tested. The development shell uses GHC 9.12 and Godot 4.5.

| GHC \\ Godot | 4.3 | 4.4.1 | 4.5.1 | 4.6.3 | 4.7.2 |
| --- | --- | --- | --- | --- | --- |
| 9.4.8 | ❌ B | ❌ B | ❌ A | ❌ A | ❌ A |
| 9.6.7 | ❌ B | ❌ B | ✅ | ✅ | ✅ |
| 9.8.4 | ❌ B | ❌ B | ✅ | ✅ | ✅ |
| 9.10.3 | ❌ B | ❌ B | ✅ | ✅ | ✅ |
| 9.12.4 | ❌ B | ❌ B | ✅ | ✅ | ✅ |
| 9.14.1 | ❌ B | ❌ B | ✅ | ✅ | ✅ |

Reasons of the failures:

- **A**: `Godot.Task` imports `PromptTag#` and the other primitive operations
  of delimited continuations from `GHC.Exts`, which GHC 9.4 does not export.
- **B**: The API dump of Godot 4.3 and 4.4.1 has no `precision` key in its
  header, which the code generator requires (Godot 4.5 added it).

## Packages

| Package | Description |
| --- | --- |
| [`packages/gdext`](packages/gdext/README.md) | The library: bindings to the engine, registration of classes, loading of the extension |
| `packages/gdext-codegen` | The generator of the bindings, run by the build of `gdext` |
| `packages/gdext-tests` | Tests of `gdext` |
| [`packages/example-echo-hello`](packages/example-echo-hello/README.md) | A node which says hello and echoes; the one to start from |
| [`packages/example-tetris`](packages/example-tetris/README.md) | Tetris as a node |
| [`packages/example-vr-sandbox`](packages/example-vr-sandbox/README.md) | A sandbox for VR with OpenXR |
| `packages/smoketest-signal-arguments` | A smoke test, run by `nix flake check`: Haskell functions connected to the signals of an extension class get arguments which the engine converts |
| `packages/smoketest-unicode-names` | A smoke test, run by `nix flake check`: an extension class whose method, property, signal and argument are named in Japanese |
| `packages/smoketest-inheritance` | A smoke test, run by `nix flake check`: extension classes which are derived from other extension classes |
| `packages/smoketest-script-callables` | A smoke test, run by `nix flake check`: an extension class which drops and keeps lambdas of GDScript, and the engine shutting down cleanly afterwards |
| `packages/smoketest-held-objects` | A smoke test, run by `nix flake check`: the engine shuts down while Haskell holds objects of the extension |
| `packages/smoketest-early-init` | A smoke test, run by `nix flake check`: an extension which runs code when the engine initializes the servers level, before the scene level |
| `packages/smoketest-rts-args` | A smoke test, run by `nix flake check`: an extension whose RTS arguments come from its build and from `GHCRTS` |
| `packages/smoketest-rts-default` | A smoke test, run by `nix flake check`: an extension which says nothing about its RTS arguments, and so gets the default `-N` |
| `packages/smoketest-profiling` | A smoke test, run by `nix flake check` on a build for profiling: an extension which asks the runtime system for a cost-centre profile with `-p` |

## Getting started

Enter the development shell with `nix develop` (or direnv) at the root of the
repository. It provides Godot 4.5 and the other tools of the project.

Without the development shell, use Cabal 3.14 or later (below 3.19): `gdext`
uses `build-type: Hooks`, whose setup depends on `Cabal` and
`Cabal-hooks` in that range. The test suites of `gdext-tests`, `example-tetris`
and `example-vr-sandbox` find their specs with `hspec-discover`, which GHC runs
as a program, so put the `hspec-discover` executable in `PATH` (for example with
`cabal install --ignore-project hspec-discover`). The development shell already
provides it.

```sh
# Build everything
cabal build all

# Run all the tests
cabal test all

# Run all the checks of the flake, which build the examples and run smoke tests
nix flake check
```

To write an extension of your own, read the README of
[`gdext`](packages/gdext/README.md) and copy
[`example-echo-hello`](packages/example-echo-hello/README.md).

## License

MIT, see [LICENSE](LICENSE).
