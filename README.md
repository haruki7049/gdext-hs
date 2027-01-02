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
| `packages/smoketest-reload` | A smoke test, run by `nix flake check`: the editor reloads an extension, and keeps the objects of its classes and their properties |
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

## Profiling

An extension can be built for profiling, and then the runtime system writes a
cost-centre profile, `gdextension.prof`, when Godot exits, in the directory of
the project. Ask for it with the RTS
argument `-p` when the extension is built:

```haskell
$(exportExtensionWith defaultExportOptions {rtsArgs = ["-N", "-p"]} "my_extension_entry" 'setup)
```

When the extension is not built for profiling, the runtime exits on `-p` with
the message `the flag -p requires the program to be built with -prof`, and takes
Godot down with it.

The extension is a shared library, so it needs the profiling libraries of the
dynamic way (`p_dyn`) of the extension and of every package it depends on,
except the packages which GHC ships. The only dependency of `gdext` which GHC
does not ship is `unliftio-core`. Build the packages which you profile and
their dependencies this way, and leave the build tools, such as
`gdext-codegen`, alone.

With Nix, the `profiling` project of [`flake.nix`](flake.nix) is the recipe,
and the check `smoke-profiling` runs it: for `unliftio-core` and `gdext`,
`--enable-profiling-shared` with the profiling and shared libraries
(`profilingShared`), and for the extension, the same, together with
`enableExecutableProfiling = true`, which links the profiling runtime system
into it, and a `preFixup` which replaces the directory of the build in its
RPATH with the one of its library.

With Cabal, put this in `cabal.project.local`, with the name of the package of
your extension in the last stanza. `profiling: True` on that package also links
the profiling runtime system into the extension. The constraint makes Cabal
build `unliftio-core` from source, as the copy which the development shell
provides has no `p_dyn` libraries:

```
constraints: any.unliftio-core source

package gdext
  profiling: True
  profiling-shared: True
  shared: True

package unliftio-core
  profiling: True
  profiling-shared: True
  shared: True

package my-extension
  profiling: True
  profiling-shared: True
  shared: True
```

Not everything is checked. The check runs on Linux only, and whether a build for
profiling works on macOS has not been checked. No check runs the Cabal steps.

## License

MIT, see [LICENSE](LICENSE).
