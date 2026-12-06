# gdext-hs

Haskell bindings to GDExtension, to write extensions for Godot 4.5 in Haskell.

## GDExtension version

4.5

## Packages

| Package | Description |
| --- | --- |
| [`packages/gdext`](packages/gdext/README.md) | The library: bindings to the engine, registration of classes, loading of the extension |
| `packages/gdext-codegen` | The generator of the bindings, run by the build of `gdext` |
| `packages/gdext-tests` | Tests of `gdext` |
| [`packages/hswlroots`](packages/hswlroots/README.md) | Bindings to wlroots, used by the compositor example |
| `packages/hswlroots-tests` | Tests of `hswlroots` |
| [`packages/example-echo-hello`](packages/example-echo-hello/README.md) | A node which says hello and echoes; the one to start from |
| [`packages/example-tetris`](packages/example-tetris/README.md) | Tetris as a node |
| [`packages/example-vr-sandbox`](packages/example-vr-sandbox/README.md) | A sandbox for VR with OpenXR |
| [`packages/example-gdcompositor`](packages/example-gdcompositor/README.md) | A Wayland compositor inside a Godot node (Linux only) |

## Getting started

Enter the development shell with `nix develop` (or direnv) at the root of the
repository. It provides Godot 4.5 and the other tools of the project.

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
