# echo-hello

A GDExtension written in Haskell that says hello, and lets it echo. It registers
the `HelloEcho` node, which is the main scene of the project:

- a label greets you, and another one shows facts about the running engine
- polygons fly in from random places and assemble the word HELLO
- a wave of color, size and tilt runs through the word
- rings and faded copies of the word spread behind it, like echoes
- an echo message is printed every 1.5 seconds

The bindings, the loading of the extension and the header generation come from the
`gdext` package. The bindings to the engine API are written by hand, and cover
only what this example calls.

## Development

Enter the development shell with `nix develop` (or direnv) at the repository
root, then run the following in this directory.

```sh
# Required once after a fresh checkout
just import

# Build the library and run the project
just run
```

Set the `GODOT` environment variable to generate the GDExtension header from a
Godot executable other than the `godot` in `PATH`.

## Distribution

Build an exported game for Linux x86_64. This requires `podman` on the host.

```sh
just dist
```

Ship every file in `dist-game/` together, and start the game with
`echo-hello.x86_64`.

- The first run downloads the build image, Godot and its export templates.
- The game needs glibc 2.34 or later.
- Only release builds are exported.
- License notices of the bundled libraries are not included. Add them before
  distributing the game.

## Layout

| Path | Description |
| --- | --- |
| `haskell/src/Game.hs` | The `HelloEcho` node |
| `haskell/src/Game/Font.hs` | Bitmap letters of HELLO |
| `haskell/plugin/Extension.hs` | Entry point: the classes to register |
| `haskell/SetupHooks.hs` | Lets Godot load the library from the build tree |
| `../../packages/gdext/` | Bindings, loading of the extension, header generation |
| `godot/` | Godot project |
| `packaging/` | Container image and script behind `just dist` |

## Extending the bindings

Method hashes, argument types and enum values come from `extension_api.json`,
which the build of `gdext` writes next to the generated header under
`dist-newstyle`. The memory layouts assume a 64-bit Godot with single-precision
vectors.
