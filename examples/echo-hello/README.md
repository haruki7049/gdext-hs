# echo-hello

A GDExtension written in Haskell that says hello, and lets it echo. It registers
the `HelloEcho` node, which is the main scene of the project:

- a label greets you, and another one shows facts about the running engine
- polygons fly in from random places and assemble the word HELLO
- a wave of color, size and tilt runs through the word
- rings and faded copies of the word spread behind it, like echoes
- an echo message is printed every 1.5 seconds

The bindings to the engine are written by hand, and cover only what the example
calls. It does not use the `gdext` package yet.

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
| `haskell/src/Godot/Interface.hs` | GDExtension interface functions |
| `haskell/src/Godot/Core.hs` | Built-in value types and the ways of calling in |
| `haskell/src/Godot/Engine.hs` | Engine classes, singletons and utility functions |
| `haskell/src/Godot/Class.hs` | Registration of extension classes |
| `haskell/ffi/flib/` | Entry point of the extension |
| `haskell/ffi/cbits/` | C entry point, C structs and start-up of the runtime |
| `haskell/SetupHooks.hs` | Generates the GDExtension header from Godot |
| `godot/` | Godot project |
| `packaging/` | Container image and script behind `just dist` |

## Extending the bindings

Method hashes, argument types and enum values come from `extension_api.json`,
which the build writes next to the generated header under `dist-newstyle`. The
memory layouts assume a 64-bit Godot with single-precision vectors.
