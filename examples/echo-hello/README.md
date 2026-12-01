# echo-hello

A minimal GDExtension written in Haskell. Godot loads the shared library, and the
initialization and de-initialization callbacks print a log line for each level.
It registers no classes and does not use the `gdext` package yet.

## Development

Enter the development shell with `nix develop` (or direnv) at the repository
root, then run the following in this directory.

```sh
# Required once after a fresh checkout
godot --headless --path ./godot --import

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
| ------------------------- | ---------------------------------------------------- |
| `haskell/src/Game.hs` | Logic called from the callbacks |
| `haskell/ffi/flib/` | Haskell side of the FFI bridge |
| `haskell/ffi/cbits/` | C entry point, and start-up of the Haskell runtime |
| `haskell/SetupHooks.hs` | Generates the GDExtension header from Godot |
| `godot/` | Godot project |
| `packaging/` | Container image and script behind `just dist` |
