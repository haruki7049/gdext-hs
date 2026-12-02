# example-gdcompositor

A Wayland compositor inside of a Godot game, written in Haskell. The windows of
Wayland clients are shown as sprites in the scene, and the mouse and the keyboard
of the game are handed to the window under them.

The `GdCompositor` node is the whole program: `hswlroots` speaks the protocol of
Wayland, and `gdext` lets the node live in the unmodified Godot 4.5 of nixpkgs.

## Development

Enter the development shell with `nix develop` (or direnv) at the repository
root, then run the following in this directory.

```sh
# Required once after a fresh checkout
just import

# Build the library and run the project
just run
```

The compositor listens on a socket in `XDG_RUNTIME_DIR` and prints its name.
Start clients on it from another terminal:

```sh
WAYLAND_DISPLAY=wayland-1 foot
```

The name is the first free one of `wayland-0`, `wayland-1` and so on, so a
Wayland session which runs Godot itself has taken `wayland-0`.

## What it does

- Shows every window, at the place where it was mapped, in the order they are
  stacked. A client decorates its own windows.
- Gives the focus to the window you click, and brings it to the front. The focus
  goes to the window below when a window closes.
- Hands the pointer, the buttons, the wheel and the keys to the clients. The keys
  are the physical ones, and the keymap is the default one (US).
- Lets the clients draw their next frame once per frame of the game.

## What it does not do

- Move, resize, minimize or close windows. There are no decorations, and no
  outputs, so clients do not learn how large the screen is.
- Text input beyond the keymap, clipboard, drag and drop, and popups of menus.
- Alpha: the pixels are handed to Godot as they are, although Wayland uses
  premultiplied alpha, so soft edges of translucent windows come out slightly
  wrong.
- Fast windows: every commit of a client is copied by the CPU, through pixman,
  into a texture. That is fine for windows of ordinary size, and not for a
  full-screen video.
- X11 clients, which need a bridge such as xwayland-satellite.

## How it works

| File | Description |
| --------------------------- | ------------------------------------------------------------------ |
| `haskell/src/Compositor.hs` | The node: the windows, the input, and one pass per frame |
| `haskell/src/Compositor/Keymap.hs` | The keys of Godot as the key codes of Linux |
| `haskell/src/Compositor/Pixels.hs` | Fills a `PackedByteArray` with the pixels of a window |
| `haskell/plugin/Extension.hs` | Entry point: the classes to register |
| `../hswlroots/` | The bindings to wlroots |

Every frame, `_process` dispatches the event loop of Wayland, so the listeners of
`hswlroots` run: a new window, a commit, the window going away. A commit marks the
window as dirty. Then every dirty window is read from wlroots as RGBA bytes
straight into a `PackedByteArray`, made into an `Image`, and put into the
`ImageTexture` of its `Sprite2D`. `_input` turns the events of Godot into the
calls on the seat of wlroots, and `_exit_tree` stops everything before the scene
is freed.

## Notes on `gdext`

The example uses `gdext` as it is. Two things were not offered by it, and are done
here instead:

- A `PackedByteArray` can only be written one byte per call through the
  generated functions, which is far too slow for pixels. `Compositor.Pixels`
  writes to the memory of the elements, which relies on the layout of the array
  in Godot 4.5. It checks the layout when the node is ready, and the node does
  not start if it does not hold.
- The argument of a virtual method such as `_input` is a pointer to the pointer
  to the object. `Compositor` reads it by hand, and wraps it with
  `borrowedObject`.
- The values of the engine which Haskell no longer refers to are released only
  after the garbage collector has found them, and it cannot see how large they
  are. The pixels of one frame of a 1920x1080 window are 8 MB, so left alone
  they piled up to about 3.7 GB. `_process` runs a minor collection every frame,
  which keeps the memory at the level of an idle node (about 320 MB) at no
  noticeable cost.
