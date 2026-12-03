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

## Distribution

Build an exported game for Linux x86_64. This requires `podman` on the host.

```sh
just dist
```

Ship every file in `dist-game/` together, and start the game with
`gdcompositor.x86_64`.

- The first run builds the build image, which compiles wlroots 0.20 and the
  libraries it needs from pinned sources (Debian bookworm has none of them), and
  downloads Godot and its export templates. That takes a while.
- The game needs glibc 2.34 or later, and every library but glibc and the Vulkan
  loader is bundled. The system has to provide:
  - a Vulkan loader (`libvulkan.so.1`) and a Vulkan driver, which Godot needs anyway,
  - the keyboard layouts of xkeyboard-config at `/usr/share/X11/xkb` (the package
    `xkb-data` on Debian and Ubuntu), which the bundled xkbcommon reads. Without
    them the game crashes.
- wlroots is built without GPU backends, session and input devices, because only
  its headless backend and its pixman renderer are used. The GPU is Godot's.
- Only release builds are exported.
- License notices of the bundled libraries are not included. Add them before
  distributing the game.

## What it does

- Shows every window, at the place where it was mapped, in the order they are
  stacked. A client decorates its own windows.
- Gives the focus to the window you click, and brings it to the front. The focus
  goes to the window below when a window closes.
- Takes the pixels of a client in shared memory, and the DMA-BUFs of a client
  which draws with the GPU. A DMA-BUF is not copied: the GPU of Godot reads the
  memory of the client.
- Gives the clients an output as large as the game, which follows its size, because
  many clients (foot, for one) refuse to start without one. Nothing is drawn on it.
- Hands the pointer, the buttons, the wheel and the keys to the clients. The keys
  are the physical ones, and the keymap is the default one (US).
- Lets the clients draw their next frame once per frame of the game, except for
  a window which cannot be seen (outside of the screen, or entirely behind one
  opaque window). Such a window gets neither its pixels nor a frame, so its
  client stops drawing until the window can be seen again.

## What it does not do

- Move, resize, minimize or close windows. There are no decorations.
- Text input beyond the keymap, clipboard, drag and drop, and popups of menus.
- Subsurfaces. A client which draws its content in one shows an empty window:
  Firefox does, and so does anything of GTK which puts its content in a
  subsurface. Terminals (foot, alacritty) and the demos work.
- Alpha: the pixels are handed to Godot as they are, although Wayland uses
  premultiplied alpha, so soft edges of translucent windows come out slightly
  wrong.
- Buffers of any layout but the linear one, and of more than one plane. Only
  the linear layout is offered to the clients, so a client which draws with the
  GPU allocates its buffers that way, which can be slower for it than the layout
  its GPU prefers.
- X11 clients, which need a bridge such as xwayland-satellite.

## Requirements

The project uses the Vulkan renderer (Forward+) of Godot, and the node does not
start with another one. The images of the windows are made with Vulkan on the
device which Godot renders with, so that Godot can sample them without copying
them.

## How it works

| File | Description |
| --------------------------- | ------------------------------------------------------------------ |
| `haskell/src/Compositor.hs` | The node: the windows, the input, and one pass per frame |
| `haskell/src/Compositor/Present.hs` | The images of a window, and when they may be freed |
| `haskell/src/Compositor/Vulkan.hs` | The images in Vulkan, through `haskell/cbits/gdvk.c` |
| `haskell/src/Compositor/Visibility.hs` | Which windows can be seen |
| `haskell/src/Compositor/Stack.hs` | The decisions about the windows and the input, without the engine or wlroots |
| `haskell/src/Compositor/Damage.hs` | Which parts of the images of a window lack the latest frame |
| `haskell/src/Compositor/Graveyard.hs` | Things which are freed some frames later |
| `haskell/src/Compositor/Keymap.hs` | The keys of Godot as the key codes of Linux |
| `haskell/plugin/Extension.hs` | Entry point: the classes to register |
| `haskell/test/` | Tests of the keymap and of the visibility |
| `packaging/` | Container image and script behind `just dist` |
| `../hswlroots/` | The bindings to wlroots (the protocol, the buffers, the seat, the output) |

The compositor has no renderer of wlroots, so the buffers of the clients stay as
they are. Every frame, `_process` dispatches the event loop of Wayland, so the
listeners of `hswlroots` run: a new window, a commit, the window going away. A
commit notes which box the client has damaged, and holds the buffer.

Every window has a ring of three images in memory which the CPU can write and the
GPU can sample. A dirty window has its damaged box copied from the buffer into the
next image of the ring, and that image becomes the texture of its `Sprite2D`
(through `texture_create_from_extension` and a `Texture2DRD`). Nothing of the
size of a frame is allocated in Haskell or in Godot, and a window of which a
corner changes costs a corner. The images are freed some frames after they have
been given up, when Godot cannot be using them any more.

A client which draws with the GPU hands over DMA-BUFs instead. The compositor
offers the linear layout of ARGB8888 and XRGB8888 on the render node of the GPU
of Godot, and imports each buffer of the client once as a Vulkan image on that
device. It shows the image directly, and keeps the buffer locked while the GPU may
read it. A format without alpha is shown through a small shader, because its
unused byte says nothing. Godot enables no extension for DMA-BUFs, so the import
relies on the driver accepting it anyway. It has run on an AMD GPU (RADV, Radeon
RX 6700 XT) with clients which draw with the GPU (an OpenGL ES one and a Vulkan
one) and with buffers made from memory, and with the software renderer
(llvmpipe). Other drivers are untried. A client which draws with the GPU commits
before the GPU is done, so a buffer is shown only once the fence which the kernel
keeps with it has signaled (it is read as a sync file); until then the frame is
tried again with the next one. The other way round, Godot does not tell the
client when its GPU is done with a buffer, so the compositor holds a replaced
buffer for two frames, which is how many frames Godot keeps in flight; holding it
longer slows a client which has few buffers: one with three draws at the full rate
of Godot, and one with two at half of it. The AMD driver orders the
client's writes after those reads itself, and that is not guaranteed elsewhere.

When the node starts, it exports a buffer on the GPU of Godot and imports it
again. If that fails, DMA-BUFs are not offered, and the clients draw in shared
memory. If a buffer cannot be imported later, DMA-BUFs are copied through the CPU
instead, which works for any GPU whose memory the CPU can map, but is slow: the
CPU reads the memory of a GPU at a few megabytes per second. A window which is
slow to copy is copied less often, so that it costs a quarter of a frame at most.
Setting `GDCOMPOSITOR_DMABUF=copy` makes every DMA-BUF be copied, to find out
whether the import is at fault.

The node also makes an output of the headless backend of wlroots, as large as the
viewport, and resizes it when the viewport changes. Nothing is drawn on it; it
only gives the clients a `wl_output`.

`_input` turns the events of Godot into the calls on the seat of wlroots, and
flushes the clients at once, so that an event does not wait for the next frame.
`_exit_tree` stops everything before the scene is freed.

## Performance

Measured on an AMD Radeon RX 6700 XT (RADV) with a 60 Hz monitor, with test
clients which redraw the whole window every frame:

| Clients | Godot | CPU | GPU |
| ---------------------------------- | ------ | ---- | --- |
| none | 60 fps | 1% | 1% |
| one 4K window, shared memory | 60 fps | 15% | 5% |
| one 4K window, DMA-BUF | 60 fps | 2% | 4% |
| three 4K windows, shared memory | 60 fps | 59% | 10% |
| three 4K windows, DMA-BUF | 60 fps | 2% | 9% |

A client with three or more buffers draws at 60 fps, and one with two at 30 fps
(see above). Every window of 4K costs about 80 to 100 MB in shared memory and
15 to 30 MB as DMA-BUFs. Not measured: other GPUs, monitors faster than 60 Hz,
the delay between an input and the screen, and long runs of real applications.
The applications tried are alacritty and foot, which work, and Firefox, which does
not (see above).

## Tests

`cabal test gdcompositor:test:tests` runs the tests of the keymap, the
visibility, the decisions about windows and input, the damage and the graveyard. The rest needs a GPU and a Wayland client, and was checked by running
the project with clients of Mesa, foot and alacritty.

## Notes on `gdext`

The example uses `gdext` as it is. One thing was not offered by it, and is done
here instead:

- The argument of a virtual method such as `_input` is a pointer to the pointer
  to the object. `Compositor` reads it by hand, and wraps it with
  `borrowedObject`.
