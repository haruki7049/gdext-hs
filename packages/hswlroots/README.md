# hswlroots

Haskell bindings to [wlroots](https://gitlab.freedesktop.org/wlroots/wlroots)
0.20, the library for building Wayland compositors.

The bindings cover what a compositor needs to show the windows of clients and to
feed input to them, without any outputs or devices of its own. That is the case
of a compositor embedded in another program, such as a game.

| Module | Covers |
| ------------------- | ------------------------------------------------------------------------- |
| `Wlroots.Wayland` | The display, its event loop and sockets, and listeners on signals |
| `Wlroots.Render` | The pixman renderer, which draws with the CPU |
| `Wlroots.Compositor`| `wl_compositor`, `wl_subcompositor`, `wl_data_device_manager`, surfaces |
| `Wlroots.XdgShell` | `xdg_shell` and its toplevel windows |
| `Wlroots.Seat` | The seat, the pointer and a keyboard which the compositor itself drives |

Everything else of wlroots (backends, outputs, the scene graph and the other
protocols) is not bound yet.

## Using it

```haskell
display <- displayCreate
renderer <- pixmanRendererCreate
_ <- rendererInitWlDisplay renderer display
_ <- compositorCreate display 6 renderer
shell <- xdgShellCreate display 6
Just socket <- displayAddSocketAuto display

listener <- xdgShellNewToplevel shell >>= \signal -> listen signal $ \toplevel -> do
  surface <- toplevelSurface toplevel
  -- ...
  pure ()

loop <- displayGetEventLoop display
-- Every frame of the program; the listeners run in here
_ <- eventLoopDispatch loop 0
displayFlushClients display
```

## Design

- A pointer to a struct of wlroots is a plain `Ptr`. Haskell does not own any
  memory of wlroots, so the order of destruction is the one of wlroots: remove
  your listeners first, then destroy the display, then the renderer.
- Signals are heard with `listen`. A listener runs on the thread which calls
  `eventLoopDispatch`, so it may call back into the program freely. An
  exception in a listener is reported and dropped, because it could not cross
  into C.
- `cbits/hswlroots.c` holds what Haskell cannot express: the `wl_listener`
  glue, access to the fields of structs, and a keyboard whose keys the
  compositor feeds in. Functions of wlroots which only take plain arguments are
  imported directly.
- wlroots is not thread safe. Use one thread, and call from it everything on the
  same display.
- Its API is unstable, so the package is bound to one version. It is compiled
  with `-DWLR_USE_UNSTABLE`, which wlroots demands.
- The discrete value of a scroll is counted in 1/120 of a wheel step by wlroots.
  `pointerNotifyAxis` takes whole steps and converts them; passing steps
  as they are makes wlroots swallow the event.

## Building

The libraries are found with `pkg-config`: `wlroots-0.20`, `wayland-server`,
`xkbcommon` and `pixman-1`. The development shell of this repository provides
them.

`cbits/xdg-shell-protocol.h` is generated, and wlroots expects the user of its
headers to provide it. Regenerate it, for a new version of the protocol, with

```sh
wayland-scanner server-header \
  "$(nix build --no-link --print-out-paths nixpkgs#wayland-protocols)/share/wayland-protocols/stable/xdg-shell/xdg-shell.xml" \
  cbits/xdg-shell-protocol.h
```

## Tests

`cabal test hswlroots:test:tests` tests the listeners, and starts and stops a
whole compositor without clients.
