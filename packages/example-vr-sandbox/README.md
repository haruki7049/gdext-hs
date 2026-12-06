# example-vr-sandbox

A small VR sandbox, written as a GDExtension in Haskell: grab the balls and
throw them. It registers the `VrSandbox` node, which is the main scene of the
project. There is no GDScript: the node builds the scene, starts rendering to
the headset, reads the hands and moves the balls.

For scripts, the node has the signal `ball_released(index, velocity)`, which it
emits when a hand lets go of a ball.

It targets PC VR on Linux, with OpenXR. The target device is a Meta Quest 3
connected with [WiVRn](https://github.com/WiVRn/WiVRn).

## Playing

Four balls float in a row in front of you, at a height of one meter. They stay
there until you grab them. A ball which you let go falls, bounces and rolls, and
flies on with the speed of your hand.

| Hand | Grab | Throw |
| --- | --- | --- |
| Controller | Hold the grip button, with the controller at the ball | Release the grip while swinging |
| Bare hand | Pinch thumb and index finger, with the pinch at the ball | Open the pinch while swinging |

- A ball is taken at the moment the hand closes, within 12 cm of its center.
  Moving a closed hand through a ball does not pick it up.
- A ball in one hand cannot be taken by the other one.
- A hand which loses tracking drops its ball.
- Balls do not return: restart the game for a new set.

## Development

Enter the development shell with `nix develop` (or direnv) at the repository
root, then run the following in this directory. Only Linux is supported.

```sh
# Required once after a fresh checkout
just import

# Build the library and run the game
just run
```

### Running on a Quest 3 with WiVRn

1. Start the WiVRn server on the PC, and connect the WiVRn app of the headset.
1. Run `just run`. The game prints `[VR] OpenXR is running.` once it renders to
   the headset.
1. For bare hands, turn on hand tracking on the headset, and put the controllers
   down.

If the game prints `[VR] OpenXR is not available`, the OpenXR loader may not
have found the runtime. `XR_RUNTIME_JSON` selects it, for example on NixOS:

```sh
XR_RUNTIME_JSON=/run/current-system/sw/share/openxr/1/openxr_wivrn.json just run
```

### Refresh rate

This example supports refresh rates **up to 90 Hz**. In the WiVRn app of the
headset, set "Refresh rate" to 72, 80 or 90 Hz. Do not use 120 Hz, and avoid
"Auto": it chooses by the frame time of the application, which says nothing about
the video encoder, so it may choose 120 Hz.

The game does not enforce this limit: it follows the rate of the headset.

The limit comes from the video encoder of the PC, not from the game. WiVRn encodes
the picture of both eyes on the GPU before it sends it to the headset. Measured
with a Radeon RX 6700 XT, connected over USB, with two H.265 10-bit streams of
2176x2304:

- Encoding one frame takes about 10.7 ms. At 90 Hz, with 11.1 ms for each frame,
  the encoder is about 97% busy.
- At 120 Hz, with 8.3 ms for each frame, the encoder cannot keep up, and the
  headset missed about 30 frames every second. The game itself still ran at
  120 FPS.

As little is left at 90 Hz, a higher streaming resolution or passthrough, which
adds a third video stream, may require a lower rate. Other GPUs have other limits.

## Tests

```sh
# The hands and the rules of grabbing, which do not need Godot
cabal test vr-sandbox

# A scripted throw with each hand in the engine, without a headset
just smoke
```

`just smoke` starts the game with `VR_SANDBOX_SMOKE=1`. The node then registers
trackers of its own with the `XRServer`, a controller for the left hand and a
bare hand for the right one, and each of them throws a ball. The game reads them
like the trackers of a runtime. It checks that the balls follow the hands, fly
forward, bounce off the floor and stay on it, and that the other balls do not
move, then quits with exit code 0 if all went well.

What the smoke test does not prove: it does not use OpenXR, so neither the
rendering to a headset nor what a runtime reports for real controllers and hands
is covered. Those need a headset.

## Distribution

Build an exported game for Linux x86_64. This requires `podman` on the host.

```sh
just dist
```

Ship every file in `dist-game/` together, and start the game with
`vr-sandbox.x86_64`. An OpenXR runtime is needed on the machine which runs it.

- The first run downloads the build image, Godot and its export templates.
- The game needs glibc 2.34 or later.
- Only release builds are exported.
- License notices of the bundled libraries are not included. Add them before
  distributing the game.

## Layout

| Path | Description |
| --- | --- |
| `haskell/src/VrSandbox.hs` | The `VrSandbox` node: the scene, OpenXR, the trackers and the balls |
| `haskell/src/VrSandbox/Hand.hs` | Controllers and bare hands: which one counts, and when it is closed |
| `haskell/src/VrSandbox/Grab.hs` | Grabbing, carrying and the velocity of a throw |
| `haskell/src/VrSandbox/Judge.hs` | What the smoke test sees of the balls, and its verdict |
| `haskell/src/VrSandbox/Smoke.hs` | The script of the smoke test |
| `haskell/plugin/Extension.hs` | Entry point: the classes to register |
| `haskell/test/` | Unit tests |
| `godot/` | Godot project: one scene with one node, and the OpenXR action map |
| `packaging/` | Container image and script behind `just dist` |
