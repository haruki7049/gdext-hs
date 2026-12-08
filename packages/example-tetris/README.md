# example-tetris

A playable Tetris, written as a GDExtension in Haskell. It registers the `Tetris`
node, which is the main scene of the project. There is no GDScript: the node
reads the input, runs the game and draws the field with `_draw`, and the texts
are `Label` children that it creates itself.

For scripts, the node has the signal `game_over(score)`, which it emits once for
every game that ends, and the method `get_score()`.

## Playing

Pieces fall in a field of 10x20 cells. Fill a row to clear it. The game is over
when a new piece has no room to appear, or when a piece locks above the field.

- Seven pieces, from a 7-bag: each bag has one of every kind, in random order.
- Rotation follows SRS, with its wall kicks.
- The ghost piece shows where the piece lands. The next three pieces are shown
  on the right, and the held piece on the left.
- A piece which rests on something locks after 0.5 seconds. Moves and rotations
  postpone it, at most 15 times.
- Every ten lines raise the level (up to 15), and the pieces fall faster. At
  level 1 a row takes one second.
- Score: 100, 300, 500 or 800 points for 1 to 4 lines, times the level; 1 point
  for every row of a soft drop and 2 for every row of a hard drop.

### Keyboard

| Key | Action |
| --- | --- |
| Left / Right | Move (holding repeats: 170 ms delay, then every 50 ms) |
| Down | Soft drop (20 times faster) |
| Space | Hard drop |
| X or Up | Rotate clockwise |
| Z | Rotate counterclockwise |
| C or Shift | Hold |
| Esc or P | Pause and resume; starts a new game when the game is over |
| Enter | Start a new game |

### Gamepad

The buttons are those of `JoyButton` in Godot, named by the Xbox layout.

| Input | Action |
| --- | --- |
| D-pad left / right, left stick left / right | Move (holding repeats) |
| D-pad down, left stick down | Soft drop |
| D-pad up | Hard drop |
| Button 0 (A, the bottom button) | Rotate clockwise |
| Button 1 (B, the right button) | Rotate counterclockwise |
| Left or right shoulder | Hold |
| Start | Pause and resume; starts a new game when the game is over |

A stick counts as pushed from 0.5 of its range, and as let go below 0.35, so a
stick resting at the edge does not flicker. Pushing the stick up does nothing.

## Not implemented

- T-spin detection and its bonus score.
- Combo and back-to-back bonuses.
- An animation for clearing lines: cleared rows disappear at once.
- `just dist`, a distributable build (`example-echo-hello`, `example-vr-sandbox`
  and `example-gdcompositor` have one).

## Development

Enter the development shell with `nix develop` (or direnv) at the repository
root, then run the following in this directory. Linux and macOS are supported.

```sh
# Required once after a fresh checkout
just import

# Build the library and run the game
just run
```

On macOS the game runs with the OpenGL renderer, as the Godot of nixpkgs
crashes with Metal.

## Tests

```sh
# The rules and the input, which do not need Godot
cabal test tetris

# A scripted game through the real input path of the engine
just smoke
```

The tests under `haskell/test` cover the pieces and the kicks of SRS, the 7-bag,
the board and the clearing of lines, the rules (movement, rotation, drops,
scoring, levels, gravity, lock delay, hold, game over, pause), the conversion of
keyboard, gamepad button and stick events into actions (thresholds, dead zone,
holding, several sources for one action), the repeat of a held direction, and
the frames of a whole session, up to the verdict of the smoke test.

`just smoke` starts the game with `TETRIS_SMOKE=1`. The node then sends the
events of `Tetris.Smoke` (keys, gamepad buttons and stick motion) to itself with
`Input.parse_input_event`, one frame after another, so they take the same way as
real ones: the engine, `_input`, the conversion, the game. It plays until the
game is over, starts a new game and checks the result, then quits with exit code
0 if all went well. `just smoke-window` does the same in a window.

What the smoke test does not prove: it does not use a physical gamepad, and its
events are made by the game itself, so the engine's own device handling (the
numbers a real controller reports, the dead zones of the driver) is not covered.

## Layout

| Path | Description |
| --- | --- |
| `haskell/src/Tetris.hs` | The `Tetris` node: events, time and drawing |
| `haskell/src/Tetris/Piece.hs` | The tetrominoes, rotation and SRS kicks |
| `haskell/src/Tetris/Bag.hs` | The 7-bag, a pure function of a seed |
| `haskell/src/Tetris/Board.hs` | The field, collision and the clearing of lines |
| `haskell/src/Tetris/Game.hs` | The rules: state, commands and time |
| `haskell/src/Tetris/Input.hs` | Raw keyboard and gamepad events to actions |
| `haskell/src/Tetris/Control.hs` | Actions to effects, with the repeat of a held direction |
| `haskell/src/Tetris/View.hs` | What the game looks like, as rectangles and texts |
| `haskell/src/Tetris/Session.hs` | Everything which changes while the node runs, and how frames and events change it |
| `haskell/src/Tetris/Smoke.hs` | The script of the smoke test |
| `haskell/plugin/Extension.hs` | Entry point: the classes to register |
| `haskell/test/` | Unit tests |
| `godot/` | Godot project: one scene with one node |
| `packaging/` | Bundles the libraries of the plugin on macOS |

Everything except `Tetris` itself is independent of Godot. The state changes are
pure functions, and the seed of the bag is an argument, so a game can be
reproduced.
