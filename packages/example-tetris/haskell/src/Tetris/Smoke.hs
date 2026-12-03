-- | A scripted play for the smoke test: events of the keyboard and of the
-- gamepad, sent to the running game frame by frame. The game under test is the
-- real one, in the engine, so this exercises the whole way of an event: the
-- engine, the virtual method @_input@, the conversion and the game.
module Tetris.Smoke
  ( script,
    lastFrame,
  )
where

import Godot.Enums.J (JoyAxis (..), JoyButton (..))
import Godot.Enums.K (Key (..))
import Tetris.Input (Raw (..))

-- | The events, with the frame to send them in.
script :: [(Int, Raw)]
script =
  concat
    [ key 5 KeyLeft,
      key 20 KeyRight,
      [(40, RawAxis JoyAxisLeftX (-0.9)), (45, RawAxis JoyAxisLeftX 0)], -- the stick left, then rest
      [(50, RawAxis JoyAxisLeftY 0.9), (55, RawAxis JoyAxisLeftY 0)], -- the stick down: soft drop
      button 60 JoyButtonA, -- rotate clockwise
      button 65 JoyButtonB, -- rotate counterclockwise
      key 70 KeyC, -- hold
      button 75 JoyButtonDpadLeft, -- the pad left
      button 80 JoyButtonDpadRight, -- the pad right
      key 85 KeyEscape, -- Escape: pause
      key 90 KeyEscape, -- Escape: resume

      -- Drops the pieces one after another until the stack reaches the top
      concat [button frame JoyButtonDpadUp | frame <- [100, 104 .. 100 + 4 * 24]],
      -- Starts a new game with the pad, and drops one more piece
      button 220 JoyButtonStart,
      button 230 JoyButtonDpadUp
    ]
  where
    key frame code = [(frame, RawKey code True False), (frame + 2, RawKey code False False)]
    button frame code = [(frame, RawButton code True), (frame + 2, RawButton code False)]

-- | The frame to check the result in.
lastFrame :: Int
lastFrame = 250
