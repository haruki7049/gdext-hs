-- | A scripted play for the smoke test: events of the keyboard and of the
-- gamepad, sent to the running game frame by frame. The game under test is the
-- real one, in the engine, so this exercises the whole way of an event: the
-- engine, the virtual method @_input@, the conversion and the game.
module Tetris.Smoke
  ( script,
    lastFrame,
  )
where

import Tetris.Input (Raw (..))

-- | The events, with the frame to send them in.
script :: [(Int, Raw)]
script =
  concat
    [ key 5 4194319, -- Left
      key 20 4194321, -- Right
      [(40, RawAxis 0 (-0.9)), (45, RawAxis 0 0)], -- the stick left, then rest
      [(50, RawAxis 1 0.9), (55, RawAxis 1 0)], -- the stick down: soft drop
      button 60 0, -- rotate clockwise
      button 65 1, -- rotate counterclockwise
      key 70 67, -- hold
      button 75 13, -- the pad left
      button 80 14, -- the pad right
      key 85 4194305, -- Escape: pause
      key 90 4194305, -- Escape: resume

      -- Drops the pieces one after another until the stack reaches the top
      concat [button frame 11 | frame <- [100, 104 .. 100 + 4 * 24]],
      -- Starts a new game with the pad, and drops one more piece
      button 220 6,
      button 230 11
    ]
  where
    key frame code = [(frame, RawKey code True False), (frame + 2, RawKey code False False)]
    button frame code = [(frame, RawButton code True), (frame + 2, RawButton code False)]

-- | The frame to check the result in.
lastFrame :: Int
lastFrame = 250
