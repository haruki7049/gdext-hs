-- | What the player does, from the events of the devices to the effects on the
-- game, including the auto-repeat of the held direction (DAS and ARR).
module Tetris.Control
  ( Control,
    Effect (..),
    newControl,
    handle,
    advance,
    apply,
    dasDelay,
    arrInterval,
  )
where

import Data.List (delete)
import Tetris.Game
import Tetris.Input

-- | A change of the game which the player asks for.
data Effect
  = Do Command
  | SoftDrop Bool
  | Pause
  | Restart
  deriving (Eq, Show)

data Control = Control
  { tracker :: Tracker,
    -- | The held directions, the newest first. The newest one moves the piece.
    directions :: [Action],
    -- | Seconds since the newest direction went down
    heldFor :: Double,
    -- | How many repeats of it have been sent
    repeats :: Int
  }
  deriving (Show)

newControl :: Control
newControl = Control newTracker [] 0 0

-- | Seconds a direction is held before it repeats (delayed auto shift).
dasDelay :: Double
dasDelay = 0.17

-- | Seconds between two repeats (auto repeat rate).
arrInterval :: Double
arrInterval = 0.05

-- | Takes an event of a device.
handle :: Raw -> Control -> (Control, [Effect])
handle raw control = foldl step (control {tracker = tracker'}, []) changes
  where
    (changes, tracker') = translate raw (tracker control)
    step (c, effects) (action, down) =
      let (c', new) = onAction action down c in (c', effects ++ new)

onAction :: Action -> Bool -> Control -> (Control, [Effect])
onAction action down control = case (action, down) of
  (ActLeft, True) -> direction ActLeft (Do MoveLeft)
  (ActRight, True) -> direction ActRight (Do MoveRight)
  (ActLeft, False) -> release ActLeft
  (ActRight, False) -> release ActRight
  (ActSoftDrop, _) -> (control, [SoftDrop down])
  (ActHardDrop, True) -> (control, [Do HardDrop])
  (ActRotateCW, True) -> (control, [Do RotateCW])
  (ActRotateCCW, True) -> (control, [Do RotateCCW])
  (ActHold, True) -> (control, [Do Hold])
  (ActPause, True) -> (control, [Pause])
  (ActRestart, True) -> (control, [Restart])
  _ -> (control, [])
  where
    direction a effect =
      (control {directions = a : delete a (directions control), heldFor = 0, repeats = 0}, [effect])
    -- Letting go of an older direction leaves the repeat of the newest one alone.
    release a
      | take 1 (directions control) == [a] =
          (control {directions = delete a (directions control), heldFor = 0, repeats = 0}, [])
      | otherwise = (control {directions = delete a (directions control)}, [])

-- | Lets time pass: after the delay, the held direction repeats at the rate.
advance :: Double -> Control -> (Control, [Effect])
advance dt control = case directions control of
  [] -> (control, [])
  direction : _ ->
    let time = heldFor control + dt
        due = repeatsAt time
        new = due - repeats control
        effect = if direction == ActLeft then Do MoveLeft else Do MoveRight
     in (control {heldFor = time, repeats = due}, replicate new effect)

-- | How many repeats have happened after the time of holding.
repeatsAt :: Double -> Int
repeatsAt time
  | time < dasDelay = 0
  | otherwise = 1 + floor ((time - dasDelay) / arrInterval)

-- | Applies an effect to the game.
apply :: Effect -> Game -> Game
apply effect game = case effect of
  Do cmd -> command cmd game
  SoftDrop on -> setSoftDrop on game
  Pause -> if phase game == GameOver then restart game else togglePause game
  Restart -> restart game
