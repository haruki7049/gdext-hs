-- | Turns the raw events of the keyboard and of the gamepad into what the
-- player means: the actions of the game, pressed and released.
--
-- It knows nothing of Godot. The numbers are those of Godot: @Key@ for the
-- keys (physical keycodes), @JoyButton@ and @JoyAxis@ for the gamepad.
module Tetris.Input
  ( Raw (..),
    Action (..),
    Source (..),
    Tracker,
    newTracker,
    translate,
    keyAction,
    buttonActions,
    axisDirection,
    axisPress,
  )
where

import Data.Int (Int64)
import Data.List (nub)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

-- | What the player can do.
data Action
  = ActLeft
  | ActRight
  | ActSoftDrop
  | ActHardDrop
  | ActRotateCW
  | ActRotateCCW
  | ActHold
  | -- | Pauses, resumes, and starts the next game when this one is over
    ActPause
  | -- | Starts a new game
    ActRestart
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | An event of a device.
data Raw
  = -- | Physical keycode, pressed, and whether it is a repeat of the system
    RawKey Int64 Bool Bool
  | -- | Button, pressed
    RawButton Int64 Bool
  | -- | Axis and value, from -1 to 1
    RawAxis Int64 Double
  deriving (Eq, Show)

-- | What holds an action down. An action stays down while any source holds it.
data Source = FromKey Int64 | FromButton Int64 | FromAxis Int64
  deriving (Eq, Ord, Show)

data Tracker = Tracker
  { sources :: Map.Map Action (Set.Set Source),
    -- | The direction of every axis which is pushed: -1 or 1
    axes :: Map.Map Int64 Int
  }
  deriving (Eq, Show)

newTracker :: Tracker
newTracker = Tracker Map.empty Map.empty

-- Mappings --------------------------------------------------------------------

-- | The action of a physical keycode.
keyAction :: Int64 -> [Action]
keyAction key = case key of
  4194319 -> [ActLeft] -- Left
  4194321 -> [ActRight] -- Right
  4194322 -> [ActSoftDrop] -- Down
  32 -> [ActHardDrop] -- Space
  90 -> [ActRotateCCW] -- Z
  88 -> [ActRotateCW] -- X
  4194320 -> [ActRotateCW] -- Up
  67 -> [ActHold] -- C
  4194325 -> [ActHold] -- Shift
  4194305 -> [ActPause] -- Escape
  80 -> [ActPause] -- P
  4194309 -> [ActRestart] -- Enter
  4194310 -> [ActRestart] -- Enter of the keypad
  _ -> []

-- | The action of a button of the gamepad (the numbers of @JoyButton@).
buttonActions :: Int64 -> [Action]
buttonActions button = case button of
  0 -> [ActRotateCW] -- A, the bottom button
  1 -> [ActRotateCCW] -- B, the right button
  6 -> [ActPause] -- Start
  9 -> [ActHold] -- Left shoulder
  10 -> [ActHold] -- Right shoulder
  11 -> [ActHardDrop] -- Pad up
  12 -> [ActSoftDrop] -- Pad down
  13 -> [ActLeft] -- Pad left
  14 -> [ActRight] -- Pad right
  _ -> []

-- | The stick pushed this far is a press, and it is let go below the lower one.
-- The gap between them keeps a stick on the edge from flickering.
pressThreshold, releaseThreshold :: Double
pressThreshold = 0.5
releaseThreshold = 0.35

-- | The action of an axis pushed in a direction: the left stick moves the piece
-- sideways and down. Pushing it up does nothing, as it is easy to do by mistake.
axisDirection :: Int64 -> Int -> [Action]
axisDirection 0 (-1) = [ActLeft]
axisDirection 0 1 = [ActRight]
axisDirection 1 1 = [ActSoftDrop]
axisDirection _ _ = []

-- | The direction of an axis after its value changed, given the direction
-- before: 0 for rest.
axisPress :: Int -> Double -> Int
axisPress before value
  | value <= negate pressThreshold = -1
  | value >= pressThreshold = 1
  | before /= 0 && fromIntegral before * value >= releaseThreshold = before
  | otherwise = 0

-- Tracking --------------------------------------------------------------------

-- | The actions which went down or up because of an event, in order.
translate :: Raw -> Tracker -> ([(Action, Bool)], Tracker)
translate raw tracker = case raw of
  RawKey _ _ True -> ([], tracker) -- a repeat of the system: the key is held already
  RawKey key pressed _ -> change (FromKey key) pressed (keyAction key) tracker
  RawButton button pressed -> change (FromButton button) pressed (buttonActions button) tracker
  RawAxis axis value ->
    let before = Map.findWithDefault 0 axis (axes tracker)
        after = axisPress before value
        tracker' = tracker {axes = if after == 0 then Map.delete axis (axes tracker) else Map.insert axis after (axes tracker)}
     in if after == before
          then ([], tracker)
          else
            let (released, t1) = if before /= 0 then change (FromAxis axis) False (axisDirection axis before) tracker' else ([], tracker')
                (pressed, t2) = if after /= 0 then change (FromAxis axis) True (axisDirection axis after) t1 else ([], t1)
             in (released ++ pressed, t2)

-- | One source goes down or up on some actions.
change :: Source -> Bool -> [Action] -> Tracker -> ([(Action, Bool)], Tracker)
change source pressed actions tracker = foldl step ([], tracker) (nub actions)
  where
    step (events, t) action =
      let held = Map.findWithDefault Set.empty action (sources t)
          held' = (if pressed then Set.insert else Set.delete) source held
          wasDown = not (Set.null held)
          isDown = not (Set.null held')
          t' = t {sources = if Set.null held' then Map.delete action (sources t) else Map.insert action held' (sources t)}
       in if wasDown == isDown then (events, t') else (events ++ [(action, isDown)], t')
