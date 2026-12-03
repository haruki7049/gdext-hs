-- | The decisions of the compositor about its windows and its input, independent
-- of the engine and of wlroots.
module Compositor.Stack
  ( raise,
    topmost,
    placement,
    inside,
    PointerStep (..),
    pointerStep,
    Scroll (..),
    wheel,
    cooldownAfter,
    screenSize,
  )
where

import Data.List (find, partition)
import Data.Maybe (isNothing)
import Godot.Enums.M (MouseButton (..))

-- | Moves the chosen items to the front of the stack, which is its end.
raise :: (a -> Bool) -> [a] -> [a]
raise chosen items = rest ++ raised
  where
    (raised, rest) = partition chosen items

-- | The front item of the stack which may be chosen.
topmost :: (a -> Bool) -> [a] -> Maybe a
topmost may = find may . reverse

-- | How far from the corner of the screen a window appears, given how many are
-- shown already. It depends on those, not on how many exist: clients which start
-- together would all get the same place, and the ones behind the first would be
-- hidden entirely.
placement :: Int -> Float
placement shown = fromIntegral (40 + 36 * (shown `mod` 8))

-- | The position inside of a window at the corner and of the size, if the point
-- is in it.
inside :: (Float, Float) -> (Float, Float) -> (Int, Int) -> Maybe (Double, Double)
inside (x, y) (left, top) (width, height)
  | localX >= 0 && localY >= 0 && localX < fromIntegral width && localY < fromIntegral height =
      Just (localX, localY)
  | otherwise = Nothing
  where
    localX = realToFrac (x - left)
    localY = realToFrac (y - top)

-- | What the pointer does, given the window it was over and the one it is over.
data PointerStep
  = Entered
  | Moved
  | Left'
  | Stayed
  deriving (Eq, Show)

pointerStep :: (Eq a) => Maybe a -> Maybe a -> PointerStep
pointerStep before now = case now of
  Just window
    | before == Just window -> Moved
    | otherwise -> Entered
  Nothing
    | isNothing before -> Stayed
    | otherwise -> Left'

-- | A step of the wheel.
data Scroll = Scroll
  { scrollVertical :: Bool,
    -- | One step is 15 units
    scrollValue :: Double,
    scrollSteps :: Int
  }
  deriving (Eq, Show)

-- | The step which a mouse button of the engine stands for: the wheel up, down,
-- left and right.
wheel :: MouseButton -> Maybe Scroll
wheel button = case button of
  MouseButtonWheelUp -> Just (Scroll True (-15) (-1))
  MouseButtonWheelDown -> Just (Scroll True 15 1)
  MouseButtonWheelLeft -> Just (Scroll False (-15) (-1))
  MouseButtonWheelRight -> Just (Scroll False 15 1)
  _ -> Nothing

-- | The frames to wait after a copy which took the milliseconds, so that it
-- costs a quarter of a frame at most.
cooldownAfter :: Double -> Int
cooldownAfter milliseconds = max 0 (ceiling (milliseconds / 4) - 1)

-- | The size in pixels of the output for a game of the size, at least 1 by 1.
screenSize :: Float -> Float -> (Int, Int)
screenSize width height = (max 1 (round width), max 1 (round height))
