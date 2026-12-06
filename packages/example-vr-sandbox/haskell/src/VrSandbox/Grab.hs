-- | Grabbing and throwing, independent of the engine.
module VrSandbox.Grab
  ( BallId,
    Grab,
    newGrab,
    held,
    heldElsewhere,
    Effect (..),
    step,
    grabRadius,
    velocityWindow,
  )
where

import Data.List (minimumBy)
import Data.Ord (comparing)
import Godot.Types (Vector3 (..))
import VrSandbox.Hand
  ( Reading (position, source),
    Source,
    closed,
    distance,
  )

type BallId = Int

-- | The state of one hand.
data Grab = Grab
  { wasClosed :: Bool,
    -- | The ball in the hand
    held :: Maybe BallId,
    lastSource :: Maybe Source,
    -- | The recent positions with their ages in seconds, the newest first
    history :: [(Double, Vector3)]
  }
  deriving (Eq, Show)

newGrab :: Grab
newGrab = Grab False Nothing Nothing []

-- | The balls which the hands other than the one with the number hold
heldElsewhere :: Int -> [Grab] -> [BallId]
heldElsewhere own grabs = [ball | (number, grab) <- zip [0 ..] grabs, number /= own, Just ball <- [held grab]]

-- | What has to happen to the balls.
data Effect
  = -- | The hand takes the ball
    Take BallId
  | -- | The held ball is at this position now
    Carry BallId Vector3
  | -- | The hand lets go of the ball, which flies on with this velocity
    Release BallId Vector3
  deriving (Eq, Show)

-- | How far the center of a ball may be from the hand to be grabbed, in meters
grabRadius :: Double
grabRadius = 0.12

-- | The velocity of a throw is the mean over this many seconds
velocityWindow :: Double
velocityWindow = 0.1

-- | Advances one hand by @dt@ seconds. The balls are those which this hand may
-- take, with their positions: the ones in the other hand are not among them.
--
-- A ball is taken only at the moment the hand closes, so neither moving a closed
-- hand through a ball nor a hand which appears closed picks it up. A hand which loses tracking drops its
-- ball without a velocity.
step :: Double -> [(BallId, Vector3)] -> Maybe Reading -> Grab -> (Grab, [Effect])
step _ _ Nothing grab =
  (newGrab, [Release ball (Vector3 0 0 0) | Just ball <- [held grab]])
step dt balls (Just reading) grab =
  case (held grab, isClosed) of
    (Just ball, True) -> (next (Just ball), [Carry ball here])
    (Just ball, False) -> (next Nothing, [Release ball (velocity trail)])
    (Nothing, True)
      | not (wasClosed previous),
        Just ball <- nearest here balls ->
          (next (Just ball), [Take ball, Carry ball here])
    _ -> (next Nothing, [])
  where
    here = position reading
    -- After a change of the device the position jumps, which is not a movement,
    -- and the thresholds are others.
    sameSource = lastSource grab == Just (source reading)
    previous
      | sameSource = grab
      -- A hand which appears closed has not just closed, so it counts as
      -- closed before.
      | otherwise = grab {wasClosed = True, history = []}
    isClosed = closed (wasClosed previous) reading
    trail = recent ((0, here) : [(age + dt, p) | (age, p) <- history previous])
    next ball = Grab isClosed ball (Just (source reading)) trail

-- | The samples within the window, with a tolerance for the sum of the ages.
recent :: [(Double, Vector3)] -> [(Double, Vector3)]
recent = takeWhile ((<= velocityWindow + 1e-6) . fst)

-- | The mean velocity from the oldest sample to the newest one.
velocity :: [(Double, Vector3)] -> Vector3
velocity trail = case trail of
  (_, newest) : rest@(_ : _)
    | (age, oldest) <- last rest, age > 0 -> per (realToFrac age) newest oldest
  _ -> Vector3 0 0 0
  where
    per t (Vector3 ax ay az) (Vector3 bx by bz) =
      Vector3 ((ax - bx) / t) ((ay - by) / t) ((az - bz) / t)

nearest :: Vector3 -> [(BallId, Vector3)] -> Maybe BallId
nearest here balls =
  case [(ball, d) | (ball, p) <- balls, let d = distance here p, d <= grabRadius] of
    [] -> Nothing
    near -> Just (fst (minimumBy (comparing snd) near))
