-- | A scripted play for the smoke test. Without a headset, the game registers
-- trackers of its own with the @XRServer@, a controller for the left hand and a
-- bare hand for the right one, and moves them frame by frame. The game reads
-- them the same way as the trackers of a runtime.
module VrSandbox.Smoke
  ( Pose (..),
    left,
    right,
    fingertips,
    leftBall,
    rightBall,
    carryFrame,
    releaseFrame,
    thrownFrame,
    lastFrame,
  )
where

import Godot.Types (Vector3 (..))

-- | Where a scripted hand is, and whether it is closed.
data Pose = Pose
  { posePosition :: Vector3,
    poseClosed :: Bool
  }

-- | Where the tips of thumb and index finger of a scripted bare hand are
fingertips :: Pose -> (Vector3, Vector3)
fingertips (Pose (Vector3 x y z) isClosed) = (Vector3 (x - half) y z, Vector3 (x + half) y z)
  where
    half = if isClosed then 0.005 else 0.05

-- | The balls which the hands throw, by their position in the row
leftBall, rightBall :: Int
leftBall = 0
rightBall = 3

grabFrame, carryFrame, releaseFrame, thrownFrame, lastFrame :: Int
grabFrame = 35

-- | A frame in which both hands carry their balls
carryFrame = 50

releaseFrame = 56

-- | A frame shortly after the release
thrownFrame = 58

-- | The frame to check the result in
lastFrame = 240

-- | The hands, given the starting positions of their balls. Each one closes on
-- its ball, swings it forward and up, and lets go while still moving.
left, right :: Vector3 -> Int -> Pose
left = swing
right = swing

swing :: Vector3 -> Int -> Pose
swing (Vector3 x y z) frame =
  Pose (Vector3 x (y + 0.01 * travel) (z - 0.03 * travel)) (frame >= grabFrame && frame < releaseFrame)
  where
    travel = fromIntegral (max 0 (min (releaseFrame + 4) frame - grabFrame))
