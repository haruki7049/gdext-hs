-- | What the smoke test sees of the thrown balls, and its verdict.
module VrSandbox.Judge
  ( SmokeLog (..),
    newSmokeLog,
    Sample (..),
    judge,
    verdict,
  )
where

import Godot.Types (Vector3 (..))
import VrSandbox.Grab (BallId)
import VrSandbox.Hand (distance)
import qualified VrSandbox.Smoke as Smoke

data SmokeLog = SmokeLog
  { -- | The number of frames which have been judged
    frame :: Int,
    -- | The names of the checks which have passed
    passed :: [String],
    -- | The balls which have reached the floor
    landed :: [BallId]
  }
  deriving (Eq, Show)

newSmokeLog :: SmokeLog
newSmokeLog = SmokeLog 0 [] []

-- | A thrown ball in one frame.
data Sample = Sample
  { -- | The name of the hand which throws it
    thrower :: String,
    sampleBall :: BallId,
    at :: Vector3,
    velocity :: Vector3,
    -- | Where the script has the hand
    handAt :: Vector3
  }

-- | The throwing hands
throwers :: [String]
throwers = ["controller", "bare hand"]

-- | Notes the balls in the next frame, given their radius.
judge :: Double -> [Sample] -> SmokeLog -> SmokeLog
judge radius samples log' = (foldl note log' samples) {frame = now + 1}
  where
    now = frame log'
    note current sample =
      let Vector3 _ height depth = at sample
          Vector3 _ rise forward = velocity sample
          reached = sampleBall sample `elem` landed current
          checks =
            [("the ball follows the hand", distance (at sample) (handAt sample) < 0.01) | now == Smoke.carryFrame]
              ++ [("the ball is thrown forward", forward < -1.5) | now == Smoke.thrownFrame]
              ++ [("the ball bounces off the floor", reached && rise > 0.5)]
              ++ [("the ball flew away", depth < -1) | now == Smoke.lastFrame]
              ++ [("the ball stays on the floor", height > 0.9 * realToFrac radius) | now == Smoke.lastFrame]
          new = [thrower sample ++ ": " ++ check | (check, True) <- checks]
       in current
            { passed = passed current ++ filter (`notElem` passed current) new,
              landed = [sampleBall sample | not reached, height < 0.1] ++ landed current
            }

-- | In the last frame: every check with its result, given whether the balls
-- which are not thrown have stayed in place.
verdict :: Bool -> SmokeLog -> Maybe [(String, Bool)]
verdict untouched log'
  | frame log' /= Smoke.lastFrame + 1 = Nothing
  | otherwise =
      Just ([(check, check `elem` passed log') | check <- expected] ++ [("the other balls stay in place", untouched)])
  where
    expected =
      [ name ++ ": " ++ check
      | name <- throwers,
        check <-
          [ "the ball follows the hand",
            "the ball is thrown forward",
            "the ball bounces off the floor",
            "the ball flew away",
            "the ball stays on the floor"
          ]
      ]
