module VrSandbox.GrabSpec (spec) where

import Data.List (mapAccumL)
import Godot.Types (Vector3 (..))
import Test.Hspec
  ( Spec,
    describe,
    expectationFailure,
    it,
    shouldBe,
    shouldSatisfy,
  )
import VrSandbox.Grab (BallId, Effect (..), newGrab, step)
import VrSandbox.Hand
  ( Reading (Reading),
    Source (BareHand, Controller),
  )

balls :: [(BallId, Vector3)]
balls = [(0, Vector3 0 1 0), (1, Vector3 0.1 1 0)]

-- | A controller at the position, with the grip pressed or not.
at :: Float -> Bool -> Maybe Reading
at x pressed = Just (Reading Controller (Vector3 x 1 0) (if pressed then 0 else 1))

-- | A bare hand at the position, pinching or not.
bareAt :: Float -> Bool -> Maybe Reading
bareAt x pinching = Just (Reading BareHand (Vector3 x 1 0) (if pinching then 0.01 else 0.1))

-- | The effects of the readings, one every 1/90 second.
run :: [Maybe Reading] -> [[Effect]]
run = snd . mapAccumL (flip (step (1 / 90) balls)) newGrab

spec :: Spec
spec = describe "step" $ do
  it "takes the nearest ball when the hand closes" $
    run [at 0.08 False, at 0.08 True]
      `shouldBe` [[], [Take 1, Carry 1 (Vector3 0.08 1 0)]]

  it "takes nothing out of reach" $
    run [at 1 False, at 1 True] `shouldBe` [[], []]

  it "does not pick up a ball with a hand which is closed already" $
    run [at 1 False, at 1 True, at 0 True] `shouldBe` [[], [], []]

  it "carries the ball with the hand" $
    last (run [at 0 False, at 0 True, at 0.5 True]) `shouldBe` [Carry 0 (Vector3 0.5 1 0)]

  it "throws with the velocity of the hand" $ do
    -- 1 cm every 1/90 s is 0.9 m/s
    let moves = [at 0 False] ++ [at (0.01 * fromIntegral i) True | i <- [0 .. 20 :: Int]] ++ [at 0.21 False]
    case last (run moves) of
      [Release 0 (Vector3 x y z)] -> do
        x `shouldSatisfy` (\v -> abs (v - 0.9) < 0.001)
        (y, z) `shouldBe` (0, 0)
      other -> expectationFailure (show other)

  it "forgets movements older than the window" $ do
    let moves = [at 0 False, at 0 True, at 0.5 True] ++ replicate 20 (at 0.5 True) ++ [at 0.5 False]
    last (run moves) `shouldBe` [Release 0 (Vector3 0 0 0)]

  it "drops the ball without a velocity when tracking is lost" $
    last (run [at 0 False, at 0 True, at 0.05 True, Nothing]) `shouldBe` [Release 0 (Vector3 0 0 0)]

  it "takes a ball with a pinch of a bare hand" $
    run [bareAt 0 False, bareAt 0 True]
      `shouldBe` [[], [Take 0, Carry 0 (Vector3 0 1 0)]]

  it "does not count the jump between two devices as a movement" $
    last (run [bareAt 0 False, bareAt 0 True, at 0.5 False]) `shouldBe` [Release 0 (Vector3 0 0 0)]

  it "does not pick up a ball when a closed hand appears" $
    run [Nothing, at 0 True, at 0 True] `shouldBe` [[], [], []]
