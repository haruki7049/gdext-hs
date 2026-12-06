module VrSandbox.JudgeSpec (spec) where

import Godot.Types (Vector3 (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import VrSandbox.Judge
  ( Sample (Sample),
    SmokeLog (frame, landed, passed),
    judge,
    newSmokeLog,
    verdict,
  )
import qualified VrSandbox.Smoke as Smoke

-- | A ball at the height and depth, moving up and forward with the speeds.
sample :: Float -> Float -> Float -> Float -> Sample
sample height depth rise forward =
  Sample "controller" 0 (Vector3 0 height depth) (Vector3 0 rise forward) (Vector3 0 height depth)

judged :: Int -> Sample -> SmokeLog -> SmokeLog
judged n s = (!! n) . iterate (judge 0.06 [s])

spec :: Spec
spec = do
  describe "judge" $ do
    it "counts the frames" $
      frame (judged 3 (sample 1 0 0 0) newSmokeLog) `shouldBe` 3

    it "sees a bounce only after the ball has reached the floor" $ do
      passed (judged 1 (sample 1 0 2 0) newSmokeLog) `shouldBe` []
      let low = judge 0.06 [sample 0.05 0 (-3) 0] newSmokeLog
      landed low `shouldBe` [0]
      passed (judge 0.06 [sample 0.2 0 2 0] low) `shouldBe` ["controller: the ball bounces off the floor"]

    it "notes a check once" $ do
      let low = judge 0.06 [sample 0.05 0 (-3) 0] newSmokeLog
      length (passed (judged 5 (sample 0.2 0 2 0) low)) `shouldBe` 1

  describe "verdict" $ do
    it "is given after the last frame only" $
      verdict True (judged 3 (sample 1 0 0 0) newSmokeLog) `shouldBe` Nothing

    it "fails what has not been seen" $ do
      let end = judged (Smoke.lastFrame + 1) (sample 1 0 0 0) newSmokeLog
      fmap (lookup "bare hand: the ball flew away") (verdict True end) `shouldBe` Just (Just False)
      fmap (lookup "the other balls stay in place") (verdict False end) `shouldBe` Just (Just False)
