module Tetris.InputSpec (spec) where

import Test.Hspec
import Tetris.Input

-- | Sends the events one after another, and collects what the actions did.
run :: [Raw] -> [(Action, Bool)]
run = snd . foldl' step (newTracker, [])
  where
    step (t, acc) raw = let (events, t') = translate raw t in (t', acc ++ events)

left, right, up :: Int
left = 4194319
right = 4194321
up = 4194320

spec :: Spec
spec = do
  describe "keys" $ do
    it "maps the arrow keys" $
      run [RawKey (fromIntegral left) True False, RawKey (fromIntegral left) False False]
        `shouldBe` [(ActLeft, True), (ActLeft, False)]
    it "maps the letters by their physical keycodes" $
      run [RawKey 90 True False, RawKey 88 True False, RawKey 67 True False, RawKey 32 True False]
        `shouldBe` [(ActRotateCCW, True), (ActRotateCW, True), (ActHold, True), (ActHardDrop, True)]
    it "rotates with Up as well as X" $
      run [RawKey (fromIntegral up) True False] `shouldBe` [(ActRotateCW, True)]
    it "pauses with Escape and P, and restarts with Enter" $
      run [RawKey 4194305 True False, RawKey 4194305 False False, RawKey 80 True False, RawKey 4194309 True False]
        `shouldBe` [(ActPause, True), (ActPause, False), (ActPause, True), (ActRestart, True)]
    it "does not pause again while another key of the pause is held" $
      run [RawKey 4194305 True False, RawKey 80 True False] `shouldBe` [(ActPause, True)]
    it "ignores the repeats of the system" $
      run [RawKey (fromIntegral right) True False, RawKey (fromIntegral right) True True, RawKey (fromIntegral right) True True]
        `shouldBe` [(ActRight, True)]
    it "ignores keys it does not know" $
      run [RawKey 65 True False] `shouldBe` []
    it "keeps an action down until every key of it is up" $
      -- X and Up both rotate clockwise
      run [RawKey 88 True False, RawKey (fromIntegral up) True False, RawKey 88 False False, RawKey (fromIntegral up) False False]
        `shouldBe` [(ActRotateCW, True), (ActRotateCW, False)]
    it "maps the shift keys and C to the hold" $
      run [RawKey 4194325 True False] `shouldBe` [(ActHold, True)]
  describe "gamepad buttons" $ do
    it "maps the face buttons to the rotations" $
      run [RawButton 0 True, RawButton 1 True] `shouldBe` [(ActRotateCW, True), (ActRotateCCW, True)]
    it "maps the pad to moves and drops" $
      run (map (`RawButton` True) [13, 14, 12, 11])
        `shouldBe` [(ActLeft, True), (ActRight, True), (ActSoftDrop, True), (ActHardDrop, True)]
    it "maps the shoulders to the hold and Start to the pause" $
      run [RawButton 9 True, RawButton 9 False, RawButton 10 True, RawButton 6 True]
        `shouldBe` [(ActHold, True), (ActHold, False), (ActHold, True), (ActPause, True)]
    it "reports a release" $
      run [RawButton 13 True, RawButton 13 False] `shouldBe` [(ActLeft, True), (ActLeft, False)]
    it "ignores buttons it does not know" $
      run [RawButton 3 True, RawButton 99 True] `shouldBe` []
    it "holds an action while the key or the pad holds it" $
      run [RawKey (fromIntegral left) True False, RawButton 13 True, RawKey (fromIntegral left) False False, RawButton 13 False]
        `shouldBe` [(ActLeft, True), (ActLeft, False)]
  describe "left stick" $ do
    it "does nothing within the dead zone" $
      run [RawAxis 0 0.1, RawAxis 0 (-0.3), RawAxis 0 0.49, RawAxis 1 0.49] `shouldBe` []
    it "moves left and right past the threshold" $
      run [RawAxis 0 (-0.5), RawAxis 0 0, RawAxis 0 0.5, RawAxis 0 0]
        `shouldBe` [(ActLeft, True), (ActLeft, False), (ActRight, True), (ActRight, False)]
    it "does not repeat the press while the stick is held" $
      run [RawAxis 0 (-0.6), RawAxis 0 (-0.8), RawAxis 0 (-1), RawAxis 0 (-0.7)]
        `shouldBe` [(ActLeft, True)]
    it "lets go only below the lower threshold, so the edge does not flicker" $
      run [RawAxis 0 (-0.6), RawAxis 0 (-0.4), RawAxis 0 (-0.45), RawAxis 0 (-0.3)]
        `shouldBe` [(ActLeft, True), (ActLeft, False)]
    it "does not press again at the upper threshold after a small step back" $
      run [RawAxis 0 0.9, RawAxis 0 0.45, RawAxis 0 0.55] `shouldBe` [(ActRight, True)]
    it "switches from one side to the other at once" $
      run [RawAxis 0 (-0.9), RawAxis 0 0.9]
        `shouldBe` [(ActLeft, True), (ActLeft, False), (ActRight, True)]
    it "soft drops with the stick down, but does nothing when it is pushed up" $
      run [RawAxis 1 0.9, RawAxis 1 0, RawAxis 1 (-1)] `shouldBe` [(ActSoftDrop, True), (ActSoftDrop, False)]
    it "ignores the other axes, like the right stick and the triggers" $
      run [RawAxis 2 1, RawAxis 3 (-1), RawAxis 4 1, RawAxis 5 1] `shouldBe` []
    it "holds left while the stick or the pad holds it" $
      run [RawAxis 0 (-1), RawButton 13 True, RawAxis 0 0, RawButton 13 False]
        `shouldBe` [(ActLeft, True), (ActLeft, False)]
  describe "axisPress" $ do
    it "is at rest below the threshold" $ axisPress 0 0.49 `shouldBe` 0
    it "presses at the threshold" $ axisPress 0 0.5 `shouldBe` 1
    it "keeps the direction above the release threshold" $ axisPress 1 0.36 `shouldBe` 1
    it "rests below the release threshold" $ axisPress 1 0.34 `shouldBe` 0
