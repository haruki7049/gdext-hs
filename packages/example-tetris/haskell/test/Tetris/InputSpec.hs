module Tetris.InputSpec (spec) where

import Godot.Enumeration (fromRaw)
import Godot.Enums.J (JoyAxis (..), JoyButton (..))
import Godot.Enums.K (Key (..))
import Test.Hspec
import Tetris.Input

-- | Sends the events one after another, and collects what the actions did.
run :: [Raw] -> [(Action, Bool)]
run = snd . foldl' step (newTracker, [])
  where
    step (t, acc) raw = let (events, t') = translate raw t in (t', acc ++ events)

spec :: Spec
spec = do
  describe "keys" $ do
    it "maps the arrow keys" $
      run [RawKey KeyLeft True False, RawKey KeyLeft False False]
        `shouldBe` [(ActLeft, True), (ActLeft, False)]
    it "maps the letters by their physical keycodes" $
      run [RawKey KeyZ True False, RawKey KeyX True False, RawKey KeyC True False, RawKey KeySpace True False]
        `shouldBe` [(ActRotateCCW, True), (ActRotateCW, True), (ActHold, True), (ActHardDrop, True)]
    it "rotates with Up as well as X" $
      run [RawKey KeyUp True False] `shouldBe` [(ActRotateCW, True)]
    it "pauses with Escape and P, and restarts with Enter" $
      run [RawKey KeyEscape True False, RawKey KeyEscape False False, RawKey KeyP True False, RawKey KeyEnter True False]
        `shouldBe` [(ActPause, True), (ActPause, False), (ActPause, True), (ActRestart, True)]
    it "does not pause again while another key of the pause is held" $
      run [RawKey KeyEscape True False, RawKey KeyP True False] `shouldBe` [(ActPause, True)]
    it "ignores the repeats of the system" $
      run [RawKey KeyRight True False, RawKey KeyRight True True, RawKey KeyRight True True]
        `shouldBe` [(ActRight, True)]
    it "ignores keys it does not know" $
      run [RawKey KeyA True False] `shouldBe` []
    it "keeps an action down until every key of it is up" $
      -- X and Up both rotate clockwise
      run [RawKey KeyX True False, RawKey KeyUp True False, RawKey KeyX False False, RawKey KeyUp False False]
        `shouldBe` [(ActRotateCW, True), (ActRotateCW, False)]
    it "maps the shift keys and C to the hold" $
      run [RawKey KeyShift True False] `shouldBe` [(ActHold, True)]
  describe "gamepad buttons" $ do
    it "maps the face buttons to the rotations" $
      run [RawButton JoyButtonA True, RawButton JoyButtonB True] `shouldBe` [(ActRotateCW, True), (ActRotateCCW, True)]
    it "maps the pad to moves and drops" $
      run (map (`RawButton` True) [JoyButtonDpadLeft, JoyButtonDpadRight, JoyButtonDpadDown, JoyButtonDpadUp])
        `shouldBe` [(ActLeft, True), (ActRight, True), (ActSoftDrop, True), (ActHardDrop, True)]
    it "maps the shoulders to the hold and Start to the pause" $
      run [RawButton JoyButtonLeftShoulder True, RawButton JoyButtonLeftShoulder False, RawButton JoyButtonRightShoulder True, RawButton JoyButtonStart True]
        `shouldBe` [(ActHold, True), (ActHold, False), (ActHold, True), (ActPause, True)]
    it "reports a release" $
      run [RawButton JoyButtonDpadLeft True, RawButton JoyButtonDpadLeft False] `shouldBe` [(ActLeft, True), (ActLeft, False)]
    it "ignores buttons it does not know" $
      run [RawButton JoyButtonY True, RawButton (fromRaw 99) True] `shouldBe` []
    it "holds an action while the key or the pad holds it" $
      run [RawKey KeyLeft True False, RawButton JoyButtonDpadLeft True, RawKey KeyLeft False False, RawButton JoyButtonDpadLeft False]
        `shouldBe` [(ActLeft, True), (ActLeft, False)]
  describe "left stick" $ do
    it "does nothing within the dead zone" $
      run [RawAxis JoyAxisLeftX 0.1, RawAxis JoyAxisLeftX (-0.3), RawAxis JoyAxisLeftX 0.49, RawAxis JoyAxisLeftY 0.49] `shouldBe` []
    it "moves left and right past the threshold" $
      run [RawAxis JoyAxisLeftX (-0.5), RawAxis JoyAxisLeftX 0, RawAxis JoyAxisLeftX 0.5, RawAxis JoyAxisLeftX 0]
        `shouldBe` [(ActLeft, True), (ActLeft, False), (ActRight, True), (ActRight, False)]
    it "does not repeat the press while the stick is held" $
      run [RawAxis JoyAxisLeftX (-0.6), RawAxis JoyAxisLeftX (-0.8), RawAxis JoyAxisLeftX (-1), RawAxis JoyAxisLeftX (-0.7)]
        `shouldBe` [(ActLeft, True)]
    it "lets go only below the lower threshold, so the edge does not flicker" $
      run [RawAxis JoyAxisLeftX (-0.6), RawAxis JoyAxisLeftX (-0.4), RawAxis JoyAxisLeftX (-0.45), RawAxis JoyAxisLeftX (-0.3)]
        `shouldBe` [(ActLeft, True), (ActLeft, False)]
    it "does not press again at the upper threshold after a small step back" $
      run [RawAxis JoyAxisLeftX 0.9, RawAxis JoyAxisLeftX 0.45, RawAxis JoyAxisLeftX 0.55] `shouldBe` [(ActRight, True)]
    it "switches from one side to the other at once" $
      run [RawAxis JoyAxisLeftX (-0.9), RawAxis JoyAxisLeftX 0.9]
        `shouldBe` [(ActLeft, True), (ActLeft, False), (ActRight, True)]
    it "soft drops with the stick down, but does nothing when it is pushed up" $
      run [RawAxis JoyAxisLeftY 0.9, RawAxis JoyAxisLeftY 0, RawAxis JoyAxisLeftY (-1)] `shouldBe` [(ActSoftDrop, True), (ActSoftDrop, False)]
    it "ignores the other axes, like the right stick and the triggers" $
      run [RawAxis JoyAxisRightX 1, RawAxis JoyAxisRightY (-1), RawAxis JoyAxisTriggerLeft 1, RawAxis JoyAxisTriggerRight 1] `shouldBe` []
    it "holds left while the stick or the pad holds it" $
      run [RawAxis JoyAxisLeftX (-1), RawButton JoyButtonDpadLeft True, RawAxis JoyAxisLeftX 0, RawButton JoyButtonDpadLeft False]
        `shouldBe` [(ActLeft, True), (ActLeft, False)]
  describe "axisPress" $ do
    it "is at rest below the threshold" $ axisPress 0 0.49 `shouldBe` 0
    it "presses at the threshold" $ axisPress 0 0.5 `shouldBe` 1
    it "keeps the direction above the release threshold" $ axisPress 1 0.36 `shouldBe` 1
    it "rests below the release threshold" $ axisPress 1 0.34 `shouldBe` 0
