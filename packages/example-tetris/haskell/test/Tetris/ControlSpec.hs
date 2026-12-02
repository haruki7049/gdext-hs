module Tetris.ControlSpec (spec) where

import Data.List (foldl')
import Test.Hspec
import Tetris.Control
import Tetris.Game
import Tetris.Input (Raw (..))
import Tetris.Piece (Piece (..))

-- | Plays events and the passing of time in order; collects the effects.
data Step = Event Raw | Time Double

play :: [Step] -> [Effect]
play = snd . foldl' go (newControl, [])
  where
    go (c, acc) (Event raw) = let (c', e) = handle raw c in (c', acc ++ e)
    go (c, acc) (Time dt) = let (c', e) = advance dt c in (c', acc ++ e)

key :: Int -> Bool -> Step
key code pressed = Event (RawKey (fromIntegral code) pressed False)

leftKey, rightKey, downKey :: Int
leftKey = 4194319
rightKey = 4194321
downKey = 4194322

spec :: Spec
spec = do
  describe "moving" $ do
    it "moves once at the press" $
      play [key leftKey True] `shouldBe` [Do MoveLeft]
    it "does not repeat before the delay" $
      play [key leftKey True, Time 0.1, Time 0.06] `shouldBe` [Do MoveLeft]
    it "starts repeating after the delay" $
      play [key leftKey True, Time 0.1, Time 0.1] `shouldBe` [Do MoveLeft, Do MoveLeft]
    it "repeats at the rate" $
      play [key rightKey True, Time 0.18, Time 0.06, Time 0.06]
        `shouldBe` replicate 4 (Do MoveRight)
    it "catches up in a long frame" $
      length (play [key leftKey True, Time 0.2, Time 0.26]) `shouldBe` 1 + 6
    it "does not run ahead when the frames are short" $
      length (play (key leftKey True : replicate 100 (Time 0.01))) `shouldBe` 1 + (1 + floor ((1.0 - dasDelay) / arrInterval) :: Int)
    it "stops when the key is let go" $
      play [key leftKey True, Time 0.3, key leftKey False, Time 1] `shouldBe` Do MoveLeft : replicate 3 (Do MoveLeft)
    it "follows the key pressed last" $
      play [key leftKey True, key rightKey True, Time 0.2] `shouldBe` [Do MoveLeft, Do MoveRight, Do MoveRight]
    it "goes back to the first key when the second is let go, with a new delay" $
      play [key leftKey True, key rightKey True, key rightKey False, Time 0.1, Time 0.1]
        `shouldBe` [Do MoveLeft, Do MoveRight, Do MoveLeft]
    it "keeps repeating the newest key when an older one is let go" $
      play [key rightKey True, key leftKey True, Time 0.2, key rightKey False, Time 0.05]
        `shouldBe` [Do MoveRight, Do MoveLeft, Do MoveLeft, Do MoveLeft]
    it "does nothing with time when no key is held" $
      play [Time 1, Time 1] `shouldBe` []
    it "starts the delay again at every press" $
      play [key leftKey True, Time 0.15, key leftKey False, key leftKey True, Time 0.15]
        `shouldBe` [Do MoveLeft, Do MoveLeft]
  describe "the gamepad" $ do
    it "moves with the pad, and repeats" $
      play [Event (RawButton 14 True), Time 0.2] `shouldBe` [Do MoveRight, Do MoveRight]
    it "moves with the stick, and repeats while it is held" $
      play [Event (RawAxis 0 (-0.9)), Time 0.2, Event (RawAxis 0 (-0.95)), Time 0.05]
        `shouldBe` [Do MoveLeft, Do MoveLeft, Do MoveLeft]
    it "stops repeating when the stick returns" $
      play [Event (RawAxis 0 (-0.9)), Event (RawAxis 0 0), Time 1] `shouldBe` [Do MoveLeft]
    it "does not move with a stick in the dead zone" $
      play [Event (RawAxis 0 0.3), Time 1] `shouldBe` []
    it "rotates, holds and drops with the buttons" $
      play (map (Event . (`RawButton` True)) [0, 1, 9, 11])
        `shouldBe` [Do RotateCW, Do RotateCCW, Do Hold, Do HardDrop]
    it "soft drops while the stick is down" $
      play [Event (RawAxis 1 0.8), Event (RawAxis 1 0)] `shouldBe` [SoftDrop True, SoftDrop False]
  describe "other actions" $ do
    it "soft drops while the key is down" $
      play [key downKey True, key downKey False] `shouldBe` [SoftDrop True, SoftDrop False]
    it "does not repeat a rotation or a drop while the key is held" $
      play [key 88 True, Time 1, key 32 True, Time 1] `shouldBe` [Do RotateCW, Do HardDrop]
    it "pauses and restarts" $
      play [key 4194305 True, key 4194309 True] `shouldBe` [Pause, Restart]
    it "does not act on a release of a one-shot key" $
      play [key 88 False, key 32 False] `shouldBe` []
  describe "apply" $ do
    it "moves the piece" $
      xOf (apply (Do MoveLeft) (newGame 3)) `shouldBe` xOf (newGame 3) - 1
    it "sets the soft drop" $
      softDrop (apply (SoftDrop True) (newGame 3)) `shouldBe` True
    it "pauses and resumes" $
      phase (apply Pause (apply Pause (newGame 3))) `shouldBe` Playing
    it "restarts" $
      score (apply Restart (apply (Do HardDrop) (newGame 3))) `shouldBe` 0
  where
    xOf g = fst (piecePosition (piece g))
