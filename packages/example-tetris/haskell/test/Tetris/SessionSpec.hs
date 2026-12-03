module Tetris.SessionSpec (spec) where

import Test.Hspec
import Tetris.Game (Phase (..), phase, score)
import Tetris.Session
import Tetris.Smoke (lastFrame, script)

-- | One frame of the node, with the events of the smoke test reaching it.
frameOf :: Session -> Session
frameOf session = advanceFrame (1 / 60) (foldl (flip onEvent) begun events)
  where
    (begun, events) = startFrame session

frames :: Int -> Session -> Session
frames n = (!! n) . iterate frameOf

spec :: Spec
spec = describe "Session" $ do
  it "sends no events without the smoke test" $
    snd (startFrame (newSession False 1)) `shouldSatisfy` null

  it "notes nothing without the smoke test" $
    smokeLog (frames 3 (newSession False 1)) `shouldBe` Nothing

  it "counts the frames and the events of the smoke test" $
    fmap received (smokeLog (frames lastFrame (newSession True 12345)))
      `shouldBe` Just (length script)

  it "gives its verdict in the last frame only" $ do
    verdict (frames (lastFrame - 1) (newSession True 12345)) `shouldSatisfy` (== Nothing)
    fmap (all snd . snd) (verdict (frames lastFrame (newSession True 12345))) `shouldBe` Just True

  it "plays the script to a new game with a score" $ do
    let end = frames lastFrame (newSession True 12345)
    phase (game end) `shouldBe` Playing
    score (game end) `shouldSatisfy` (> 0)

  it "hands out the texts only when they change" $ do
    let (first, texts) = takeTexts (newSession False 1)
    texts `shouldSatisfy` (/= Nothing)
    snd (takeTexts first) `shouldBe` Nothing
