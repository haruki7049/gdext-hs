module Tetris.BoardSpec (spec) where

import Test.Hspec
import Tetris.Board
import Tetris.Piece

fullRow :: Int -> [Cell]
fullRow y = [(x, y) | x <- [0 .. width - 1]]

spec :: Spec
spec = do
  describe "fits" $ do
    it "accepts free cells inside of the field" $
      fits empty [(0, 0), (width - 1, height - 1)] `shouldBe` True
    it "refuses cells outside of the field" $ do
      fits empty [(-1, 5)] `shouldBe` False
      fits empty [(width, 5)] `shouldBe` False
      fits empty [(0, height)] `shouldBe` False
      fits empty [(0, -1)] `shouldBe` False
    it "refuses taken cells" $
      fits (place T [(4, 10)] empty) [(4, 10)] `shouldBe` False
  describe "clearLines" $ do
    it "clears nothing on an empty board" $
      fst (clearLines empty) `shouldBe` 0
    it "removes a full row and drops what is above it" $ do
      let board = place L [(2, height - 2)] (place I (fullRow (height - 1)) empty)
          (count, after) = clearLines board
      count `shouldBe` 1
      cellAt after (2, height - 1) `shouldBe` Just (Just L)
      cellAt after (2, height - 2) `shouldBe` Just Nothing
    it "keeps rows which are not full" $ do
      let board = place I (take (width - 1) (fullRow (height - 1))) empty
      fst (clearLines board) `shouldBe` 0
      clearLines board `shouldBe` (0, board)
    it "removes four rows at once, even when they are apart" $ do
      let board = place O (concatMap fullRow [height - 4, height - 3, height - 2, height - 1]) empty
      fst (clearLines board) `shouldBe` 4
      snd (clearLines board) `shouldBe` empty
    it "removes rows which are not next to each other" $ do
      let board = place J (fullRow (height - 1) ++ fullRow (height - 3) ++ [(0, height - 2)]) empty
          (count, after) = clearLines board
      count `shouldBe` 2
      cellAt after (0, height - 1) `shouldBe` Just (Just J)
      cellAt after (1, height - 1) `shouldBe` Just Nothing
    it "keeps the size of the board" $
      length (rows (snd (clearLines (place I (fullRow 5) empty)))) `shouldBe` height
