module Tetris.PieceSpec (spec) where

import Data.List (nub, sort)
import Test.Hspec
import Tetris.Piece

spec :: Spec
spec = do
  describe "shape" $ do
    it "has four cells for every kind and orientation" $
      sequence_ [length (shape k r) `shouldBe` 4 | k <- allKinds, r <- [minBound .. maxBound]]
    it "has no two cells in one place" $
      sequence_ [length (nub (shape k r)) `shouldBe` 4 | k <- allKinds, r <- [minBound .. maxBound]]
    it "turns the T piece clockwise" $ do
      sort (shape T R0) `shouldBe` sort [(1, 0), (0, 1), (1, 1), (2, 1)]
      sort (shape T R1) `shouldBe` sort [(1, 0), (1, 1), (2, 1), (1, 2)]
      sort (shape T R2) `shouldBe` sort [(0, 1), (1, 1), (2, 1), (1, 2)]
      sort (shape T R3) `shouldBe` sort [(1, 0), (0, 1), (1, 1), (1, 2)]
    it "turns the I piece to a vertical bar and back" $ do
      sort (shape I R1) `shouldBe` [(2, 0), (2, 1), (2, 2), (2, 3)]
      sort (shape I R3) `shouldBe` [(1, 0), (1, 1), (1, 2), (1, 3)]
    it "keeps the O piece where it is" $
      sequence_ [shape O r `shouldBe` shape O R0 | r <- [minBound .. maxBound]]
  describe "spawn" $
    it "puts every piece in the middle of the top" $
      sequence_ [all (\(x, _) -> x >= 3 && x <= 6) (cells (spawn k)) `shouldBe` True | k <- allKinds]
  describe "rotateCW and rotateCCW" $ do
    it "undo each other, when the first kick fits" $
      sequence_
        [ map pieceRotation (take 1 (rotateCCW =<< take 1 (rotateCW p))) `shouldBe` [pieceRotation p]
        | k <- [I, T, S, Z, J, L],
          let p = spawn k
        ]
    it "offers one piece for every kick" $ do
      length (rotateCW (spawn T)) `shouldBe` 5
      length (rotateCCW (spawn I)) `shouldBe` 5
    it "does not turn the O piece, and has no kicks for it" $
      rotateCW (spawn O) `shouldBe` [spawn O]
  describe "kicks" $ do
    it "starts with no offset" $
      sequence_ [take 1 (kicks k a b) `shouldBe` [(0, 0)] | k <- allKinds, (a, b) <- pairs]
    it "has five offsets for every turn" $
      sequence_ [length (kicks k a b) `shouldBe` 5 | k <- allKinds, (a, b) <- pairs]
    it "follows the SRS table for a T piece turning from 0 to R" $
      -- The table counts y upwards; here y grows downwards.
      kicks T R0 R1 `shouldBe` [(0, 0), (-1, 0), (-1, -1), (0, 2), (-1, 2)]
    it "follows the SRS table for an I piece turning from 0 to R" $
      kicks I R0 R1 `shouldBe` [(0, 0), (-2, 0), (1, 0), (-2, 1), (1, -2)]
    it "reverses the offsets for the opposite turn" $
      kicks T R1 R0 `shouldBe` [(0, 0), (1, 0), (1, 1), (0, -2), (1, -2)]
  where
    pairs = [(a, toEnum ((fromEnum a + 1) `mod` 4)) | a <- [minBound .. maxBound]] ++ [(toEnum ((fromEnum a + 1) `mod` 4), a) | a <- [minBound .. maxBound :: Rotation]]
