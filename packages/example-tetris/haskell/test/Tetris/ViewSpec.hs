module Tetris.ViewSpec (spec) where

import Test.Hspec
import qualified Tetris.Board as Board
import Tetris.Game
import Tetris.Piece
import Tetris.View

spec :: Spec
spec = do
  describe "rects" $ do
    it "does not draw the piece which has no room after a block-out" $ do
      let stack = Board.place J [(x, y) | x <- [3 .. 6], y <- [3 .. 21]] (board (newGame 1))
          dead = (newGame 1) {board = stack, piece = Piece T R0 (3, 5), phase = GameOver}
          away = dead {piece = (spawn T) {piecePosition = (3, -10)}}
      rects dead `shouldBe` rects away
    it "draws the piece while playing" $ do
      let g = newGame 1
          away = g {piece = (piece g) {piecePosition = (3, -10)}}
      length (rects g) `shouldSatisfy` (> length (rects away))
