module Tetris.GameSpec (spec) where

import Test.Hspec
import qualified Tetris.Board as Board
import Tetris.Control (Effect (..), apply)
import Tetris.Game
import Tetris.Piece

fresh :: Game
fresh = newGame 1

-- | The cells of the board which are taken.
taken :: Game -> Int
taken = length . concatMap (filter id . map (/= Nothing)) . Board.rows . board

-- | Fills the cells of rows with a kind.
fill :: [(Int, Int)] -> Game -> Game
fill cs g = g {board = Board.place J cs (board g)}

row :: Int -> [Int] -> [(Int, Int)]
row y xs = [(x, y) | x <- xs]

spec :: Spec
spec = do
  describe "newGame" $ do
    it "starts playing, with a piece in the field and nothing else" $ do
      phase fresh `shouldBe` Playing
      score fresh `shouldBe` 0
      linesCleared fresh `shouldBe` 0
      held fresh `shouldBe` Nothing
      taken fresh `shouldBe` 0
    it "is the same game for the same seed" $
      nextKinds 5 (newGame 9) `shouldBe` nextKinds 5 (newGame 9)
    it "shows the next three pieces" $
      length (nextKinds 3 fresh) `shouldBe` 3
  describe "moving" $ do
    it "moves the piece sideways" $ do
      let (x, y) = piecePosition (piece fresh)
      piecePosition (piece (command MoveLeft fresh)) `shouldBe` (x - 1, y)
      piecePosition (piece (command MoveRight fresh)) `shouldBe` (x + 1, y)
    it "stops at the walls" $ do
      let atLeft = iterate (command MoveLeft) fresh !! 20
          atRight = iterate (command MoveRight) fresh !! 20
      minimum (map fst (cells (piece atLeft))) `shouldBe` 0
      maximum (map fst (cells (piece atRight))) `shouldBe` Board.width - 1
    it "stops at the cells which are taken" $ do
      let g = fill (row 1 [2] ++ row 2 [2]) fresh {piece = (spawn T) {piecePosition = (3, 1)}}
      piecePosition (piece (command MoveLeft g)) `shouldBe` (3, 1)
  describe "rotating" $ do
    it "turns the piece" $ do
      pieceRotation (piece (command RotateCW fresh {piece = spawn T})) `shouldBe` R1
      pieceRotation (piece (command RotateCCW fresh {piece = spawn T})) `shouldBe` R3
    it "kicks a vertical I piece off the wall" $ do
      let g = fresh {piece = Piece I R1 (-2, 5)}
          turned = piece (command RotateCCW g)
      pieceRotation turned `shouldBe` R0
      piecePosition turned `shouldBe` (0, 5)
      all (\(x, _) -> x >= 0) (cells turned) `shouldBe` True
    it "kicks a piece off the right wall" $ do
      let g = fresh {piece = Piece I R1 (Board.width - 3, 5)}
          turned = piece (command RotateCW g)
      pieceRotation turned `shouldBe` R2
      all (\(x, _) -> x < Board.width) (cells turned) `shouldBe` True
    it "turns a vertical I piece which stands on the floor" $ do
      let g = fresh {piece = Piece I R1 (3, Board.height - 4)}
          turned = piece (command RotateCW g)
      pieceRotation turned `shouldBe` R2
      all (\(_, y) -> y < Board.height) (cells turned) `shouldBe` True
    it "kicks a T piece off the left wall" $ do
      let turned = piece (command RotateCW fresh {piece = Piece T R1 (-1, 5)})
      pieceRotation turned `shouldBe` R2
      piecePosition turned `shouldBe` (0, 5)
    it "does not turn into a wall when every kick is blocked" $ do
      -- A vertical I piece in a shaft of width 1, closed above
      let shaft = concat [row y ([0 .. 3] ++ [5 .. 9]) | y <- [10 .. 21]] ++ row 9 [0 .. 9]
          g = fill shaft fresh {piece = Piece I R1 (2, 10)}
      piece (command RotateCW g) `shouldBe` piece g
  describe "dropping" $ do
    it "lands the ghost on the floor of an empty field" $
      maximum (map snd (cells (ghost fresh))) `shouldBe` Board.height - 1
    it "lands the ghost on top of the stack" $ do
      let g = fill (row 21 [0 .. 9]) fresh
      maximum (map snd (cells (ghost g))) `shouldBe` Board.height - 2
    it "puts the hard dropped piece where the ghost was" $ do
      let g = fresh
          landed = cells (ghost g)
          afterwards = command HardDrop g
      all (\c -> Board.cellAt (board afterwards) c == Just (Just (pieceKind (piece g)))) landed `shouldBe` True
      taken afterwards `shouldBe` 4
    it "scores two points for every row of a hard drop" $ do
      let distance = snd (piecePosition (ghost fresh)) - snd (piecePosition (piece fresh))
      score (command HardDrop fresh) `shouldBe` 2 * distance
    it "brings the next piece afterwards a hard drop" $ do
      let next = next1 fresh
      pieceKind (piece (command HardDrop fresh)) `shouldBe` next
  describe "clearing lines" $ do
    it "clears one line and scores it with the level" $ do
      let g = fill (row 21 ([0, 1, 2] ++ [7, 8, 9])) fresh {piece = Piece I R0 (3, 0)}
          afterwards = command HardDrop g
      linesCleared afterwards `shouldBe` 1
      taken afterwards `shouldBe` 0
      score afterwards `shouldBe` 100 + 2 * (Board.height - 2)
    it "scores a tetris with 800 points" $ do
      let stack = concat [row y [0 .. 8] | y <- [18 .. 21]]
          g = fill stack fresh {piece = Piece I R1 (7, 0)}
          afterwards = command HardDrop g
      linesCleared afterwards `shouldBe` 4
      taken afterwards `shouldBe` 0
      score afterwards `shouldBe` 800 + 2 * (Board.height - 4)
    it "scores 100, 300, 500 and 800 for one to four lines" $
      map lineScore [1, 2, 3, 4] `shouldBe` [100, 300, 500, 800]
    it "multiplies the score by the level" $ do
      let stack = row 21 ([0, 1, 2] ++ [7, 8, 9])
          g = (fill stack fresh {piece = Piece I R0 (3, 0)}) {linesCleared = 10}
      score (command HardDrop g) `shouldBe` 200 + 2 * (Board.height - 2)
    it "drops what is above the cleared line" $ do
      let g = fill (row 21 ([0, 1, 2] ++ [7, 8, 9]) ++ [(0, 20)]) fresh {piece = Piece I R0 (3, 0)}
          afterwards = command HardDrop g
      Board.cellAt (board afterwards) (0, 21) `shouldBe` Just (Just J)
  describe "levels and gravity" $ do
    it "goes up every ten lines, to 15" $ do
      map (\n -> level fresh {linesCleared = n}) [0, 9, 10, 19, 20, 140, 149, 150, 500]
        `shouldBe` [1, 1, 2, 2, 3, 15, 15, 15, 15]
    it "takes one second per row at level 1" $
      gravity 1 `shouldBe` 1
    it "gets faster with every level" $
      and (zipWith (>) (map gravity [1 .. 14]) (map gravity [2 .. 15])) `shouldBe` True
    it "makes the pieces fall faster at a higher level" $ do
      let y g = snd (piecePosition (piece g))
          later = update 0.3 fresh {linesCleared = 100}
      y later `shouldSatisfy` (> y (update 0.3 fresh))
  describe "falling" $ do
    it "drops one row afterwards one second at level 1" $ do
      let y g = snd (piecePosition (piece g))
      y (update 0.5 fresh) `shouldBe` y fresh
      y (update 0.5 (update 0.5 fresh)) `shouldBe` y fresh + 1
      y (update 2.5 fresh) `shouldBe` y fresh + 2
    it "falls 20 times as fast while soft dropping, and scores a point for a row" $ do
      let y g = snd (piecePosition (piece g))
          soft = update 0.52 (setSoftDrop True fresh)
      y soft `shouldBe` y fresh + 10
      score soft `shouldBe` 10
    it "does not score a soft drop which is let go" $
      score (update 0.5 (setSoftDrop False (setSoftDrop True fresh))) `shouldBe` 0
  describe "locking" $ do
    let onFloor = fresh {piece = ghost fresh}
        locked g = taken g > 0
    it "waits for the lock delay on the ground" $ do
      locked (update 0.4 onFloor) `shouldBe` False
      locked (update 0.4 (update 0.4 onFloor)) `shouldBe` True
    it "locks a piece which rests on the stack" $ do
      let g = fill (row 21 [0 .. 9]) fresh
      locked (update 0.6 g {piece = ghost g}) `shouldBe` True
    it "gives a move the time to slide the piece before it locks" $ do
      let g = command MoveLeft (update 0.4 onFloor)
      locked (update 0.4 g) `shouldBe` False
    it "does not postpone the lock forever" $ do
      let step i g = update 0.3 (command (if even (i :: Int) then MoveLeft else MoveRight) g)
          states = scanl (flip step) onFloor [0 .. 60]
      any locked states `shouldBe` True
    it "postpones the lock at most 15 times" $ do
      let step i g = update 0.3 (command (if even (i :: Int) then MoveLeft else MoveRight) g)
          states = scanl (flip step) onFloor [0 .. 60]
          firstLock = length (takeWhile (not . locked) states)
      firstLock `shouldSatisfy` (>= maxLockResets)
      firstLock `shouldSatisfy` (<= maxLockResets + 3)
    it "does not postpone the lock by turning an O piece, which does not change" $ do
      let g = update 0.3 fresh {piece = ghost fresh {piece = spawn O}}
      command RotateCW g `shouldBe'` g
      lockResets (command RotateCCW g) `shouldBe` 0
    it "locks at once when the piece is dropped by hand" $
      locked (command HardDrop fresh) `shouldBe` True
  describe "holding" $ do
    it "keeps the piece and brings the next one" $ do
      let first = pieceKind (piece fresh)
          second = next1 fresh
          g = command Hold fresh
      held g `shouldBe` Just first
      pieceKind (piece g) `shouldBe` second
    it "swaps with the held piece" $ do
      let dropped = command HardDrop (command Hold fresh)
          g = command Hold dropped
      pieceKind (piece g) `shouldBe` pieceKind (piece fresh)
      held g `shouldBe` Just (pieceKind (piece dropped))
    it "can be used only once for a piece" $ do
      let once = command Hold fresh
          twice = command Hold once
      piece twice `shouldBe` piece once
      held twice `shouldBe` held once
    it "can be used again for the next piece" $ do
      let once = command Hold fresh
          next = command Hold (command HardDrop once)
      held next `shouldNotBe` held once
    it "starts the held piece again at the top" $ do
      let g = command Hold (command HardDrop (command Hold fresh))
      piecePosition (piece g) `shouldSatisfy` (\(x, y) -> x == 3 && y <= 1)
    it "is forgotten by a new game" $
      held (restart (command Hold fresh)) `shouldBe` Nothing
  describe "game over" $ do
    it "ends when a piece is locked above the field" $ do
      let g = fill (concat [row y [3 .. 6] | y <- [2 .. 21]]) fresh {piece = spawn O}
      phase (command HardDrop g) `shouldBe` GameOver
    it "ends when the next piece has no room" $ do
      let g = fill (concat [row y [3 .. 6] | y <- [3 .. 21]]) fresh {piece = spawn T}
      phase (command HardDrop g) `shouldBe` GameOver
    it "ignores commands and time" $ do
      let over = fill (concat [row y [3 .. 6] | y <- [2 .. 21]]) fresh {piece = spawn O}
          dead = command HardDrop over
      command MoveLeft dead `shouldBe'` dead
      update 5 dead `shouldBe'` dead
    it "starts a new game with the pause button" $ do
      let dead = (fresh {phase = GameOver, score = 500})
          again = apply Pause dead
      phase again `shouldBe` Playing
      score again `shouldBe` 0
      taken again `shouldBe` 0
    it "does not start the same game again" $
      nextKinds 7 (restart fresh) `shouldNotBe` nextKinds 7 fresh
    it "goes on with a soft drop which is held" $ do
      softDrop (restart (setSoftDrop True fresh)) `shouldBe` True
      softDrop (restart fresh) `shouldBe` False
  describe "pausing" $ do
    it "stops the time and the commands" $ do
      let paused = togglePause fresh
      phase paused `shouldBe` Paused
      piece (update 5 paused) `shouldBe` piece paused
      piece (command MoveLeft paused) `shouldBe` piece paused
    it "resumes" $
      phase (togglePause (togglePause fresh)) `shouldBe` Playing
  where
    next1 g = case nextKinds 1 g of k : _ -> k; [] -> error "empty bag"
    shouldBe' a b = (phase a, piece a, score a, taken a) `shouldBe` (phase b, piece b, score b, taken b)
