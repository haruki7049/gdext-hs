-- | The field: a grid of settled cells. The top 'hiddenRows' rows are above the
-- visible field, where the pieces appear.
module Tetris.Board
  ( Board,
    width,
    height,
    hiddenRows,
    empty,
    cellAt,
    rows,
    fits,
    place,
    clearLines,
  )
where

import Tetris.Piece (Cell, Kind)

newtype Board = Board [[Maybe Kind]]
  deriving (Eq, Show)

width, height, hiddenRows :: Int
width = 10

-- | Visible rows and hidden ones
height = 22

hiddenRows = 2

empty :: Board
empty = Board (replicate height emptyRow)

emptyRow :: [Maybe Kind]
emptyRow = replicate width Nothing

-- | What is in a cell. Outside of the field, every cell is taken.
cellAt :: Board -> Cell -> Maybe (Maybe Kind)
cellAt (Board grid) (x, y)
  | x < 0 || x >= width || y < 0 || y >= height = Nothing
  | otherwise = Just (grid !! y !! x)

rows :: Board -> [[Maybe Kind]]
rows (Board grid) = grid

-- | Whether all the cells are inside of the field and free. Above the field is
-- out of it.
fits :: Board -> [Cell] -> Bool
fits board = all free
  where
    free cell = cellAt board cell == Just Nothing

-- | Fills cells of the board.
place :: Kind -> [Cell] -> Board -> Board
place kind cs (Board grid) =
  Board [[if (x, y) `elem` cs then Just kind else c | (x, c) <- zip [0 ..] row] | (y, row) <- zip [0 ..] grid]

-- | Removes the full rows, and tells how many were removed.
clearLines :: Board -> (Int, Board)
clearLines (Board grid) = (cleared, Board (replicate cleared emptyRow ++ kept))
  where
    kept = filter (elem Nothing) grid
    cleared = length grid - length kept
