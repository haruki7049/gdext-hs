-- | The seven tetrominoes, their rotations and the wall kicks of the Super
-- Rotation System (SRS).
--
-- Coordinates are @(x, y)@ with @y@ growing downwards, as on the screen.
module Tetris.Piece
  ( Kind (..),
    Rotation (..),
    Cell,
    Piece (..),
    allKinds,
    spawn,
    cells,
    shape,
    moveBy,
    rotateCW,
    rotateCCW,
    kicks,
  )
where

-- | The seven tetrominoes.
data Kind = I | O | T | S | Z | J | L
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | How far a piece is turned clockwise from its spawn orientation.
data Rotation = R0 | R1 | R2 | R3
  deriving (Eq, Ord, Show, Enum, Bounded)

type Cell = (Int, Int)

-- | A piece on the board: the top left corner of its bounding box and its
-- orientation.
data Piece = Piece
  { pieceKind :: Kind,
    pieceRotation :: Rotation,
    piecePosition :: Cell
  }
  deriving (Eq, Show)

allKinds :: [Kind]
allKinds = [minBound .. maxBound]

-- | A new piece in the middle of the top of the board. @I@ and @O@ live in a box
-- of 4x4 cells, the others in a box of 3x3.
spawn :: Kind -> Piece
spawn kind = Piece kind R0 (3, 0)

-- | The cells of a piece on the board.
cells :: Piece -> [Cell]
cells (Piece kind rotation (px, py)) =
  [(px + x, py + y) | (x, y) <- shape kind rotation]

-- | The cells of a kind in an orientation, relative to the box.
shape :: Kind -> Rotation -> [Cell]
shape O _ = spawnShape O
shape kind rotation = iterate (map turn) (spawnShape kind) !! fromEnum rotation
  where
    n = boxSize kind
    -- A quarter turn clockwise inside of the box
    turn (x, y) = (n - 1 - y, x)

boxSize :: Kind -> Int
boxSize I = 4
boxSize O = 4
boxSize _ = 3

-- | The orientation which the piece has when it appears. @O@ looks the same
-- when turned, so every orientation of it is this one.
spawnShape :: Kind -> [Cell]
spawnShape I = [(0, 1), (1, 1), (2, 1), (3, 1)]
spawnShape O = [(1, 0), (2, 0), (1, 1), (2, 1)]
spawnShape T = [(1, 0), (0, 1), (1, 1), (2, 1)]
spawnShape S = [(1, 0), (2, 0), (0, 1), (1, 1)]
spawnShape Z = [(0, 0), (1, 0), (1, 1), (2, 1)]
spawnShape J = [(0, 0), (0, 1), (1, 1), (2, 1)]
spawnShape L = [(2, 0), (0, 1), (1, 1), (2, 1)]

moveBy :: Cell -> Piece -> Piece
moveBy (dx, dy) piece = piece {piecePosition = (x + dx, y + dy)}
  where
    (x, y) = piecePosition piece

-- | The pieces which a turn may end in, in order of preference: one for each
-- kick. A piece which does not turn (@O@) has only itself.
rotateCW, rotateCCW :: Piece -> [Piece]
rotateCW = rotateWith 1
rotateCCW = rotateWith 3

-- | The turned piece, moved by each of the kicks in order of preference.
rotateWith :: Int -> Piece -> [Piece]
rotateWith turns piece
  | pieceKind piece == O = [piece]
  | otherwise = [moveBy offset turned | offset <- kicks (pieceKind piece) from to]
  where
    from = pieceRotation piece
    to = toEnum ((fromEnum from + turns) `mod` 4)
    turned = piece {pieceRotation = to}

-- | The offsets of the wall kicks of SRS, in the order to try them, for a turn
-- from one orientation to another one next to it.
kicks :: Kind -> Rotation -> Rotation -> [Cell]
kicks kind from to
  | to == next from = clockwise kind from
  | otherwise = map negateCell (clockwise kind to)
  where
    next rotation = toEnum ((fromEnum rotation + 1) `mod` 4)
    negateCell (x, y) = (negate x, negate y)

-- | The kicks of the turns clockwise, from the table of SRS. The table counts
-- @y@ upwards, so it is flipped here.
clockwise :: Kind -> Rotation -> [Cell]
clockwise kind from = [(x, negate y) | (x, y) <- table kind from]
  where
    table I R0 = [(0, 0), (-2, 0), (1, 0), (-2, -1), (1, 2)]
    table I R1 = [(0, 0), (-1, 0), (2, 0), (-1, 2), (2, -1)]
    table I R2 = [(0, 0), (2, 0), (-1, 0), (2, 1), (-1, -2)]
    table I R3 = [(0, 0), (1, 0), (-2, 0), (1, -2), (-2, 1)]
    table _ R0 = [(0, 0), (-1, 0), (-1, 1), (0, -2), (-1, -2)]
    table _ R1 = [(0, 0), (1, 0), (1, -1), (0, 2), (1, 2)]
    table _ R2 = [(0, 0), (1, 0), (1, 1), (0, -2), (1, -2)]
    table _ R3 = [(0, 0), (-1, 0), (-1, -1), (0, 2), (-1, 2)]
