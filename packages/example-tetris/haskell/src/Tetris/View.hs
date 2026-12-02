-- | What the game looks like, as plain data: colored rectangles and texts at
-- places of a window of 'windowWidth' x 'windowHeight' pixels. The Godot side
-- only draws them.
module Tetris.View
  ( Rgba (..),
    Rect (..),
    Label (..),
    windowWidth,
    windowHeight,
    background,
    rects,
    labels,
    kindColor,
  )
where

import qualified Tetris.Board as Board
import Tetris.Game
import Tetris.Piece

data Rgba = Rgba Float Float Float Float
  deriving (Eq, Show)

-- | A filled rectangle: left, top, width, height.
data Rect = Rect Float Float Float Float Rgba
  deriving (Eq, Show)

-- | A text: left, top, width, font size, and the text, centered in the width
-- when the width is not 0.
data Label = Label
  { labelLeft :: Float,
    labelTop :: Float,
    labelWidth :: Float,
    labelSize :: Int,
    labelText :: String
  }
  deriving (Eq, Show)

windowWidth, windowHeight :: Int
windowWidth = 640
windowHeight = 720

background :: Rgba
background = Rgba 0.05 0.06 0.1 1

cellSize, boardLeft, boardTop, miniSize, holdLeft, nextLeft :: Float
cellSize = 32
boardLeft = 160
boardTop = 40
miniSize = 24
holdLeft = 24
nextLeft = 508

-- | The colors of the guideline.
kindColor :: Kind -> Rgba
kindColor kind = case kind of
  I -> Rgba 0.0 0.9 0.95 1
  O -> Rgba 0.97 0.87 0.1 1
  T -> Rgba 0.7 0.25 0.85 1
  S -> Rgba 0.25 0.85 0.3 1
  Z -> Rgba 0.95 0.2 0.2 1
  J -> Rgba 0.2 0.35 0.95 1
  L -> Rgba 0.98 0.58 0.1 1

rects :: Game -> [Rect]
rects game =
  boardBackdrop
    ++ settled
    ++ ghostCells
    ++ current
    ++ holdBox
    ++ nextBoxes
    ++ shade
  where
    visible = Board.height - Board.hiddenRows
    boardBackdrop =
      Rect boardLeft boardTop (cellSize * fromIntegral Board.width) (cellSize * fromIntegral visible) (Rgba 0.1 0.11 0.17 1)
        : [ Rect (boardLeft + cellSize * fromIntegral x) boardTop 1 (cellSize * fromIntegral visible) (Rgba 1 1 1 0.05)
          | x <- [1 .. Board.width - 1]
          ]
        ++ [ Rect boardLeft (boardTop + cellSize * fromIntegral y) (cellSize * fromIntegral Board.width) 1 (Rgba 1 1 1 0.05)
           | y <- [1 .. visible - 1]
           ]
    settled =
      [ cellRect (x, y) (kindColor kind)
      | (y, row) <- zip [0 ..] (Board.rows (board game)),
        y >= Board.hiddenRows,
        (x, Just kind) <- zip [0 ..] row
      ]
    ghostCells =
      [cellRect c (withAlpha 0.3 (kindColor (pieceKind p))) | let p = ghost game, phase game /= GameOver, c <- onField (cells p)]
    -- After a block-out the new piece overlaps the stack, so it is not drawn.
    current =
      [cellRect c (kindColor (pieceKind p)) | let p = piece game, phase game /= GameOver, c <- onField (cells p)]
    onField = filter ((>= Board.hiddenRows) . snd)
    holdBox = maybe [] (miniPiece holdLeft 80 (holdColor game)) (held game)
    nextBoxes =
      concat
        [ miniPiece nextLeft (80 + 72 * fromIntegral i) (kindColor kind) kind
        | (i, kind) <- zip [0 :: Int ..] (nextKinds 3 game)
        ]
    shade
      | phase game == Playing = []
      | otherwise =
          [Rect boardLeft boardTop (cellSize * fromIntegral Board.width) (cellSize * fromIntegral visible) (Rgba 0 0 0 0.6)]

-- | A held piece is dimmed while it can not be swapped in.
holdColor :: Game -> Rgba
holdColor game = case held game of
  Just kind | holdUsed game -> withAlpha 0.35 (kindColor kind)
  Just kind -> kindColor kind
  Nothing -> Rgba 0 0 0 0

withAlpha :: Float -> Rgba -> Rgba
withAlpha a (Rgba r g b _) = Rgba r g b a

-- | A cell of the board; the hidden rows are not drawn.
cellRect :: Cell -> Rgba -> Rect
cellRect (x, y) = Rect (boardLeft + cellSize * fromIntegral x + 1) (boardTop + cellSize * fromIntegral (y - Board.hiddenRows) + 1) (cellSize - 2) (cellSize - 2)

-- | A small piece in a box whose top left corner is given, centered in it.
miniPiece :: Float -> Float -> Rgba -> Kind -> [Rect]
miniPiece left top color kind =
  [ Rect (left + offsetX + miniSize * fromIntegral (x - minX) + 1) (top + offsetY + miniSize * fromIntegral (y - minY) + 1) (miniSize - 2) (miniSize - 2) color
  | (x, y) <- shape'
  ]
  where
    shape' = shape kind R0
    minX = minimum (map fst shape')
    minY = minimum (map snd shape')
    cols = maximum (map fst shape') - minX + 1
    rows' = maximum (map snd shape') - minY + 1
    offsetX = (4 * miniSize - miniSize * fromIntegral cols) / 2
    offsetY = (2 * miniSize - miniSize * fromIntegral rows') / 2

labels :: Game -> [Label]
labels game =
  [ Label holdLeft 40 96 22 "HOLD",
    Label nextLeft 40 96 22 "NEXT",
    Label holdLeft 360 112 20 ("SCORE\n" ++ show (score game)),
    Label holdLeft 440 112 20 ("LEVEL\n" ++ show (level game)),
    Label holdLeft 520 112 20 ("LINES\n" ++ show (linesCleared game)),
    Label boardLeft 300 (cellSize * fromIntegral Board.width) 40 overlay,
    Label 500 500 140 13 controls
  ]
  where
    overlay = case phase game of
      Playing -> ""
      Paused -> "PAUSED"
      GameOver -> "GAME OVER\n\nEsc / Start:\nplay again"
    controls = "Left/Right  move\nDown  soft drop\nSpace  hard drop\nX / Up  rotate\nZ  rotate back\nC / Shift  hold\nEsc  pause"
