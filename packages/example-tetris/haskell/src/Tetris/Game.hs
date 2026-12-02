-- | The rules of the game, as pure functions from a state to a state. Time
-- comes in as the seconds since the last 'update'; the randomness is in the seed
-- of the 'Bag'.
module Tetris.Game
  ( Game (..),
    Phase (..),
    Command (..),
    newGame,
    restart,
    command,
    setSoftDrop,
    togglePause,
    update,
    ghost,
    level,
    gravity,
    lineScore,
    lockDelay,
    maxLockResets,
    nextKinds,
  )
where

import Data.Word (Word64)
import Tetris.Bag (Bag)
import qualified Tetris.Bag as Bag
import Tetris.Board (Board)
import qualified Tetris.Board as Board
import Tetris.Piece

data Phase = Playing | Paused | GameOver
  deriving (Eq, Show)

-- | What the player does to the piece, once.
data Command = MoveLeft | MoveRight | RotateCW | RotateCCW | HardDrop | Hold
  deriving (Eq, Show)

data Game = Game
  { board :: Board,
    piece :: Piece,
    held :: Maybe Kind,
    -- | Whether the piece has been swapped with the held one since the last lock
    holdUsed :: Bool,
    bag :: Bag,
    score :: Int,
    linesCleared :: Int,
    phase :: Phase,
    -- | Seconds of falling which are not spent on a row yet
    fallTime :: Double,
    -- | Seconds the piece has rested on something
    lockTime :: Double,
    -- | How often a move has delayed the lock of this piece
    lockResets :: Int,
    -- | The lowest row which the piece has reached
    lowest :: Int,
    softDrop :: Bool
  }
  deriving (Show)

-- | Seconds a resting piece may be moved before it locks.
lockDelay :: Double
lockDelay = 0.5

-- | How often moves of a resting piece postpone the lock.
maxLockResets :: Int
maxLockResets = 15

newGame :: Word64 -> Game
newGame seed = spawnNext Board.empty bag0 0 0 Nothing
  where
    bag0 = Bag.newBag seed

-- | A new game with the seed after the one of this game. A soft drop which is
-- held goes on, as the key is still down.
restart :: Game -> Game
restart game = (newGame (Bag.nextSeed (Bag.bagSeed (bag game)))) {softDrop = softDrop game}

-- | The kinds which come next.
nextKinds :: Int -> Game -> [Kind]
nextKinds count = Bag.peek count . bag

-- | Level 1 to 15: every ten lines.
level :: Game -> Int
level game = min 15 (linesCleared game `div` 10 + 1)

-- | Seconds a piece takes to fall one row, from the guideline.
gravity :: Int -> Double
gravity lvl = (0.8 - fromIntegral (lvl - 1) * 0.007) ^ (lvl - 1)

-- | Points of clearing lines at once, before the level multiplies them.
lineScore :: Int -> Int
lineScore 1 = 100
lineScore 2 = 300
lineScore 3 = 500
lineScore 4 = 800
lineScore _ = 0

-- Pieces ----------------------------------------------------------------------

-- | Puts the next piece of the bag in the field. It is dropped one row at once.
-- The game is over if there is no room for it.
spawnNext :: Board -> Bag -> Int -> Int -> Maybe Kind -> Game
spawnNext brd bg points cleared kept = startPiece brd bag' points cleared kept (spawn kind)
  where
    (kind, bag') = Bag.draw bg

startPiece :: Board -> Bag -> Int -> Int -> Maybe Kind -> Piece -> Game
startPiece brd bg points cleared kept new = game {phase = if fits' new then Playing else GameOver, piece = dropped}
  where
    fits' p = Board.fits brd (cells p)
    dropped = let below = moveBy (0, 1) new in if fits' new && fits' below then below else new
    game =
      Game
        { board = brd,
          piece = new,
          held = kept,
          holdUsed = False,
          bag = bg,
          score = points,
          linesCleared = cleared,
          phase = Playing,
          fallTime = 0,
          lockTime = 0,
          lockResets = 0,
          lowest = snd (piecePosition dropped),
          softDrop = False
        }

fitsPiece :: Game -> Piece -> Bool
fitsPiece game p = Board.fits (board game) (cells p)

onGround :: Game -> Bool
onGround game = not (fitsPiece game (moveBy (0, 1) (piece game)))

-- | Where the piece would land.
ghost :: Game -> Piece
ghost game = go (piece game)
  where
    go p = let below = moveBy (0, 1) p in if fitsPiece game below then go below else p

-- Commands --------------------------------------------------------------------

command :: Command -> Game -> Game
command cmd game
  | phase game /= Playing = game
  | otherwise = case cmd of
      MoveLeft -> tryMove (-1) game
      MoveRight -> tryMove 1 game
      RotateCW -> tryRotate rotateCW game
      RotateCCW -> tryRotate rotateCCW game
      HardDrop -> hardDrop game
      Hold -> hold game

tryMove :: Int -> Game -> Game
tryMove dx game
  | fitsPiece game moved = afterMove game {piece = moved}
  | otherwise = game
  where
    moved = moveBy (dx, 0) (piece game)

tryRotate :: (Piece -> [Piece]) -> Game -> Game
tryRotate turn game = case filter (fitsPiece game) (turn (piece game)) of
  -- A piece which looks the same after the turn (@O@) is not moved at all.
  p : _ | p /= piece game -> afterMove game {piece = p}
  _ -> game

-- | Postpones the lock after a move of a resting piece, as often as allowed.
afterMove :: Game -> Game
afterMove game
  | y > lowest game = game {lowest = y, lockResets = 0, lockTime = 0}
  | not (onGround game) = game {lockTime = 0}
  | lockResets game < maxLockResets = game {lockTime = 0, lockResets = lockResets game + 1}
  | otherwise = game
  where
    y = snd (piecePosition (piece game))

hardDrop :: Game -> Game
hardDrop game = lockPiece game {piece = landed, score = score game + 2 * distance}
  where
    landed = ghost game
    distance = snd (piecePosition landed) - snd (piecePosition (piece game))

hold :: Game -> Game
hold game
  | holdUsed game = game
  | otherwise = case held game of
      Nothing ->
        let (kind, bag') = Bag.draw (bag game)
         in swapped game {bag = bag'} kind
      Just kind -> swapped game kind
  where
    swapped g kind =
      (startPiece (board g) (bag g) (score g) (linesCleared g) (Just (pieceKind (piece g))) (spawn kind))
        { holdUsed = True,
          softDrop = softDrop g
        }

setSoftDrop :: Bool -> Game -> Game
setSoftDrop on game = game {softDrop = on}

togglePause :: Game -> Game
togglePause game = case phase game of
  Playing -> game {phase = Paused}
  Paused -> game {phase = Playing}
  GameOver -> game

-- Time ------------------------------------------------------------------------

-- | Lets the time pass: the piece falls, and locks when it has rested for long.
update :: Double -> Game -> Game
update dt game
  | phase game /= Playing = game
  | onGround game' = lockWhenDue dt game' {fallTime = 0}
  | otherwise = game' {lockTime = 0}
  where
    game' = fall (fallTime game + dt) game

lockWhenDue :: Double -> Game -> Game
lockWhenDue dt game
  | time >= lockDelay = lockPiece game
  | otherwise = game {lockTime = time}
  where
    time = lockTime game + dt

-- | Drops the piece one row for every interval of the time.
fall :: Double -> Game -> Game
fall time game
  | time < interval = game {fallTime = time}
  | onGround game = game {fallTime = 0}
  | otherwise = fall (time - interval) (afterMove moved)
  where
    interval = (if softDrop game then (/ 20) else id) (gravity (level game))
    moved =
      game
        { piece = moveBy (0, 1) (piece game),
          score = score game + (if softDrop game then 1 else 0)
        }

-- Locking ---------------------------------------------------------------------

-- | Settles the piece, removes the full rows and brings the next piece.
lockPiece :: Game -> Game
lockPiece game
  | lockedOut = game {board = settled, phase = GameOver}
  | otherwise = (spawnNext cleared' (bag game) points total (held game)) {softDrop = softDrop game}
  where
    p = piece game
    settled = Board.place (pieceKind p) (cells p) (board game)
    (count, cleared') = Board.clearLines settled
    total = linesCleared game + count
    points = score game + lineScore count * level game
    -- The whole piece is above the visible field
    lockedOut = all ((< Board.hiddenRows) . snd) (cells p)
