-- | The 7-bag randomizer: the pieces come in bags of one of each kind, in a
-- random order. The randomness is a pure function of the seed, so the same
-- seed gives the same game.
module Tetris.Bag
  ( Bag,
    newBag,
    bagSeed,
    draw,
    peek,
    nextSeed,
  )
where

import Data.Bits (shiftR, xor)
import Data.List (mapAccumL, sortOn)
import Data.Word (Word64)
import Tetris.Piece (Kind, allKinds)

data Bag = Bag
  { -- | The state of the generator, for the bags which are not drawn yet
    bagSeed :: Word64,
    queue :: [Kind]
  }
  deriving (Show)

newBag :: Word64 -> Bag
newBag seed = refill (Bag seed [])

-- | Takes the next kind.
draw :: Bag -> (Kind, Bag)
draw bag = case queue bag of
  kind : rest -> (kind, refill bag {queue = rest})
  [] -> draw (refill bag) -- never: the queue is kept filled

-- | The next kinds, without taking them. At most 7 are known.
peek :: Int -> Bag -> [Kind]
peek count = take count . queue

-- | Keeps at least 7 kinds in the queue, so a preview of a few pieces works.
refill :: Bag -> Bag
refill bag
  | length (queue bag) >= 7 = bag
  | otherwise = refill bag {bagSeed = seed', queue = queue bag ++ shuffled}
  where
    (seed', shuffled) = shuffle (bagSeed bag) allKinds

-- | Shuffles by sorting on random keys.
shuffle :: Word64 -> [a] -> (Word64, [a])
shuffle seed items = (seed', map snd (sortOn fst keyed))
  where
    (seed', keyed) = mapAccumL (\state item -> let (state', key) = next state in (state', (key, item))) seed items

-- | The state after the one given, for another game.
nextSeed :: Word64 -> Word64
nextSeed = fst . next

-- | One step of SplitMix64: the new state and the output.
next :: Word64 -> (Word64, Word64)
next state = (state', mixed)
  where
    state' = state + 0x9e3779b97f4a7c15
    z1 = (state' `xor` (state' `shiftR` 30)) * 0xbf58476d1ce4e5b9
    z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb
    mixed = z2 `xor` (z2 `shiftR` 31)
