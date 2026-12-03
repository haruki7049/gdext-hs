-- | What the generated enumerations of the engine, in @Godot.Enums.A@ to @Z@,
-- have in common.
--
-- Each enumeration is a data type with a constructor for every value. Values
-- with several names have one constructor, and pattern synonyms for the other
-- names. A value which is not in the table of the engine which the bindings were
-- generated from reads as a constructor which is not exported: it can be
-- received, compared and passed on, but not made. So a @case@ needs a branch for
-- it.
module Godot.Enumeration
  ( EngineEnum (..),

    -- * Bit fields
    Flags,
    flags,
    hasFlag,
    flagsToRaw,
    flagsFromRaw,
  )
where

import Data.Bits ((.&.), (.|.))
import Data.Int (Int64)

-- | An enumeration of the engine, and its numbers, as a @Variant@ holds them.
class EngineEnum a where
  toRaw :: a -> Int64
  fromRaw :: Int64 -> a

-- | A combination of the flags of a bit field.
newtype Flags f = Flags Int64
  deriving (Eq, Show)

instance Semigroup (Flags f) where
  Flags a <> Flags b = Flags (a .|. b)

-- | No flag
instance Monoid (Flags f) where
  mempty = Flags 0

-- | The combination of the flags.
flags :: (EngineEnum f) => [f] -> Flags f
flags = Flags . foldr ((.|.) . toRaw) 0

-- | Whether every bit of the flag is set. A flag without bits is never set.
hasFlag :: (EngineEnum f) => f -> Flags f -> Bool
hasFlag flag (Flags set) = bits /= 0 && set .&. bits == bits
  where
    bits = toRaw flag

flagsToRaw :: Flags f -> Int64
flagsToRaw (Flags bits) = bits

flagsFromRaw :: Int64 -> Flags f
flagsFromRaw = Flags
