{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Atomic operations on memory which C shares with Haskell, through the
-- primitive operations of GHC, which are sequentially consistent.
module Godot.Atomic
  ( casPtr,
    casWord32,
  )
where

import Data.Word (Word32)
import Foreign.Ptr (Ptr)
import GHC.Exts (Ptr (Ptr), atomicCasAddrAddr#, atomicCasWord32Addr#)
import GHC.IO (IO (IO))
import GHC.Word (Word32 (W32#))

-- | Gives the value which the field held: the swap happened if it is the
-- expected one.
casPtr :: Ptr (Ptr a) -> Ptr a -> Ptr a -> IO (Ptr a)
casPtr (Ptr field) (Ptr expected) (Ptr new) = IO $ \s ->
  case atomicCasAddrAddr# field expected new s of
    (# s', old #) -> (# s', Ptr old #)

-- | Like 'casPtr', for 32 bits.
casWord32 :: Ptr Word32 -> Word32 -> Word32 -> IO Word32
casWord32 (Ptr field) (W32# expected) (W32# new) = IO $ \s ->
  case atomicCasWord32Addr# field expected new s of
    (# s', old #) -> (# s', W32# old #)
