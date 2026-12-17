-- | The queue of the values which Haskell no longer refers to, for "Godot.Handle".
--
-- The queue is a lock-free stack. Its finalizer, which pushes to it, is the C
-- function @hs_gd_handle_finalizer@ of @cbits/gdext.c@, because the garbage
-- collector runs it and it must not enter the Haskell runtime. The layout of
-- the structs is read from @cbits/gdext_queue.h@, which that function includes
-- as well.
--
-- The operations here are atomic through the primitive operations of GHC, which
-- are sequentially consistent. The C finalizer is at most as strong, so the two
-- sides agree.
module Godot.Queue
  ( Queue,
    Released,
    newQueue,
    newReleased,
    handleFinalizer,
    takeQueued,
    closeQueue,
  )
where

import Control.Concurrent (yield)
import Control.Monad (unless, when)
import Data.Int (Int32)
import Data.Word (Word32)
import Foreign.C.Types (CIntPtr, CSize (..))
import Foreign.ForeignPtr (FinalizerEnvPtr)
import Foreign.Ptr (Ptr, nullPtr, plusPtr)
import Foreign.Storable (peekByteOff, poke, pokeByteOff)
import Godot.Atomic (casPtr, casWord32)

#include <limits.h>
#include "gdext_queue.h"

-- The 32-bit operations below act on the fields which are @int@ in C.
#if INT_MAX != 2147483647
#error "int is not 32 bits wide"
#endif

-- | The values which Haskell no longer refers to, kept by C
data Queue

-- | What the finalizer of one handle queues
data Released

foreign import ccall unsafe "stdlib.h calloc"
  c_calloc :: CSize -> CSize -> IO (Ptr a)

foreign import ccall unsafe "stdlib.h malloc"
  c_malloc :: CSize -> IO (Ptr a)

foreign import ccall unsafe "stdlib.h free"
  c_free :: Ptr a -> IO ()

-- | Queues the value of the handle once Haskell no longer refers to the handle.
-- It must not call into the engine or the Haskell runtime.
foreign import ccall unsafe "&hs_gd_handle_finalizer"
  handleFinalizer :: FinalizerEnvPtr Released ()

-- | The pointer to the first value, to the flag which tells whether the queue is
-- open, and to the count of the running finalizers.
firstField :: Ptr Queue -> Ptr (Ptr Released)
firstField = #{ptr struct hs_gd_queue, first}

openField, runningField :: Ptr Queue -> Ptr Word32
openField = #{ptr struct hs_gd_queue, open}
runningField = #{ptr struct hs_gd_queue, running}

-- | An open queue, or null when out of memory. The queue is never freed: the
-- finalizers of handles may run after the store is closed, until the runtime
-- exits.
newQueue :: IO (Ptr Queue)
newQueue = do
  queue <- c_calloc 1 #{size struct hs_gd_queue}
  when (queue /= nullPtr) $ poke (openField queue) 1
  pure queue

-- | The environment of the finalizer of one handle, or null when out of memory.
newReleased :: Ptr Queue -> CIntPtr -> IO (Ptr Released)
newReleased queue key = do
  released <- c_malloc #{size struct hs_gd_released}
  when (released /= nullPtr) $ do
    #{poke struct hs_gd_released, next} released (nullPtr :: Ptr Released)
    #{poke struct hs_gd_released, queue} released queue
    #{poke struct hs_gd_released, key} released key
  pure released

-- | The key of a queued value, or -1 when the queue is empty. Only one thread may
-- take values.
takeQueued :: Ptr Queue -> IO CIntPtr
takeQueued queue = loop =<< readFirst
  where
    -- A compare-and-swap which cannot change the value, as GHC has no atomic
    -- read of a pointer.
    readFirst = casPtr (firstField queue) nullPtr nullPtr
    loop first
      | first == nullPtr = pure (-1)
      | otherwise = do
          next <- #{peek struct hs_gd_released, next} first
          seen <- casPtr (firstField queue) first next
          if seen == first
            then do
              key <- #{peek struct hs_gd_released, key} first
              c_free first
              pure key
            else loop seen

-- | Later finalizers queue nothing, and the queued values are dropped. It waits
-- for the finalizers which are running.
closeQueue :: Ptr Queue -> IO ()
closeQueue queue = do
  writeOpen 0
  -- A finalizer does not wait for anything, so this ends at once.
  waitForFinalizers
  drain
  where
    writeOpen value = do
      old <- casWord32 (openField queue) 0 0
      seen <- casWord32 (openField queue) old value
      unless (seen == old) (writeOpen value)
    waitForFinalizers = do
      running <- casWord32 (runningField queue) 0 0
      when (fromIntegral running > (0 :: Int32)) $ yield >> waitForFinalizers
    drain = do
      key <- takeQueued queue
      when (key >= 0) drain

