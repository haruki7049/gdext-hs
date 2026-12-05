{-# LANGUAGE ForeignFunctionInterface #-}

-- | Releases engine values once Haskell no longer refers to them.
--
-- Finalizers run on threads which must not call into the engine, and they may
-- not run before the extension is unloaded. So a finalizer only queues its
-- value, and the thread which owns the store (the main thread of the engine)
-- destroys the queued values with 'releasePending'. 'closeHandleStore' destroys
-- everything which is still alive.
module Godot.Handle
  ( HandleStore,
    newHandleStore,
    releasePending,
    closeHandleStore,

    -- * Handles
    Handle,
    newHandle,
    withHandle,
    dropHandle,

    -- * Statistics
    HandleStats (..),
    handleStats,
  )
where

import Control.Monad (when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.IntMap.Strict as IntMap
import Data.Maybe (mapMaybe)
import Foreign.C.Types (CUIntPtr (..))
import qualified Foreign.Concurrent as Concurrent
import Foreign.ForeignPtr (ForeignPtr, finalizeForeignPtr, withForeignPtr)
import Foreign.Ptr (Ptr)

foreign import ccall unsafe "hs_gd_thread_id"
  currentThread :: IO CUIntPtr

data HandleStore = HandleStore
  { -- | The OS thread which created the store.
    owner :: CUIntPtr,
    state :: IORef State
  }

data State = State
  { isOpen :: !Bool,
    nextKey :: !Int,
    -- | How to destroy each value which has not been destroyed yet
    live :: !(IntMap.IntMap (IO ())),
    -- | Values which Haskell no longer refers to
    pending :: [Int],
    createdCount :: !Int,
    destroyedCount :: !Int
  }

-- | A reference to a value which the store destroys.
newtype Handle = Handle (ForeignPtr ())

data HandleStats = HandleStats
  { handlesCreated :: Int,
    handlesDestroyed :: Int
  }
  deriving (Eq, Show)

-- | Creates a store owned by the calling OS thread. The caller has to be a bound
-- thread, as every callback from the engine is.
newHandleStore :: IO HandleStore
newHandleStore =
  HandleStore
    <$> currentThread
    <*> newIORef (State True 0 IntMap.empty [] 0 0)

-- | Takes ownership of the value at the pointer. The action runs exactly once,
-- on the owner thread, and has to destroy the value and free its memory.
newHandle :: HandleStore -> Ptr () -> IO () -> IO Handle
newHandle store pointer destroy = do
  registered <- atomicModifyIORef' (state store) register
  case registered of
    Nothing -> do
      destroy
      ioError (userError "The handle store is already closed")
    Just key -> Handle <$> Concurrent.newForeignPtr pointer (enqueue (state store) key)
  where
    register current
      | isOpen current =
          let key = nextKey current
           in ( current
                  { nextKey = key + 1,
                    live = IntMap.insert key destroy (live current),
                    createdCount = createdCount current + 1
                  },
                Just key
              )
      | otherwise = (current, Nothing)

-- | The finalizer of a handle. It must not call into the engine.
enqueue :: IORef State -> Int -> IO ()
enqueue ref key = atomicModifyIORef' ref $ \current ->
  if isOpen current
    then (current {pending = key : pending current}, ())
    else (current, ())

-- | Gives access to the value, which stays alive until the action returns.
withHandle :: Handle -> (Ptr () -> IO r) -> IO r
withHandle (Handle pointer) = withForeignPtr pointer

-- | Gives up the value without waiting for Haskell to notice that nothing
-- refers to it: it is queued, and destroyed by the next 'releasePending'. The
-- handle must not be used afterwards.
dropHandle :: Handle -> IO ()
dropHandle (Handle pointer) = finalizeForeignPtr pointer

-- | Destroys the queued values. Does nothing on any other thread than the owner.
releasePending :: HandleStore -> IO ()
releasePending store = do
  thread <- currentThread
  when (thread == owner store) $ do
    destructions <- atomicModifyIORef' (state store) takePending
    sequence_ destructions
  where
    takePending current =
      let keys = pending current
          destructions = mapMaybe (`IntMap.lookup` live current) keys
       in ( current
              { pending = [],
                live = foldr IntMap.delete (live current) keys,
                destroyedCount = destroyedCount current + length destructions
              },
            destructions
          )

-- | Destroys every value which is still alive. Handles must not be used after
-- this, and their finalizers do nothing. Call it on the owner thread.
closeHandleStore :: HandleStore -> IO ()
closeHandleStore store = do
  destructions <- atomicModifyIORef' (state store) close
  sequence_ destructions
  where
    close current =
      let destructions = IntMap.elems (live current)
       in ( current
              { isOpen = False,
                pending = [],
                live = IntMap.empty,
                destroyedCount = destroyedCount current + length destructions
              },
            destructions
          )

handleStats :: HandleStore -> IO HandleStats
handleStats store = do
  current <- readIORef (state store)
  pure (HandleStats (createdCount current) (destroyedCount current))
