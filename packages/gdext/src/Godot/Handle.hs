{-# LANGUAGE ForeignFunctionInterface #-}

-- | Releases engine values once Haskell no longer refers to them.
--
-- Finalizers run on threads which must not call into the engine. So a
-- finalizer only queues its value, and the thread which owns the store (the
-- main thread of the engine) destroys the queued values with 'releasePending'.
-- The finalizers are C functions, so after 'collectUnused', 'releasePending'
-- destroys every value which nothing refers to. 'closeHandleStore' destroys
-- everything which is still alive.
module Godot.Handle
  ( HandleStore,
    newHandleStore,
    releasePending,
    collectUnused,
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
import Foreign.C.Types (CIntPtr (..), CUIntPtr (..))
import Foreign.ForeignPtr (FinalizerEnvPtr, ForeignPtr, finalizeForeignPtr, newForeignPtrEnv, withForeignPtr)
import Foreign.Ptr (Ptr, nullPtr)
import System.Mem (performMajorGC)

foreign import ccall unsafe "hs_gd_thread_id"
  currentThread :: IO CUIntPtr

-- | The values which Haskell no longer refers to, kept by C
data Queue

-- | What the finalizer of one handle queues
data Released

foreign import ccall unsafe "hs_gd_queue_new"
  newQueue :: IO (Ptr Queue)

foreign import ccall unsafe "hs_gd_released_new"
  newReleased :: Ptr Queue -> CIntPtr -> IO (Ptr Released)

foreign import ccall unsafe "&hs_gd_handle_finalizer"
  handleFinalizer :: FinalizerEnvPtr Released ()

-- | The key of a queued value, or -1 when there is none
foreign import ccall unsafe "hs_gd_queue_take"
  takeQueued :: Ptr Queue -> IO CIntPtr

foreign import ccall unsafe "hs_gd_queue_close"
  closeQueue :: Ptr Queue -> IO ()

data HandleStore = HandleStore
  { -- | The OS thread which created the store.
    owner :: CUIntPtr,
    queue :: Ptr Queue,
    state :: IORef State
  }

data State = State
  { isOpen :: !Bool,
    nextKey :: !Int,
    -- | How to destroy each value which has not been destroyed yet
    live :: !(IntMap.IntMap (IO ())),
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
newHandleStore = do
  thread <- currentThread
  made <- newQueue
  when (made == nullPtr) $ ioError (userError "Out of memory for the handle store")
  HandleStore thread made <$> newIORef (State True 0 IntMap.empty 0 0)

-- | Takes ownership of the value at the pointer. The action runs exactly once,
-- on the owner thread, and has to destroy the value and free its memory.
newHandle :: HandleStore -> Ptr () -> IO () -> IO Handle
newHandle store pointer destroy = do
  registered <- atomicModifyIORef' (state store) register
  case registered of
    Nothing -> do
      destroy
      ioError (userError "The handle store is already closed")
    Just key -> do
      released <- newReleased (queue store) (fromIntegral key)
      when (released == nullPtr) $ do
        forget key
        destroy
        ioError (userError "Out of memory for a handle")
      Handle <$> newForeignPtrEnv handleFinalizer released pointer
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
    forget key = atomicModifyIORef' (state store) $ \current ->
      ( current
          { live = IntMap.delete key (live current),
            createdCount = createdCount current - 1
          },
        ()
      )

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
  when (thread == owner store) loop
  where
    loop = do
      key <- takeQueued (queue store)
      when (key >= 0) $ do
        destruction <- atomicModifyIORef' (state store) (takeLive (fromIntegral key))
        sequence_ destruction
        loop
    takeLive key current =
      case IntMap.lookup key (live current) of
        Nothing -> (current, Nothing)
        Just destruction ->
          ( current
              { live = IntMap.delete key (live current),
                destroyedCount = destroyedCount current + 1
              },
            Just destruction
          )

-- | Queues every value which nothing refers to, so that the next
-- 'releasePending' destroys them. The runtime of GHC runs the C finalizers which
-- a collection finds later, when it is idle, and at the latest at the start of
-- the next collection. So this collects twice: the second collection runs the
-- finalizers of the first.
collectUnused :: IO ()
collectUnused = performMajorGC >> performMajorGC

-- | Destroys every value which is still alive. Handles must not be used after
-- this, and their finalizers do nothing. Call it on the owner thread.
closeHandleStore :: HandleStore -> IO ()
closeHandleStore store = do
  destructions <- atomicModifyIORef' (state store) close
  closeQueue (queue store)
  sequence_ destructions
  where
    close current =
      let destructions = IntMap.elems (live current)
       in ( current
              { isOpen = False,
                live = IntMap.empty,
                destroyedCount = destroyedCount current + length destructions
              },
            destructions
          )

handleStats :: HandleStore -> IO HandleStats
handleStats store = do
  current <- readIORef (state store)
  pure (HandleStats (createdCount current) (destroyedCount current))
