module HandleSpec (spec) where

import Control.Concurrent (forkOS, runInBoundThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Monad (replicateM_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Foreign.Marshal.Alloc (free, mallocBytes)
import Foreign.Ptr (Ptr)
import Godot.Handle
import System.Mem (performMajorGC)
import Test.Hspec

-- | A handle for a fresh allocation, counting its destructions.
allocate :: HandleStore -> IORef Int -> IO Handle
allocate store destructions = do
  pointer <- mallocBytes 8 :: IO (Ptr ())
  newHandle store pointer (modifyIORef' destructions (+ 1) >> free pointer)

-- | Creates handles and drops them right away.
discard :: HandleStore -> IORef Int -> Int -> IO ()
discard store destructions count =
  replicateM_ count (allocate store destructions >>= \handle -> withHandle handle (\_ -> pure ()))

-- | Gives the finalizers time to run.
collect :: IO ()
collect = replicateM_ 5 (performMajorGC >> threadDelay 2000)

spec :: Spec
spec = do
  it "destroys unused values when asked to, not in the finalizer" $
    runInBoundThread $ do
      store <- newHandleStore
      destructions <- newIORef 0
      discard store destructions 100
      collect
      readIORef destructions `shouldReturn` 0
      releasePending store
      readIORef destructions `shouldReturn` 100
      handleStats store `shouldReturn` HandleStats 100 100

  it "queues every unused value by the time collectUnused returns" $
    runInBoundThread $ do
      store <- newHandleStore
      destructions <- newIORef 0
      discard store destructions 100
      collectUnused
      releasePending store
      readIORef destructions `shouldReturn` 100

  it "keeps a value which is in use" $
    runInBoundThread $ do
      store <- newHandleStore
      destructions <- newIORef 0
      handle <- allocate store destructions
      withHandle handle $ \_ -> do
        collect
        releasePending store
        readIORef destructions `shouldReturn` 0

  it "releases nothing on another thread" $ do
    done <- newEmptyMVar
    runInBoundThread $ do
      store <- newHandleStore
      destructions <- newIORef 0
      discard store destructions 10
      collect
      -- The caller stays on its OS thread while a second bound thread runs.
      runInOtherThread (releasePending store >> putMVar done ())
      takeMVar done
      readIORef destructions `shouldReturn` 0
      releasePending store
      readIORef destructions `shouldReturn` 10

  it "destroys every value on close, and each only once" $
    runInBoundThread $ do
      store <- newHandleStore
      destructions <- newIORef 0
      kept <- allocate store destructions
      discard store destructions 10
      closeHandleStore store
      readIORef destructions `shouldReturn` 11
      withHandle kept (\_ -> pure ())
      collect
      releasePending store
      readIORef destructions `shouldReturn` 11

  it "refuses new values once closed" $
    runInBoundThread $ do
      store <- newHandleStore
      destructions <- newIORef 0
      closeHandleStore store
      allocate store destructions `shouldThrow` anyIOException
      readIORef destructions `shouldReturn` 1
  where
    runInOtherThread action = do
      finished <- newEmptyMVar
      _ <- forkOS (action >> putMVar finished ())
      takeMVar finished
