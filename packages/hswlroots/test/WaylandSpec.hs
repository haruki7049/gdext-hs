module WaylandSpec (spec) where

import Data.IORef (modifyIORef', newIORef, readIORef)
import Foreign.Ptr (nullPtr)
import Test.Hspec
import Wlroots.Wayland

spec :: Spec
spec = describe "Wlroots.Wayland" $ do
  it "calls a listener every time the signal is emitted, until it is removed" $ do
    signal <- newSignal
    calls <- newIORef (0 :: Int)
    listener <- listen signal (\_ -> modifyIORef' calls (+ 1))
    emitSignal signal nullPtr
    emitSignal signal nullPtr
    unlisten listener
    emitSignal signal nullPtr
    freeSignal signal
    readIORef calls `shouldReturn` 2

  it "allows a listener to remove itself" $ do
    signal <- newSignal
    calls <- newIORef (0 :: Int)
    listener <- newIORef Nothing
    registered <- listen signal $ \_ -> do
      modifyIORef' calls (+ 1)
      readIORef listener >>= mapM_ unlisten
    modifyIORef' listener (const (Just registered))
    emitSignal signal nullPtr
    emitSignal signal nullPtr
    freeSignal signal
    readIORef calls `shouldReturn` 1

  it "survives an exception in a listener" $ do
    signal <- newSignal
    calls <- newIORef (0 :: Int)
    first <- listen signal (\_ -> ioError (userError "expected failure"))
    second <- listen signal (\_ -> modifyIORef' calls (+ 1))
    emitSignal signal nullPtr
    unlisten first
    unlisten second
    freeSignal signal
    readIORef calls `shouldReturn` 1
