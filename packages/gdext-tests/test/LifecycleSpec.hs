module LifecycleSpec (spec) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (castPtr, nullPtr, plusPtr)
import Foreign.Storable (peek, poke)
import Godot.Core
import Godot.Lifecycle
import Godot.VirtualMethod
import MonadSpec (noEngine)
import Test.Hspec

-- | Virtual methods which note what runs, with the state they get.
noting :: IORef [String] -> [Virtual () Int]
noting seen =
  [ unsafeBeforeReady "_enter_tree" (\_ _ _ -> note "enter"),
    unsafeVirtual "_process" (\ref _ _ -> modifyState ref (+ 1) >> getState ref >>= note . ("process " ++) . show),
    unsafeVirtual "_ready" (\ref _ _ -> getState ref >>= note . ("ready " ++) . show)
  ]
  where
    note text = liftIO (modifyIORef' seen (++ [text]))

-- | An object for instances, none of whose methods call into the engine.
dummy :: IO (Obj ())
dummy = unsafeRetypeObject <$> requireObject "a dummy" (borrowedObject (nullPtr `plusPtr` 1))

-- | Calls the methods on a new instance, and returns what has run.
run :: (IORef [String] -> Lifecycle () Int) -> [String] -> IO [String]
run lifecycle calls = do
  seen <- newIORef []
  let life = lifecycle seen
      virtuals = noting seen
  runGodot noEngine $ do
    made <- liftIO dummy >>= createInstance life
    mapM_ (\name -> dispatch life virtuals name made nullPtr nullPtr) calls
  readIORef seen

-- | A state of 10, noting when it is made.
atReady :: IORef [String] -> Lifecycle () Int
atReady seen = AtReady (\_ -> liftIO (modifyIORef' seen (++ ["make"]) >> pure 10))

spec :: Spec
spec = describe "Lifecycle" $ do
  it "runs no method with the state before the node is ready" $
    run atReady ["_process", "_enter_tree"] `shouldReturn` ["enter"]

  it "makes the state in _ready, before the _ready of the class" $
    run atReady ["_ready", "_process", "_process"] `shouldReturn` ["make", "ready 10", "process 11", "process 12"]

  it "makes the state once, even if the node is ready again" $
    run atReady ["_ready", "_process", "_ready"] `shouldReturn` ["make", "ready 10", "process 11", "ready 11"]

  it "has the state from the creation on, for objects which are not nodes" $
    run (const (AtCreation (\_ -> pure 0))) ["_process"] `shouldReturn` ["process 1"]

  it "has the state of a class with properties from the creation on" $
    run (const (AtCreationWith [] (\_ -> pure 0))) ["_process"] `shouldReturn` ["process 1"]

  it "skips the methods with the state if making it fails" $ do
    seen <- newIORef []
    let life = AtReady (\_ -> fail "no")
        virtuals = noting seen
    made <- runGodot noEngine (liftIO dummy >>= createInstance life)
    runGodot noEngine (dispatch life virtuals "_ready" made nullPtr nullPtr) `shouldThrow` anyIOException
    runGodot noEngine (dispatch life virtuals "_process" made nullPtr nullPtr)
    readIORef seen `shouldReturn` []

  it "offers _ready to the engine for a state which is made there" $ do
    methodNames (AtReady (\_ -> pure (0 :: Int))) [] `shouldBe` ["_ready"]
    methodNames (AtCreation (\_ -> pure (0 :: Int))) [unsafeBeforeReady "_exit_tree" (\_ _ _ -> pure ())] `shouldBe` ["_exit_tree"]

  it "writes the default result of a method which does not run" $
    result atReady [virtual answer (\_ -> pure 5)] `shouldReturn` (-1)

  it "writes the result of the implementation" $
    result (const (AtCreation (\_ -> pure 0))) [virtual answer getState] `shouldReturn` 0

  it "takes the result of the last of several implementations" $
    result (const (AtCreation (\_ -> pure 0))) [virtual answer (\_ -> pure 5), virtual answer (\_ -> pure 6)]
      `shouldReturn` 6

-- | A method which returns a number, with -1 for a call which reaches no
-- implementation.
answer :: VirtualMethod () (GodotM Int)
answer =
  unsafeVirtualMethod "_answer" (\pointer -> poke (castPtr pointer) (-1 :: Int)) $
    \implementation _ pointer -> implementation >>= liftIO . poke (castPtr pointer)

-- | The result of a call of 'answer' on a new instance.
result :: (IORef [String] -> Lifecycle () Int) -> [Virtual () Int] -> IO Int
result lifecycle virtuals = do
  life <- lifecycle <$> newIORef []
  alloca $ \pointer -> do
    poke pointer 100
    runGodot noEngine $ do
      made <- liftIO dummy >>= createInstance life
      dispatch life virtuals "_answer" made nullPtr (castPtr pointer)
    peek pointer
