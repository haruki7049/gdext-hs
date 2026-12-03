module LifecycleSpec (spec) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Foreign.Ptr (nullPtr)
import Godot.Core
import Godot.Lifecycle
import MonadSpec (noEngine)
import Test.Hspec

-- | Virtual methods which note what runs, with the state they get.
noting :: IORef [String] -> [Virtual Int]
noting seen =
  [ BeforeReady "_enter_tree" (\_ _ -> note "enter"),
    Virtual "_process" (\ref _ -> modifyState ref (+ 1) >> getState ref >>= note . ("process " ++) . show),
    Virtual "_ready" (\ref _ -> getState ref >>= note . ("ready " ++) . show)
  ]
  where
    note text = liftIO (modifyIORef' seen (++ [text]))

-- | Calls the methods on a new instance, and returns what has run.
run :: (IORef [String] -> Lifecycle Int) -> [String] -> IO [String]
run lifecycle calls = do
  seen <- newIORef []
  let life = lifecycle seen
      virtuals = noting seen
  runGodot noEngine $ do
    made <- createInstance life (borrowedObject nullPtr)
    mapM_ (\name -> dispatch life virtuals name made nullPtr) calls
  readIORef seen

-- | A state of 10, noting when it is made.
atReady :: IORef [String] -> Lifecycle Int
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

  it "skips the methods with the state if making it fails" $ do
    seen <- newIORef []
    let life = AtReady (\_ -> fail "no")
        virtuals = noting seen
    made <- runGodot noEngine (createInstance life (borrowedObject nullPtr))
    runGodot noEngine (dispatch life virtuals "_ready" made nullPtr) `shouldThrow` anyIOException
    runGodot noEngine (dispatch life virtuals "_process" made nullPtr)
    readIORef seen `shouldReturn` []

  it "offers _ready to the engine for a state which is made there" $ do
    methodNames (AtReady (\_ -> pure (0 :: Int))) [] `shouldBe` ["_ready"]
    methodNames (AtCreation (\_ -> pure (0 :: Int))) [BeforeReady "_exit_tree" (\_ _ -> pure ())] `shouldBe` ["_exit_tree"]
