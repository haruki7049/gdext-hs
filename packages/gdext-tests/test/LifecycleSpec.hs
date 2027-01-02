module LifecycleSpec (spec) where

import Control.Monad ((>=>))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Maybe (isJust)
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
  [ unsafeBeforeReady "_enter_tree" (\_ _ _ -> note seen "enter"),
    unsafeVirtual "_process" (\ref _ _ -> modifyState ref (+ 1) >> getState ref >>= note seen . ("process " ++) . show),
    unsafeVirtual "_ready" (\ref _ _ -> getState ref >>= note seen . ("ready " ++) . show)
  ]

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

  it "makes the state after a reload without running the _ready of the class" $ do
    seen <- newIORef []
    runGodot noEngine $ do
      object <- liftIO dummy
      parts <- addPart "Reloaded" (atReady seen) (noting seen) object (noParts nullPtr)
      liftIO $ do
        readyParts parts
        readyParts parts
        runParts parts "_process" nullPtr nullPtr
    readIORef seen `shouldReturn` ["make", "process 11"]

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

  it "does not offer beforeUnload to the engine" $
    methodNames (AtCreation (\_ -> pure (0 :: Int))) [beforeUnload (\_ -> pure ())] `shouldBe` []

  it "runs beforeUnload with the state, and goes on after an exception" $ do
    seen <- newIORef []
    let virtuals =
          [ beforeUnload (\_ -> fail "no"),
            beforeUnload (getState >=> note seen . ("unload " ++) . show)
          ]
    parts <- runGodot noEngine $ do
      object <- liftIO dummy
      addPart "Unloaded" (atReady seen) virtuals object (noParts nullPtr)
    unloadParts parts
    readyParts parts
    unloadParts parts
    readIORef seen `shouldReturn` ["make", "unload 10"]

  it "writes the default result of a method which does not run" $
    result atReady [virtual answer (\_ -> pure 5)] `shouldReturn` (-1)

  it "writes the result of the implementation" $
    result (const (AtCreation (\_ -> pure 0))) [virtual answer getState] `shouldReturn` 0

  it "takes the result of the last of several implementations" $
    result (const (AtCreation (\_ -> pure 0))) [virtual answer (\_ -> pure 5), virtual answer (\_ -> pure 6)]
      `shouldReturn` 6

  describe "a class derived from another class of the extension" $ do
    it "runs only the implementation of the class of the object" $ do
      seen <- newIORef []
      parts <- derived (creation, [named seen process "base"]) (creation, [named seen process "child"])
      runParts parts "_process" nullPtr nullPtr
      readIORef seen `shouldReturn` ["child"]

    it "runs the implementation of the class it is derived from if it has none" $ do
      seen <- newIORef []
      parts <- derived (creation, [named seen process "base"]) (creation, [])
      runParts parts "_process" nullPtr nullPtr
      readIORef seen `shouldReturn` ["base"]

    it "runs the implementation of the class it is derived from with super" $ do
      seen <- newIORef []
      let child = virtualWithSuper process (\super ref -> super >> getState ref >>= note seen . ("child " ++) . show)
      parts <- derived (creation, [named seen process "base"]) (AtCreation (\_ -> pure 1), [child])
      runParts parts "_process" nullPtr nullPtr
      readIORef seen `shouldReturn` ["base", "child 1"]

    it "does nothing with super if no class it is derived from implements the method" $ do
      seen <- newIORef []
      let child = virtualWithSuper process (\super _ -> super >> note seen "child")
      parts <- derived (creation, [named seen ready "base"]) (creation, [child])
      runParts parts "_process" nullPtr nullPtr
      readIORef seen `shouldReturn` ["child"]

    it "runs beforeUnload of every class, starting with the class of the object" $ do
      seen <- newIORef []
      let unloading name = beforeUnload (\_ -> note seen name)
      parts <- derived (creation, [unloading "base"]) (creation, [unloading "child"])
      unloadParts parts
      readIORef seen `shouldReturn` ["child", "base"]

    it "makes the states starting with the class it is derived from" $ do
      seen <- newIORef []
      _ <- derived (AtCreation (\_ -> note seen "base" >> pure 0), []) (AtCreation (\_ -> note seen "child" >> pure 0), [])
      readIORef seen `shouldReturn` ["base", "child"]

    it "makes every state of _ready before the implementation of _ready runs" $ do
      seen <- newIORef []
      let making name = AtReady (\_ -> note seen ("make " ++ name) >> pure 0)
      parts <- derived (making "base", [named seen ready "base"]) (making "child", [named seen ready "child"])
      runParts parts "_ready" nullPtr nullPtr
      runParts parts "_ready" nullPtr nullPtr
      readIORef seen `shouldReturn` ["make base", "make child", "child", "child"]

    it "makes the state of _ready of a class whose _ready does not run" $ do
      seen <- newIORef []
      parts <- derived (AtReady (\_ -> pure 7), []) (creation, [named seen ready "child"])
      runParts parts "_ready" nullPtr nullPtr
      found <- partInstanceState "Base" parts
      isJust (found :: Maybe (Ref Int)) `shouldBe` True

    it "finds the state of each class by its name" $ do
      parts <- derived (AtCreation (\_ -> pure 3), []) (AtCreation (\_ -> pure 4), [])
      base <- partInstanceState "Base" parts >>= traverse (runGodot noEngine . getState)
      child <- partInstanceState "Child" parts >>= traverse (runGodot noEngine . getState)
      (base, child) `shouldBe` (Just (3 :: Int), Just (4 :: Int))
      wrongType <- partInstanceState "Base" parts
      isJust (wrongType :: Maybe (Ref String)) `shouldBe` False
      missing <- partInstanceState "Other" parts
      isJust (missing :: Maybe (Ref Int)) `shouldBe` False

    it "writes the result of the class of the object after the one of super" $ do
      let base = virtual answer (\_ -> pure 5)
      derivedResult [base] [virtualWithSuper answer (\super _ -> super >> pure 6)] `shouldReturn` 6
      derivedResult [base] [] `shouldReturn` 5
      derivedResult [] [virtualWithSuper answer (\super _ -> super >> pure 6)] `shouldReturn` 6

-- | A state of 0 from the creation on.
creation :: Lifecycle () Int
creation = AtCreation (\_ -> pure 0)

note :: IORef [String] -> String -> GodotM ()
note seen text = liftIO (modifyIORef' seen (++ [text]))

-- | A method without arguments and result.
process :: VirtualMethod () (GodotM ())
process = unsafeVirtualMethod "_process" (\_ -> pure ()) (\implementation _ _ -> implementation)

ready :: VirtualMethod () (GodotM ())
ready = unsafeVirtualMethod "_ready" (\_ -> pure ()) (\implementation _ _ -> implementation)

-- | An implementation which notes the text.
named :: IORef [String] -> VirtualMethod () (GodotM ()) -> String -> Virtual () Int
named seen method text = virtual method (\_ -> note seen text)

-- | The instance of an object of a class Child, derived from a class Base.
derived :: (Lifecycle () Int, [Virtual () Int]) -> (Lifecycle () Int, [Virtual () Int]) -> IO Parts
derived (baseLife, baseVirtuals) (childLife, childVirtuals) = runGodot noEngine $ do
  object <- liftIO dummy
  addPart "Base" baseLife baseVirtuals object (noParts nullPtr)
    >>= addPart "Child" childLife childVirtuals object

-- | The result of a call of 'answer' on an object of a derived class.
derivedResult :: [Virtual () Int] -> [Virtual () Int] -> IO Int
derivedResult baseVirtuals childVirtuals = do
  parts <- derived (creation, baseVirtuals) (creation, childVirtuals)
  alloca $ \pointer -> do
    poke pointer 100
    runParts parts "_answer" nullPtr (castPtr pointer)
    peek pointer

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
