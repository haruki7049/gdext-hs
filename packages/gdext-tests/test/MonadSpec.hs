{-# LANGUAGE ScopedTypeVariables #-}

module MonadSpec (spec, noEngine) where

import Control.Exception (IOException)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (isNothing)
import Foreign.Ptr (nullPtr)
import Godot.Core
import Test.Hspec

-- | A context for actions which do not call into the engine, none of whose
-- fields is used.
noEngine :: Context
noEngine = Context unused unused unused unused unused unused unused unused unused
  where
    unused :: a
    unused = error "There is no engine"

spec :: Spec
spec = describe "GodotM" $ do
  it "runs its actions in order" $ do
    seen <- newIORef []
    let note n = liftIO (modifyIORef' seen (n :))
    result <- runGodot noEngine (mapM_ note [1, 2, 3 :: Int] >> liftIO (readIORef seen))
    result `shouldBe` [3, 2, 1]

  it "combines results" $ do
    number <- newIORef (1 :: Int)
    result <- runGodot noEngine ((+) <$> liftIO (readIORef number) <*> pure 2)
    result `shouldBe` 3

  it "lets an IO callback run actions of the engine" $ do
    result <- runGodot noEngine (withRunInIO (\run -> mapM (run . pure) [1, 2 :: Int]))
    result `shouldBe` [1, 2]

  it "has no object for a null pointer" $
    isNothing (borrowedObject nullPtr) `shouldBe` True

  it "fails, naming what was looked for, without an object which has to be there" $
    requireObject "the node" Nothing
      `shouldThrow` (\(NullObject what) -> what == "the node")

  it "fails like IO" $
    runGodot noEngine (fail "no") `shouldThrow` (\(_ :: IOException) -> True)
