{-# LANGUAGE ScopedTypeVariables #-}

module TaskSpec (spec) where

import Control.Exception (SomeException)
import Control.Monad (void)
import Foreign.Ptr (nullPtr, plusPtr)
import Godot.Core
import Godot.Signal
import Godot.Task
import MonadSpec (noEngine)
import Test.Hspec

-- | An object which nothing calls into
dummy :: IO Object
dummy = requireObject "a dummy" (borrowedObject (nullPtr `plusPtr` 1))

spec :: Spec
spec = describe "Task" $
  it "fails to wait outside of a task" $ do
    object <- dummy
    runGodot noEngine (void (await object (unsafeSignal "done") (\done _ -> done ())))
      `shouldThrow` \(_ :: SomeException) -> True
