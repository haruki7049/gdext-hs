{-# LANGUAGE ScopedTypeVariables #-}

-- | Keeps Haskell exceptions out of the engine.
module Godot.Guard (guarded) where

import Control.Exception (SomeException, catch, displayException)
import System.IO (hPutStrLn, stderr)

-- | Keeps Haskell exceptions from escaping into the engine, which would abort
-- the whole process.
guarded :: String -> a -> IO a -> IO a
guarded label fallback action =
  action `catch` \(exception :: SomeException) -> do
    hPutStrLn stderr ("[HASKELL] " ++ label ++ " failed: " ++ displayException exception)
    pure fallback
