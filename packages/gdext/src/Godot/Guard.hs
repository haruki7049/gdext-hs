{-# LANGUAGE ScopedTypeVariables #-}

-- | Keeps Haskell exceptions out of the engine.
module Godot.Guard (guarded) where

import Control.Exception (SomeException, catch, displayException)
import qualified GHC.Foreign as GHC
import GHC.IO.Encoding (utf8)
import System.IO (hPutBuf, stderr)

-- | Keeps Haskell exceptions from escaping into the engine, which would abort
-- the whole process.
guarded :: String -> a -> IO a -> IO a
guarded label fallback action =
  action `catch` \(exception :: SomeException) -> do
    report ("[HASKELL] " ++ label ++ " failed: " ++ displayException exception)
    pure fallback

-- | Writes the line to stderr as UTF-8, as the engine does, whatever the locale
-- is. Nothing may escape from here either, so the line is left out when it
-- cannot be written, or when making it fails, as for an exception whose message
-- is an error itself.
report :: String -> IO ()
report line =
  GHC.withCStringLen utf8 (line ++ "\n") (uncurry (hPutBuf stderr))
    `catch` \(_ :: SomeException) -> pure ()
