{-# LANGUAGE TemplateHaskell #-}

-- | The C code which starts the Haskell runtime of an extension, and what it is
-- built with. Not meant to be used apart from "Godot.Extension"; it is exposed
-- for the tests.
module Godot.Extension.Internal
  ( ExportOptions (..),
    defaultExportOptions,
    haskellEntry,
    entryStub,
    cString,
  )
where

import Data.List (intercalate, isPrefixOf)
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (addDependentFile)
import Numeric (showOct)

-- | What the C code which starts the Haskell runtime is built with.
newtype ExportOptions = ExportOptions
  { -- | The arguments for the GHC runtime system, as they would follow @+RTS@
    -- on a command line, such as @["-N4", "--nonmoving-gc", "-T"]@. They are
    -- fixed when the extension is built. Each one has to be ASCII, and none may be empty or one of @+RTS@, @-RTS@ and @--RTS@, which
    -- mark the arguments of the runtime themselves; building the extension fails
    -- otherwise.
    --
    -- The runtime exits during initialization when it does not accept one, and
    -- that takes the whole Godot process down: nothing here checks them. Flags
    -- which need a special build, such as @-p@, still need it.
    rtsArgs :: [String]
  }
  deriving (Eq, Show)

-- | The options of 'exportExtension': @rtsArgs = ["-N"]@.
defaultExportOptions :: ExportOptions
defaultExportOptions = ExportOptions {rtsArgs = ["-N"]}

-- | The name under which the Haskell side is visible to the C stub.
haskellEntry :: String
haskellEntry = "hs_gd_entry"

-- | The C source which starts and stops the runtime, with a placeholder for the
-- entry symbol of the extension and one for 'haskellEntry'. It is read when this
-- module is compiled: the extension which is the user of this package has no
-- such file in its own directory.
entryTemplate :: String
entryTemplate =
  $( do
       let path = "cbits/entry.c.in"
       addDependentFile path
       contents <- runIO (readFile path)
       litE (stringL contents)
   )

-- | The runtime is started by the first call of the entry point rather than when
-- the library is loaded: by then every @foreign export@ has been registered.
entryStub :: ExportOptions -> String -> String
entryStub options entrySymbol =
  substitute
    [ ("@ENTRY_SYMBOL@", entrySymbol),
      ("@HASKELL_ENTRY@", haskellEntry),
      ("@RTS_ARGV@", intercalate ", " (map cString argv))
    ]
    entryTemplate
  where
    argv = "gdextension" : if null (rtsArgs options) then [] else "+RTS" : rtsArgs options

-- | A C string literal for an ASCII string. A character beyond ASCII gives a
-- wrong literal, so the caller has to reject it first, as the export functions of "Godot.Extension" do.
cString :: String -> String
cString text = "\"" ++ concatMap escape text ++ "\""
  where
    escape c
      | c `elem` "\\\"?" = ['\\', c]
      | c >= ' ' && c <= '~' = [c]
      | otherwise = '\\' : pad (showOct (fromEnum c) "")
    pad digits = replicate (3 - length digits) '0' ++ digits

-- | Replaces each placeholder with its value, in one pass.
substitute :: [(String, String)] -> String -> String
substitute replacements = go
  where
    go [] = []
    go text@(c : rest) =
      case [(placeholder, value) | (placeholder, value) <- replacements, placeholder `isPrefixOf` text] of
        (placeholder, value) : _ -> value ++ go (drop (length placeholder) text)
        [] -> c : go rest
