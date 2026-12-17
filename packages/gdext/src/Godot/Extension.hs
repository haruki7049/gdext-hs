{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Everything an extension needs to be loaded by Godot. An extension is a
-- foreign library with a module like this one:
--
-- > {-# LANGUAGE TemplateHaskell #-}
-- >
-- > module Extension () where
-- >
-- > import Godot.Class
-- > import Godot.Extension
-- >
-- > setup :: Setup
-- > setup version = registerClass (myClass version)
-- >
-- > $(exportExtension "my_extension_entry" 'setup)
--
-- The first argument of 'exportExtension' is the @entry_symbol@ of the
-- @.gdextension@ file. The library has to be linked with @-threaded@.
--
-- The arguments of the GHC runtime system are @-N@ unless 'exportExtensionWith'
-- is given others. The runtime also reads the environment variable @GHCRTS@, but
-- every option of the runtime is enabled, and the arguments which are fixed at
-- build time win over it: to choose an option
-- such as @-N@ at run time, leave it out of 'rtsArgs'.
module Godot.Extension
  ( Setup,
    Early,
    exportExtension,
    exportExtensionEarly,
    ExportOptions (..),
    defaultExportOptions,
    exportExtensionWith,
    exportExtensionEarlyWith,
    initializeExtension,
    initializeExtensionWith,
  )
where

import Control.Exception (finally)
import Control.Monad (forM_, join, unless, when)
import Data.Char (isAscii)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (intercalate, isPrefixOf)
import Data.Word (Word8)
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (FunPtr, Ptr)
import Godot.Core
import Godot.Guard
import Godot.Interface
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (ForeignSrcLang (LangC), addDependentFile, addForeignSource)
import Numeric (showOct)

-- | Called once the node classes are available, with the version string of the
-- running engine. It registers the classes of the extension and returns the
-- action which unregisters them. The values which Haskell held, such as those in
-- the states of objects, are released before that action runs.
type Setup = String -> GodotM (GodotM ())

-- | Called when the engine initializes the servers level, with the version
-- string of the running engine. This is before the engine creates the display
-- server, so it can still change what that creates, such as the setting
-- @display/display_server/driver.linuxbsd@ of @ProjectSettings@ (on Linux the
-- setting with the suffix of the platform wins over @display/display_server/driver@).
-- Only what the engine has initialized at this level is available, such as
-- @ProjectSettings@, so do not register classes here. It runs in a context of its
-- own, whose values are released when it has returned.
type Early = String -> GodotM ()

-- | @GDEXTENSION_INITIALIZATION_SERVERS@, before the display server is created
serversLevel :: CInt
serversLevel = 1

-- | @GDEXTENSION_INITIALIZATION_SCENE@, where node classes become available
sceneLevel :: CInt
sceneLevel = 2

foreign import ccall "wrapper"
  wrapLevelCallback :: LevelCallback -> IO (FunPtr LevelCallback)

foreign import ccall "wrapper"
  wrapMainLoopCallback :: MainLoopCallback -> IO (FunPtr MainLoopCallback)

-- | The body of the entry point: runs the 'Setup' when Godot initializes the
-- scene level, and undoes it on de-initialization. Returns 1 on success.
initializeExtension :: Setup -> GetProcAddress -> Ptr () -> Ptr () -> IO Word8
initializeExtension = initializeExtensionWith Nothing

-- | Like 'initializeExtension'. With an 'Early' action, the extension is also
-- initialized at the servers level, where the action runs once. The 'Setup' still
-- runs at the scene level only.
initializeExtensionWith :: Maybe Early -> Setup -> GetProcAddress -> Ptr () -> Ptr () -> IO Word8
initializeExtensionWith early setup getProcAddress libraryPtr initialization =
  guarded "initialization" 0 $ do
    api <- loadInterface getProcAddress
    version <- versionString api
    -- Undoes what the initialization at the scene level has done.
    cleanup <- newIORef (pure ())

    initialize <- wrapLevelCallback $ \_userdata level -> do
      forM_ early $ \action ->
        when (level == serversLevel) $
          guarded "initialize early" () $ do
            ctx <- newContext api libraryPtr
            runGodot ctx (action version) `finally` (releaseHeldValues ctx >> freeContext ctx)
      when (level == sceneLevel) $
        guarded "initialize" () $ do
          ctx <- newContext api libraryPtr
          -- Releases what Haskell no longer uses before the scripts are gone.
          shutdown <- wrapMainLoopCallback (guarded "shutdown" () (shutDown ctx))
          registerShutdown api libraryPtr shutdown
          unregister <- runGodot ctx (setup version)
          writeIORef cleanup $ do
            releaseHeldValues ctx
            runGodot ctx unregister
            freeContext ctx

    deinitialize <- wrapLevelCallback $ \_userdata level ->
      when (level == sceneLevel) $
        guarded "deinitialize" () $ do
          join (readIORef cleanup)
          writeIORef cleanup (pure ())

    fillInitialization initialization (maybe sceneLevel (const serversLevel) early) initialize deinitialize
    pure 1

-- | Defines the entry point of an extension for the given 'Setup', together with
-- the C code which starts and stops the Haskell runtime. Use it once per
-- library.
exportExtension :: String -> Name -> Q [Dec]
exportExtension = exportExtensionWith defaultExportOptions

-- | What the C code which starts the Haskell runtime is built with.
newtype ExportOptions = ExportOptions
  { -- | The arguments for the GHC runtime system, as they would follow @+RTS@
    -- on a command line, such as @["-N4", "--nonmoving-gc", "-T"]@. They are
    -- fixed when the extension is built. Each one has to be ASCII.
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

-- | Like 'exportExtension', with 'ExportOptions'.
--
-- > $(exportExtensionWith defaultExportOptions {rtsArgs = ["-N4", "-T"]} "my_extension_entry" 'setup)
exportExtensionWith :: ExportOptions -> String -> Name -> Q [Dec]
exportExtensionWith options entrySymbol setup =
  exportWith options entrySymbol [|initializeExtension $(varE setup)|]

-- | Like 'exportExtension', with a second name: an 'Early' action, which runs
-- when the engine initializes the servers level, before it creates the display
-- server. The 'Setup' still runs at the scene level.
--
-- > early :: Early
-- > early _version = do
-- >   settings <- projectSettingsSingleton
-- >   projectSettingsSetSetting settings "display/display_server/driver.linuxbsd" (VariantString "headless")
-- >
-- > $(exportExtensionEarly "my_extension_entry" 'early 'setup)
exportExtensionEarly :: String -> Name -> Name -> Q [Dec]
exportExtensionEarly = exportExtensionEarlyWith defaultExportOptions

-- | Like 'exportExtensionEarly', with 'ExportOptions'.
exportExtensionEarlyWith :: ExportOptions -> String -> Name -> Name -> Q [Dec]
exportExtensionEarlyWith options entrySymbol early setup =
  exportWith options entrySymbol [|initializeExtensionWith (Just $(varE early)) $(varE setup)|]

exportWith :: ExportOptions -> String -> Q Exp -> Q [Dec]
exportWith options entrySymbol initializer = do
  unless (all (all isAscii) (rtsArgs options)) $
    fail "Godot.Extension: the rtsArgs have to be ASCII"
  addForeignSource LangC (entryStub options entrySymbol)
  name <- newName "gdextensionInit"
  signature <- [t|GetProcAddress -> Ptr () -> Ptr () -> IO Word8|]
  body <- initializer
  pure
    [ SigD name signature,
      ValD (VarP name) (NormalB body) [],
      ForeignD (ExportF CCall haskellEntry name signature)
    ]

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

-- | A C string literal for an ASCII string.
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
