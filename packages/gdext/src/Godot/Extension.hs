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
module Godot.Extension
  ( Setup,
    Early,
    exportExtension,
    exportExtensionEarly,
    initializeExtension,
    initializeExtensionWith,
  )
where

import Control.Exception (finally)
import Control.Monad (forM_, join, when)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf)
import Data.Word (Word8)
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (FunPtr, Ptr)
import Godot.Core
import Godot.Guard
import Godot.Interface
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (ForeignSrcLang (LangC), addDependentFile, addForeignSource)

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
exportExtension entrySymbol setup = exportWith entrySymbol [|initializeExtension $(varE setup)|]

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
exportExtensionEarly entrySymbol early setup =
  exportWith entrySymbol [|initializeExtensionWith (Just $(varE early)) $(varE setup)|]

exportWith :: String -> Q Exp -> Q [Dec]
exportWith entrySymbol initializer = do
  addForeignSource LangC (entryStub entrySymbol)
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
entryStub :: String -> String
entryStub entrySymbol =
  substitute [("@ENTRY_SYMBOL@", entrySymbol), ("@HASKELL_ENTRY@", haskellEntry)] entryTemplate

-- | Replaces each placeholder with its value, in one pass.
substitute :: [(String, String)] -> String -> String
substitute replacements = go
  where
    go [] = []
    go text@(c : rest) =
      case [(placeholder, value) | (placeholder, value) <- replacements, placeholder `isPrefixOf` text] of
        (placeholder, value) : _ -> value ++ go (drop (length placeholder) text)
        [] -> c : go rest
