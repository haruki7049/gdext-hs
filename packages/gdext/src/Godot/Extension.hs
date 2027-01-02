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
-- is given others.
--
-- The runtime also reads the environment variable @GHCRTS@. Every option of the
-- runtime is enabled for it, such as those which write files (@-l@, @-S@) or
-- change the heap, so whoever sets the environment of the Godot process can
-- change how the runtime of every extension behaves. The arguments which are
-- fixed at build time win over it: to choose an option such as @-N@ at run
-- time, leave it out of 'rtsArgs'.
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
import Data.Word (Word8)
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (FunPtr, Ptr)
import Godot.ClassRegistry (unloadObjects)
import Godot.Classes.E (engineHasSingleton, engineSingleton)
import Godot.Core
import Godot.Extension.Internal
import Godot.Guard
import Godot.Interface
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (ForeignSrcLang (LangC), addForeignSource)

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
-- own, whose values are released when it has returned. It does not run again when
-- the editor reloads the extension, as the servers exist by then.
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
            runInOwnContext api libraryPtr (action version)
      when (level == sceneLevel) $
        guarded "initialize" () $ do
          ctx <- newContext api libraryPtr
          -- Releases what Haskell no longer uses before the scripts are gone.
          shutdown <- wrapMainLoopCallback (guarded "shutdown" () (shutDown ctx))
          registerShutdown api libraryPtr shutdown
          unregister <- runGodot ctx (setup version)
          writeIORef cleanup $ do
            -- First, as the functions may use anything which is released below.
            releasePendingValues ctx
            unloadObjects (classes ctx)
            releaseHeldValues ctx
            runGodot ctx unregister
            freeContext ctx

    deinitialize <- wrapLevelCallback $ \_userdata level ->
      when (level == sceneLevel) $
        guarded "deinitialize" () $ do
          join (readIORef cleanup)
          writeIORef cleanup (pure ())

    -- The engine refuses to reload an extension which asks for a level below the
    -- scene level, and has unloaded the old library by then.
    level <- case early of
      Nothing -> pure sceneLevel
      Just _ -> do
        serversExist <- runInOwnContext api libraryPtr $ do
          engine <- engineSingleton
          engineHasSingleton engine "RenderingServer"
        pure (if serversExist then sceneLevel else serversLevel)
    fillInitialization initialization level initialize deinitialize
    pure 1

-- | Runs the action in a context of its own, whose values are released when it
-- has returned.
runInOwnContext :: Interface -> Ptr () -> GodotM a -> IO a
runInOwnContext api libraryPtr action = do
  ctx <- newContext api libraryPtr
  runGodot ctx action `finally` (releaseHeldValues ctx >> freeContext ctx)

-- | Defines the entry point of an extension for the given 'Setup', together with
-- the C code which starts and stops the Haskell runtime. Use it once per
-- library.
exportExtension :: String -> Name -> Q [Dec]
exportExtension = exportExtensionWith defaultExportOptions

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
  when (any (`elem` ["", "+RTS", "-RTS", "--RTS"]) (rtsArgs options)) $
    fail "Godot.Extension: the rtsArgs have to be neither empty nor one of +RTS, -RTS and --RTS"
  addForeignSource LangC (entryStub options entrySymbol)
  name <- newName "gdextensionInit"
  signature <- [t|GetProcAddress -> Ptr () -> Ptr () -> IO Word8|]
  body <- initializer
  pure
    [ SigD name signature,
      ValD (VarP name) (NormalB body) [],
      ForeignD (ExportF CCall haskellEntry name signature)
    ]
