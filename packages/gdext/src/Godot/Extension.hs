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
    exportExtension,
    initializeExtension,
  )
where

import Control.Monad (join, when)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Word (Word8)
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (FunPtr, Ptr)
import Godot.Core
import Godot.Guard
import Godot.Interface
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (ForeignSrcLang (LangC), addForeignSource)

-- | Called once the node classes are available, with the version string of the
-- running engine. It registers the classes of the extension and returns the
-- action which unregisters them. The values which Haskell held, such as those in
-- the states of objects, are released before that action runs.
type Setup = String -> GodotM (GodotM ())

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
initializeExtension setup getProcAddress libraryPtr initialization =
  guarded "initialization" 0 $ do
    api <- loadInterface getProcAddress
    version <- versionString api
    -- Undoes what the initialization at the scene level has done.
    cleanup <- newIORef (pure ())

    initialize <- wrapLevelCallback $ \_userdata level ->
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

    fillInitialization initialization sceneLevel initialize deinitialize
    pure 1

-- | Defines the entry point of an extension for the given 'Setup', together with
-- the C code which starts and stops the Haskell runtime. Use it once per
-- library.
exportExtension :: String -> Name -> Q [Dec]
exportExtension entrySymbol setup = do
  addForeignSource LangC (entryStub entrySymbol)
  name <- newName "gdextensionInit"
  signature <- [t|GetProcAddress -> Ptr () -> Ptr () -> IO Word8|]
  body <- [|initializeExtension $(varE setup)|]
  pure
    [ SigD name signature,
      ValD (VarP name) (NormalB body) [],
      ForeignD (ExportF CCall haskellEntry name signature)
    ]

-- | The name under which the Haskell side is visible to the C stub.
haskellEntry :: String
haskellEntry = "hs_gd_entry"

-- | The runtime is started by the first call of the entry point rather than when
-- the library is loaded: by then every @foreign export@ has been registered.
entryStub :: String -> String
entryStub entrySymbol =
  unlines
    [ "#include \"HsFFI.h\"",
      "",
      "extern HsWord8 " ++ haskellEntry ++ "(void *, void *, void *);",
      "",
      "static int started = 0;",
      "",
      "__attribute__((destructor)) static void stop_runtime(void) {",
      "  if (started)",
      "    hs_exit();",
      "}",
      "",
      "__attribute__((visibility(\"default\"))) HsWord8",
      entrySymbol ++ "(void *p_get_proc_address, void *p_library,",
      "    void *r_initialization) {",
      "  static char *argv[] = {\"gdextension\", \"+RTS\", \"-N\", 0}, **argv_ = argv;",
      "  static int argc = sizeof(argv) / sizeof(argv[0]) - 1;",
      "  if (!started) {",
      "    hs_init(&argc, &argv_);",
      "    started = 1;",
      "  }",
      "  return " ++ haskellEntry ++ "(p_get_proc_address, p_library, r_initialization);",
      "}"
    ]
