{-# LANGUAGE ForeignFunctionInterface #-}

-- | Entry point of the extension, called by the C stub (@flib.c@).
module FLib (haskellGDExtensionInit) where

import Control.Monad (join, when)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Word (Word8)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (FunPtr, Ptr, castFunPtr)
import Game (helloEcho)
import Godot.Class
import Godot.Core
import Godot.Interface

-- | @GDExtensionInitializeCallback@ and @GDExtensionDeinitializeCallback@
type LevelCallback = Ptr () -> CInt -> IO ()

-- | @GDEXTENSION_INITIALIZATION_SCENE@, where node classes become available
sceneLevel :: CInt
sceneLevel = 2

foreign import ccall "wrapper"
  wrapLevelCallback :: LevelCallback -> IO (FunPtr LevelCallback)

-- Helpers in flib.c, which fill the C structs of the generated header.

foreign import ccall unsafe "hs_gd_fill_initialization"
  fillInitialization :: Ptr () -> CInt -> FunPtr LevelCallback -> FunPtr LevelCallback -> IO ()

foreign import ccall unsafe "hs_gd_version_string"
  versionString :: FunPtr () -> IO CString

foreign import ccall safe "hs_gd_register_class"
  registerClassInC ::
    FunPtr () ->
    Ptr () ->
    Ptr () ->
    Ptr () ->
    FunPtr CreateInstance ->
    FunPtr FreeInstance ->
    FunPtr GetVirtual ->
    IO ()

haskellGDExtensionInit :: GetProcAddress -> Ptr () -> Ptr () -> IO Word8
haskellGDExtensionInit getProcAddress libraryPtr initialization =
  guarded "initialization" 0 $ do
    api <- loadInterface getProcAddress
    version <- versionString (getGodotVersion2 api) >>= peekCString
    -- Undoes what the initialization at the scene level has done.
    cleanup <- newIORef (pure ())

    initialize <- wrapLevelCallback $ \_userdata level ->
      when (level == sceneLevel) $
        guarded "initialize" () $ do
          ctx <- newContext api libraryPtr
          let registrar = registerClassInC (castFunPtr (classdbRegisterExtensionClass5 api))
          unregister <- registerClass ctx registrar (helloEcho ctx version)
          writeIORef cleanup (unregister >> freeContext ctx)
          printLine ctx "[HASKELL] Registered the HelloEcho class."

    deinitialize <- wrapLevelCallback $ \_userdata level ->
      when (level == sceneLevel) $
        guarded "deinitialize" () $ do
          join (readIORef cleanup)
          writeIORef cleanup (pure ())

    fillInitialization initialization sceneLevel initialize deinitialize
    pure 1

-- 'foreign export' for the C stub (flib.c) to call
foreign export ccall
  haskellGDExtensionInit :: GetProcAddress -> Ptr () -> Ptr () -> IO Word8
