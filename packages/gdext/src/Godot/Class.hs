{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Registration of an extension class whose instances carry a Haskell state,
-- which the library keeps (see "Godot.Lifecycle").
--
-- The parent class is a value of "Godot.ClassTags", and virtual methods are
-- implemented with their descriptions in @Godot.Virtuals.A@ to
-- @Godot.Virtuals.Z@, which also fix the types of the arguments and results:
--
-- > ClassSpec
-- >   { className = "Spinner",
-- >     parentClass = node2DClass,
-- >     lifecycle = AtReady ready,
-- >     virtuals = [virtual nodeVirtualProcess process]
-- >   }
-- >
-- > process :: Ref Spinner -> Double -> GodotM ()
module Godot.Class
  ( ClassSpec (..),
    Lifecycle (..),
    Ref,
    getState,
    putState,
    modifyState,
    updateState,
    Virtual,
    virtual,
    beforeReady,
    unsafeVirtual,
    unsafeBeforeReady,
    EngineClass,
    unsafeEngineClass,
    VirtualMethod,
    registerClass,
    guarded,
  )
where

import Control.Exception (SomeException, catch, displayException)
import Control.Monad (forM, forM_, unless)
import Data.Word (Word32, Word8)
import Foreign.Ptr (FunPtr, Ptr, castPtr, freeHaskellFunPtr, nullFunPtr, nullPtr)
import Foreign.StablePtr
  ( castPtrToStablePtr,
    castStablePtrToPtr,
    deRefStablePtr,
    freeStablePtr,
    newStablePtr,
  )
import Foreign.Storable (peek)
import Godot.Core
import Godot.Interface
import Godot.Lifecycle
import Godot.VirtualMethod
import System.IO (hPutStrLn, stderr)

type CreateInstance = Ptr () -> Word8 -> IO (Ptr ())

type FreeInstance = Ptr () -> Ptr () -> IO ()

type CallVirtual = Ptr () -> Ptr (Ptr ()) -> Ptr () -> IO ()

type GetVirtual = Ptr () -> Ptr () -> Word32 -> IO (FunPtr CallVirtual)

-- | Fills @GDExtensionClassCreationInfo5@ and registers the class. It takes the
-- registration function of the interface, the library, the class name, the
-- parent class name and the callbacks. The struct is built in C, against the
-- generated header.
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

-- | A class of an extension. The virtual methods have to belong to the parent
-- class or to one which it is derived from.
data ClassSpec s = forall p. ClassSpec
  { className :: String,
    parentClass :: EngineClass p,
    -- | When and how the state of an instance is made
    lifecycle :: Lifecycle p s,
    virtuals :: [Virtual p s]
  }

foreign import ccall "wrapper"
  wrapCreateInstance :: CreateInstance -> IO (FunPtr CreateInstance)

foreign import ccall "wrapper"
  wrapFreeInstance :: FreeInstance -> IO (FunPtr FreeInstance)

foreign import ccall "wrapper"
  wrapCallVirtual :: CallVirtual -> IO (FunPtr CallVirtual)

foreign import ccall "wrapper"
  wrapGetVirtual :: GetVirtual -> IO (FunPtr GetVirtual)

-- | Keeps Haskell exceptions from escaping into the engine, which would abort
-- the whole process.
guarded :: String -> a -> IO a -> IO a
guarded label fallback action =
  action `catch` \(exception :: SomeException) -> do
    hPutStrLn stderr ("[HASKELL] " ++ label ++ " failed: " ++ displayException exception)
    pure fallback

-- | Registers the class and returns the action that unregisters it.
registerClass :: ClassSpec s -> GodotM (GodotM ())
registerClass (ClassSpec registered base life implementations) = withContext $ \ctx -> do
  let api = interface ctx
  name <- stringName ctx registered
  parent <- stringName ctx (engineClassName base)

  methods <- forM (methodNames life implementations) $ \method -> do
    methodName <- stringName ctx method
    callback <- wrapCallVirtual $ \instancePtr arguments result ->
      guarded method () $ do
        releasePendingValues ctx
        made <- deRefStablePtr (castPtrToStablePtr instancePtr)
        runGodot ctx (dispatch life implementations method made arguments result)
    pure (methodName, callback)

  create <- wrapCreateInstance $ \_classData notifyPostInitialize ->
    guarded "create_instance" nullPtr $ do
      pointer <- classdbConstructObject2 api parent
      releasePendingValues ctx
      object <- requireObject ("new " ++ engineClassName base) (borrowedObject pointer)
      made <- runGodot ctx (createInstance life (unsafeRetypeObject object))
      stable <- newStablePtr made
      objectSetInstance api pointer name (castStablePtrToPtr stable)
      unless (notifyPostInitialize == 0) $
        runGodot ctx $
          callMethod "Object" "notification" 4023243586 object [argInt 0, argBool False]
      pure pointer

  destroyInstance <- wrapFreeInstance $ \_classData instancePtr ->
    guarded "free_instance" () $
      freeStablePtr (castPtrToStablePtr instancePtr)

  getVirtual <- wrapGetVirtual $ \_classData requested _hash ->
    guarded "get_virtual" nullFunPtr $ do
      -- Equal StringNames share their data, so the pointers can be compared.
      wanted <- peek (castPtr requested :: Ptr (Ptr ()))
      matches <- forM methods $ \(methodName, callback) -> do
        candidate <- peek (castPtr methodName)
        pure [callback | candidate == wanted]
      pure $ case concat matches of
        callback : _ -> callback
        [] -> nullFunPtr

  registerClassInC
    (classdbRegisterExtensionClass5 api)
    (library ctx)
    name
    parent
    create
    destroyInstance
    getVirtual

  pure $ liftIO $ do
    classdbUnregisterExtensionClass api (library ctx) name
    freeHaskellFunPtr create
    freeHaskellFunPtr destroyInstance
    freeHaskellFunPtr getVirtual
    forM_ methods (freeHaskellFunPtr . snd)
