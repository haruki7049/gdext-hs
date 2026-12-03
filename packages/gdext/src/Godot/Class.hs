{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Registration of an extension class whose instances carry a Haskell state.
module Godot.Class
  ( ClassSpec (..),
    Virtual (..),
    registerClass,
    peekDouble,
    guarded,
  )
where

import Control.Exception (SomeException, catch, displayException)
import Control.Monad (forM, forM_, unless)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Word (Word32, Word8)
import Foreign.C.Types (CDouble (..))
import Foreign.Ptr (FunPtr, Ptr, castPtr, freeHaskellFunPtr, nullFunPtr, nullPtr)
import Foreign.StablePtr
  ( castPtrToStablePtr,
    castStablePtrToPtr,
    deRefStablePtr,
    freeStablePtr,
    newStablePtr,
  )
import Foreign.Storable (peek, peekElemOff)
import Godot.Core
import Godot.Interface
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

-- | A virtual method of the parent class, such as @_ready@.
data Virtual s = Virtual
  { virtualName :: String,
    -- | Receives the instance state and the pointers to the arguments.
    virtualCall :: s -> Ptr (Ptr ()) -> GodotM ()
  }

data ClassSpec s = ClassSpec
  { className :: String,
    parentName :: String,
    -- | Creates the state of a new instance, given the engine object.
    newInstance :: Object -> GodotM s,
    virtuals :: [Virtual s]
  }

foreign import ccall "wrapper"
  wrapCreateInstance :: CreateInstance -> IO (FunPtr CreateInstance)

foreign import ccall "wrapper"
  wrapFreeInstance :: FreeInstance -> IO (FunPtr FreeInstance)

foreign import ccall "wrapper"
  wrapCallVirtual :: CallVirtual -> IO (FunPtr CallVirtual)

foreign import ccall "wrapper"
  wrapGetVirtual :: GetVirtual -> IO (FunPtr GetVirtual)

-- | Reads the first argument of a virtual method as a @float@.
peekDouble :: (MonadIO m) => Ptr (Ptr ()) -> m Double
peekDouble arguments = liftIO $ do
  first <- peekElemOff arguments 0
  CDouble value <- peek (castPtr first)
  pure value

-- | Keeps Haskell exceptions from escaping into the engine, which would abort
-- the whole process.
guarded :: String -> a -> IO a -> IO a
guarded label fallback action =
  action `catch` \(exception :: SomeException) -> do
    hPutStrLn stderr ("[HASKELL] " ++ label ++ " failed: " ++ displayException exception)
    pure fallback

-- | Registers the class and returns the action that unregisters it.
registerClass :: ClassSpec s -> GodotM (GodotM ())
registerClass spec = withContext $ \ctx -> do
  let api = interface ctx
  name <- stringName ctx (className spec)
  parent <- stringName ctx (parentName spec)

  methods <- forM (virtuals spec) $ \virtual -> do
    methodName <- stringName ctx (virtualName virtual)
    callback <- wrapCallVirtual $ \instancePtr arguments _result ->
      guarded (virtualName virtual) () $ do
        releasePendingValues ctx
        state <- deRefStablePtr (castPtrToStablePtr instancePtr)
        runGodot ctx (virtualCall virtual state arguments)
    pure (methodName, callback)

  create <- wrapCreateInstance $ \_classData notifyPostInitialize ->
    guarded "create_instance" nullPtr $ do
      pointer <- classdbConstructObject2 api parent
      releasePendingValues ctx
      let object = borrowedObject pointer
      state <- runGodot ctx (newInstance spec object)
      stable <- newStablePtr state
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
