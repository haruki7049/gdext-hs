{-# LANGUAGE ForeignFunctionInterface #-}

-- | Custom callables, which call the functions of "Godot.Connections".
module Godot.Custom
  ( makeCallbacks,
    newCustomCallable,
    withCallable,
    instanceId,
  )
where

import Control.Exception (bracket)
import Data.Proxy (Proxy (..))
import Data.Word (Word64, Word8)
import Foreign.C.Types (CInt)
import Foreign.Marshal.Alloc (free, mallocBytes)
import Foreign.Marshal.Array (peekArray, withArray)
import Foreign.Marshal.Utils (fromBool)
import Foreign.Ptr (FunPtr, Ptr, castFunPtrToPtr, castPtr, castPtrToFunPtr, intPtrToPtr, ptrToIntPtr)
import Foreign.Storable (poke)
import Godot.ClassTypes (asObject)
import Godot.Classes.O (objectGetInstanceId)
import Godot.Connections
import Godot.Core
import Godot.Guard (guarded)
import Godot.Handle (newHandle)
import Godot.Interface
import Godot.Native (createCallable)

type CallCallback = Ptr () -> Ptr (Ptr ()) -> Word -> Ptr () -> Ptr () -> IO ()

type FreeCallback = Ptr () -> IO ()

type ValidCallback = Ptr () -> IO Word8

foreign import ccall unsafe "hs_gd_callable_stubs"
  callableStubs :: Ptr (Ptr ()) -> IO ()

foreign import ccall "wrapper"
  wrapCall :: CallCallback -> IO (FunPtr CallCallback)

foreign import ccall "wrapper"
  wrapValid :: ValidCallback -> IO (FunPtr ValidCallback)

foreign import ccall "wrapper"
  wrapFree :: FreeCallback -> IO (FunPtr FreeCallback)

foreign import ccall "wrapper"
  wrapArgumentCount :: ArgumentCountCallback -> IO (FunPtr ArgumentCountCallback)

makeCallbacks :: Context -> IO Callbacks
makeCallbacks ctx = callbacks (connections ctx) $ do
  call <- wrapCall $ \userdata arguments count result callError -> do
    -- @GDExtensionCallError@ starts with the code, and zero is success.
    poke (castPtr callError) (0 :: CInt)
    releasePendingValues ctx
    found <- lookupEntry (connections ctx) (keyOf userdata)
    case found of
      Nothing -> pure ()
      Just entry -> guarded (entryLabel entry) () (entryInvoke entry arguments (fromIntegral count) result callError)
  release <- wrapFree $ \userdata -> do
    released <- takeEntry (connections ctx) (keyOf userdata)
    mapM_ (\entry -> guarded (entryLabel entry) () (entryReleased entry)) released
    guarded "free" () (releaseWhileShuttingDown ctx)
  valid <- wrapValid $ \userdata ->
    guarded "is_valid" 0 $
      lookupEntry (connections ctx) (keyOf userdata)
        >>= maybe (pure 0) (fmap fromBool . entryValid)
  count <- wrapArgumentCount $ \userdata known ->
    guarded "get_argument_count" 0 $ do
      found <- lookupEntry (connections ctx) (keyOf userdata)
      poke known (maybe 0 (const 1) found)
      pure (maybe 0 entryArguments found)
  -- The engine gets stubs, which stay when the library is unloaded.
  withArray [castFunPtrToPtr call, castFunPtrToPtr valid, castFunPtrToPtr release, castFunPtrToPtr count] $ \functions -> do
    callableStubs functions
    stubs <- peekArray 4 functions
    case stubs of
      [callStub, validStub, releaseStub, countStub] ->
        pure (Callbacks (castPtrToFunPtr callStub) (castPtrToFunPtr releaseStub) (castPtrToFunPtr validStub) (castPtrToFunPtr countStub))
      _ -> fail "gdext: a custom callable has four functions"
  where
    keyOf = fromIntegral . ptrToIntPtr

-- | A callable which calls the function of the key, for the owner with the
-- instance id. The value is released once Haskell no longer refers to it.
newCustomCallable :: Context -> Callbacks -> Int -> Word64 -> IO Callable
newCustomCallable ctx (Callbacks call release valid count) key owner = do
  let variantType = opaqueType (Proxy :: Proxy Callable)
  value <- mallocBytes (opaqueSize (Proxy :: Proxy Callable))
  createCallable
    (callableCustomCreate (interface ctx))
    value
    (intPtrToPtr (fromIntegral key))
    (library ctx)
    owner
    call
    valid
    release
    count
  opaqueFromHandle <$> newHandle (handles ctx) value (destroy ctx variantType value >> free value)

-- | Runs the action with such a callable, and gives up the value afterwards: the
-- engine keeps one of its own. The value is given up when the action throws too.
withCallable :: Context -> Callbacks -> Int -> Word64 -> (Callable -> IO a) -> IO a
withCallable ctx made key owner =
  bracket (newCustomCallable ctx made key owner) (releaseOpaque ctx)

instanceId :: Context -> Obj c -> IO Word64
instanceId ctx object = fromIntegral <$> runGodot ctx (objectGetInstanceId (asObject object))
