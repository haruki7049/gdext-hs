{-# LANGUAGE ForeignFunctionInterface #-}

-- | Fills the structs of the GDExtension interface and calls the functions of the
-- engine which take them. The layout of the structs is read from the generated
-- @gdextension_interface.h@ by hsc2hs. A struct is zeroed before its fields are
-- set, as an initializer with designators does in C, unless it is said not to be.
--
-- The functions of the engine are called through @dynamic@ imports. Each is
-- @unsafe@ or @safe@ as the C helper it replaces was: a call which the engine may
-- answer by calling back into Haskell has to be @safe@.
module Godot.Native
  (
    fillInitialization,
    cRegisterMainLoopCallbacks,
    cVersionString,
    registerClassInC,
    createCallable,
    propertyInfoSize,
    fillPropertyInfo,
    registerMethodInC,
  )
where

import Data.Word (Word32, Word64, Word8)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (FunPtr, Ptr, castFunPtr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (peekByteOff, poke, pokeByteOff)

#include "gdextension_interface.h"

-- | Fills @GDExtensionInitialization@. It takes the struct, the minimum
-- initialization level and the two callbacks. Its other fields are not written:
-- there is @userdata@ only, which is set to null.
fillInitialization :: Ptr () -> CInt -> FunPtr a -> FunPtr b -> IO ()
fillInitialization initialization level initialize deinitialize = do
  #{poke GDExtensionInitialization, minimum_initialization_level} initialization (fromIntegral level :: #{type GDExtensionInitializationLevel})
  #{poke GDExtensionInitialization, userdata} initialization (nullPtr :: Ptr ())
  #{poke GDExtensionInitialization, initialize} initialization initialize
  #{poke GDExtensionInitialization, deinitialize} initialization deinitialize

foreign import ccall unsafe "dynamic"
  callRegisterMainLoopCallbacks :: FunPtr (Ptr () -> Ptr () -> IO ()) -> Ptr () -> Ptr () -> IO ()

-- | Registers the callback which the engine calls when it starts to shut down.
-- Takes @register_main_loop_callbacks@, the library and the callback. The call is
-- @unsafe@, as the C helper was.
cRegisterMainLoopCallbacks :: FunPtr () -> Ptr () -> FunPtr a -> IO ()
cRegisterMainLoopCallbacks register library shutdown =
  allocaBytes #{size GDExtensionMainLoopCallbacks} $ \callbacks -> do
    fillBytes callbacks 0 #{size GDExtensionMainLoopCallbacks}
    #{poke GDExtensionMainLoopCallbacks, shutdown_func} callbacks shutdown
    callRegisterMainLoopCallbacks (castFunPtr register) library callbacks

foreign import ccall unsafe "dynamic"
  callGetGodotVersion2 :: FunPtr (Ptr () -> IO ()) -> Ptr () -> IO ()

-- | The version string of the engine, which it owns. Takes @get_godot_version2@.
-- The call is @unsafe@, as the C helper was.
cVersionString :: FunPtr () -> IO CString
cVersionString getGodotVersion2 =
  allocaBytes #{size GDExtensionGodotVersion2} $ \version -> do
    callGetGodotVersion2 (castFunPtr getGodotVersion2) version
    #{peek GDExtensionGodotVersion2, string} version

foreign import ccall safe "dynamic"
  callRegisterClass :: FunPtr (Ptr () -> Ptr () -> Ptr () -> Ptr () -> IO ()) -> Ptr () -> Ptr () -> Ptr () -> Ptr () -> IO ()

-- | Fills @GDExtensionClassCreationInfo5@ and registers the class. It takes the
-- registration function of the interface, the library, the class name, the
-- parent class name and the callbacks. The call is @safe@ as before: the engine
-- is free to call into Haskell while it registers. The callback for the
-- notifications may be null.
registerClassInC ::
  FunPtr () ->
  Ptr () ->
  Ptr () ->
  Ptr () ->
  FunPtr a ->
  FunPtr b ->
  FunPtr c ->
  FunPtr d ->
  FunPtr e ->
  IO ()
registerClassInC register library className parentName create free recreate getVirtual notification =
  allocaBytes #{size GDExtensionClassCreationInfo5} $ \info -> do
    fillBytes info 0 #{size GDExtensionClassCreationInfo5}
    #{poke GDExtensionClassCreationInfo5, is_exposed} info (1 :: #{type GDExtensionBool})
    -- Do not run the callbacks inside the editor.
    #{poke GDExtensionClassCreationInfo5, is_runtime} info (1 :: #{type GDExtensionBool})
    #{poke GDExtensionClassCreationInfo5, create_instance_func} info create
    #{poke GDExtensionClassCreationInfo5, free_instance_func} info free
    #{poke GDExtensionClassCreationInfo5, recreate_instance_func} info recreate
    #{poke GDExtensionClassCreationInfo5, get_virtual_func} info getVirtual
    #{poke GDExtensionClassCreationInfo5, notification_func} info notification
    callRegisterClass (castFunPtr register) library className parentName info

foreign import ccall unsafe "dynamic"
  callCreateCallable :: FunPtr (Ptr () -> Ptr () -> IO ()) -> Ptr () -> Ptr () -> IO ()

-- | Fills @GDExtensionCallableCustomInfo2@ and creates the callable in the
-- uninitialized memory. The call is @unsafe@ as before.
createCallable ::
  FunPtr () ->
  Ptr () ->
  Ptr () ->
  Ptr () ->
  Word64 ->
  FunPtr a ->
  FunPtr b ->
  FunPtr c ->
  FunPtr d ->
  IO ()
createCallable create result userdata token objectId call valid release argumentCount =
  allocaBytes #{size GDExtensionCallableCustomInfo2} $ \info -> do
    fillBytes info 0 #{size GDExtensionCallableCustomInfo2}
    #{poke GDExtensionCallableCustomInfo2, callable_userdata} info userdata
    #{poke GDExtensionCallableCustomInfo2, token} info token
    #{poke GDExtensionCallableCustomInfo2, object_id} info objectId
    #{poke GDExtensionCallableCustomInfo2, call_func} info call
    #{poke GDExtensionCallableCustomInfo2, is_valid_func} info valid
    #{poke GDExtensionCallableCustomInfo2, free_func} info release
    #{poke GDExtensionCallableCustomInfo2, get_argument_count_func} info argumentCount
    callCreateCallable (castFunPtr create) result info

-- | The size of @GDExtensionPropertyInfo@
propertyInfoSize :: CInt
propertyInfoSize = #{size GDExtensionPropertyInfo}

-- | Fills @GDExtensionPropertyInfo@: the struct, the type, the name, the class
-- name, the hint, the hint string and the usage. It has no other field.
fillPropertyInfo :: Ptr () -> CInt -> Ptr () -> Ptr () -> Word32 -> Ptr () -> Word32 -> IO ()
fillPropertyInfo info number name className hint hintString usage = do
  #{poke GDExtensionPropertyInfo, type} info (fromIntegral number :: #{type GDExtensionVariantType})
  #{poke GDExtensionPropertyInfo, name} info name
  #{poke GDExtensionPropertyInfo, class_name} info className
  #{poke GDExtensionPropertyInfo, hint} info hint
  #{poke GDExtensionPropertyInfo, hint_string} info hintString
  #{poke GDExtensionPropertyInfo, usage} info usage

foreign import ccall safe "dynamic"
  callRegisterMethod :: FunPtr (Ptr () -> Ptr () -> Ptr () -> IO ()) -> Ptr () -> Ptr () -> Ptr () -> IO ()

-- | Fills @GDExtensionClassMethodInfo@ and registers the method. The first of
-- the property infos describes the result, and the arguments follow. The call
-- is @safe@ as before.
registerMethodInC ::
  FunPtr () ->
  Ptr () ->
  Ptr () ->
  Ptr () ->
  FunPtr a ->
  FunPtr b ->
  Word8 ->
  Ptr () ->
  Word32 ->
  IO ()
registerMethodInC register library className methodName call ptrCall hasReturn infos argumentCount =
  allocaBytes (metadataSize * (count + 1)) $ \metadata ->
    allocaBytes #{size GDExtensionClassMethodInfo} $ \info -> do
      mapM_
        (\i -> pokeMetadata (metadata `plusPtr` (i * metadataSize)))
        [0 .. count]
      fillBytes info 0 #{size GDExtensionClassMethodInfo}
      #{poke GDExtensionClassMethodInfo, name} info methodName
      #{poke GDExtensionClassMethodInfo, call_func} info call
      #{poke GDExtensionClassMethodInfo, ptrcall_func} info ptrCall
      #{poke GDExtensionClassMethodInfo, method_flags} info (#{const GDEXTENSION_METHOD_FLAGS_DEFAULT} :: Word32)
      #{poke GDExtensionClassMethodInfo, has_return_value} info (hasReturn :: #{type GDExtensionBool})
      #{poke GDExtensionClassMethodInfo, return_value_info} info infos
      #{poke GDExtensionClassMethodInfo, argument_count} info argumentCount
      #{poke GDExtensionClassMethodInfo, arguments_info} info (infos `plusPtr` fromIntegral propertyInfoSize :: Ptr ())
      #{poke GDExtensionClassMethodInfo, arguments_metadata} info metadata
      callRegisterMethod (castFunPtr register) library className info
  where
    count = fromIntegral argumentCount
    metadataSize = #{size GDExtensionClassMethodArgumentMetadata}
    pokeMetadata :: Ptr () -> IO ()
    pokeMetadata = flip poke (#{const GDEXTENSION_METHOD_ARGUMENT_METADATA_NONE} :: #{type GDExtensionClassMethodArgumentMetadata}) . castPtr
