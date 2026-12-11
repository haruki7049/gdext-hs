{-# LANGUAGE ForeignFunctionInterface #-}

-- | The GDExtension interface functions used by this package, loaded through
-- @p_get_proc_address@. The signatures follow @gdextension_interface.h@.
module Godot.Interface
  ( Interface (..),
    GetProcAddress,
    loadInterface,
    versionString,

    -- * Initialization
    LevelCallback,
    fillInitialization,
    MainLoopCallback,
    registerShutdown,

    -- * Function pointers returned by the interface
    PtrConstructor,
    PtrDestructor,
    PtrBuiltinMethod,
    PtrUtilityFunction,
    VariantFromType,
    TypeFromVariant,
    PtrBinary,
    PtrMember,
    PtrIndexed,
    callConstructor,
    callDestructor,
    callBuiltinMethod,
    callUtilityFunction,
    callVariantFromType,
    callTypeFromVariant,
    callBinary,
    callMember,
    callIndexed,
  )
where

import Data.Int (Int32, Int64)
import Data.Word (Word64, Word8)
import Foreign.C.String (CString, peekCString, withCString)
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (FunPtr, Ptr, castFunPtr, nullFunPtr)

type GetProcAddress = FunPtr (CString -> IO (FunPtr ()))

-- | @GDExtensionInitializeCallback@ and @GDExtensionDeinitializeCallback@
type LevelCallback = Ptr () -> CInt -> IO ()

-- | Fills @GDExtensionInitialization@. It takes the struct, the minimum
-- initialization level and the two callbacks.
foreign import ccall unsafe "hs_gd_fill_initialization"
  fillInitialization :: Ptr () -> CInt -> FunPtr LevelCallback -> FunPtr LevelCallback -> IO ()

-- | @GDExtensionMainLoopShutdownCallback@
type MainLoopCallback = IO ()

foreign import ccall unsafe "hs_gd_register_main_loop_callbacks"
  cRegisterMainLoopCallbacks :: FunPtr () -> Ptr () -> FunPtr MainLoopCallback -> IO ()

-- | Has the engine call the action when it starts to shut down, while it is still
-- fully running. It takes @p_library@ of the entry point.
registerShutdown :: Interface -> Ptr () -> FunPtr MainLoopCallback -> IO ()
registerShutdown api = cRegisterMainLoopCallbacks (registerMainLoopCallbacks api)

foreign import ccall unsafe "hs_gd_version_string"
  cVersionString :: FunPtr () -> IO CString

-- | The version of the engine which loaded the extension.
versionString :: Interface -> IO String
versionString api = cVersionString (getGodotVersion2 api) >>= peekCString

type PtrConstructor = Ptr () -> Ptr (Ptr ()) -> IO ()

type PtrDestructor = Ptr () -> IO ()

type PtrBuiltinMethod = Ptr () -> Ptr (Ptr ()) -> Ptr () -> CInt -> IO ()

type PtrUtilityFunction = Ptr () -> Ptr (Ptr ()) -> CInt -> IO ()

type VariantFromType = Ptr () -> Ptr () -> IO ()

type TypeFromVariant = Ptr () -> Ptr () -> IO ()

-- | Operator evaluators, and the keyed getters and setters
type PtrBinary = Ptr () -> Ptr () -> Ptr () -> IO ()

-- | Member getters and setters
type PtrMember = Ptr () -> Ptr () -> IO ()

-- | Indexed getters and setters
type PtrIndexed = Ptr () -> Int64 -> Ptr () -> IO ()

data Interface = Interface
  { stringNameNewWithUtf8Chars :: Ptr () -> CString -> IO (),
    stringNewWithUtf8Chars :: Ptr () -> CString -> IO (),
    stringToUtf8Chars :: Ptr () -> CString -> Int64 -> IO Int64,
    variantGetPtrConstructor :: CInt -> Int32 -> IO (FunPtr PtrConstructor),
    variantGetPtrDestructor :: CInt -> IO (FunPtr PtrDestructor),
    variantGetPtrBuiltinMethod :: CInt -> Ptr () -> Int64 -> IO (FunPtr PtrBuiltinMethod),
    variantGetPtrUtilityFunction :: Ptr () -> Int64 -> IO (FunPtr PtrUtilityFunction),
    getVariantFromTypeConstructor :: CInt -> IO (FunPtr VariantFromType),
    variantDestroy :: Ptr () -> IO (),
    variantNewNil :: Ptr () -> IO (),
    variantGetType :: Ptr () -> IO CInt,
    getVariantToTypeConstructor :: CInt -> IO (FunPtr TypeFromVariant),
    variantGetObjectInstanceId :: Ptr () -> IO Word64,
    objectGetInstanceFromId :: Word64 -> IO (Ptr ()),
    classdbGetClassTag :: Ptr () -> IO (Ptr ()),
    objectCastTo :: Ptr () -> Ptr () -> IO (Ptr ()),
    variantGetPtrOperatorEvaluator :: CInt -> CInt -> CInt -> IO (FunPtr PtrBinary),
    variantGetPtrGetter :: CInt -> Ptr () -> IO (FunPtr PtrMember),
    variantGetPtrSetter :: CInt -> Ptr () -> IO (FunPtr PtrMember),
    variantGetPtrIndexedGetter :: CInt -> IO (FunPtr PtrIndexed),
    variantGetPtrIndexedSetter :: CInt -> IO (FunPtr PtrIndexed),
    variantGetPtrKeyedGetter :: CInt -> IO (FunPtr PtrBinary),
    variantGetPtrKeyedSetter :: CInt -> IO (FunPtr PtrBinary),
    variantGetConstantValue :: CInt -> Ptr () -> Ptr () -> IO (),
    packedVector2ArrayOperatorIndex :: Ptr () -> Int64 -> IO (Ptr ()),
    classdbGetMethodBind :: Ptr () -> Ptr () -> Int64 -> IO (Ptr ()),
    classdbConstructObject2 :: Ptr () -> IO (Ptr ()),
    classdbUnregisterExtensionClass :: Ptr () -> Ptr () -> IO (),
    objectMethodBindPtrcall :: Ptr () -> Ptr () -> Ptr (Ptr ()) -> Ptr () -> IO (),
    objectSetInstance :: Ptr () -> Ptr () -> Ptr () -> IO (),
    objectDestroy :: Ptr () -> IO (),
    variantNewCopy :: Ptr () -> Ptr () -> IO (),
    refGetObject :: Ptr () -> IO (Ptr ()),
    refSetObject :: Ptr () -> Ptr () -> IO (),
    globalGetSingleton :: Ptr () -> IO (Ptr ()),
    -- | Takes a C struct, so it is only passed on to a C helper.
    classdbRegisterExtensionClass5 :: FunPtr (),
    -- | Takes a C struct, so it is only passed on to a C helper.
    callableCustomCreate :: FunPtr (),
    -- | Returns a C struct, so it is only passed on to a C helper.
    getGodotVersion2 :: FunPtr (),
    -- | Takes a C struct, so it is only passed on to a C helper.
    classdbRegisterExtensionClassMethod :: FunPtr (),
    -- | Takes a C struct, so it is only passed on to a C helper.
    registerMainLoopCallbacks :: FunPtr (),
    classdbRegisterExtensionClassProperty :: Ptr () -> Ptr () -> Ptr () -> Ptr () -> Ptr () -> IO (),
    classdbRegisterExtensionClassSignal :: Ptr () -> Ptr () -> Ptr () -> Ptr () -> Int64 -> IO (),
    variantCanConvertStrict :: CInt -> CInt -> IO Word8,
    variantConstruct :: CInt -> Ptr () -> Ptr (Ptr ()) -> Int32 -> Ptr () -> IO ()
  }

foreign import ccall "dynamic"
  mkGetProcAddress :: GetProcAddress -> CString -> IO (FunPtr ())

foreign import ccall "dynamic"
  mkStringNew :: FunPtr (Ptr () -> CString -> IO ()) -> Ptr () -> CString -> IO ()

foreign import ccall "dynamic"
  mkStringToUtf8 :: FunPtr (Ptr () -> CString -> Int64 -> IO Int64) -> Ptr () -> CString -> Int64 -> IO Int64

foreign import ccall "dynamic"
  mkGetConstructor :: FunPtr (CInt -> Int32 -> IO (FunPtr PtrConstructor)) -> CInt -> Int32 -> IO (FunPtr PtrConstructor)

foreign import ccall "dynamic"
  mkGetDestructor :: FunPtr (CInt -> IO (FunPtr PtrDestructor)) -> CInt -> IO (FunPtr PtrDestructor)

foreign import ccall "dynamic"
  mkGetBuiltinMethod ::
    FunPtr (CInt -> Ptr () -> Int64 -> IO (FunPtr PtrBuiltinMethod)) ->
    CInt ->
    Ptr () ->
    Int64 ->
    IO (FunPtr PtrBuiltinMethod)

foreign import ccall "dynamic"
  mkGetUtilityFunction ::
    FunPtr (Ptr () -> Int64 -> IO (FunPtr PtrUtilityFunction)) ->
    Ptr () ->
    Int64 ->
    IO (FunPtr PtrUtilityFunction)

foreign import ccall "dynamic"
  mkGetVariantFromType :: FunPtr (CInt -> IO (FunPtr VariantFromType)) -> CInt -> IO (FunPtr VariantFromType)

foreign import ccall "dynamic"
  mkUnary :: FunPtr (Ptr () -> IO ()) -> Ptr () -> IO ()

foreign import ccall "dynamic"
  mkUnaryReturn :: FunPtr (Ptr () -> IO (Ptr ())) -> Ptr () -> IO (Ptr ())

foreign import ccall "dynamic"
  mkBinary :: FunPtr (Ptr () -> Ptr () -> IO ()) -> Ptr () -> Ptr () -> IO ()

foreign import ccall "dynamic"
  mkTernary :: FunPtr (Ptr () -> Ptr () -> Ptr () -> IO ()) -> Ptr () -> Ptr () -> Ptr () -> IO ()

foreign import ccall "dynamic"
  mkOperatorIndex :: FunPtr (Ptr () -> Int64 -> IO (Ptr ())) -> Ptr () -> Int64 -> IO (Ptr ())

foreign import ccall "dynamic"
  mkGetMethodBind ::
    FunPtr (Ptr () -> Ptr () -> Int64 -> IO (Ptr ())) -> Ptr () -> Ptr () -> Int64 -> IO (Ptr ())

foreign import ccall "dynamic"
  mkPtrcall ::
    FunPtr (Ptr () -> Ptr () -> Ptr (Ptr ()) -> Ptr () -> IO ()) ->
    Ptr () ->
    Ptr () ->
    Ptr (Ptr ()) ->
    Ptr () ->
    IO ()

foreign import ccall "dynamic"
  mkRegisterProperty ::
    FunPtr (Ptr () -> Ptr () -> Ptr () -> Ptr () -> Ptr () -> IO ()) ->
    Ptr () ->
    Ptr () ->
    Ptr () ->
    Ptr () ->
    Ptr () ->
    IO ()

foreign import ccall "dynamic"
  mkRegisterSignal ::
    FunPtr (Ptr () -> Ptr () -> Ptr () -> Ptr () -> Int64 -> IO ()) ->
    Ptr () ->
    Ptr () ->
    Ptr () ->
    Ptr () ->
    Int64 ->
    IO ()

foreign import ccall "dynamic"
  mkCanConvert :: FunPtr (CInt -> CInt -> IO Word8) -> CInt -> CInt -> IO Word8

foreign import ccall "dynamic"
  mkVariantConstruct ::
    FunPtr (CInt -> Ptr () -> Ptr (Ptr ()) -> Int32 -> Ptr () -> IO ()) ->
    CInt ->
    Ptr () ->
    Ptr (Ptr ()) ->
    Int32 ->
    Ptr () ->
    IO ()

foreign import ccall "dynamic"
  callConstructor :: FunPtr PtrConstructor -> PtrConstructor

foreign import ccall "dynamic"
  callDestructor :: FunPtr PtrDestructor -> PtrDestructor

foreign import ccall "dynamic"
  callBuiltinMethod :: FunPtr PtrBuiltinMethod -> PtrBuiltinMethod

foreign import ccall "dynamic"
  callUtilityFunction :: FunPtr PtrUtilityFunction -> PtrUtilityFunction

foreign import ccall "dynamic"
  callVariantFromType :: FunPtr VariantFromType -> VariantFromType

foreign import ccall "dynamic"
  mkVariantGetType :: FunPtr (Ptr () -> IO CInt) -> Ptr () -> IO CInt

foreign import ccall "dynamic"
  mkGetTypeFromVariant :: FunPtr (CInt -> IO (FunPtr TypeFromVariant)) -> CInt -> IO (FunPtr TypeFromVariant)

foreign import ccall "dynamic"
  mkGetInstanceId :: FunPtr (Ptr () -> IO Word64) -> Ptr () -> IO Word64

foreign import ccall "dynamic"
  mkGetInstance :: FunPtr (Word64 -> IO (Ptr ())) -> Word64 -> IO (Ptr ())

foreign import ccall "dynamic"
  mkCastTo :: FunPtr (Ptr () -> Ptr () -> IO (Ptr ())) -> Ptr () -> Ptr () -> IO (Ptr ())

foreign import ccall "dynamic"
  callTypeFromVariant :: FunPtr TypeFromVariant -> TypeFromVariant

foreign import ccall "dynamic"
  mkGetOperator ::
    FunPtr (CInt -> CInt -> CInt -> IO (FunPtr PtrBinary)) -> CInt -> CInt -> CInt -> IO (FunPtr PtrBinary)

foreign import ccall "dynamic"
  mkGetMember :: FunPtr (CInt -> Ptr () -> IO (FunPtr PtrMember)) -> CInt -> Ptr () -> IO (FunPtr PtrMember)

foreign import ccall "dynamic"
  mkGetIndexed :: FunPtr (CInt -> IO (FunPtr PtrIndexed)) -> CInt -> IO (FunPtr PtrIndexed)

foreign import ccall "dynamic"
  mkGetKeyed :: FunPtr (CInt -> IO (FunPtr PtrBinary)) -> CInt -> IO (FunPtr PtrBinary)

foreign import ccall "dynamic"
  mkGetConstant :: FunPtr (CInt -> Ptr () -> Ptr () -> IO ()) -> CInt -> Ptr () -> Ptr () -> IO ()

foreign import ccall "dynamic"
  callBinary :: FunPtr PtrBinary -> PtrBinary

foreign import ccall "dynamic"
  callMember :: FunPtr PtrMember -> PtrMember

foreign import ccall "dynamic"
  callIndexed :: FunPtr PtrIndexed -> PtrIndexed

loadInterface :: GetProcAddress -> IO Interface
loadInterface getProcAddress =
  Interface
    <$> load mkStringNew "string_name_new_with_utf8_chars"
    <*> load mkStringNew "string_new_with_utf8_chars"
    <*> load mkStringToUtf8 "string_to_utf8_chars"
    <*> load mkGetConstructor "variant_get_ptr_constructor"
    <*> load mkGetDestructor "variant_get_ptr_destructor"
    <*> load mkGetBuiltinMethod "variant_get_ptr_builtin_method"
    <*> load mkGetUtilityFunction "variant_get_ptr_utility_function"
    <*> load mkGetVariantFromType "get_variant_from_type_constructor"
    <*> load mkUnary "variant_destroy"
    <*> load mkUnary "variant_new_nil"
    <*> load mkVariantGetType "variant_get_type"
    <*> load mkGetTypeFromVariant "get_variant_to_type_constructor"
    <*> load mkGetInstanceId "variant_get_object_instance_id"
    <*> load mkGetInstance "object_get_instance_from_id"
    <*> load mkUnaryReturn "classdb_get_class_tag"
    <*> load mkCastTo "object_cast_to"
    <*> load mkGetOperator "variant_get_ptr_operator_evaluator"
    <*> load mkGetMember "variant_get_ptr_getter"
    <*> load mkGetMember "variant_get_ptr_setter"
    <*> load mkGetIndexed "variant_get_ptr_indexed_getter"
    <*> load mkGetIndexed "variant_get_ptr_indexed_setter"
    <*> load mkGetKeyed "variant_get_ptr_keyed_getter"
    <*> load mkGetKeyed "variant_get_ptr_keyed_setter"
    <*> load mkGetConstant "variant_get_constant_value"
    <*> load mkOperatorIndex "packed_vector2_array_operator_index"
    <*> load mkGetMethodBind "classdb_get_method_bind"
    <*> load mkUnaryReturn "classdb_construct_object2"
    <*> load mkBinary "classdb_unregister_extension_class"
    <*> load mkPtrcall "object_method_bind_ptrcall"
    <*> load mkTernary "object_set_instance"
    <*> load mkUnary "object_destroy"
    <*> load mkBinary "variant_new_copy"
    <*> load mkUnaryReturn "ref_get_object"
    <*> load mkBinary "ref_set_object"
    <*> load mkUnaryReturn "global_get_singleton"
    <*> lookupFunction "classdb_register_extension_class5"
    <*> lookupFunction "callable_custom_create2"
    <*> lookupFunction "get_godot_version2"
    <*> lookupFunction "classdb_register_extension_class_method"
    <*> lookupFunction "register_main_loop_callbacks"
    <*> load mkRegisterProperty "classdb_register_extension_class_property"
    <*> load mkRegisterSignal "classdb_register_extension_class_signal"
    <*> load mkCanConvert "variant_can_convert_strict"
    <*> load mkVariantConstruct "variant_construct"
  where
    load :: (FunPtr f -> f) -> String -> IO f
    load wrap name = wrap . castFunPtr <$> lookupFunction name

    lookupFunction :: String -> IO (FunPtr ())
    lookupFunction name = do
      function <- withCString name (mkGetProcAddress getProcAddress)
      if function == nullFunPtr
        then ioError (userError ("GDExtension interface function not found: " ++ name))
        else pure function
