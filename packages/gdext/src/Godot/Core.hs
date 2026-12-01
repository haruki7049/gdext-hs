{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Shared state, built-in value types and the three ways of calling into the
-- engine: class methods, built-in type methods and utility functions.
--
-- The memory layouts assume a 64-bit build of Godot with single-precision
-- vectors (@float_64@ in @extension_api.json@).
module Godot.Core
  ( -- * Context
    Context (..),
    newContext,
    freeContext,
    releasePendingValues,
    stringName,

    -- * Values
    module Godot.Types,
    newOpaque,
    newRefCounted,
    constructObject,
    destroyObject,
    singletonObject,
    adoptReference,

    -- * Arguments
    Arg (..),
    argInt,
    argFloat,
    argBool,
    argVector2,
    argColor,
    argRect2,
    argObject,
    argOpaque,
    argString,
    argStringName,
    argNodePath,
    argVariantVector2,
    argPackedVector2Array,

    -- * Calls
    callMethod,
    callMethodReturning,
    callMethodString,
    callMethodObject,
    callMethodRef,
    callStaticBuiltin,
    callUtility,
    callUtilityReturning,
    printLine,

    -- * Support for "Godot.Variant"
    variantTypeOf,
    withNilVariant,
    withStorableVariant,
    withStringVariant,
    withStringNameVariant,
    withNodePathVariant,
    withObjectVariant,
    withOpaqueVariant,
    peekStorableVariant,
    peekStringVariant,
    peekStringNameVariant,
    peekNodePathVariant,
    peekObjectVariant,
    peekOpaqueVariant,

    -- * Support for "Godot.Support"
    argStorable,
    argTemporaryStringName,
    withArg,
    withArgs,
    callBuiltin,
    construct,
    destroy,
    peekString,
    peekAsString,
    retainObject,
    ptrcall,
    utility,
  )
where

import Control.Exception (bracket_)
import Control.Monad (forM_, when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Word (Word8)
import Foreign.C.String (castCharToCChar)
import Foreign.C.Types (CDouble (..), CInt)
import Foreign.Marshal.Alloc (alloca, allocaBytes, free, mallocBytes)
import Foreign.Marshal.Array (withArray0, withArrayLen)
import Foreign.Marshal.Utils (fillBytes, fromBool, toBool, with)
import Foreign.Ptr (Ptr, castPtr, nullFunPtr, nullPtr)
import Foreign.Storable (Storable (..))
import qualified GHC.Foreign as GHC
import GHC.IO.Encoding (utf8)
import Godot.Handle
import Godot.Interface
import Godot.Types

data Context = Context
  { interface :: Interface,
    -- | @p_library@ of the entry point, which identifies this extension.
    library :: Ptr (),
    -- | Every @StringName@ created so far. They live as long as the context.
    names :: IORef (Map.Map String (Ptr ())),
    methodBinds :: IORef (Map.Map (String, String) (Ptr ())),
    -- | Every value which has to be released
    handles :: HandleStore
  }

-- | Has to be called on the main thread of the engine.
newContext :: Interface -> Ptr () -> IO Context
newContext api libraryPtr =
  Context api libraryPtr
    <$> newIORef Map.empty
    <*> newIORef Map.empty
    <*> newHandleStore

-- | Releases every remaining value and frees the context.
freeContext :: Context -> IO ()
freeContext ctx = do
  -- Releasing calls into the engine, which needs the cached names.
  closeHandleStore (handles ctx)
  cached <- readIORef (names ctx)
  forM_ (Map.elems cached) $ \name -> do
    destroy ctx typeStringName name
    free name

-- | Releases the values which Haskell no longer refers to. The callbacks of the
-- engine do this on entry. Only the main thread releases anything.
releasePendingValues :: Context -> IO ()
releasePendingValues ctx = releasePending (handles ctx)

-- | Returns a pointer to the cached @StringName@ with the given ASCII content.
stringName :: Context -> String -> IO (Ptr ())
stringName ctx text = do
  cached <- Map.lookup text <$> readIORef (names ctx)
  case cached of
    Just name -> pure name
    Nothing -> do
      name <- mallocBytes pointerSizedBuiltin
      withArray0 0 (map castCharToCChar text) $ \chars ->
        stringNameNewWithLatin1Chars (interface ctx) name chars 0
      atomicModifyIORef' (names ctx) $ \m -> (Map.insert text name m, name)

-- Values ----------------------------------------------------------------------

-- | A new, empty value of an opaque built-in type, such as an @Array@.
newOpaque :: forall a. (Opaque a) => Context -> IO a
newOpaque ctx = do
  let variantType = opaqueType (Proxy :: Proxy a)
  value <- mallocBytes (opaqueSize (Proxy :: Proxy a))
  construct ctx variantType 0 value []
  opaqueFromHandle
    <$> newHandle (handles ctx) value (destroy ctx variantType value >> free value)

-- | Instantiates an engine class derived from @RefCounted@.
newRefCounted :: Context -> String -> IO Object
newRefCounted ctx className = do
  name <- stringName ctx className
  pointer <- classdbConstructObject2 (interface ctx) name
  let object = borrowedObject pointer
  -- NOTIFICATION_POSTINITIALIZE has to be sent after construction.
  callMethod ctx "Object" "notification" 4023243586 object [argInt 0, argBool False]
  _ <- callMethodReturning ctx "RefCounted" "init_ref" 2240911060 object [] :: IO Word8
  adoptReference ctx pointer

-- | Instantiates an engine class which is not derived from @RefCounted@. The
-- object lives until the engine or 'destroyObject' frees it.
constructObject :: Context -> String -> IO Object
constructObject ctx className = do
  name <- stringName ctx className
  object <- borrowedObject <$> classdbConstructObject2 (interface ctx) name
  -- NOTIFICATION_POSTINITIALIZE has to be sent after construction.
  callMethod ctx "Object" "notification" 4023243586 object [argInt 0, argBool False]
  pure object

-- | Frees an object which is not @RefCounted@. The object, and every other
-- 'Object' referring to it, must not be used afterwards.
destroyObject :: Context -> Object -> IO ()
destroyObject ctx (Object pointer Nothing) = objectDestroy (interface ctx) pointer
destroyObject _ (Object _ (Just _)) =
  ioError (userError "A RefCounted object is freed by releasing its references")

-- | The engine singleton with the name.
singletonObject :: Context -> String -> IO Object
singletonObject ctx name = do
  namePointer <- stringName ctx name
  borrowedObject <$> globalGetSingleton (interface ctx) namePointer

-- | Takes over a reference to a @RefCounted@ object, which is given back once
-- the result is no longer used.
adoptReference :: Context -> Ptr () -> IO Object
adoptReference ctx pointer
  | pointer == nullPtr = pure (borrowedObject pointer)
  | otherwise = Object pointer . Just <$> newHandle (handles ctx) pointer unreference
  where
    unreference = do
      isLast <-
        callMethodReturning ctx "RefCounted" "unreference" 2240911060 (borrowedObject pointer) []
      when (toBool (isLast :: Word8)) $
        objectDestroy (interface ctx) pointer

-- Variant types (GDExtensionVariantType) and their sizes ----------------------

typeString, typeVector2, typeStringName, typeNodePath, typeObject, typePackedVector2Array :: CInt
typeString = 4
typeVector2 = 5
typeStringName = 21
typeNodePath = 22
typeObject = 24
typePackedVector2Array = 35

-- | Size of @String@, @StringName@ and @NodePath@.
pointerSizedBuiltin :: Int
pointerSizedBuiltin = 8

variantSize, packedArraySize :: Int
variantSize = 24
packedArraySize = 16

destroy :: Context -> CInt -> Ptr () -> IO ()
destroy ctx variantType value = do
  destructor <- variantGetPtrDestructor (interface ctx) variantType
  callDestructor destructor value

construct :: Context -> CInt -> Int -> Ptr () -> [Ptr ()] -> IO ()
construct ctx variantType index destination arguments = do
  constructor <- variantGetPtrConstructor (interface ctx) variantType (fromIntegral index)
  withArrayLen arguments $ \_ array -> callConstructor constructor destination array

withString :: Context -> String -> (Ptr () -> IO r) -> IO r
withString ctx text action =
  allocaBytes pointerSizedBuiltin $ \string ->
    bracket_
      (GHC.withCString utf8 text (stringNewWithUtf8Chars (interface ctx) string))
      (destroy ctx typeString string)
      (action string)

peekString :: Context -> Ptr () -> IO String
peekString ctx string = do
  bytes <- stringToUtf8Chars (interface ctx) string nullPtr 0
  allocaBytes (fromIntegral bytes) $ \buffer -> do
    _ <- stringToUtf8Chars (interface ctx) string buffer bytes
    GHC.peekCStringLen utf8 (buffer, fromIntegral bytes)

-- | A temporary value of a type which has a constructor from @String@, namely
-- @StringName@ and @NodePath@.
withFromString :: Context -> CInt -> String -> (Ptr () -> IO r) -> IO r
withFromString ctx variantType text action =
  withString ctx text $ \string ->
    allocaBytes pointerSizedBuiltin $ \value ->
      bracket_
        -- Constructor 2 of both types takes a String.
        (construct ctx variantType 2 value [string])
        (destroy ctx variantType value)
        (action value)

-- | Reads a value through the constructor of @String@ with the given index.
peekAsString :: Context -> Int -> Ptr () -> IO String
peekAsString ctx constructor value =
  allocaBytes pointerSizedBuiltin $ \string ->
    bracket_
      (construct ctx typeString constructor string [value])
      (destroy ctx typeString string)
      (peekString ctx string)

withTypedVariant :: Context -> CInt -> Ptr () -> (Ptr () -> IO r) -> IO r
withTypedVariant ctx variantType value action =
  allocaBytes variantSize $ \variant -> do
    fromType <- getVariantFromTypeConstructor (interface ctx) variantType
    bracket_
      (callVariantFromType fromType variant value)
      (variantDestroy (interface ctx) variant)
      (action variant)

-- Variants --------------------------------------------------------------------

-- The @with@ functions build a Variant which lives until the action returns. The
-- @peek@ functions read a Variant of the matching type, without taking it over.

-- | The number of the type of the value in @Variant.Type@.
variantTypeOf :: Context -> Ptr () -> IO CInt
variantTypeOf ctx = variantGetType (interface ctx)

withNilVariant :: Context -> (Ptr () -> IO r) -> IO r
withNilVariant ctx action =
  allocaBytes variantSize $ \variant ->
    bracket_
      (variantNewNil (interface ctx) variant)
      (variantDestroy (interface ctx) variant)
      (action variant)

-- | For the types which Haskell holds by value, given the type number.
withStorableVariant :: (Storable a) => Context -> CInt -> a -> (Ptr () -> IO r) -> IO r
withStorableVariant ctx variantType value action =
  with value $ \pointer -> withTypedVariant ctx variantType (castPtr pointer) action

withStringVariant :: Context -> String -> (Ptr () -> IO r) -> IO r
withStringVariant ctx text action =
  withString ctx text $ \string -> withTypedVariant ctx typeString string action

-- | The @StringName@ is not cached, unlike the ones of 'stringName'.
withStringNameVariant :: Context -> String -> (Ptr () -> IO r) -> IO r
withStringNameVariant ctx text action =
  withFromString ctx typeStringName text $ \name ->
    withTypedVariant ctx typeStringName name action

withNodePathVariant :: Context -> String -> (Ptr () -> IO r) -> IO r
withNodePathVariant ctx text action =
  withFromString ctx typeNodePath text $ \path ->
    withTypedVariant ctx typeNodePath path action

withObjectVariant :: Context -> Object -> (Ptr () -> IO r) -> IO r
withObjectVariant ctx object@(Object pointer _) action =
  withObject object $ \_ -> withStorableVariant ctx typeObject pointer action

withOpaqueVariant :: forall a r. (Opaque a) => Context -> a -> (Ptr () -> IO r) -> IO r
withOpaqueVariant ctx value action =
  withHandle (opaqueHandle value) $ \pointer ->
    withTypedVariant ctx (opaqueType (Proxy :: Proxy a)) pointer action

-- | Copies the value of the Variant to uninitialized memory.
fromVariant :: Context -> CInt -> Ptr () -> Ptr () -> IO ()
fromVariant ctx variantType destination variant = do
  constructor <- getVariantToTypeConstructor (interface ctx) variantType
  callTypeFromVariant constructor destination variant

peekStorableVariant :: (Storable a) => Context -> CInt -> Ptr () -> IO a
peekStorableVariant ctx variantType variant =
  alloca $ \result -> do
    fromVariant ctx variantType (castPtr result) variant
    peek result

-- | Reads a value of a type which is converted to @String@, by way of the
-- action which reads the temporary copy.
peekTextVariant :: Context -> CInt -> (Ptr () -> IO String) -> Ptr () -> IO String
peekTextVariant ctx variantType readCopy variant =
  allocaBytes pointerSizedBuiltin $ \copy ->
    bracket_
      (fromVariant ctx variantType copy variant)
      (destroy ctx variantType copy)
      (readCopy copy)

peekStringVariant :: Context -> Ptr () -> IO String
peekStringVariant ctx = peekTextVariant ctx typeString (peekString ctx)

peekStringNameVariant :: Context -> Ptr () -> IO String
peekStringNameVariant ctx =
  -- Constructor 2 is String(StringName).
  peekTextVariant ctx typeStringName (peekAsString ctx 2)

peekNodePathVariant :: Context -> Ptr () -> IO String
peekNodePathVariant ctx =
  -- Constructor 3 is String(NodePath).
  peekTextVariant ctx typeNodePath (peekAsString ctx 3)

-- | A freed object reads as a null one. For a @RefCounted@ object the result
-- holds a reference of its own.
peekObjectVariant :: Context -> Ptr () -> IO Object
peekObjectVariant ctx variant = do
  let api = interface ctx
  -- The pointer stored in the Variant may be dangling, so look the object up.
  instanceId <- variantGetObjectInstanceId api variant
  objectGetInstanceFromId api instanceId >>= retainObject ctx

-- | Takes a reference of its own if the object at the pointer, which has to be
-- alive or null, is @RefCounted@.
retainObject :: Context -> Ptr () -> IO Object
retainObject ctx pointer
  | pointer == nullPtr = pure (borrowedObject pointer)
  | otherwise = do
      let api = interface ctx
      tag <- stringName ctx "RefCounted" >>= classdbGetClassTag api
      counted <- objectCastTo api pointer tag
      if counted == nullPtr
        then pure (borrowedObject pointer)
        else do
          referenced <-
            callMethodReturning ctx "RefCounted" "reference" 2240911060 (borrowedObject pointer) []
          if toBool (referenced :: Word8)
            then adoptReference ctx pointer
            else pure (borrowedObject nullPtr)

peekOpaqueVariant :: forall a. (Opaque a) => Context -> Ptr () -> IO a
peekOpaqueVariant ctx variant = do
  let variantType = opaqueType (Proxy :: Proxy a)
  value <- mallocBytes (opaqueSize (Proxy :: Proxy a))
  fromVariant ctx variantType value variant
  opaqueFromHandle
    <$> newHandle (handles ctx) value (destroy ctx variantType value >> free value)

-- Arguments -------------------------------------------------------------------

-- | A value that lives in memory for the duration of a call.
newtype Arg = Arg (forall r. (Ptr () -> IO r) -> IO r)

argStorable :: (Storable a) => a -> Arg
argStorable value = Arg $ \action -> with value (action . castPtr)

argInt :: Int -> Arg
argInt value = argStorable (fromIntegral value :: Int64)

argFloat :: Double -> Arg
argFloat value = argStorable (CDouble value)

argBool :: Bool -> Arg
argBool value = argStorable (fromBool value :: Word8)

argVector2 :: Vector2 -> Arg
argVector2 = argStorable

argColor :: Color -> Arg
argColor = argStorable

argRect2 :: Rect2 -> Arg
argRect2 = argStorable

argObject :: Object -> Arg
argObject object@(Object pointer _) = Arg $ \action ->
  withObject object $ \_ -> with pointer (action . castPtr)

-- | A value of an opaque built-in type.
argOpaque :: (Opaque a) => a -> Arg
argOpaque value = Arg (withHandle (opaqueHandle value))

argString :: Context -> String -> Arg
argString ctx text = Arg (withString ctx text)

argStringName :: Context -> String -> Arg
argStringName ctx text = Arg (\action -> stringName ctx text >>= action)

-- | A @StringName@ which is not cached, for arbitrary text.
argTemporaryStringName :: Context -> String -> Arg
argTemporaryStringName ctx text = Arg (withFromString ctx typeStringName text)

-- | Gives access to the value of the argument.
withArg :: Arg -> (Ptr () -> IO r) -> IO r
withArg (Arg withPointer) = withPointer

argNodePath :: Context -> String -> Arg
argNodePath ctx text = Arg (withFromString ctx typeNodePath text)

argVariantVector2 :: Context -> Vector2 -> Arg
argVariantVector2 ctx value = Arg $ \action ->
  with value $ \pointer -> withTypedVariant ctx typeVector2 (castPtr pointer) action

argVariantString :: Context -> String -> Arg
argVariantString ctx text = Arg $ \action ->
  withString ctx text $ \string -> withTypedVariant ctx typeString string action

argPackedVector2Array :: Context -> [Vector2] -> Arg
argPackedVector2Array ctx points = Arg $ \action ->
  allocaBytes packedArraySize $ \array ->
    bracket_
      (construct ctx typePackedVector2Array 0 array [])
      (destroy ctx typePackedVector2Array array)
      $ do
        alloca $ \result ->
          callBuiltin
            ctx
            typePackedVector2Array
            "resize"
            848867239
            array
            [argInt (length points)]
            (castPtr (result :: Ptr Int64))
        forM_ (zip [0 ..] points) $ \(index, point) -> do
          element <- packedVector2ArrayOperatorIndex (interface ctx) array index
          poke (castPtr element) point
        action array

withArgs :: [Arg] -> (Ptr (Ptr ()) -> CInt -> IO r) -> IO r
withArgs arguments action = go arguments []
  where
    go [] pointers =
      withArrayLen (reverse pointers) $ \count array -> action array (fromIntegral count)
    go (Arg withPointer : rest) pointers =
      withPointer $ \pointer -> go rest (pointer : pointers)

-- Calls -----------------------------------------------------------------------

methodBind :: Context -> String -> String -> Int64 -> IO (Ptr ())
methodBind ctx className method hash = do
  cached <- Map.lookup (className, method) <$> readIORef (methodBinds ctx)
  case cached of
    Just bind -> pure bind
    Nothing -> do
      classPtr <- stringName ctx className
      methodPtr <- stringName ctx method
      bind <- classdbGetMethodBind (interface ctx) classPtr methodPtr hash
      if bind == nullPtr
        then ioError (userError ("Method not found: " ++ className ++ "." ++ method))
        else atomicModifyIORef' (methodBinds ctx) $ \m ->
          (Map.insert (className, method) bind m, bind)

ptrcall :: Context -> String -> String -> Int64 -> Object -> [Arg] -> Ptr () -> IO ()
ptrcall ctx className method hash object arguments result = do
  bind <- methodBind ctx className method hash
  withArgs arguments $ \array _ ->
    withObject object $ \self ->
      objectMethodBindPtrcall (interface ctx) bind self array result

-- | Calls a class method that returns nothing. The class name, method name and
-- hash come from @extension_api.json@.
callMethod :: Context -> String -> String -> Int64 -> Object -> [Arg] -> IO ()
callMethod ctx className method hash object arguments =
  ptrcall ctx className method hash object arguments nullPtr

-- | Calls a class method that returns a plain value.
callMethodReturning ::
  (Storable r) => Context -> String -> String -> Int64 -> Object -> [Arg] -> IO r
callMethodReturning ctx className method hash object arguments =
  alloca $ \result -> do
    ptrcall ctx className method hash object arguments (castPtr result)
    peek result

callMethodString :: Context -> String -> String -> Int64 -> Object -> [Arg] -> IO String
callMethodString ctx className method hash object arguments =
  allocaBytes pointerSizedBuiltin $ \result -> do
    -- An all-zero String is a valid empty one, ready to be assigned to.
    fillBytes result 0 pointerSizedBuiltin
    bracket_ (pure ()) (destroy ctx typeString result) $ do
      ptrcall ctx className method hash object arguments result
      peekString ctx result

-- | Calls a class method that returns an object which is not @RefCounted@.
callMethodObject :: Context -> String -> String -> Int64 -> Object -> [Arg] -> IO Object
callMethodObject ctx className method hash object arguments =
  borrowedObject <$> callMethodPointer ctx className method hash object arguments

-- | Calls a class method that returns a @RefCounted@ object. The reference which
-- comes with it is given back once the result is no longer used.
callMethodRef :: Context -> String -> String -> Int64 -> Object -> [Arg] -> IO Object
callMethodRef ctx className method hash object arguments =
  callMethodPointer ctx className method hash object arguments >>= adoptReference ctx

callMethodPointer ::
  Context -> String -> String -> Int64 -> Object -> [Arg] -> IO (Ptr ())
callMethodPointer ctx className method hash object arguments =
  alloca $ \result -> do
    poke result nullPtr
    ptrcall ctx className method hash object arguments (castPtr result)
    peek result

callBuiltin ::
  Context -> CInt -> String -> Int64 -> Ptr () -> [Arg] -> Ptr () -> IO ()
callBuiltin ctx variantType method hash base arguments result = do
  methodPtr <- stringName ctx method
  function <- variantGetPtrBuiltinMethod (interface ctx) variantType methodPtr hash
  when (function == nullFunPtr) $
    ioError (userError ("Method not found: type " ++ show variantType ++ "." ++ method))
  withArgs arguments $ \array count ->
    callBuiltinMethod function base array result count

-- | Calls a static method of a built-in type, given its variant type number.
callStaticBuiltin :: (Storable r) => Context -> CInt -> String -> Int64 -> [Arg] -> IO r
callStaticBuiltin ctx variantType method hash arguments =
  alloca $ \result -> do
    callBuiltin ctx variantType method hash nullPtr arguments (castPtr result)
    peek result

utility :: Context -> String -> Int64 -> [Arg] -> Ptr () -> IO ()
utility ctx name hash arguments result = do
  namePtr <- stringName ctx name
  function <- variantGetPtrUtilityFunction (interface ctx) namePtr hash
  when (function == nullFunPtr) $
    ioError (userError ("Utility function not found: " ++ name))
  withArgs arguments $ \array count -> callUtilityFunction function result array count

-- | Calls a utility function that returns nothing.
callUtility :: Context -> String -> Int64 -> [Arg] -> IO ()
callUtility ctx name hash arguments = utility ctx name hash arguments nullPtr

callUtilityReturning :: (Storable r) => Context -> String -> Int64 -> [Arg] -> IO r
callUtilityReturning ctx name hash arguments =
  alloca $ \result -> do
    utility ctx name hash arguments (castPtr result)
    peek result

-- | Godot's @print@, which also reaches the output panel of the editor.
printLine :: Context -> String -> IO ()
printLine ctx text = callUtility ctx "print" 2648703342 [argVariantString ctx text]
