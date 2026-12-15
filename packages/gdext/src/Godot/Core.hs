{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Shared state and the basis of the generated bindings: creating objects,
-- converting values and calling into the engine.
--
-- The memory layouts assume a 64-bit build of Godot with single-precision
-- vectors (@float_64@ in @extension_api.json@).
module Godot.Core
  ( -- * Context
    Context (..),
    newContext,
    releaseHeldValues,
    freeContext,
    releasePendingValues,
    shutDown,
    releaseWhileShuttingDown,
    releaseOpaque,
    stringName,
    cachedClassName,

    -- * Calling into the engine
    GodotM,
    withContext,
    askContext,
    runGodot,
    MonadIO (..),
    MonadUnliftIO (..),

    -- * Values
    module Godot.Types,
    newOpaque,
    newRefCounted,
    constructObject,
    destroyObject,
    releaseObject,
    singletonObject,
    adoptReference,
    NullObject (..),
    requireObject,
    unsafeRetypeObject,

    -- * Arguments
    Arg (..),
    argInt,
    argBool,
    argObject,
    argNullableObject,
    argOpaque,
    argString,
    argStringName,
    argNodePath,

    -- * Calls
    callMethod,
    callMethodReturning,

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

import Control.Exception (Exception (..), IOException, bracket_, throwIO, try)
import Control.Monad (forM_, when)
import Control.Monad.IO.Unlift (MonadIO (..), MonadUnliftIO (..))
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.List (foldl')
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Word (Word8)
import Foreign.C.Types (CInt)
import Foreign.Marshal.Alloc (alloca, allocaBytes, free, mallocBytes)
import Foreign.Marshal.Array (peekArray, withArrayLen)
import Foreign.Marshal.Utils (fromBool, toBool, with)
import Foreign.Ptr (Ptr, castPtr, nullFunPtr, nullPtr)
import Foreign.Storable (Storable (..))
import qualified GHC.Foreign as GHC
import GHC.IO.Encoding (utf8)
import Godot.ClassRegistry (Classes, newClasses)
import Godot.Connections (Connections, Entry (entryReleased), disconnections, newConnections, takeEntries)
import Godot.Handle
import Godot.Interface
import Godot.Object.Internal (Obj (..), unsafeRetypeObject)
import Godot.Types

data Context = Context
  { interface :: Interface,
    -- | @p_library@ of the entry point, which identifies this extension.
    library :: Ptr (),
    -- | Every @StringName@ created so far. They live as long as the context.
    names :: IORef (Map.Map String (Ptr ())),
    methodBinds :: IORef (Map.Map (String, String) (Ptr ())),
    -- | The classes found by 'cachedClassName'
    classNames :: IORef (Map.Map String String),
    -- | The functions which are connected to signals
    connections :: Connections,
    -- | Every value which has to be released
    handles :: HandleStore,
    -- | The classes of the extension and the instances of their objects
    classes :: Classes,
    -- | Whether the engine is shutting down, see 'shutDown'
    shuttingDown :: IORef Bool
  }

-- Calling into the engine -----------------------------------------------------

-- | An action which calls into the engine. It is an 'IO' action which knows the
-- 'Context', so the calls do not take it. Other 'IO' actions are used with
-- 'liftIO'.
--
-- The library runs these actions: the setup of an extension and the virtual
-- methods of its classes are written in this monad. They run on the thread of
-- the engine which has called the extension.
newtype GodotM a = GodotM (Context -> IO a)

instance Functor GodotM where
  fmap f (GodotM action) = GodotM (fmap f . action)
  {-# INLINE fmap #-}

instance Applicative GodotM where
  pure value = GodotM (\_ -> pure value)
  {-# INLINE pure #-}
  GodotM function <*> GodotM argument = GodotM (\ctx -> function ctx <*> argument ctx)
  {-# INLINE (<*>) #-}

instance Monad GodotM where
  GodotM action >>= next = GodotM (\ctx -> action ctx >>= runGodot ctx . next)
  {-# INLINE (>>=) #-}

instance MonadIO GodotM where
  liftIO action = GodotM (const action)
  {-# INLINE liftIO #-}

instance MonadFail GodotM where
  fail message = liftIO (fail message)

-- | The action which does the given thing with the context. For bindings written
-- by hand on top of "Godot.Interface".
withContext :: (Context -> IO a) -> GodotM a
withContext = GodotM
{-# INLINE withContext #-}

-- | The context of the running action.
askContext :: GodotM Context
askContext = GodotM pure

-- | Runs the action with the context. It has to run on a thread on which calling
-- into the engine is allowed.
runGodot :: Context -> GodotM a -> IO a
runGodot ctx (GodotM action) = action ctx
{-# INLINE runGodot #-}

-- | 'withRunInIO' gives an 'IO' action the means to run actions of the engine,
-- for functions which take 'IO' callbacks, such as exception handlers:
--
-- > withRunInIO $ \run -> run work `finally` cleanUp
--
-- The same rule as for 'runGodot' applies to the thread which runs them.
-- Libraries which are written for 'MonadUnliftIO' take actions of 'GodotM' as
-- callbacks directly.
instance MonadUnliftIO GodotM where
  withRunInIO action = do
    ctx <- askContext
    liftIO (action (runGodot ctx))
  {-# INLINE withRunInIO #-}

-- Context ---------------------------------------------------------------------

-- | Has to be called on the main thread of the engine.
newContext :: Interface -> Ptr () -> IO Context
newContext api libraryPtr =
  Context api libraryPtr
    <$> newIORef Map.empty
    <*> newIORef Map.empty
    <*> newIORef Map.empty
    <*> newConnections
    <*> newHandleStore
    <*> newClasses
    <*> newIORef False

-- | Releases every value which Haskell still holds, even those which the state
-- of an object refers to, and disconnects the signals. The classes of the
-- extension have to be registered still: a value may be the last reference to
-- an object of one of them, such as one of a cycle of references, and the
-- engine frees such an object with the callbacks of its class.
releaseHeldValues :: Context -> IO ()
releaseHeldValues ctx = do
  -- Signals must not call into an extension which is gone.
  disconnections (connections ctx) >>= sequence_
  -- What the engine has not given up, such as callables which it still holds
  takeEntries (connections ctx) >>= mapM_ entryReleased
  closeHandleStore (handles ctx)

-- | Frees the context, once 'releaseHeldValues' has released its values. Those
-- need the cached names, as releasing calls into the engine.
freeContext :: Context -> IO ()
freeContext ctx = do
  cached <- readIORef (names ctx)
  forM_ (Map.elems cached) $ \name -> do
    destroy ctx typeStringName name
    free name

-- | Releases the values which Haskell no longer refers to. The callbacks of the
-- engine do this on entry. Only the main thread releases anything.
releasePendingValues :: Context -> IO ()
releasePendingValues ctx = releasePending (handles ctx)

-- | Called when the engine starts to shut down, before it frees the scene and
-- before the script languages finish. Values which the scripts made, such as
-- the lambdas of GDScript, have to be destroyed before then. So this releases
-- every value which Haskell no longer refers to, and from now on so does
-- 'releaseWhileShuttingDown', for the values which the freed objects held.
shutDown :: Context -> IO ()
shutDown ctx = do
  writeIORef (shuttingDown ctx) True
  releaseUnreferenced ctx

-- | Releases every value which Haskell no longer refers to, if the engine is
-- shutting down. For the callbacks which free what Haskell holds.
releaseWhileShuttingDown :: Context -> IO ()
releaseWhileShuttingDown ctx = do
  shutting <- readIORef (shuttingDown ctx)
  when shutting (releaseUnreferenced ctx)

-- | Finds every value which nothing refers to, and destroys it.
releaseUnreferenced :: Context -> IO ()
releaseUnreferenced ctx = do
  collectUnused
  releasePendingValues ctx

-- | Gives up the value at once, if on the main thread of the engine, and with
-- the next release otherwise. It must not be used afterwards.
releaseOpaque :: (Opaque a) => Context -> a -> IO ()
releaseOpaque ctx value = do
  dropHandle (opaqueHandle value)
  releasePending (handles ctx)

-- | Returns a pointer to the cached @StringName@ with the given content. Any
-- text is fine, such as a method named in Japanese, since it is passed as UTF-8.
stringName :: Context -> String -> IO (Ptr ())
stringName ctx text = do
  cached <- Map.lookup text <$> readIORef (names ctx)
  case cached of
    Just name -> pure name
    Nothing -> do
      name <- mallocBytes pointerSizedBuiltin
      GHC.withCString utf8 (engineText text) (stringNameNewWithUtf8Chars (interface ctx) name)
      -- Another thread may have cached the name since the lookup. Keep that one,
      -- so that every thread gets the same pointer, and free this one.
      kept <- atomicModifyIORef' (names ctx) $ \m -> case Map.lookup text m of
        Just earlier -> (m, earlier)
        Nothing -> (Map.insert text name m, name)
      when (kept /= name) $ do
        destroy ctx typeStringName name
        free name
      pure kept

-- | What the action finds for the class with the name, which it runs only the
-- first time.
cachedClassName :: String -> GodotM String -> GodotM String
cachedClassName name find = do
  ctx <- askContext
  cached <- Map.lookup name <$> liftIO (readIORef (classNames ctx))
  case cached of
    Just found -> pure found
    Nothing -> do
      found <- find
      liftIO (atomicModifyIORef' (classNames ctx) $ \m -> (Map.insert name found m, ()))
      pure found

-- Values ----------------------------------------------------------------------

-- | A new, empty value of an opaque built-in type, such as an @Array@.
newOpaque :: forall a. (Opaque a) => GodotM a
newOpaque = withContext $ \ctx -> do
  let variantType = opaqueType (Proxy :: Proxy a)
  value <- mallocBytes (opaqueSize (Proxy :: Proxy a))
  construct ctx variantType 0 value []
  opaqueFromHandle
    <$> newHandle (handles ctx) value (destroy ctx variantType value >> free value)

-- | There was no object where there has to be one, such as in a result which
-- the API of the engine says is never null. Takes what was looked for.
newtype NullObject = NullObject String
  deriving (Show)

instance Exception NullObject where
  displayException (NullObject what) = "Null object: " ++ what

-- | The object, or 'NullObject' naming what was looked for.
--
-- Do not use this just to get rid of a 'Maybe'. That gives up what the
-- 'Maybe' is for: that the type checker makes the case of no object be
-- handled. Where there can be no object in normal use, handle 'Nothing',
-- for example with @case@ or @maybe@. This is for an object without which
-- the program cannot go on.
requireObject :: String -> Maybe (Obj c) -> IO (Obj c)
requireObject what = maybe (throwIO (NullObject what)) pure

-- | Instantiates an engine class derived from @RefCounted@.
newRefCounted :: String -> GodotM Object
newRefCounted className = withContext $ \ctx -> do
  name <- stringName ctx className
  pointer <- classdbConstructObject2 (interface ctx) name
  object <- requireObject ("new " ++ className) (borrowedObject pointer)
  -- NOTIFICATION_POSTINITIALIZE has to be sent after construction.
  runGodot ctx $ do
    callMethod "Object" "notification" 4023243586 object [argInt 0, argBool False]
    _ <- callMethodReturning "RefCounted" "init_ref" 2240911060 object [] :: GodotM Word8
    adopted <- adoptReference pointer
    liftIO (requireObject ("new " ++ className) adopted)

-- | Instantiates an engine class which is not derived from @RefCounted@. The
-- object lives until the engine or 'destroyObject' frees it.
constructObject :: String -> GodotM Object
constructObject className = withContext $ \ctx -> do
  name <- stringName ctx className
  pointer <- classdbConstructObject2 (interface ctx) name
  object <- requireObject ("new " ++ className) (borrowedObject pointer)
  -- NOTIFICATION_POSTINITIALIZE has to be sent after construction.
  runGodot ctx $ callMethod "Object" "notification" 4023243586 object [argInt 0, argBool False]
  pure object

-- | Frees an object which is not @RefCounted@. The object, and every other
-- 'Object' referring to it, must not be used afterwards.
destroyObject :: Obj c -> GodotM ()
destroyObject (Obj pointer Nothing) =
  withContext $ \ctx -> objectDestroy (interface ctx) pointer
destroyObject (Obj _ (Just _)) =
  liftIO (ioError (userError "A RefCounted object is freed by releasing its references"))

-- | Gives up the reference which Haskell holds to a @RefCounted@ object, at once
-- if on the main thread of the engine, and with the next release otherwise. By
-- default Haskell lets go of it only once GHC finds that nothing refers to it
-- and the engine next calls into Haskell, so an object which a script has
-- dropped can stay alive until then.
--
-- Call it once the engine has a reference of its own, such as after the object
-- was put into an @Array@, or set as a property. Do not call it while that is
-- not so, as the object is then freed: a method which returns the object does
-- not give the engine its reference before it returns, so use 'newObject' as
-- its result type instead.
--
-- Neither this 'Object' nor any other referring to it may be used afterwards.
-- It does nothing for an object which is not @RefCounted@.
releaseObject :: Obj c -> GodotM ()
releaseObject (Obj _ (Just handle)) = withContext $ \ctx -> do
  dropHandle handle
  releasePending (handles ctx)
releaseObject (Obj _ Nothing) = pure ()

-- | The engine singleton with the name.
singletonObject :: String -> GodotM Object
singletonObject name = withContext $ \ctx -> do
  namePointer <- stringName ctx name
  pointer <- globalGetSingleton (interface ctx) namePointer
  requireObject ("the singleton " ++ name) (borrowedObject pointer)

-- | Takes over a reference to a @RefCounted@ object, which is given back once
-- the result is no longer used. A null pointer is nothing.
adoptReference :: Ptr () -> GodotM (Maybe Object)
adoptReference pointer
  | pointer == nullPtr = pure Nothing
  | otherwise = withContext $ \ctx ->
      Just . Obj pointer . Just <$> newHandle (handles ctx) pointer (unreference ctx)
  where
    unreference ctx = do
      isLast <-
        runGodot ctx $
          callMethodReturning "RefCounted" "unreference" 2240911060 (Obj pointer Nothing :: Object) []
      when (toBool (isLast :: Word8)) $
        objectDestroy (interface ctx) pointer

-- Variant types (GDExtensionVariantType) and their sizes ----------------------

typeString, typeStringName, typeNodePath, typeObject :: CInt
typeString = 4
typeStringName = 21
typeNodePath = 22
typeObject = 24

-- | Size of @String@, @StringName@ and @NodePath@.
pointerSizedBuiltin :: Int
pointerSizedBuiltin = 8

variantSize :: Int
variantSize = 24

destroy :: Context -> CInt -> Ptr () -> IO ()
destroy ctx variantType value = do
  destructor <- variantGetPtrDestructor (interface ctx) variantType
  callDestructor destructor value

construct :: Context -> CInt -> Int -> Ptr () -> [Ptr ()] -> IO ()
construct ctx variantType index destination arguments = do
  constructor <- variantGetPtrConstructor (interface ctx) variantType (fromIntegral index)
  withArrayLen arguments $ \_ array -> callConstructor constructor destination array

-- | The text which the engine can take: each NUL and each lone surrogate is
-- replaced by U+FFFD, as the engine does where it converts text. Its functions
-- which make a @String@ end the text at the first NUL, so a NUL would silently
-- cut the rest, and a lone surrogate cannot be encoded as UTF-8, so it would
-- make the call fail.
engineText :: String -> String
engineText = map (\c -> if c == '\0' || (c >= '\xD800' && c <= '\xDFFF') then '\xFFFD' else c)

withString :: Context -> String -> (Ptr () -> IO r) -> IO r
withString ctx text action =
  allocaBytes pointerSizedBuiltin $ \string ->
    bracket_
      (GHC.withCString utf8 (engineText text) (stringNewWithUtf8Chars (interface ctx) string))
      (destroy ctx typeString string)
      (action string)

peekString :: Context -> Ptr () -> IO String
peekString ctx string = do
  bytes <- stringToUtf8Chars (interface ctx) string nullPtr 0
  allocaBytes (fromIntegral bytes) $ \buffer -> do
    _ <- stringToUtf8Chars (interface ctx) string buffer bytes
    strict <- try (GHC.peekCStringLen utf8 (buffer, fromIntegral bytes))
    case strict of
      Right text -> pure text
      -- A string of the engine can hold what UTF-8 does not allow, for example a
      -- lone surrogate from @get_string_from_utf16@. Do not fail the call for it.
      Left (_ :: IOException) -> decodeLenient <$> peekArray (fromIntegral bytes) (castPtr buffer)

-- | Decodes UTF-8, with U+FFFD for each sequence which is not valid: a lone
-- surrogate, a code point past U+10FFFF, an overlong form, a lead byte without
-- its continuation bytes, and a stray continuation byte.
decodeLenient :: [Word8] -> String
decodeLenient [] = []
decodeLenient (lead : rest)
  | lead < 0x80 = toEnum (fromIntegral lead) : decodeLenient rest
  | Just (count, least) <- sequenceOf lead =
      let (continuation, after) = splitAt count rest
          bits = fromIntegral lead .&. (0x7F `shiftR` (count + 1)) :: Int
          point = foldl' (\acc byte -> acc `shiftL` 6 .|. (fromIntegral byte .&. 0x3F)) bits continuation
          valid =
            length continuation == count
              && all isContinuation continuation
              && lead <= 0xF4
              && point >= least
              && point <= 0x10FFFF
              && not (point >= 0xD800 && point <= 0xDFFF)
       in if valid
            then toEnum point : decodeLenient after
            else '\xFFFD' : decodeLenient (drop (length (takeWhile isContinuation (take count rest))) rest)
  | otherwise = '\xFFFD' : decodeLenient rest
  where
    isContinuation byte = byte .&. 0xC0 == 0x80
    -- The number of continuation bytes after a lead byte, and the least code
    -- point which needs that many.
    sequenceOf byte
      | byte >= 0xC0 && byte <= 0xDF = Just (1, 0x80)
      | byte >= 0xE0 && byte <= 0xEF = Just (2, 0x800)
      | byte >= 0xF0 && byte <= 0xF7 = Just (3, 0x10000)
      | byte >= 0xF8 && byte <= 0xFB = Just (4, 0x200000)
      | byte >= 0xFC && byte <= 0xFD = Just (5, 0x4000000)
      | otherwise = Nothing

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

withObjectVariant :: Context -> Maybe (Obj c) -> (Ptr () -> IO r) -> IO r
withObjectVariant ctx Nothing action = withStorableVariant ctx typeObject nullPtr action
withObjectVariant ctx (Just object@(Obj pointer _)) action =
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

-- | A freed object reads as nothing, as a null one does. For a @RefCounted@
-- object the result holds a reference of its own.
peekObjectVariant :: Context -> Ptr () -> IO (Maybe Object)
peekObjectVariant ctx variant = do
  let api = interface ctx
  -- The pointer stored in the Variant may be dangling, so look the object up.
  instanceId <- variantGetObjectInstanceId api variant
  objectGetInstanceFromId api instanceId >>= retainObject ctx

-- | Takes a reference of its own if the object at the pointer, which has to be
-- alive or null, is @RefCounted@.
retainObject :: Context -> Ptr () -> IO (Maybe Object)
retainObject ctx pointer
  | pointer == nullPtr = pure Nothing
  | otherwise = do
      let api = interface ctx
      tag <- stringName ctx "RefCounted" >>= classdbGetClassTag api
      counted <- objectCastTo api pointer tag
      if counted == nullPtr
        then pure (borrowedObject pointer)
        else do
          referenced <-
            runGodot ctx $
              callMethodReturning "RefCounted" "reference" 2240911060 (Obj pointer Nothing :: Object) []
          if toBool (referenced :: Word8)
            then runGodot ctx (adoptReference pointer)
            else pure Nothing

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

argBool :: Bool -> Arg
argBool value = argStorable (fromBool value :: Word8)

argObject :: Obj c -> Arg
argObject object@(Obj pointer _) = Arg $ \action ->
  withObject object $ \_ -> with pointer (action . castPtr)

-- | An object, or null for nothing.
argNullableObject :: Maybe (Obj c) -> Arg
argNullableObject = maybe (argStorable (nullPtr :: Ptr ())) argObject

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

ptrcall :: Context -> String -> String -> Int64 -> Maybe (Obj c) -> [Arg] -> Ptr () -> IO ()
ptrcall ctx className method hash object arguments result = do
  bind <- methodBind ctx className method hash
  withArgs arguments $ \array _ ->
    maybe ($ nullPtr) withObject object $ \self ->
      objectMethodBindPtrcall (interface ctx) bind self array result

-- | Calls a class method that returns nothing. The class name, method name and
-- hash come from @extension_api.json@.
callMethod :: String -> String -> Int64 -> Obj c -> [Arg] -> GodotM ()
callMethod className method hash object arguments = withContext $ \ctx ->
  ptrcall ctx className method hash (Just object) arguments nullPtr

-- | Calls a class method that returns a plain value.
callMethodReturning ::
  (Storable r) => String -> String -> Int64 -> Obj c -> [Arg] -> GodotM r
callMethodReturning className method hash object arguments = withContext $ \ctx ->
  alloca $ \result -> do
    ptrcall ctx className method hash (Just object) arguments (castPtr result)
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

utility :: Context -> String -> Int64 -> [Arg] -> Ptr () -> IO ()
utility ctx name hash arguments result = do
  namePtr <- stringName ctx name
  function <- variantGetPtrUtilityFunction (interface ctx) namePtr hash
  when (function == nullFunPtr) $
    ioError (userError ("Utility function not found: " ++ name))
  withArgs arguments $ \array count -> callUtilityFunction function result array count
