{-# LANGUAGE ScopedTypeVariables #-}

-- | What the generated functions are made of.
--
-- A call writes its result to a destination. The @result@ functions provide an
-- initialized one, as methods, operators and getters assign to it, and the
-- @constructed@ functions an uninitialized one, as constructors need.
module Godot.Support
  ( Invocation,

    -- * Calls
    method,
    classMethod,
    utilityFunction,
    constructor,
    operator,
    getter,
    setter,
    indexedGet,
    indexedSet,
    keyedGet,
    keyedSet,
    constant,
    nilArg,

    -- * Results
    noResult,
    resultStorable,
    resultBool,
    resultString,
    resultStringName,
    resultNodePath,
    resultOpaque,
    resultObject,
    resultOwned,
    resultBorrowed,
    resultVariant,
    constructedString,
    constructedStringName,
    constructedNodePath,
    constructedOpaque,

    -- * Changing values which Haskell holds by value
    updateStorable,
    updateString,

    -- * Arguments of virtual methods
    argumentBool,
    argumentStorable,
    argumentString,
    argumentStringName,
    argumentNodePath,
    argumentVariant,
    argumentObject,
    argumentBorrowed,
    argumentReference,
    argumentOpaque,

    -- * Results of virtual methods
    noDefault,
    defaultStorable,
    returnNothing,
    returnBool,
    returnStorable,
    returnString,
    returnStringName,
    returnNodePath,
    returnVariant,
    returnObject,
    returnReference,
    returnOpaque,
    returnTypedArray,
  )
where

import Control.Exception (bracket_, onException)
import Data.Int (Int64)
import Data.Proxy (Proxy (..))
import Data.Word (Word8)
import Foreign.C.Types (CInt)
import Foreign.Marshal.Alloc (alloca, allocaBytes, free, mallocBytes)
import Foreign.Marshal.Utils (fillBytes, fromBool, toBool, with)
import Foreign.Ptr (FunPtr, Ptr, castPtr, nullFunPtr, nullPtr)
import Foreign.Storable (Storable (..))
import Godot.Core
import Godot.Handle (newHandle, withHandle)
import Godot.Interface
import Godot.Variant (Variant, peekVariant, withVariant)

-- | A call which writes its result to the destination.
type Invocation = Ptr () -> IO ()

-- Calls -----------------------------------------------------------------------

found :: String -> FunPtr f -> IO (FunPtr f)
found what function
  | function == nullFunPtr = ioError (userError ("Godot has no " ++ what))
  | otherwise = pure function

-- | A method of a built-in type. A static method has no self.
method :: Context -> CInt -> String -> Int64 -> Maybe Arg -> [Arg] -> Invocation
method ctx variantType name hash self arguments destination =
  maybe ($ nullPtr) withArg self $ \base ->
    callBuiltin ctx variantType name hash base arguments destination

-- | A method of an engine class. A static method has no self.
classMethod ::
  Context -> String -> String -> Int64 -> Maybe (Obj c) -> [Arg] -> Invocation
classMethod = ptrcall

-- | A utility function of the engine.
utilityFunction :: Context -> String -> Int64 -> [Arg] -> Invocation
utilityFunction = utility

-- | The constructor of the type with the given index.
constructor :: Context -> CInt -> CInt -> [Arg] -> Invocation
constructor ctx variantType index arguments destination = do
  function <-
    variantGetPtrConstructor (interface ctx) variantType (fromIntegral index)
      >>= found ("constructor " ++ show index ++ " of type " ++ show variantType)
  withArgs arguments $ \array _ -> callConstructor function destination array

-- | An operator, given its number in @Variant.Operator@ and the types of the
-- operands. A unary operator has no right operand.
operator :: Context -> CInt -> CInt -> CInt -> Arg -> Maybe Arg -> Invocation
operator ctx number leftType rightType left right destination = do
  function <-
    variantGetPtrOperatorEvaluator (interface ctx) number leftType rightType
      >>= found ("operator " ++ show (number, leftType, rightType))
  withArg left $ \leftPointer ->
    maybe ($ nullPtr) withArg right $ \rightPointer ->
      callBinary function leftPointer rightPointer destination

-- | The operand which stands for @nil@.
nilArg :: Arg
nilArg = Arg $ \action ->
  -- As large as a Variant, and zero.
  allocaBytes 24 $ \pointer -> fillBytes pointer 0 24 >> action pointer

getter :: Context -> CInt -> String -> Arg -> Invocation
getter ctx variantType member self destination = do
  name <- stringName ctx member
  function <-
    variantGetPtrGetter (interface ctx) variantType name >>= found ("getter of " ++ member)
  withArg self $ \base -> callMember function base destination

-- | Changes the value at the base pointer.
setter :: Context -> CInt -> String -> Ptr () -> Arg -> IO ()
setter ctx variantType member base value = do
  name <- stringName ctx member
  function <-
    variantGetPtrSetter (interface ctx) variantType name >>= found ("setter of " ++ member)
  withArg value (callMember function base)

-- | The engine does not report an index out of bounds to the caller.
indexedGet :: Context -> CInt -> Arg -> Int64 -> Invocation
indexedGet ctx variantType self index destination = do
  function <-
    variantGetPtrIndexedGetter (interface ctx) variantType
      >>= found ("indexed getter of type " ++ show variantType)
  withArg self $ \base -> callIndexed function base index destination

indexedSet :: Context -> CInt -> Ptr () -> Int64 -> Arg -> IO ()
indexedSet ctx variantType base index value = do
  function <-
    variantGetPtrIndexedSetter (interface ctx) variantType
      >>= found ("indexed setter of type " ++ show variantType)
  withArg value (callIndexed function base index)

keyedGet :: Context -> CInt -> Arg -> Arg -> Invocation
keyedGet ctx variantType self key destination = do
  function <-
    variantGetPtrKeyedGetter (interface ctx) variantType
      >>= found ("keyed getter of type " ++ show variantType)
  withArg self $ \base ->
    withArg key $ \keyPointer -> callBinary function base keyPointer destination

keyedSet :: Context -> CInt -> Ptr () -> Arg -> Arg -> IO ()
keyedSet ctx variantType base key value = do
  function <-
    variantGetPtrKeyedSetter (interface ctx) variantType
      >>= found ("keyed setter of type " ++ show variantType)
  withArg key $ \keyPointer -> withArg value (callBinary function base keyPointer)

-- | Reads a constant of the type, which the engine returns as a Variant.
constant :: Context -> CInt -> String -> (Ptr () -> IO a) -> IO a
constant ctx variantType name readVariant = do
  let api = interface ctx
  namePointer <- stringName ctx name
  allocaBytes 24 $ \variant ->
    bracket_
      (variantGetConstantValue api variantType namePointer variant)
      (variantDestroy api variant)
      (readVariant variant)

-- Results ---------------------------------------------------------------------

noResult :: Invocation -> IO ()
noResult invoke = invoke nullPtr

-- | For the types which Haskell holds by value.
resultStorable :: forall a. (Storable a) => Invocation -> IO a
resultStorable invoke =
  alloca $ \result -> do
    fillBytes result 0 (sizeOf (undefined :: a))
    invoke (castPtr result)
    peek result

resultBool :: Invocation -> IO Bool
resultBool invoke = toBool <$> (resultStorable invoke :: IO Word8)

-- | The variant type numbers of @String@, @StringName@ and @NodePath@, and the
-- size of each of them
typeString, typeStringName, typeNodePath :: CInt
typeString = 4
typeStringName = 21
typeNodePath = 22

textSize :: Int
textSize = 8

typeArray :: CInt
typeArray = 28

resultText :: Context -> CInt -> (Ptr () -> IO String) -> Invocation -> IO String
resultText ctx variantType readValue invoke =
  allocaBytes textSize $ \value ->
    bracket_
      (construct ctx variantType 0 value [])
      (destroy ctx variantType value)
      (invoke value >> readValue value)

resultString, resultStringName, resultNodePath :: Context -> Invocation -> IO String
resultString ctx = resultText ctx typeString (peekString ctx)
-- Constructors 2 and 3 are String(StringName) and String(NodePath).
resultStringName ctx = resultText ctx typeStringName (peekAsString ctx 2)
resultNodePath ctx = resultText ctx typeNodePath (peekAsString ctx 3)

constructedText :: Context -> CInt -> (Ptr () -> IO String) -> Invocation -> IO String
constructedText ctx variantType readValue invoke =
  allocaBytes textSize $ \value ->
    bracket_ (invoke value) (destroy ctx variantType value) (readValue value)

constructedString, constructedStringName, constructedNodePath :: Context -> Invocation -> IO String
constructedString ctx = constructedText ctx typeString (peekString ctx)
constructedStringName ctx = constructedText ctx typeStringName (peekAsString ctx 2)
constructedNodePath ctx = constructedText ctx typeNodePath (peekAsString ctx 3)

resultOpaque :: (Opaque a) => Context -> Invocation -> IO a
resultOpaque ctx invoke = do
  value <- runGodot ctx newOpaque
  withHandle (opaqueHandle value) invoke
  pure value

constructedOpaque :: forall a. (Opaque a) => Context -> Invocation -> IO a
constructedOpaque ctx invoke = do
  let variantType = opaqueType (Proxy :: Proxy a)
  value <- mallocBytes (opaqueSize (Proxy :: Proxy a))
  -- The value is not made when the invocation throws, so only its memory is freed.
  invoke value `onException` free value
  opaqueFromHandle
    <$> newHandle (handles ctx) value (destroy ctx variantType value >> free value)

-- | An object of which it is only known that it is an @Object@: if it turns out
-- to be @RefCounted@, a reference of its own is taken.
resultObject :: Context -> Invocation -> IO (Maybe (Obj c))
resultObject ctx invoke = retyped <$> (resultPointer invoke >>= retainObject ctx)

-- | An object which comes with a reference, as methods return the @RefCounted@
-- classes.
resultOwned :: Context -> Invocation -> IO (Maybe (Obj c))
resultOwned ctx invoke = retyped <$> (resultPointer invoke >>= runGodot ctx . adoptReference)

-- | An object of a class which is not @RefCounted@.
resultBorrowed :: Invocation -> IO (Maybe (Obj c))
resultBorrowed invoke = retyped . borrowedObject <$> resultPointer invoke

-- The generated bindings give the objects the classes which the API of the
-- engine says they have.
retyped :: Maybe Object -> Maybe (Obj c)
retyped = fmap unsafeRetypeObject

resultPointer :: Invocation -> IO (Ptr ())
resultPointer invoke =
  alloca $ \result -> do
    poke result nullPtr
    invoke (castPtr result)
    peek result

resultVariant :: Context -> Invocation -> IO Variant
resultVariant ctx invoke =
  withNilVariant ctx $ \variant -> invoke variant >> peekVariant ctx variant

-- Changing values -------------------------------------------------------------

updateStorable :: (Storable a) => a -> (Ptr () -> IO ()) -> IO a
updateStorable value change =
  with value $ \pointer -> change (castPtr pointer) >> peek pointer

updateString :: Context -> String -> (Ptr () -> IO ()) -> IO String
updateString ctx text change =
  withArg (argString ctx text) $ \pointer -> change pointer >> peekString ctx pointer

-- Virtual methods -------------------------------------------------------------

-- The arguments of a virtual method belong to the engine, so what is kept of
-- them is copied. The pointer for the result refers to an initialized value of
-- the result type, except for plain memory, which may be anything.

argumentPointer :: Ptr (Ptr ()) -> Int -> IO (Ptr ())
argumentPointer = peekElemOff

argumentStorable :: (Storable a) => Ptr (Ptr ()) -> Int -> IO a
argumentStorable arguments index = argumentPointer arguments index >>= peek . castPtr

argumentBool :: Ptr (Ptr ()) -> Int -> IO Bool
argumentBool arguments index = toBool <$> (argumentStorable arguments index :: IO Word8)

argumentString, argumentStringName, argumentNodePath :: Context -> Ptr (Ptr ()) -> Int -> IO String
argumentString ctx arguments index = argumentPointer arguments index >>= peekString ctx
argumentStringName ctx arguments index = argumentPointer arguments index >>= peekAsString ctx 2
argumentNodePath ctx arguments index = argumentPointer arguments index >>= peekAsString ctx 3

argumentVariant :: Context -> Ptr (Ptr ()) -> Int -> IO Variant
argumentVariant ctx arguments index = argumentPointer arguments index >>= peekVariant ctx

-- | An object of which it is only known that it is an @Object@.
argumentObject :: Context -> Ptr (Ptr ()) -> Int -> IO (Maybe (Obj c))
argumentObject ctx arguments index = retyped <$> (argumentStorable arguments index >>= retainObject ctx)

-- | An object of a class which is not @RefCounted@.
argumentBorrowed :: Ptr (Ptr ()) -> Int -> IO (Maybe (Obj c))
argumentBorrowed arguments index = retyped . borrowedObject <$> argumentStorable arguments index

-- | An object of a @RefCounted@ class, which is passed as a reference.
argumentReference :: Context -> Ptr (Ptr ()) -> Int -> IO (Maybe (Obj c))
argumentReference ctx arguments index =
  retyped <$> (argumentPointer arguments index >>= refGetObject (interface ctx) >>= retainObject ctx)

argumentOpaque :: forall a. (Opaque a) => Context -> Ptr (Ptr ()) -> Int -> IO a
argumentOpaque ctx arguments index = do
  source <- argumentPointer arguments index
  -- Constructor 1 of every type is the copy constructor.
  constructedOpaque ctx $ \value ->
    construct ctx (opaqueType (Proxy :: Proxy a)) 1 value [source]

-- | For results which the engine has initialized.
noDefault :: Ptr () -> IO ()
noDefault _ = pure ()

-- | For results in plain memory: zero.
defaultStorable :: forall a. (Storable a) => Proxy a -> Ptr () -> IO ()
defaultStorable _ result = fillBytes result 0 (sizeOf (undefined :: a))

returnNothing :: Ptr () -> () -> IO ()
returnNothing _ () = pure ()

returnStorable :: (Storable a) => Ptr () -> a -> IO ()
returnStorable result = poke (castPtr result)

returnBool :: Ptr () -> Bool -> IO ()
returnBool result value = returnStorable result (fromBool value :: Word8)

-- | Replaces the value by one made from the text, with the constructor of the
-- given index which takes a @String@.
returnText :: Context -> CInt -> Int -> Ptr () -> String -> IO ()
returnText ctx variantType index result text =
  withArg (argString ctx text) $ \string -> do
    destroy ctx variantType result
    construct ctx variantType index result [string]

returnString, returnStringName, returnNodePath :: Context -> Ptr () -> String -> IO ()
returnString ctx = returnText ctx typeString 1
returnStringName ctx = returnText ctx typeStringName 2
returnNodePath ctx = returnText ctx typeNodePath 2

returnVariant :: Context -> Ptr () -> Variant -> IO ()
returnVariant ctx result value =
  withVariant ctx value $ \source -> do
    variantDestroy (interface ctx) result
    variantNewCopy (interface ctx) result source

returnObject :: Ptr () -> Maybe (Obj c) -> IO ()
returnObject result = maybe (returnStorable result (nullPtr :: Ptr ())) (`withObject` returnStorable result)

-- | The engine takes a reference of its own.
returnReference :: Context -> Ptr () -> Maybe (Obj c) -> IO ()
returnReference ctx result = maybe (set nullPtr) (`withObject` set)
  where
    set = refSetObject (interface ctx) result

returnOpaque :: forall a. (Opaque a) => Context -> Ptr () -> a -> IO ()
returnOpaque ctx result value =
  withHandle (opaqueHandle value) $ \source -> do
    let variantType = opaqueType (Proxy :: Proxy a)
    destroy ctx variantType result
    construct ctx variantType 1 result [source]

-- | A typed array keeps its type: the elements are assigned to it with
-- @Array.assign@, whose hash this takes. The engine reports elements of another
-- type.
returnTypedArray :: (Opaque a) => Context -> Int64 -> Ptr () -> a -> IO ()
returnTypedArray ctx hash result value =
  callBuiltin ctx typeArray "assign" hash result [argOpaque value] nullPtr
