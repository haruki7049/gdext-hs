{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The types of the values which the members of extension classes take, return
-- and hold (see "Godot.Member"). A type is a value with the conversions of a
-- Haskell type. A type of your own is made from one of these with 'refine':
--
-- > data Level = Easy | Hard
-- >
-- > level :: Type Level
-- > level = refine toLevel fromLevel int
module Godot.ValueType
  ( Type,
    GodotType (..),
    refine,

    -- * Basic types
    bool,
    int,
    double,
    string,
    stringNameType,
    nodePath,
    variant,

    -- * Value types of the engine
    vector2,
    vector2i,
    rect2,
    rect2i,
    vector3,
    vector3i,
    transform2D,
    vector4,
    vector4i,
    plane,
    quaternion,
    aabb,
    basis,
    transform3D,
    projection,
    color,
    rid,

    -- * Arrays, dictionaries and others
    callable,
    signalType,
    dictionary,
    array,
    packedByteArray,
    packedInt32Array,
    packedInt64Array,
    packedFloat32Array,
    packedFloat64Array,
    packedStringArray,
    packedVector2Array,
    packedVector3Array,
    packedColorArray,
    packedVector4Array,

    -- * Objects
    object,
    newObject,
  )
where

import Data.Int (Int64)
import Data.Proxy (Proxy (..))
import Data.Word (Word8)
import Foreign.C.Types (CInt)
import Foreign.Marshal.Utils (fromBool)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (Storable)
import Godot.Cast (castTo)
import Godot.Core
import Godot.ObjectClass
import qualified Godot.Support as S
import Godot.ValueType.Internal
import Godot.Variant (Variant (..))
import Godot.VirtualMethod (unsafeEngineClass)

-- | A type with a conversion to and from the one of the engine. A value which
-- the first function does not accept is refused: an argument of a method makes
-- the call fail.
refine :: (a -> Maybe b) -> (b -> a) -> Type a -> Type b
refine accept back base =
  Type
    { typeInfo = typeInfo base,
      typeDecode = fmap (>>= accept) . typeDecode base,
      typeEncode = typeEncode base . back,
      typeRead = \arguments index -> (>>= accept) <$> typeRead base arguments index,
      typeWrite = \result -> typeWrite base result . back,
      typeZero = typeZero base,
      typeReleased = typeReleased base . back
    }

plain :: CInt -> Info
plain number = Info number "" noHint usageDefault

-- | A type which is held in plain memory, given the number of the type and the
-- size of its zero
storable ::
  forall a.
  (Storable a) =>
  CInt ->
  (a -> Variant) ->
  (Variant -> Maybe a) ->
  Type a
storable number encode decode =
  Type
    { typeInfo = plain number,
      typeDecode = pure . decode,
      typeEncode = encode,
      typeRead = \arguments index -> liftIO (Just <$> S.argumentStorable arguments index),
      typeWrite = \result -> liftIO . S.returnStorable result,
      typeZero = S.defaultStorable (Proxy :: Proxy a),
      typeReleased = const (pure ())
    }

-- | A type whose values the engine builds and destroys
built ::
  CInt ->
  (a -> Variant) ->
  (Variant -> Maybe a) ->
  (Context -> Ptr (Ptr ()) -> Int -> IO a) ->
  (Context -> Ptr () -> a -> IO ()) ->
  Type a
built number encode decode reading writing =
  Type
    { typeInfo = plain number,
      typeDecode = pure . decode,
      typeEncode = encode,
      typeRead = \arguments index -> withContext $ \ctx -> Just <$> reading ctx arguments index,
      typeWrite = \result value -> withContext $ \ctx -> writing ctx result value,
      typeZero = S.noDefault,
      typeReleased = const (pure ())
    }

opaque :: (Opaque a) => CInt -> (a -> Variant) -> (Variant -> Maybe a) -> Type a
opaque number encode decode = built number encode decode S.argumentOpaque S.returnOpaque

bool :: Type Bool
bool =
  Type
    { typeInfo = plain 1,
      typeDecode =
        pure . \case
          VariantBool x -> Just x
          _ -> Nothing,
      typeEncode = VariantBool,
      typeRead = \arguments index -> liftIO (Just <$> S.argumentBool arguments index),
      typeWrite = \result -> liftIO . S.returnBool result,
      typeZero = \result -> S.returnStorable result (fromBool False :: Word8),
      typeReleased = const (pure ())
    }

int :: Type Int64
int = storable 2 VariantInt $ \case
  VariantInt x -> Just x
  _ -> Nothing

-- | The @float@ of the engine
double :: Type Double
double = storable 3 VariantFloat $ \case
  VariantFloat x -> Just x
  _ -> Nothing

string :: Type String
string = built 4 VariantString decode S.argumentString S.returnString
  where
    decode (VariantString x) = Just x
    decode _ = Nothing

-- | The @StringName@ of the engine
stringNameType :: Type String
stringNameType = built 21 VariantStringName decode S.argumentStringName S.returnStringName
  where
    decode (VariantStringName x) = Just x
    decode _ = Nothing

nodePath :: Type String
nodePath = built 22 VariantNodePath decode S.argumentNodePath S.returnNodePath
  where
    decode (VariantNodePath x) = Just x
    decode _ = Nothing

-- | A value of any type
variant :: Type Variant
variant =
  (built 0 id Just S.argumentVariant S.returnVariant)
    { typeInfo = Info 0 "" noHint usageNilIsVariant
    }

vector2 :: Type Vector2
vector2 = storable 5 VariantVector2 $ \case
  VariantVector2 x -> Just x
  _ -> Nothing

vector2i :: Type Vector2i
vector2i = storable 6 VariantVector2i $ \case
  VariantVector2i x -> Just x
  _ -> Nothing

rect2 :: Type Rect2
rect2 = storable 7 VariantRect2 $ \case
  VariantRect2 x -> Just x
  _ -> Nothing

rect2i :: Type Rect2i
rect2i = storable 8 VariantRect2i $ \case
  VariantRect2i x -> Just x
  _ -> Nothing

vector3 :: Type Vector3
vector3 = storable 9 VariantVector3 $ \case
  VariantVector3 x -> Just x
  _ -> Nothing

vector3i :: Type Vector3i
vector3i = storable 10 VariantVector3i $ \case
  VariantVector3i x -> Just x
  _ -> Nothing

transform2D :: Type Transform2D
transform2D = storable 11 VariantTransform2D $ \case
  VariantTransform2D x -> Just x
  _ -> Nothing

vector4 :: Type Vector4
vector4 = storable 12 VariantVector4 $ \case
  VariantVector4 x -> Just x
  _ -> Nothing

vector4i :: Type Vector4i
vector4i = storable 13 VariantVector4i $ \case
  VariantVector4i x -> Just x
  _ -> Nothing

plane :: Type Plane
plane = storable 14 VariantPlane $ \case
  VariantPlane x -> Just x
  _ -> Nothing

quaternion :: Type Quaternion
quaternion = storable 15 VariantQuaternion $ \case
  VariantQuaternion x -> Just x
  _ -> Nothing

aabb :: Type AABB
aabb = storable 16 VariantAABB $ \case
  VariantAABB x -> Just x
  _ -> Nothing

basis :: Type Basis
basis = storable 17 VariantBasis $ \case
  VariantBasis x -> Just x
  _ -> Nothing

transform3D :: Type Transform3D
transform3D = storable 18 VariantTransform3D $ \case
  VariantTransform3D x -> Just x
  _ -> Nothing

projection :: Type Projection
projection = storable 19 VariantProjection $ \case
  VariantProjection x -> Just x
  _ -> Nothing

color :: Type Color
color = storable 20 VariantColor $ \case
  VariantColor x -> Just x
  _ -> Nothing

rid :: Type RID
rid = storable 23 VariantRID $ \case
  VariantRID x -> Just x
  _ -> Nothing

callable :: Type Callable
callable = opaque 25 VariantCallable $ \case
  VariantCallable x -> Just x
  _ -> Nothing

signalType :: Type Signal
signalType = opaque 26 VariantSignal $ \case
  VariantSignal x -> Just x
  _ -> Nothing

dictionary :: Type Dictionary
dictionary = opaque 27 VariantDictionary $ \case
  VariantDictionary x -> Just x
  _ -> Nothing

array :: Type GArray
array = opaque 28 VariantArray $ \case
  VariantArray x -> Just x
  _ -> Nothing

packedByteArray :: Type PackedByteArray
packedByteArray = opaque 29 VariantPackedByteArray $ \case
  VariantPackedByteArray x -> Just x
  _ -> Nothing

packedInt32Array :: Type PackedInt32Array
packedInt32Array = opaque 30 VariantPackedInt32Array $ \case
  VariantPackedInt32Array x -> Just x
  _ -> Nothing

packedInt64Array :: Type PackedInt64Array
packedInt64Array = opaque 31 VariantPackedInt64Array $ \case
  VariantPackedInt64Array x -> Just x
  _ -> Nothing

packedFloat32Array :: Type PackedFloat32Array
packedFloat32Array = opaque 32 VariantPackedFloat32Array $ \case
  VariantPackedFloat32Array x -> Just x
  _ -> Nothing

packedFloat64Array :: Type PackedFloat64Array
packedFloat64Array = opaque 33 VariantPackedFloat64Array $ \case
  VariantPackedFloat64Array x -> Just x
  _ -> Nothing

packedStringArray :: Type PackedStringArray
packedStringArray = opaque 34 VariantPackedStringArray $ \case
  VariantPackedStringArray x -> Just x
  _ -> Nothing

packedVector2Array :: Type PackedVector2Array
packedVector2Array = opaque 35 VariantPackedVector2Array $ \case
  VariantPackedVector2Array x -> Just x
  _ -> Nothing

packedVector3Array :: Type PackedVector3Array
packedVector3Array = opaque 36 VariantPackedVector3Array $ \case
  VariantPackedVector3Array x -> Just x
  _ -> Nothing

packedColorArray :: Type PackedColorArray
packedColorArray = opaque 37 VariantPackedColorArray $ \case
  VariantPackedColorArray x -> Just x
  _ -> Nothing

packedVector4Array :: Type PackedVector4Array
packedVector4Array = opaque 38 VariantPackedVector4Array $ \case
  VariantPackedVector4Array x -> Just x
  _ -> Nothing

-- | An object of the class which the type lists, or of one derived from it, or
-- nothing. For example @object :: Type (Maybe Node)@.
--
-- A result of a method, or a property which is read, whose class is just
-- @Object@, is a @Variant@ to scripts: only that keeps a @RefCounted@ object
-- alive for every kind of call.
object :: forall c. (ObjectClass c) => Type (Maybe (Obj c))
object =
  Type
    { typeInfo = Info 24 name hint usageDefault,
      typeDecode = \case
        VariantNil -> pure (Just Nothing)
        VariantObject found -> accept found
        _ -> pure Nothing,
      typeEncode = VariantObject . fmap unsafeRetypeObject,
      typeRead = \arguments index ->
        withContext (\ctx -> S.argumentObject ctx arguments index) >>= accept,
      typeWrite = \result value -> withContext $ \ctx ->
        if "RefCounted" `elem` chain
          then S.returnReference ctx result value
          else S.returnObject result value,
      typeZero = (`S.returnStorable` nullPtr'),
      typeReleased = const (pure ())
    }
  where
    chain = classChain (Proxy :: Proxy c)
    name = if null chain then "Object" else last chain
    -- The editor offers the nodes or resources of the class for these hints:
    -- @PROPERTY_HINT_NODE_TYPE@ and @PROPERTY_HINT_RESOURCE_TYPE@.
    hint
      | "Node" `elem` chain = Hint 34 name
      | "Resource" `elem` chain = Hint 17 name
      | otherwise = noHint
    nullPtr' = nullPtr :: Ptr ()
    accept :: Maybe Object -> GodotM (Maybe (Maybe (Obj c)))
    accept Nothing = pure (Just Nothing)
    accept (Just found) = fmap Just <$> castTo (unsafeEngineClass name) found

-- | Like 'object', for the result of a method or a function which returns an
-- object which Haskell has just made, such as with 'newRefCounted'. Once the
-- engine has taken its own reference to it, Haskell gives up its own at once,
-- instead of when GHC next collects it and the engine next calls into Haskell.
-- So the object is freed as soon as the script lets go of it.
--
-- The result must not be used afterwards, so do not return an object which the
-- state of the instance or anything else still refers to.
newObject :: forall c. (ObjectClass c) => Type (Maybe (Obj c))
newObject = object {typeReleased = maybe (pure ()) releaseObject}

-- | The types which have one 'Type', for "Godot.Member.TH", which finds the types
-- of a function this way. A type of your own needs an instance:
--
-- > instance GodotType Level where
-- >   godotType = level
class GodotType a where
  godotType :: Type a

instance GodotType Bool where
  godotType = bool

instance GodotType Int64 where
  godotType = int

instance GodotType Double where
  godotType = double

instance GodotType [Char] where
  godotType = string

instance GodotType Variant where
  godotType = variant

instance GodotType Vector2 where
  godotType = vector2

instance GodotType Vector2i where
  godotType = vector2i

instance GodotType Rect2 where
  godotType = rect2

instance GodotType Rect2i where
  godotType = rect2i

instance GodotType Vector3 where
  godotType = vector3

instance GodotType Vector3i where
  godotType = vector3i

instance GodotType Transform2D where
  godotType = transform2D

instance GodotType Vector4 where
  godotType = vector4

instance GodotType Vector4i where
  godotType = vector4i

instance GodotType Plane where
  godotType = plane

instance GodotType Quaternion where
  godotType = quaternion

instance GodotType AABB where
  godotType = aabb

instance GodotType Basis where
  godotType = basis

instance GodotType Transform3D where
  godotType = transform3D

instance GodotType Projection where
  godotType = projection

instance GodotType Color where
  godotType = color

instance GodotType RID where
  godotType = rid

instance GodotType Callable where
  godotType = callable

instance GodotType Signal where
  godotType = signalType

instance GodotType Dictionary where
  godotType = dictionary

instance GodotType GArray where
  godotType = array

instance GodotType PackedByteArray where
  godotType = packedByteArray

instance GodotType PackedInt32Array where
  godotType = packedInt32Array

instance GodotType PackedInt64Array where
  godotType = packedInt64Array

instance GodotType PackedFloat32Array where
  godotType = packedFloat32Array

instance GodotType PackedFloat64Array where
  godotType = packedFloat64Array

instance GodotType PackedStringArray where
  godotType = packedStringArray

instance GodotType PackedVector2Array where
  godotType = packedVector2Array

instance GodotType PackedVector3Array where
  godotType = packedVector3Array

instance GodotType PackedColorArray where
  godotType = packedColorArray

instance GodotType PackedVector4Array where
  godotType = packedVector4Array

instance (ObjectClass c) => GodotType (Maybe (Obj c)) where
  godotType = object
