{-# LANGUAGE ExistentialQuantification #-}

-- | The representation of the types of values which members of extension classes
-- take and return. It is hidden from the users of the library, so that a
-- description of a type always agrees with its conversions.
module Godot.ValueType.Internal
  ( Info (..),
    Hint (..),
    noHint,
    usageDefault,
    usageNilIsVariant,
    Type (..),
    Property (..),
  )
where

import Data.Word (Word32)
import Foreign.C.Types (CInt)
import Foreign.Ptr (Ptr)
import Godot.Core
import Godot.Variant (Variant)

-- | What the engine is told about a value: the parts of
-- @GDExtensionPropertyInfo@ which do not depend on a name
data Info = Info
  { -- | The number in @Variant.Type@, where zero stands for any type
    infoType :: CInt,
    -- | The class of an object, or nothing
    infoClass :: String,
    infoHint :: Hint,
    -- | Bit field of @PropertyUsageFlags@
    infoUsage :: Word32
  }

-- | What the editor is told about the values of a property: a number of
-- @PropertyHint@ and the text which goes with it
data Hint = Hint Word32 String

noHint :: Hint
noHint = Hint 0 ""

-- | @PROPERTY_USAGE_DEFAULT@
usageDefault :: Word32
usageDefault = 6

-- | @PROPERTY_USAGE_DEFAULT@ and @PROPERTY_USAGE_NIL_IS_VARIANT@, for a value of
-- any type
usageNilIsVariant :: Word32
usageNilIsVariant = usageDefault + 131072

-- | A type of values which the engine knows, as the Haskell type @a@.
data Type a = Type
  { typeInfo :: Info,
    -- | Reads a value, or nothing if it is not one of the type
    typeDecode :: Variant -> GodotM (Maybe a),
    typeEncode :: a -> Variant,
    -- | Reads the argument with the index of a call with pointers
    typeRead :: Ptr (Ptr ()) -> Int -> GodotM (Maybe a),
    -- | Writes the result of a call with pointers, which refers to an
    -- initialized value except for plain memory
    typeWrite :: Ptr () -> a -> GodotM (),
    -- | Writes the result of a call with pointers which yields no value
    typeZero :: Ptr () -> IO (),
    -- | Runs once the engine has the result of a call, to give up what Haskell
    -- holds of the value
    typeReleased :: a -> GodotM ()
  }

-- | A property of an extension class whose state is @s@
data Property s = forall a. Property String (Type a) (s -> a) (a -> s -> s)
