{-# LANGUAGE ExistentialQuantification #-}

-- | The representation of the members of extension classes, which
-- "Godot.Member" makes and "Godot.Class" registers.
module Godot.Member.Internal
  ( Signature (..),
    Returned (..),
    Method (..),
    SignalDeclaration (..),
  )
where

import Foreign.Ptr (Ptr)
import Godot.Core
import Godot.Lifecycle (Ref)
import Godot.ValueType.Internal (Info)
import Godot.Variant (Variant)

-- | The result of a call: as a Variant, written to the pointer of a call with
-- pointers, and what runs once the engine has it
data Returned = Returned Variant (Ptr () -> GodotM ()) (GodotM ())

-- | The arguments and the result of a function of the type @f@. @k@ is @()@ for
-- a signature without a result, which a signal needs.
data Signature k f = Signature
  { -- | The names and the types of the arguments
    signatureArguments :: [(String, Info)],
    signatureResult :: Maybe Info,
    -- | Writes the result of a call with pointers which yields no value
    signatureZero :: Ptr () -> IO (),
    -- | Applies the function to the arguments, which have to be as many as the
    -- signature has. The number is the index of the first of them. Yields the
    -- call, or the index of an argument which is not of its type.
    signatureDecode :: f -> Int -> [Variant] -> GodotM (Either Int (GodotM Returned)),
    -- | Like 'signatureDecode', for the arguments of a call with pointers
    signatureRead :: f -> Int -> Ptr (Ptr ()) -> GodotM (Either Int (GodotM Returned)),
    -- | The function which passes its arguments on
    signatureCollect :: k -> ([Variant] -> GodotM ()) -> f
  }

-- | A method of an extension class whose state is @s@
data Method s = forall k f. Method String (Signature k f) (Ref s -> f)

-- | A signal which a class with the list @p@ declares: its name, and the names
-- and the types of its arguments
data SignalDeclaration p = SignalDeclaration String [(String, Info)]
