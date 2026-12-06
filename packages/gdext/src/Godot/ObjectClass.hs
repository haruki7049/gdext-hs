{-# LANGUAGE ScopedTypeVariables #-}

-- | The names of the classes which the type of an object lists, for what has to
-- name the class of an object whose type is all there is, such as
-- 'Godot.ValueType.object'.
--
-- The classes of the engine have their instances with their types, in
-- "Godot.ClassTypes". A class of an extension which has a type of its own needs
-- one too:
--
-- > data PlayerTag sub
-- >
-- > instance (ObjectClass sub) => ObjectClass (PlayerTag sub) where
-- >   classChain = ownClass "Player"
module Godot.ObjectClass
  ( ObjectClass (..),
    ownClass,
  )
where

import Data.Proxy (Proxy (..))
import Godot.Object.Internal (ObjectTag)

-- | A list of classes as the parameter of 'Godot.Object.Internal.Obj' has it.
class ObjectClass c where
  -- | The names of the classes, starting with @Object@
  classChain :: proxy c -> [String]

-- | The end of a list
instance ObjectClass () where
  classChain _ = []

instance (ObjectClass sub) => ObjectClass (ObjectTag sub) where
  classChain = ownClass "Object"

-- | The 'classChain' of a type which stands for the class with the name,
-- followed by the classes derived from it.
ownClass :: forall proxy tag sub. (ObjectClass sub) => String -> proxy (tag sub) -> [String]
ownClass name _ = name : classChain (Proxy :: Proxy sub)
