-- | The representation of engine objects. It is hidden from the users of the
-- library, so that an 'Object' is never null: where there can be none, it is
-- @Maybe Object@.
module Godot.Object.Internal
  ( Object (..),
    borrowedObject,
    withObject,
  )
where

import Foreign.Ptr (Ptr, nullPtr)
import Godot.Handle (Handle, withHandle)

-- | An engine object. For a @RefCounted@ object it can also hold the
-- reference, which is given back once the value is no longer used.
data Object = Object !(Ptr ()) !(Maybe Handle)

-- | An object whose lifetime is managed elsewhere, or nothing for a null
-- pointer.
borrowedObject :: Ptr () -> Maybe Object
borrowedObject pointer
  | pointer == nullPtr = Nothing
  | otherwise = Just (Object pointer Nothing)

-- | Gives access to the object, whose reference is held until the action
-- returns.
withObject :: Object -> (Ptr () -> IO r) -> IO r
withObject (Object pointer Nothing) action = action pointer
withObject (Object pointer (Just handle)) action =
  withHandle handle (\_ -> action pointer)
