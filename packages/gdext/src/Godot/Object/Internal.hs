{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE RoleAnnotations #-}

-- | The representation of engine objects. It is hidden from the users of the
-- library, so that an object is never null: where there can be none, it is a
-- @Maybe@.
module Godot.Object.Internal
  ( Obj (..),
    ObjectTag,
    Object,
    borrowedObject,
    unsafeBorrowedObject,
    unsafeRetypeObject,
    withObject,
  )
where

import Foreign.Ptr (Ptr, nullPtr)
import Godot.Handle (Handle, withHandle)

-- | An engine object. The parameter lists its class and those it is derived
-- from, starting with @Object@: for a @Node2D@ it is
-- @ObjectTag (NodeTag (CanvasItemTag (Node2DTag ())))@. A function which leaves
-- the end of the list open takes the objects of the derived classes too. The
-- types of the classes in "Godot.ClassTypes" stand for these lists.
--
-- For a @RefCounted@ object the value can also hold the reference, which is
-- given back once the value is no longer used.
data Obj c = Obj !(Ptr ()) !(Maybe Handle)

-- Without this, 'Data.Coerce.coerce' could change the class of an object.
type role Obj nominal

-- | Stands for the class @Object@ in the list of a class and its ancestors.
data ObjectTag sub

-- | Any engine object, of which only that is known.
type Object = Obj (ObjectTag ())

-- | An object whose lifetime is managed elsewhere, or nothing for a null
-- pointer.
borrowedObject :: Ptr () -> Maybe Object
borrowedObject = unsafeBorrowedObject

-- | Like 'borrowedObject', with whichever class is wanted: nothing checks it.
unsafeBorrowedObject :: Ptr () -> Maybe (Obj c)
unsafeBorrowedObject pointer
  | pointer == nullPtr = Nothing
  | otherwise = Just (Obj pointer Nothing)

-- | Takes the object to be of another class. Nothing checks that it is.
unsafeRetypeObject :: Obj a -> Obj b
unsafeRetypeObject (Obj pointer handle) = Obj pointer handle

-- | Gives access to the object, whose reference is held until the action
-- returns.
withObject :: Obj c -> (Ptr () -> IO r) -> IO r
withObject (Obj pointer Nothing) action = action pointer
withObject (Obj pointer (Just handle)) action =
  withHandle handle (\_ -> action pointer)
