-- | Finds out which classes an object has. The sum types of the modules
-- @Godot.Kinds.A@ to @Godot.Kinds.Z@ branch on it.
module Godot.Cast
  ( castTo,
    resolveClass,
  )
where

import Foreign.Ptr (nullPtr)
import Godot.Core
import Godot.Interface
import Godot.VirtualMethod (EngineClass, engineClassName)

-- | The object as one of the class, if it is of that class or of one which is
-- derived from it. The class is a value of "Godot.ClassTags":
--
-- > key <- castTo inputEventKeyClass event
castTo :: EngineClass p -> Obj c -> GodotM (Maybe (Obj p))
castTo cls object = withContext $ \ctx -> do
  let api = interface ctx
  name <- stringName ctx (engineClassName cls)
  tag <- classdbGetClassTag api name
  if tag == nullPtr
    then pure Nothing
    else withObject object $ \pointer -> do
      cast <- objectCastTo api pointer tag
      pure (if cast == nullPtr then Nothing else Just (unsafeRetypeObject object))

-- | The nearest class which is known, for an object of the class with the given
-- name. A class which is not known, such as one of an extension, is followed to
-- its ancestors. The engine does not tell the parent of some of its internal
-- classes: for them it is the first of the candidates, which have to list
-- derived classes before their ancestors, which the object is of.
resolveClass ::
  (Monad m) =>
  -- | Whether the class is known
  (String -> Bool) ->
  -- | The name of the parent class, or an empty one
  (String -> m String) ->
  -- | Whether the object is of the class
  (String -> m Bool) ->
  -- | The candidates
  [String] ->
  String ->
  m String
resolveClass known parentOf isOfClass candidates = follow
  where
    follow name
      | known name = pure name
      | otherwise = do
          parent <- parentOf name
          if null parent then search candidates else follow parent

    search [] = pure "Object"
    search (candidate : rest) = do
      matches <- isOfClass candidate
      if matches then pure candidate else search rest
