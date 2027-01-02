-- | Classes whose objects live through a reload of the extension:
--
-- * @Reloaded@, on @Node@, has the property @label@.
-- * @ReloadedChild@, derived from @Reloaded@, makes its state in @_ready@ and
--   notes the @label@ which it finds then. Its @make_callable@ gives a callable
--   made by Haskell, which the plugin keeps through the reloads.
--
-- There is an action for the servers level too, as the engine only reloads an
-- extension which asks for the scene level.
module Reload (early, setup) where

import Data.List (intercalate)
import Godot.Callable
import Godot.Class
import Godot.ClassTags (nodeClass)
import Godot.ClassTypes (Node, NodeTag)
import Godot.Core (GodotM, ObjectTag)
import Godot.Extension (Early, Setup)
import Godot.Member
import Godot.ValueType
import Godot.Virtuals.N (nodeVirtualReady)

early :: Early
early _ = pure ()

setup :: Setup
setup _ = do
  unregisterReloaded <- registerClass reloaded
  unregisterChild <- registerClass child
  pure (unregisterChild >> unregisterReloaded)

newtype Reloaded = Reloaded {label :: String}

reloadedClass :: ExtensionClass (ObjectTag (NodeTag ()))
reloadedClass = extensionClass "Reloaded" nodeClass id

reloaded :: ClassSpec Reloaded
reloaded =
  ClassSpec
    { thisClass = reloadedClass,
      lifecycle =
        AtCreationWith
          [property "label" string label (\x s -> s {label = x})]
          (\_ -> pure (Reloaded "unset")),
      virtuals = [],
      methods = [],
      signals = []
    }

-- | What has run since the state was made, oldest first
type Log = [String]

child :: ClassSpec Log
child =
  ClassSpec
    { thisClass = extensionClass "ReloadedChild" (classOf reloadedClass) id,
      lifecycle = AtReady made,
      virtuals = [virtual nodeVirtualReady (note "ready")],
      methods =
        [ method "touch" noMore (note "touched"),
          method "child_log" (returns string) (fmap (intercalate "|") . getState),
          method
            "make_callable"
            (arg "owner" (object :: Type (Maybe Node)) $ returns callable)
            ( \_ owner ->
                maybe (fail "no owner") (\node -> newCallable node (returns int) (pure 42)) owner
            )
        ],
      signals = []
    }
  where
    note :: String -> Ref Log -> GodotM ()
    note what ref = modifyState ref (++ [what])

made :: Node -> GodotM Log
made self = do
  found <- classState reloaded self
  name <- maybe (pure "nothing") (fmap label . getState) found
  pure ["made with " ++ name]
