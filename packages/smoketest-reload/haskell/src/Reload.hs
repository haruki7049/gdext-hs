-- | Classes whose objects live through a reload of the extension:
--
-- * @Reloaded@, on @Node@, has the property @label@.
-- * @ReloadedChild@, derived from @Reloaded@, makes its state in @_ready@ and
--   notes the @label@ which it finds then. Its @make_callable@ gives a callable
--   made by Haskell, which the plugin keeps through the reloads.
--
-- Both note in the metadata of @Engine@ that @beforeUnload@ has run.
--
-- There is an action for the servers level too, as the engine only reloads an
-- extension which asks for the scene level.
module Reload (early, setup) where

import Control.Monad ((>=>))
import Data.List (intercalate)
import Godot.Callable
import Godot.Class
import Godot.ClassTags (nodeClass)
import Godot.ClassTypes (Node, NodeTag)
import Godot.Classes.E (engineSingleton)
import Godot.Classes.O (objectGetMeta, objectSetMeta)
import Godot.Core (GodotM, MonadIO (..), ObjectTag)
import Godot.Extension (Early, Setup)
import Godot.Member
import Godot.ValueType
import Godot.Variant (Variant (VariantString))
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
      virtuals = [beforeUnload (getState >=> noteUnload "base" . label)],
      methods = [],
      signals = []
    }

-- | What has run since the state was made, oldest first
type Log = (Node, [String])

-- | Appends the name to the metadata of @Engine@ for the object with the label.
-- The metadata of the object itself would not do, as the reload restores it.
noteUnload :: String -> String -> GodotM ()
noteUnload name labelled = do
  engine <- engineSingleton
  let key = "unloads_" ++ labelled
  earlier <- objectGetMeta engine key (VariantString "")
  case earlier of
    VariantString text -> objectSetMeta engine key (VariantString (text ++ name ++ ";"))
    _ -> liftIO (fail (key ++ " is not a String"))

child :: ClassSpec Log
child =
  ClassSpec
    { thisClass = extensionClass "ReloadedChild" (classOf reloadedClass) id,
      lifecycle = AtReady made,
      virtuals =
        [ virtual nodeVirtualReady (note "ready"),
          beforeUnload (getState >=> noteChild . fst)
        ],
      methods =
        [ method "touch" noMore (note "touched"),
          method "child_log" (returns string) (fmap (intercalate "|" . snd) . getState),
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
    noteChild self =
      classState reloaded self >>= mapM_ (getState >=> noteUnload "child" . label)

    note :: String -> Ref Log -> GodotM ()
    note what ref = modifyState ref (fmap (++ [what]))

made :: Node -> GodotM Log
made self = do
  found <- classState reloaded self
  name <- maybe (pure "nothing") (fmap label . getState) found
  pure (self, ["made with " ++ name])
