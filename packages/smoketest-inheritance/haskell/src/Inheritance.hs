-- | Classes which are derived from other classes of the extension, as scripts
-- extend other scripts:
--
-- * @Walker@, on @Node@, has the properties @label@ and @speed@ and notes its
--   @_ready@.
-- * @WalkerChild@, derived from @Walker@, makes its state in @_ready@, runs the
--   @_ready@ of @Walker@ with @super@ and reads the state of @Walker@.
-- * @WalkerPlain@, derived from @Walker@, implements nothing, so the @_ready@ of
--   @Walker@ runs.
-- * @WalkerGrandChild@, derived from @WalkerChild@, implements nothing either
--   and has a state of its own.
--
-- The script of the scene reads with methods what ran.
module Inheritance (walker, child, plain, grandChild) where

import Data.List (intercalate)
import Godot.Class
import Godot.ClassTags (nodeClass)
import Godot.ClassTypes (Node, NodeTag)
import Godot.Core (GodotM, ObjectTag)
import Godot.Member
import Godot.ValueType
import Godot.Virtuals.N (nodeVirtualReady)

data Walker = Walker
  { label :: String,
    speed :: Double,
    -- | What has run, oldest first
    walkerLog :: [String]
  }

walkerClass :: ExtensionClass (ObjectTag (NodeTag ()))
walkerClass = extensionClass "Walker" nodeClass id

walker :: ClassSpec Walker
walker =
  ClassSpec
    { thisClass = walkerClass,
      lifecycle =
        AtCreationWith
          [ property "label" string label (\x s -> s {label = x}),
            property "speed" double speed (\x s -> s {speed = x})
          ]
          (\_ -> pure (Walker "walker" 1.5 [])),
      virtuals = [virtual nodeVirtualReady (\ref -> modifyState ref (\s -> s {walkerLog = walkerLog s ++ ["walker ready"]}))],
      methods = [method "walker_log" (returns string) (fmap (intercalate "|" . walkerLog) . getState)],
      signals = []
    }

data Child = Child
  { childSelf :: Node,
    childLog :: [String]
  }

childClass :: ExtensionClass (ObjectTag (NodeTag ()))
childClass = extensionClass "WalkerChild" (classOf walkerClass) id

child :: ClassSpec Child
child =
  ClassSpec
    { thisClass = childClass,
      lifecycle = AtReady (\o -> pure (Child o ["child made"])),
      virtuals = [virtualWithSuper nodeVirtualReady ready],
      methods = [method "child_log" (returns string) (fmap (intercalate "|" . childLog) . getState)],
      signals = []
    }
  where
    ready :: GodotM () -> Ref Child -> GodotM ()
    ready super ref = do
      super
      s <- getState ref
      found <- classState walker (childSelf s)
      seen <- case found of
        Just walkerRef -> do
          w <- getState walkerRef
          pure ("walker " ++ label w ++ " after " ++ intercalate "," (walkerLog w))
        Nothing -> pure "no walker state"
      modifyState ref (\c -> c {childLog = childLog c ++ ["child ready", seen]})

plain :: ClassSpec ()
plain =
  ClassSpec
    { thisClass = extensionClass "WalkerPlain" (classOf walkerClass) id,
      lifecycle = AtCreation (\_ -> pure ()),
      virtuals = [],
      methods = [],
      signals = []
    }

grandChild :: ClassSpec String
grandChild =
  ClassSpec
    { thisClass = extensionClass "WalkerGrandChild" (classOf childClass) id,
      lifecycle = AtReady (\_ -> pure "grand child made"),
      virtuals = [],
      methods = [method "grand_child_log" (returns string) getState],
      signals = []
    }
