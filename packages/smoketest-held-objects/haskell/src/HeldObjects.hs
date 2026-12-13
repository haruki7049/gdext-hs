-- | Classes whose objects keep a value in their state: a @RefCounted@ one and a
-- node. The script of the scene makes them refer to objects of the extension
-- which only Haskell then refers to, so that the engine shuts down while Haskell
-- still holds them.
module HeldObjects (valueBox, valueNode) where

import Godot.Class
import Godot.ClassTags (nodeClass, refCountedClass)
import Godot.ClassTypes (RefCounted)
import Godot.Classes.R (newRefCounted)
import Godot.Core (releaseObject)
import Godot.Member
import Godot.ValueType
import Godot.Variant (Variant (..))

-- | The value which 'keep' was given last
newtype Kept = Kept Variant

-- | The methods @keep@ and @kept@
keeping :: [Method Kept]
keeping =
  [ method "keep" (arg "value" variant noMore) (\ref value -> putState ref (Kept value)),
    method "kept" (returns variant) (fmap (\(Kept value) -> value) . getState)
  ]

valueBox :: ClassSpec Kept
valueBox =
  ClassSpec
    { thisClass = extensionClass "ValueBox" refCountedClass id,
      lifecycle = AtCreation (\_ -> pure (Kept VariantNil)),
      virtuals = [],
      methods = keeping,
      signals = []
    }

valueNode :: ClassSpec Kept
valueNode =
  ClassSpec
    { thisClass = extensionClass "ValueNode" nodeClass id,
      lifecycle = AtCreation (\_ -> pure (Kept VariantNil)),
      virtuals = [],
      methods =
        keeping
          ++ [ -- An object which only the script refers to once it has it
               method "make_ref" (returns (newObject :: Type (Maybe RefCounted))) (\_ -> Just <$> newRefCounted),
               -- Gives up the reference which Haskell holds to the argument at once
               method "let_go" (arg "ref" (object :: Type (Maybe RefCounted)) noMore) (\_ -> mapM_ releaseObject)
             ],
      signals = []
    }
