-- | Classes whose objects keep a value in their state: a @RefCounted@ one and a
-- node. The script of the scene makes them refer to objects of the extension
-- which only Haskell then refers to, so that the engine shuts down while Haskell
-- still holds them.
module HeldObjects (valueBox, valueNode) where

import Godot.Class
import Godot.ClassTags (nodeClass, refCountedClass)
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
      methods = keeping,
      signals = []
    }
