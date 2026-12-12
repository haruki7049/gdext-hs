-- | A node which takes callables from the script of the scene, drops one of
-- them at once and keeps another in its state until it is freed. The script
-- gives it lambdas of GDScript, which have to be released before the engine
-- finishes GDScript while it shuts down, or the engine crashes on its way out.
module ScriptCallables (holderClass) where

import Data.Int (Int64)
import Godot.Class
import Godot.ClassTags (nodeClass)
import Godot.Member
import Godot.ValueType
import Godot.Variant (Variant (..))

newtype Holder = Holder
  { -- | What 'keep' was given last
    kept :: Variant
  }

holderClass :: ClassSpec Holder
holderClass =
  ClassSpec
    { thisClass = extensionClass "CallableHolder" nodeClass id,
      lifecycle = AtCreation (\_ -> pure (Holder VariantNil)),
      virtuals = [],
      methods =
        [ -- Takes a callable and lets go of it
          method "take" (arg "callable" callable $ returns int) (\_ _ -> pure (1 :: Int64)),
          -- Keeps the value until the next call, or until the node is freed
          method "keep" (arg "value" variant noMore) (\ref value -> putState ref (Holder value)),
          method "kept" (returns variant) (fmap kept . getState)
        ],
      signals = []
    }
