{-# LANGUAGE TemplateHaskell #-}

-- | Entry point of the extension, which registers the classes of the smoke
-- test, each after the class it is derived from.
module Extension () where

import Godot.Class (registerClass)
import Godot.Extension (Setup, exportExtension)
import Inheritance (child, grandChild, plain, walker)

setup :: Setup
setup _ = do
  unregisterWalker <- registerClass walker
  unregisterChild <- registerClass child
  unregisterPlain <- registerClass plain
  unregisterGrandChild <- registerClass grandChild
  pure (unregisterGrandChild >> unregisterPlain >> unregisterChild >> unregisterWalker)

$(exportExtension "godot_haskell_entry" 'setup)
