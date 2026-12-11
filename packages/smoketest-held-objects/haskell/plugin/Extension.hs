{-# LANGUAGE TemplateHaskell #-}

-- | Entry point of the extension, which registers the classes of the smoke
-- test.
module Extension () where

import Godot.Class (registerClass)
import Godot.Extension (Setup, exportExtension)
import HeldObjects (valueBox, valueNode)

setup :: Setup
setup _ = do
  unregisterBox <- registerClass valueBox
  unregisterNode <- registerClass valueNode
  pure (unregisterNode >> unregisterBox)

$(exportExtension "godot_haskell_entry" 'setup)
