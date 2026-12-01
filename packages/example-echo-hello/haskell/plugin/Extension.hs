{-# LANGUAGE TemplateHaskell #-}

-- | Entry point of the extension. It only says which classes to register; the
-- rest comes from "Godot.Extension".
module Extension () where

import Game (helloEcho)
import Godot.Class (registerClass)
import Godot.Extension (Setup, exportExtension)
import Godot.Utility (gdPrint)
import Godot.Variant (Variant (VariantString))

setup :: Setup
setup ctx version = do
  unregister <- registerClass ctx (helloEcho ctx version)
  gdPrint ctx (VariantString "[HASKELL] Registered the HelloEcho class.") []
  pure unregister

$(exportExtension "godot_haskell_entry" 'setup)
