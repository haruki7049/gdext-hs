{-# LANGUAGE TemplateHaskell #-}

-- | Entry point of the extension. It only says which classes to register; the
-- rest comes from "Godot.Extension".
module Extension () where

import Godot.Class (registerClass)
import Godot.Extension (Setup, exportExtension)
import Godot.Utility (gdPrint)
import Godot.Variant (Variant (VariantString))
import VrSandbox (vrSandbox)

setup :: Setup
setup ctx _ = do
  unregister <- registerClass ctx (vrSandbox ctx)
  gdPrint ctx (VariantString "[HASKELL] Registered the VrSandbox class.") []
  pure unregister

$(exportExtension "godot_haskell_entry" 'setup)
