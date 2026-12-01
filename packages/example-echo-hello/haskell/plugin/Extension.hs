{-# LANGUAGE TemplateHaskell #-}

-- | Entry point of the extension. It only says which classes to register; the
-- rest comes from "Godot.Extension".
module Extension () where

import Game (helloEcho)
import Godot.Class (registerClass)
import Godot.Core (printLine)
import Godot.Extension (Setup, exportExtension)

setup :: Setup
setup ctx version = do
  unregister <- registerClass ctx (helloEcho ctx version)
  printLine ctx "[HASKELL] Registered the HelloEcho class."
  pure unregister

$(exportExtension "godot_haskell_entry" 'setup)
