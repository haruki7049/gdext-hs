{-# LANGUAGE TemplateHaskell #-}

-- | Entry point of the extension. It only says which classes to register; the
-- rest comes from "Godot.Extension".
module Extension () where

import Compositor (gdCompositor)
import Godot.Class (registerClass)
import Godot.Extension (Setup, exportExtension)

setup :: Setup
setup ctx _ = registerClass ctx (gdCompositor ctx)

$(exportExtension "godot_haskell_entry" 'setup)
