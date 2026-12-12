{-# LANGUAGE TemplateHaskell #-}

-- | Entry point of the extension, which registers the class of the smoke test.
module Extension () where

import Godot.Class (registerClass)
import Godot.Extension (Setup, exportExtension)
import ScriptCallables (holderClass)

setup :: Setup
setup _ = registerClass holderClass

$(exportExtension "godot_haskell_entry" 'setup)
