{-# LANGUAGE TemplateHaskell #-}

-- | Entry point of the extension, which registers the class of the smoke test.
module Extension () where

import Godot.Class (registerClass)
import Godot.Extension (Setup, exportExtension)
import UnicodeNames (unicodeNames)

setup :: Setup
setup _ = registerClass unicodeNames

$(exportExtension "godot_haskell_entry" 'setup)
