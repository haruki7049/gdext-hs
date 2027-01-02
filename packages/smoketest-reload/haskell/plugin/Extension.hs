{-# LANGUAGE TemplateHaskell #-}

-- | Entry point of the extension, which the editor reloads.
module Extension () where

import Godot.Extension (exportExtensionEarly)
import Reload (early, setup)

$(exportExtensionEarly "godot_haskell_entry" 'early 'setup)
