{-# LANGUAGE TemplateHaskell #-}

-- | Entry point of the extension, which has an action for the servers level.
module Extension () where

import EarlyInit (early, setup)
import Godot.Extension (exportExtensionEarly)

$(exportExtensionEarly "godot_haskell_entry" 'early 'setup)
