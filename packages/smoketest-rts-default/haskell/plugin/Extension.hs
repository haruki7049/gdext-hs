{-# LANGUAGE TemplateHaskell #-}

-- | Entry point of the extension, which says nothing about the arguments of the
-- runtime system.
module Extension () where

import Godot.Extension (exportExtension)
import RtsDefault (setup)

$(exportExtension "godot_haskell_entry" 'setup)
