{-# LANGUAGE TemplateHaskell #-}

-- | Entry point of the extension, whose runtime system is given the argument
-- @-A4m@ when it is built, through the variant with an action for the servers
-- level.
module Extension () where

import Godot.Extension (ExportOptions (..), exportExtensionEarlyWith)
import RtsArgs (early, setup)

$(exportExtensionEarlyWith (ExportOptions ["-A4m"]) "godot_haskell_entry" 'early 'setup)
