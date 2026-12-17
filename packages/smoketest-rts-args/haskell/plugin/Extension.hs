{-# LANGUAGE TemplateHaskell #-}

-- | Entry point of the extension, whose runtime system is given the argument
-- @-A4m@ when it is built.
module Extension () where

import Godot.Extension (ExportOptions (..), exportExtensionWith)
import RtsArgs (setup)

$(exportExtensionWith (ExportOptions ["-A4m"]) "godot_haskell_entry" 'setup)
