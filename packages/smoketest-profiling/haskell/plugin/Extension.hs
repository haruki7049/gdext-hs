{-# LANGUAGE TemplateHaskell #-}

-- | Entry point of the extension, whose runtime system is asked for a cost-centre
-- profile with @-p@. It only starts in a build for profiling: the runtime exits
-- on @-p@ otherwise.
module Extension () where

import Godot.Extension (ExportOptions (..), exportExtensionWith)
import Profiling (setup)

$(exportExtensionWith (ExportOptions ["-N", "-p"]) "godot_haskell_entry" 'setup)
