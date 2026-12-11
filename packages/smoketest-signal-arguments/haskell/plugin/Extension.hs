{-# LANGUAGE TemplateHaskell #-}

-- | Entry point of the extension, which registers the class of the smoke test.
module Extension () where

import Godot.Class (registerClass)
import Godot.Extension (Setup, exportExtension)
import SignalArguments (signalProbe)

setup :: Setup
setup _ = registerClass signalProbe

$(exportExtension "godot_haskell_entry" 'setup)
