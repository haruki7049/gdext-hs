-- | A setup which records what the runtime system was started with, as project
-- settings, which the script of the scene reads.
module RtsArgs (early, setup) where

import Control.Monad.IO.Class (liftIO)
import GHC.Conc (getNumCapabilities)
import GHC.RTS.Flags (GCFlags (..), getGCFlags)
import Godot.Classes.P (projectSettingsSetSetting, projectSettingsSingleton)
import Godot.Extension (Early, Setup)
import Godot.Variant (Variant (..))

-- | Does nothing: the variant of the entry point wants one.
early :: Early
early _ = pure ()

setup :: Setup
setup _ = do
  capabilities <- liftIO getNumCapabilities
  gc <- liftIO getGCFlags
  settings <- projectSettingsSingleton
  projectSettingsSetSetting settings "gdext_hs/capabilities" (VariantInt (fromIntegral capabilities))
  -- in blocks of 4 KiB
  projectSettingsSetSetting settings "gdext_hs/alloc_area_blocks" (VariantInt (fromIntegral (minAllocAreaSize gc)))
  pure (pure ())
