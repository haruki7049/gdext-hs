-- | A setup which records whether the runtime system has as many capabilities
-- as the machine has processors, as -N asks, in a project setting which the
-- script of the scene reads.
module RtsDefault (setup) where

import Control.Monad.IO.Class (liftIO)
import GHC.Conc (getNumCapabilities, getNumProcessors)
import Godot.Classes.P (projectSettingsSetSetting, projectSettingsSingleton)
import Godot.Extension (Setup)
import Godot.Variant (Variant (..))

setup :: Setup
setup _ = do
  capabilities <- liftIO getNumCapabilities
  processors <- liftIO getNumProcessors
  settings <- projectSettingsSingleton
  projectSettingsSetSetting settings "gdext_hs/uses_every_processor" (VariantBool (capabilities == processors))
  pure (pure ())
