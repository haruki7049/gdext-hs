-- | An action which the engine runs when it initializes the servers level, and
-- a setup which it runs at the scene level. Each leaves a project setting, which
-- the script of the scene reads. The setup also records whether the setting of
-- the early action was already there, to show the order.
module EarlyInit (early, setup) where

import Godot.Classes.P (projectSettingsHasSetting, projectSettingsSetSetting, projectSettingsSingleton)
import Godot.Extension (Early, Setup)
import Godot.Variant (Variant (..))

early :: Early
early version = do
  settings <- projectSettingsSingleton
  projectSettingsSetSetting settings "gdext_hs/early_ran" (VariantString version)

setup :: Setup
setup _ = do
  settings <- projectSettingsSingleton
  sawEarly <- projectSettingsHasSetting settings "gdext_hs/early_ran"
  projectSettingsSetSetting settings "gdext_hs/setup_saw_early" (VariantBool sawEarly)
  pure (pure ())
