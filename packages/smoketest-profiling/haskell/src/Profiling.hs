-- | A setup which leaves a project setting, which the script of the scene reads
-- to know that the extension was loaded. What the check of the flake looks at
-- besides is the profile which the runtime system writes when the engine exits.
module Profiling (setup) where

import Godot.Classes.P (projectSettingsSetSetting, projectSettingsSingleton)
import Godot.Extension (Setup)
import Godot.Variant (Variant (..))

setup :: Setup
setup _ = do
  settings <- projectSettingsSingleton
  projectSettingsSetSetting settings "gdext_hs/setup_ran" (VariantBool True)
  pure (pure ())
