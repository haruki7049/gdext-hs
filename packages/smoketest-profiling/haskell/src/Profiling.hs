-- | A setup which does nothing: what the smoke test looks at is the profile which
-- the runtime system writes when the engine exits.
module Profiling (setup) where

import Godot.Extension (Setup)

setup :: Setup
setup _ = pure (pure ())
