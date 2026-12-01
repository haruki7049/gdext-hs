{-# LANGUAGE DisambiguateRecordFields #-}

-- | Hooks of the @echo-hello@ package.
module SetupHooks (setupHooks) where

import Distribution.Simple.Flag (flagToMaybe)
import Distribution.Simple.Setup (CommonSetupFlags (..))
import Distribution.Simple.SetupHooks
import qualified Distribution.Types.LocalBuildConfig as LBC
import Distribution.Types.LocalBuildInfo (buildDirPBD)
import Distribution.Utils.Path (interpretSymbolicPath)
import System.Directory (makeAbsolute)

setupHooks :: SetupHooks
setupHooks =
  noSetupHooks
    { configureHooks =
        noConfigureHooks
          { preConfComponentHook = Just addLibraryRPath
          }
    }

-- | Adds the build directory of the package's own library to the run-time search
-- path of the foreign library. cabal-install builds a @Hooks@ package as a whole,
-- and Cabal then points that path at the install directory only, so Godot could
-- not load the library from the build tree.
addLibraryRPath :: PreConfComponentHook
addLibraryRPath inputs@PreConfComponentInputs {packageBuildDescr = pbd, component = comp} =
  case comp of
    CFLib _ -> do
      let workDir = flagToMaybe (setupWorkingDir (configCommonFlags (LBC.configFlags pbd)))
      libDir <- makeAbsolute (interpretSymbolicPath workDir (buildDirPBD pbd))
      let rpath = emptyBuildInfo {ldOptions = ["-Wl,-rpath," ++ libDir]}
      pure PreConfComponentOutputs {componentDiff = buildInfoComponentDiff (componentName comp) rpath}
    _ -> pure (noPreConfComponentOutputs inputs)
