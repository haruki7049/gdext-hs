{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StaticPointers #-}

-- | Hooks of the @echo-hello@ package.
--
-- Generates the GDExtension interface header and the extension API dump from
-- the local Godot executable before the foreign library is built.
--
-- Every output goes to the component's autogen directory under
-- @dist-newstyle@, which Cabal already puts on the C include path.
module SetupHooks (setupHooks) where

import Control.Monad (filterM, when)
import Control.Monad.IO.Class (liftIO)
import Data.List (isSuffixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Distribution.Simple.Flag (flagToMaybe)
import Distribution.Simple.Setup (CommonSetupFlags (..))
import Distribution.Simple.SetupHooks
import qualified Distribution.Types.LocalBuildConfig as LBC
import Distribution.Types.LocalBuildInfo (buildDirPBD)
import Distribution.Utils.Path (interpretSymbolicPath)
import System.Directory
  ( doesDirectoryExist,
    doesFileExist,
    findExecutable,
    listDirectory,
    makeAbsolute,
    removeFile,
    removePathForcibly,
  )
import System.Environment (lookupEnv)
import System.FilePath (dropExtension, normalise, takeExtension)
import qualified System.FilePath as FP
import System.Process (CreateProcess (..), proc, readCreateProcess, readProcess)

setupHooks :: SetupHooks
setupHooks =
  noSetupHooks
    { configureHooks =
        noConfigureHooks
          { preConfComponentHook = Just addLibraryRPath
          },
      buildHooks =
        noBuildHooks
          { preBuildComponentRules = Just (rules (static ()) gdextensionRules)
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

-- | Argument of the generator. Cabal re-runs the rule whenever this value
-- differs from the one of the previous build, e.g. after a Godot upgrade.
type GeneratorInput =
  ( FilePath, -- Godot executable
    String, -- Godot version
    FilePath, -- output directory
    FilePath, -- build directory of the component
    [FilePath] -- C sources of the component
  )

-- | The generated Haskell module. Cabal runs a pre-build rule only if one of its
-- outputs is demanded, and a header alone is not: this autogen module is.
versionModule :: FilePath
versionModule = "GodotVersion.hs"

-- | The files written by Godot itself.
dumpedFiles :: [FilePath]
dumpedFiles = ["gdextension_interface.h", "extension_api.json"]

gdextensionRules :: PreBuildComponentInputs -> RulesM ()
gdextensionRules PreBuildComponentInputs {localBuildInfo = lbi, targetInfo = target} =
  case targetComponent target of
    -- Only the foreign library compiles C code against the header.
    CFLib flib -> do
      let clbi = targetCLBI target
          autogenDir = autogenComponentModulesDir lbi clbi
      godot <- liftIO findGodot
      version <- liftIO (takeWhile (/= '\n') <$> readProcess godot ["--version"] "")
      let input :: GeneratorInput
          input =
            ( godot,
              version,
              interpretSymbolicPathLBI lbi autogenDir,
              interpretSymbolicPathLBI lbi (componentBuildDir lbi clbi),
              map getSymbolicPath (cSources (foreignLibBuildInfo flib))
            )
          output = Location autogenDir . makeRelativePathEx
      -- cabal-install skips the build, including these rules, while no monitored
      -- file changes. A monitor on a file that never exists is always considered
      -- changed, so a new Godot version or GODOT value is noticed on every build.
      addRuleMonitors [monitorFileExistence ".always-check-godot-version"]
      registerRule_ "gdextension" $
        staticRule
          (mkCommand (static Dict) (static generate) input)
          []
          (output versionModule :| map output dumpedFiles)
    _ -> pure ()

-- | The @GODOT@ environment variable takes precedence over @godot@ in @PATH@.
findGodot :: IO FilePath
findGodot = do
  override <- lookupEnv "GODOT"
  let name = case override of
        Just value | not (null value) -> value
        _ -> "godot"
  found <- findExecutable name
  case found of
    Just path -> makeAbsolute path
    Nothing -> fail ("Godot executable not found: " ++ name)

generate :: GeneratorInput -> IO ()
generate (godot, version, outDir, buildDir, cSourcePaths) = do
  -- Remove old outputs so that a failed run cannot leave stale files behind.
  mapM_ (removePathForcibly . (outDir FP.</>)) (versionModule : dumpedFiles)
  -- Cabal only compares a C source with its object file, not with the headers it
  -- includes, so drop the objects to have them compiled against the new header.
  removeObjects buildDir cSourcePaths
  _ <-
    readCreateProcess
      (proc godot ["--dump-gdextension-interface", "--dump-extension-api-with-docs", "--headless"])
        { cwd = Just outDir
        }
      ""
  writeFile (outDir FP.</> versionModule) $
    unlines
      [ "module GodotVersion (godotVersion) where",
        "",
        "-- | Version of the Godot executable that generated the GDExtension files.",
        "godotVersion :: String",
        "godotVersion = " ++ show version
      ]

-- | Recursively remove the object files built from the given C sources.
removeObjects :: FilePath -> [FilePath] -> IO ()
removeObjects dir sources = do
  exists <- doesDirectoryExist dir
  when exists $ do
    entries <- map (dir FP.</>) <$> listDirectory dir
    mapM_ (`removeObjects` sources) =<< filterM doesDirectoryExist entries
    mapM_ removeFile . filter isObject =<< filterM doesFileExist entries
  where
    isObject path =
      takeExtension path `elem` [".o", ".dyn_o", ".p_o", ".p_dyn_o"]
        && any (\src -> normalise (dropExtension src) `isSuffixOf` dropExtension path) sources
