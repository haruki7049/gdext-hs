{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StaticPointers #-}

-- | Hooks of the @gdext@ package.
--
-- Generates the GDExtension interface header and the extension API dump from
-- the local Godot executable, and then the bindings from that dump (see
-- @Codegen.hs@), before the library is built.
--
-- Every output goes to the library's autogen directory under @dist-newstyle@,
-- which Cabal already puts on the C include path.
--
-- A replaced executable is noticed by its hash, and the compiled results of
-- earlier ones are reused (see @ObjectCache.hs@).
module SetupHooks (setupHooks) where

import qualified Codegen
import Control.Monad (filterM, when)
import Control.Monad.IO.Class (liftIO)
import Data.List (isSuffixOf)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Distribution.ModuleName as ModuleName
import Distribution.Simple.SetupHooks
import qualified ObjectCache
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
    { buildHooks =
        noBuildHooks
          { preBuildComponentRules = Just (rules (static ()) gdextensionRules)
          }
    }

-- | Argument of the dump. Cabal re-runs the rule whenever this value
-- differs from the one of the previous build, e.g. after a Godot upgrade or a
-- rebuild of the executable.
type DumpInput =
  ( FilePath, -- Godot executable
    String, -- Godot version
    String, -- hash of the Godot executable
    FilePath, -- output directory
    FilePath, -- build directory of the component
    [FilePath], -- C sources of the component
    [FilePath] -- modules of the component, as paths without an extension
  )

-- | The generated Haskell module. Cabal runs a pre-build rule only if one of its
-- outputs is demanded, and a header alone is not: this autogen module is.
versionModule :: FilePath
versionModule = "GodotVersion.hs"

-- | The files written by Godot itself.
dumpedFiles :: [FilePath]
dumpedFiles = ["gdextension_interface.h", apiFile]

apiFile :: FilePath
apiFile = "extension_api.json"

-- | The position of 'apiFile' among the outputs of the dump rule, which start
-- with 'versionModule'.
apiOutput :: Word
apiOutput = 2

-- | The source of the generator, relative to the package directory.
generatorFile :: FilePath
generatorFile = "Codegen.hs"

generateBindings :: (FilePath, String) -> IO ()
generateBindings (outDir, _) =
  Codegen.generate (outDir FP.</> apiFile) outDir

gdextensionRules :: PreBuildComponentInputs -> RulesM ()
gdextensionRules PreBuildComponentInputs {localBuildInfo = lbi, targetInfo = target} =
  case targetComponent target of
    -- Only the library compiles C code against the header.
    CLib lib -> do
      let clbi = targetCLBI target
          autogenDir = autogenComponentModulesDir lbi clbi
      godot <- liftIO findGodot
      version <- liftIO (takeWhile (/= '\n') <$> readProcess godot ["--version"] "")
      hash <- liftIO (ObjectCache.hashExecutable godot)
      let input :: DumpInput
          input =
            ( godot,
              version,
              hash,
              interpretSymbolicPathLBI lbi autogenDir,
              interpretSymbolicPathLBI lbi (componentBuildDir lbi clbi),
              map getSymbolicPath (cSources (libBuildInfo lib)),
              map ModuleName.toFilePath (exposedModules lib ++ otherModules (libBuildInfo lib))
            )
          output = Location autogenDir . makeRelativePathEx
      -- cabal-install skips the build, including these rules, while no monitored
      -- file changes. A monitor on a file that never exists is always considered
      -- changed, so a replaced executable or a new GODOT value is noticed on
      -- every build.
      addRuleMonitors [monitorFileExistence ".always-check-godot-version"]
      -- A change of the generator alone would not re-run its rule, so its
      -- source is a part of the argument.
      -- The hooks do not run in the package directory.
      generatorSource <-
        liftIO (readFile (interpretSymbolicPathLBI lbi (makeRelativePathEx generatorFile)))
      dumpRule <-
        registerRule "gdextension" $
          staticRule
            (mkCommand (static Dict) (static dump) input)
            []
            (output versionModule :| map output dumpedFiles)
      let generatorInput =
            ( interpretSymbolicPathLBI lbi autogenDir,
              length generatorSource `seq` generatorSource
            )
      registerRule_ "bindings" $
        staticRule
          (mkCommand (static Dict) (static generateBindings) generatorInput)
          [RuleDependency (RuleOutput dumpRule apiOutput)]
          (fmap output Codegen.generatedModules)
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

dump :: DumpInput -> IO ()
dump (godot, version, hash, outDir, buildDir, cSourcePaths, modulePaths) = do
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
  -- Only after a successful dump, which the objects have to match.
  ObjectCache.switchObjects buildDir modulePaths hash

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
