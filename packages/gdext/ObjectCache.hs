-- | Reuse of compiled bindings between Godot executables, used by the build
-- hooks of @gdext@ (see @SetupHooks.hs@).
--
-- Switching to an executable with another dump regenerates the bindings, and
-- GHC would overwrite the results of the previous one. Those are kept in
-- @godot-cache@ below the build directory of the library, per hash of the dump,
-- and put back when that dump appears again. GHC checks whatever is put back
-- like its own results, and compiles again what does not fit.
--
-- Nothing is ever evicted.
module ObjectCache (hashFiles, switchObjects) where

import Control.Exception (evaluate)
import Control.Monad (filterM, forM_, when, (>=>))
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BLC
import System.Directory
  ( copyFileWithMetadata,
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    removePathForcibly,
    renameDirectory,
    renameFile,
  )
import System.FilePath (takeDirectory, (<.>), (</>))
import System.IO (readFile')

-- | A SHA-256, in hexadecimal, of the contents of the files, in their order. It
-- is the hash of their hashes, so that it also depends on where one file ends.
hashFiles :: [FilePath] -> IO String
hashFiles paths = do
  -- Forced at once, which closes the file before it may be written again.
  digests <- mapM (BL.readFile >=> evaluate . SHA256.hashlazy) paths
  let digest = Builder.byteStringHex (SHA256.hash (BS.concat digests))
  pure (BLC.unpack (Builder.toLazyByteString digest))

-- | What GHC writes for a module, in the vanilla, dynamic and profiling ways.
compiledExtensions :: [String]
compiledExtensions =
  [way ++ kind | way <- ["", "dyn_", "p_", "p_dyn_"], kind <- ["o", "hi"]]

-- | @switchObjects buildDir modules key@ saves the compiled results of the
-- modules under the key of the previous call, and puts back those saved under
-- @key@, if any. The modules are paths below @buildDir@ without an extension.
switchObjects :: FilePath -> [FilePath] -> String -> IO ()
switchObjects buildDir modules key = do
  marked <- doesFileExist marker
  previous <- if marked then Just <$> readFile' marker else pure Nothing
  when (previous /= Just key) $ do
    mapM_ save previous
    restore
    createDirectoryIfMissing True cacheDir
    writeFile marker key
  where
    cacheDir = buildDir </> "godot-cache"
    -- Holds the key of the results which are in the build directory.
    marker = cacheDir </> "current"

    compiledIn dir =
      filterM
        (doesFileExist . (dir </>))
        [name <.> extension | name <- modules, extension <- compiledExtensions]

    -- Copies, so that GHC can still reuse the modules which do not change.
    save old = do
      let saved = cacheDir </> old
          partial = saved <.> "partial"
      removePathForcibly partial
      createDirectoryIfMissing True partial
      files <- compiledIn buildDir
      forM_ files $ \file -> do
        createDirectoryIfMissing True (takeDirectory (partial </> file))
        copyFileWithMetadata (buildDir </> file) (partial </> file)
      removePathForcibly saved
      renameDirectory partial saved

    restore = do
      let saved = cacheDir </> key
      exists <- doesDirectoryExist saved
      when exists $ do
        files <- compiledIn saved
        forM_ files $ \file -> do
          createDirectoryIfMissing True (takeDirectory (buildDir </> file))
          renameFile (saved </> file) (buildDir </> file)
        removePathForcibly saved
