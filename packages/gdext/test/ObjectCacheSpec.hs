module ObjectCacheSpec (spec) where

import Control.Exception (bracket)
import ObjectCache
import System.Directory
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, openTempFile, readFile')
import Test.Hspec

withDirectory :: (FilePath -> IO a) -> IO a
withDirectory = bracket make removePathForcibly
  where
    make = do
      temporary <- getTemporaryDirectory
      (path, handle) <- openTempFile temporary "object-cache"
      hClose handle
      removeFile path
      createDirectory path
      pure path

put :: FilePath -> String -> IO ()
put path contents = do
  createDirectoryIfMissing True (takeDirectory path)
  writeFile path contents

modules :: [FilePath]
modules = ["Godot" </> "Core", "GodotVersion"]

spec :: Spec
spec = do
  describe "hashFiles" $ do
    it "depends only on the contents" $
      withDirectory $ \dir -> do
        put (dir </> "a" </> "api") "api"
        put (dir </> "b" </> "other") "api"
        expected <- hashFiles [dir </> "a" </> "api"]
        hashFiles [dir </> "b" </> "other"] `shouldReturn` expected

    it "changes with the contents of any file" $
      withDirectory $ \dir -> do
        put (dir </> "header") "header"
        put (dir </> "api") "first"
        first <- hashFiles [dir </> "header", dir </> "api"]
        put (dir </> "api") "second"
        hashFiles [dir </> "header", dir </> "api"] >>= (`shouldNotBe` first)

    it "depends on where one file ends" $
      withDirectory $ \dir -> do
        put (dir </> "header") "ab"
        put (dir </> "api") "c"
        first <- hashFiles [dir </> "header", dir </> "api"]
        put (dir </> "header") "a"
        put (dir </> "api") "bc"
        hashFiles [dir </> "header", dir </> "api"] >>= (`shouldNotBe` first)

  describe "switchObjects" $ do
    it "puts back the results of a key, with their modification times" $
      withDirectory $ \dir -> do
        let object = dir </> "Godot" </> "Core.o"
            interface = dir </> "GodotVersion.dyn_hi"
        switchObjects dir modules "a"
        put object "object of a"
        put interface "interface of a"
        time <- getModificationTime object
        switchObjects dir modules "b"
        put object "object of b"
        put interface "interface of b"
        switchObjects dir modules "a"
        readFile' object `shouldReturn` "object of a"
        readFile' interface `shouldReturn` "interface of a"
        getModificationTime object `shouldReturn` time
        switchObjects dir modules "b"
        readFile' object `shouldReturn` "object of b"

    it "leaves the results in place for a new key" $
      withDirectory $ \dir -> do
        switchObjects dir modules "a"
        put (dir </> "GodotVersion.o") "object of a"
        switchObjects dir modules "b"
        readFile' (dir </> "GodotVersion.o") `shouldReturn` "object of a"

    it "does nothing for the same key" $
      withDirectory $ \dir -> do
        switchObjects dir modules "a"
        put (dir </> "GodotVersion.o") "object"
        switchObjects dir modules "a"
        doesDirectoryExist (dir </> "godot-cache" </> "a") `shouldReturn` False

    it "keeps to the files of the modules" $
      withDirectory $ \dir -> do
        switchObjects dir modules "a"
        put (dir </> "cbits" </> "gdext.o") "C object"
        switchObjects dir modules "b"
        doesFileExist (dir </> "godot-cache" </> "a" </> "cbits" </> "gdext.o")
          `shouldReturn` False

    it "does not save results of an unknown key" $
      withDirectory $ \dir -> do
        put (dir </> "GodotVersion.o") "object"
        switchObjects dir modules "a"
        listDirectory (dir </> "godot-cache") `shouldReturn` ["current"]
