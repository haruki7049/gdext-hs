module ExtensionSpec (spec) where

import Data.List (isInfixOf)
import Godot.Extension.Internal
import Test.Hspec

spec :: Spec
spec = do
  describe "entryStub" $ do
    it "starts the runtime with -N by default" $
      entryStub defaultExportOptions "entry"
        `shouldSatisfy` isInfixOf "{\"gdextension\", \"+RTS\", \"-N\", 0}"
    it "gives the arguments of the options after +RTS" $
      entryStub (ExportOptions ["-N4", "-T"]) "entry"
        `shouldSatisfy` isInfixOf "{\"gdextension\", \"+RTS\", \"-N4\", \"-T\", 0}"
    it "leaves out +RTS when there are no arguments" $
      entryStub (ExportOptions []) "entry"
        `shouldSatisfy` isInfixOf "{\"gdextension\", 0}"
    it "fills in the entry symbol and the Haskell entry" $ do
      let stub = entryStub defaultExportOptions "my_entry"
      stub `shouldSatisfy` isInfixOf "my_entry(void *p_get_proc_address"
      stub `shouldSatisfy` isInfixOf haskellEntry
      stub `shouldSatisfy` (not . isInfixOf "@")

  describe "cString" $ do
    it "quotes a plain string" $
      cString "-N4" `shouldBe` "\"-N4\""
    it "escapes a quote, a backslash and a question mark" $
      cString "a\"b\\c?" `shouldBe` "\"a\\\"b\\\\c\\?\""
    it "writes a control character as a three-digit octal escape" $
      cString "a\tb\n" `shouldBe` "\"a\\011b\\012\""
