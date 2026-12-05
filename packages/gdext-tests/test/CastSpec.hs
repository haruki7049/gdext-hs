module CastSpec (spec) where

import Data.Functor.Identity (Identity (..))
import Godot.Cast
import Test.Hspec

-- | The class found for the name, among Object, Node and Node3D, for an object
-- which is of the given classes. Of the others the engine knows the parent of
-- Custom, and none of Internal.
resolve :: [String] -> String -> String
resolve classes =
  runIdentity
    . resolveClass
      (`elem` ["Object", "Node", "Node3D"])
      (\name -> Identity (if name == "Custom" then "Node3D" else ""))
      (\name -> Identity (name `elem` classes))
      ["Node3D", "Node", "Object"]

spec :: Spec
spec = describe "resolveClass" $ do
  it "keeps a class which is known" $
    resolve [] "Node" `shouldBe` "Node"

  it "follows a class which is not known to its ancestors" $
    resolve [] "Custom" `shouldBe` "Node3D"

  it "asks for the nearest class if the engine does not tell the parent" $
    resolve ["Node", "Object"] "Internal" `shouldBe` "Node"

  it "falls back to Object" $
    resolve [] "Internal" `shouldBe` "Object"
