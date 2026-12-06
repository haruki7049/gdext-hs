module ObjectClassSpec (spec) where

import Data.Proxy (Proxy (..))
import Godot.ClassTags (node2DClass)
import Godot.ClassTypes
import Godot.ObjectClass
import Godot.VirtualMethod
import Test.Hspec

-- | A class of an extension with a type of its own
data PlayerTag sub

instance (ObjectClass sub) => ObjectClass (PlayerTag sub) where
  classChain = ownClass "Player"

type PlayerClasses = ObjectTag (NodeTag (CanvasItemTag (Node2DTag (PlayerTag ()))))

playerClass :: ExtensionClass PlayerClasses
playerClass = extensionClass "Player" node2DClass asNode2D

spec :: Spec
spec = describe "ObjectClass" $ do
  it "names the classes of the engine which a type lists" $
    classChain (Proxy :: Proxy (ObjectTag (NodeTag ()))) `shouldBe` ["Object", "Node"]

  it "names a class of an extension which has an instance" $
    classChain (Proxy :: Proxy PlayerClasses) `shouldBe` ["Object", "Node", "CanvasItem", "Node2D", "Player"]

  it "keeps the name and the parent of a class of an extension" $ do
    extensionClassName playerClass `shouldBe` "Player"
    extensionClassParent playerClass `shouldBe` "Node2D"
    engineClassName (classOf playerClass) `shouldBe` "Player"
