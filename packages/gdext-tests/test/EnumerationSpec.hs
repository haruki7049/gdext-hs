module EnumerationSpec (spec) where

import Godot.Enumeration
import Godot.Enums.H (HorizontalAlignment (..))
import Test.Hspec

spec :: Spec
spec = do
  describe "a generated enumeration" $ do
    it "has the numbers of the engine" $ do
      toRaw HorizontalAlignmentCenter `shouldBe` 1
      fromRaw 2 `shouldBe` HorizontalAlignmentRight

    it "keeps a number which it does not know" $ do
      let strange = fromRaw 99 :: HorizontalAlignment
      toRaw strange `shouldBe` 99
      strange `shouldNotBe` HorizontalAlignmentLeft

  describe "Flags" $ do
    let both = flags [HorizontalAlignmentCenter, HorizontalAlignmentRight]

    it "combines the bits" $ do
      flagsToRaw both `shouldBe` 3
      flagsToRaw (flags [HorizontalAlignmentCenter] <> flags [HorizontalAlignmentRight]) `shouldBe` 3
      flagsToRaw (mempty :: Flags HorizontalAlignment) `shouldBe` 0

    it "tells whether a flag is set" $ do
      hasFlag HorizontalAlignmentRight both `shouldBe` True
      hasFlag HorizontalAlignmentRight (flags [HorizontalAlignmentCenter]) `shouldBe` False
      hasFlag HorizontalAlignmentLeft both `shouldBe` False
