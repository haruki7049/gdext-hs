module KeymapSpec (spec) where

import Compositor.Keymap (evdevButton, evdevKey)
import Data.List (nub)
import Data.Maybe (mapMaybe)
import Test.Hspec

spec :: Spec
spec = do
  describe "evdevKey" $ do
    it "maps the letters to the codes of their positions on the keyboard" $ do
      evdevKey 65 `shouldBe` Just 30 -- A
      evdevKey 81 `shouldBe` Just 16 -- Q
      evdevKey 90 `shouldBe` Just 44 -- Z
    it "maps the digits, where 0 comes after 9" $ do
      evdevKey 49 `shouldBe` Just 2 -- 1
      evdevKey 57 `shouldBe` Just 10 -- 9
      evdevKey 48 `shouldBe` Just 11 -- 0
    it "maps the function keys, which are not contiguous after F10" $ do
      evdevKey 4194332 `shouldBe` Just 59 -- F1
      evdevKey 4194341 `shouldBe` Just 68 -- F10
      evdevKey 4194342 `shouldBe` Just 87 -- F11
      evdevKey 4194343 `shouldBe` Just 88 -- F12
    it "maps the keys that are not characters" $ do
      evdevKey 4194309 `shouldBe` Just 28 -- Enter
      evdevKey 4194305 `shouldBe` Just 1 -- Escape
      evdevKey 32 `shouldBe` Just 57 -- Space
    it "knows nothing about a key it does not list" $
      evdevKey 4194370 `shouldBe` Nothing -- Menu
    it "gives every key its own code" $ do
      let codes = mapMaybe evdevKey ([32 .. 96] ++ [4194305 .. 4194343])
      length (nub codes) `shouldBe` length codes

  describe "evdevButton" $
    it "maps left, right and middle, and nothing else" $ do
      map evdevButton [1, 2, 3] `shouldBe` [Just 0x110, Just 0x111, Just 0x112]
      -- The wheel is scrolled, not pressed
      map evdevButton [0, 4, 5, 6, 7, 8] `shouldBe` replicate 6 Nothing
