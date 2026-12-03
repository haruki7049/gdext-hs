module StackSpec (spec) where

import Compositor.Stack
import Godot.Enums.M (MouseButton (..))
import Test.Hspec

spec :: Spec
spec = do
  it "raises a window to the front, which is the end" $
    raise (== 1) [1, 2, 3 :: Int] `shouldBe` [2, 3, 1]

  it "chooses the front item which may be chosen" $ do
    topmost even [2, 4, 5 :: Int] `shouldBe` Just 4
    topmost even [5 :: Int] `shouldBe` Nothing

  it "places windows apart, and starts over after eight" $
    map placement [0, 1, 8] `shouldBe` [40, 76, 40]

  it "finds the position inside of a window" $ do
    inside (50, 60) (40, 40) (100, 100) `shouldBe` Just (10, 20)
    inside (140, 60) (40, 40) (100, 100) `shouldBe` Nothing

  it "tells how the pointer has moved" $
    map (uncurry pointerStep) [(Nothing, Just 'a'), (Just 'a', Just 'a'), (Just 'a', Just 'b'), (Just 'a', Nothing), (Nothing, Nothing)]
      `shouldBe` [Entered, Moved, Entered, Left', Stayed]

  it "knows the buttons of the wheel" $ do
    wheel MouseButtonWheelUp `shouldBe` Just (Scroll True (-15) (-1))
    wheel MouseButtonLeft `shouldBe` Nothing

  it "waits after a slow copy only" $
    map cooldownAfter [1, 4, 9, 40] `shouldBe` [0, 0, 2, 9]

  it "makes an output of at least one pixel" $
    screenSize 0 600.4 `shouldBe` (1, 600)
