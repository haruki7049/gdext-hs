module VisibilitySpec (spec) where

import Compositor.Visibility (Rect (..), seen)
import Test.Hspec

screen :: Rect
screen = Rect 0 0 1280 720

spec :: Spec
spec = describe "seen" $ do
  it "sees a window on the screen" $
    seen screen [(Just (Rect 10 10 100 100), True)] `shouldBe` [True]

  it "does not see a window outside of the screen" $
    seen screen [(Just (Rect 1300 10 100 100), True), (Just (Rect (-200) 10 100 100), True)]
      `shouldBe` [False, False]

  it "sees a window which is partly on the screen" $
    seen screen [(Just (Rect 1200 650 200 200), True)] `shouldBe` [True]

  it "does not see a window which an opaque window in front holds entirely" $
    seen screen [(Just (Rect 76 76 200 100), True), (Just (Rect 40 40 400 300), True)]
      `shouldBe` [False, True]

  it "sees a window which only partly lies behind another" $
    seen screen [(Just (Rect 20 76 200 100), True), (Just (Rect 40 40 400 300), True)]
      `shouldBe` [True, True]

  it "sees a window behind a window which is not opaque" $
    seen screen [(Just (Rect 76 76 200 100), True), (Just (Rect 40 40 400 300), False)]
      `shouldBe` [True, True]

  it "does not see a window which an opaque window holds, whatever its own opacity" $
    seen screen [(Just (Rect 76 76 200 100), False), (Just (Rect 40 40 400 300), True)]
      `shouldBe` [False, True]

  it "sees a window of which the place is not known, and lets it hide nothing" $
    seen screen [(Just (Rect 76 76 200 100), True), (Nothing, True)] `shouldBe` [True, True]

  it "does not let a window which is hidden hide others any more than it does itself" $
    -- The smallest is held by the middle one, which is held by the biggest.
    seen
      screen
      [ (Just (Rect 100 100 50 50), True),
        (Just (Rect 80 80 100 100), True),
        (Just (Rect 40 40 400 300), True)
      ]
      `shouldBe` [False, False, True]

  describe "seen, with several windows in front" $ do
    it "does not see a window which opaque windows hold together" $
      seen
        screen
        [ (Just (Rect 100 100 200 100), True),
          (Just (Rect 50 50 150 200), True),
          (Just (Rect 200 50 150 200), True)
        ]
        `shouldBe` [False, True, True]

    it "sees a window when the windows in front leave a gap" $
      seen
        screen
        [ (Just (Rect 100 100 200 100), True),
          (Just (Rect 50 50 120 200), True),
          (Just (Rect 200 50 150 200), True)
        ]
        `shouldBe` [True, True, True]

    it "does not see a window whose part on the screen is held, though the rest lies outside" $
      seen
        screen
        [ (Just (Rect (-100) 100 200 100), True),
          (Just (Rect 0 50 150 200), True)
        ]
        `shouldBe` [False, True]

    it "sees a window which is only held outside of the screen" $
      seen
        screen
        [ (Just (Rect 1200 100 200 100), True),
          (Just (Rect 1300 50 200 200), True)
        ]
        `shouldBe` [True, False]
