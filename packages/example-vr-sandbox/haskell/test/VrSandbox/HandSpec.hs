module VrSandbox.HandSpec (spec) where

import Godot.Types (Vector3 (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import VrSandbox.Hand
  ( ControllerReading (ControllerReading),
    Reading (Reading, position, source),
    Source (BareHand, Controller),
    TrackedReading (TrackedReading),
    TrackingSource (..),
    closed,
    select,
  )

controller :: Double -> ControllerReading
controller = ControllerReading (Vector3 1 1 1)

hand :: TrackingSource -> Float -> TrackedReading
hand from gap = TrackedReading from (Vector3 0 1 0) (Vector3 gap 1 0)

grip :: Double -> Reading
grip value = Reading Controller (Vector3 0 0 0) (1 - value)

pinch :: Double -> Reading
pinch = Reading BareHand (Vector3 0 0 0)

spec :: Spec
spec = do
  describe "select" $ do
    it "takes a bare hand which the cameras see over a controller" $
      fmap source (select (Just (hand Unobstructed 0.1)) (Just (controller 0))) `shouldBe` Just BareHand

    it "takes the controller when the source of the joints is unknown" $
      fmap source (select (Just (hand UnknownSource 0.1)) (Just (controller 0))) `shouldBe` Just Controller

    it "takes joints of an unknown source without a controller" $
      fmap source (select (Just (hand UnknownSource 0.1)) Nothing) `shouldBe` Just BareHand

    it "ignores joints inferred from a controller" $
      select (Just (hand OtherSource 0.1)) Nothing `shouldBe` Nothing

    it "reports an untracked hand" $
      select Nothing Nothing `shouldBe` Nothing

    it "grabs between the fingertips of a bare hand" $
      fmap position (select (Just (hand Unobstructed 0.5)) Nothing) `shouldBe` Just (Vector3 0.25 1 0)

    it "grabs at the grip pose of a controller" $
      fmap position (select Nothing (Just (controller 0))) `shouldBe` Just (Vector3 1 1 1)

  describe "closed" $ do
    it "closes a controller at a firm grip only" $
      map (closed False . grip) [0.5, 0.69, 0.75, 1] `shouldBe` [False, False, True, True]

    it "keeps a controller closed until the grip is let go" $
      map (closed True . grip) [0.75, 0.5, 0.35, 0] `shouldBe` [True, True, False, False]

    it "closes a bare hand when the fingertips meet" $
      map (closed False . pinch) [0.05, 0.03, 0.015] `shouldBe` [False, False, True]

    it "keeps a pinch until the fingertips part" $
      map (closed True . pinch) [0.015, 0.03, 0.05] `shouldBe` [True, True, False]
