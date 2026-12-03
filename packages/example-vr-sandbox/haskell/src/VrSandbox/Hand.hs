-- | What one hand of the player does, whether it holds a controller or is
-- tracked without one.
module VrSandbox.Hand
  ( Source (..),
    ControllerReading (..),
    TrackedReading (..),
    TrackingSource (..),
    trackingSourceOf,
    positionKnown,
    Reading (..),
    select,
    closed,
    distance,
    midpoint,
  )
where

import Godot.Enumeration (Flags, hasFlag)
import Godot.Enums.X (XRHandTrackerHandJointFlags (..), XRHandTrackerHandTrackingSource (..))
import Godot.Types (Vector3 (..))

-- | The device a reading comes from.
data Source = Controller | BareHand
  deriving (Eq, Show)

data ControllerReading = ControllerReading
  { -- | The position of the grip pose
    gripPosition :: Vector3,
    -- | How far the grip button is pressed, from 0 to 1
    gripValue :: Double
  }
  deriving (Eq, Show)

-- | Where the runtime has the joints of a tracked hand from.
data TrackingSource
  = -- | The runtime does not tell
    UnknownSource
  | -- | The cameras see the bare hand
    Unobstructed
  | -- | Inferred from a controller, or not tracked at all
    OtherSource
  deriving (Eq, Show)

-- | The meaning of where a tracker says that its joints come from
trackingSourceOf :: XRHandTrackerHandTrackingSource -> TrackingSource
trackingSourceOf from = case from of
  XRHandTrackerHandTrackingSourceUnknown -> UnknownSource
  XRHandTrackerHandTrackingSourceUnobstructed -> Unobstructed
  _ -> OtherSource

-- | Whether the flags of a joint say that its position is valid
positionKnown :: Flags XRHandTrackerHandJointFlags -> Bool
positionKnown = hasFlag XRHandTrackerHandJointFlagsPositionValid

data TrackedReading = TrackedReading
  { trackingSource :: TrackingSource,
    thumbTip :: Vector3,
    indexTip :: Vector3
  }
  deriving (Eq, Show)

-- | The state of a hand in one frame.
data Reading = Reading
  { source :: Source,
    -- | Where this hand grabs
    position :: Vector3,
    -- | The distance between the fingertips of a pinch, or the openness of the
    -- grip button: smaller is more closed
    opening :: Double
  }
  deriving (Eq, Show)

-- | Chooses between the two devices. A bare hand wins when the cameras see it.
-- When the runtime does not tell where the joints come from, a tracked
-- controller wins, as the joints may be inferred from it. 'Nothing' means that
-- the hand is not tracked.
select :: Maybe TrackedReading -> Maybe ControllerReading -> Maybe Reading
select tracked controller = case (tracked, controller) of
  (Just hand, _) | trackingSource hand == Unobstructed -> Just (bare hand)
  (_, Just held) -> Just (Reading Controller (gripPosition held) (1 - gripValue held))
  (Just hand, Nothing) | trackingSource hand == UnknownSource -> Just (bare hand)
  _ -> Nothing
  where
    bare hand =
      Reading
        BareHand
        (midpoint (thumbTip hand) (indexTip hand))
        (distance (thumbTip hand) (indexTip hand))

-- | Whether the hand is closed, given whether it was before. The two thresholds
-- differ, so a value at the edge does not flicker.
--
-- A controller closes when its grip is pressed to 0.7 and opens below 0.4. A
-- bare hand closes when the fingertips of thumb and index finger are within
-- 2 cm, and opens beyond 4 cm.
closed :: Bool -> Reading -> Bool
closed before reading
  | before = opening reading < open
  | otherwise = opening reading <= close
  where
    (close, open) = case source reading of
      Controller -> (0.3, 0.6)
      BareHand -> (0.02, 0.04)

distance :: Vector3 -> Vector3 -> Double
distance (Vector3 ax ay az) (Vector3 bx by bz) =
  sqrt (square (ax - bx) + square (ay - by) + square (az - bz))
  where
    square v = realToFrac v * realToFrac v

midpoint :: Vector3 -> Vector3 -> Vector3
midpoint (Vector3 ax ay az) (Vector3 bx by bz) =
  Vector3 ((ax + bx) / 2) ((ay + by) / 2) ((az + bz) / 2)
