-- | Which windows can be seen. A window which cannot be seen needs neither its
-- pixels nor a frame of its client, so nothing is done for it.
module Compositor.Visibility
  ( Rect (..),
    seen,
  )
where

-- | A rectangle: the position of the top left corner, then the size.
data Rect = Rect
  { rectX :: Double,
    rectY :: Double,
    rectWidth :: Double,
    rectHeight :: Double
  }
  deriving (Eq, Show)

-- | Whether the rectangle has any area.
nonEmpty :: Rect -> Bool
nonEmpty (Rect _ _ width height) = width > 0 && height > 0

-- | The part of the first rectangle which lies inside of the second one.
clip :: Rect -> Rect -> Maybe Rect
clip (Rect x1 y1 w1 h1) (Rect x2 y2 w2 h2)
  | nonEmpty part = Just part
  | otherwise = Nothing
  where
    left = max x1 x2
    top = max y1 y2
    part = Rect left top (min (x1 + w1) (x2 + w2) - left) (min (y1 + h1) (y2 + h2) - top)

-- | What is left of the first rectangle when the second one is taken away: up to
-- four rectangles.
minus :: Rect -> Rect -> [Rect]
minus rect@(Rect x y w h) cover = case clip rect cover of
  Nothing -> [rect]
  Just (Rect cx cy cw ch) ->
    filter
      nonEmpty
      [ Rect x y w (cy - y),
        Rect x (cy + ch) w (y + h - cy - ch),
        Rect x cy (cx - x) ch,
        Rect (cx + cw) cy (x + w - cx - cw) ch
      ]

-- | Tells for every window whether it can be seen, given the screen and the
-- windows, the one at the back first. A window is given with its place, if it
-- is known, and whether it is opaque.
--
-- A window cannot be seen when it is outside of the screen, or when the opaque
-- windows in front of it hold the whole of its part on the screen, together if
-- need be. A window whose place is not known yet is taken to be seen, and hides
-- nothing.
seen :: Rect -> [(Maybe Rect, Bool)] -> [Bool]
seen screen windows = reverse (go [] (reverse windows))
  where
    -- The windows in front come first. `hiding` has the opaque ones among them.
    go _ [] = []
    go hiding ((place, opaque) : behind) = visible : go hiding' behind
      where
        visible = case place of
          Nothing -> True
          Just rect -> case clip rect screen of
            Nothing -> False
            Just onScreen -> not (null (foldl (\parts cover -> concatMap (`minus` cover) parts) [onScreen] hiding))
        hiding' = case place of
          Just rect | opaque -> rect : hiding
          _ -> hiding
