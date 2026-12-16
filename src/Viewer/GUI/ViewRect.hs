-- | G2 / G2b (lane-GUI 2026-12-13). Owner: "the screen center needs to follow the center of vertical
-- *and* horizontal docked panels. Right now if I dock chat on the bottom it just covers up the screen."
--
-- The WORLD RECT is the ImGui central dock node (what the native docks on every side leave free,
-- published by the engine each UI frame) minus the columns the corner-wedge panels cover (those
-- float over the central node, so the engine cannot see them). Both projection lens shifts come
-- from its centre, with ONE formula per axis: @s = 1 - (lo + hi) / full@ (see 'setProjLensShift').
-- The corner-wedge band is cut from the same central rect (G2b: a wedge next to a native bottom or
-- left dock stops at that dock's edge instead of sitting behind it).
--
-- PIN class: FREE (POD in, POD out). The caller (renderAllPanels, PIN_RENDER) reads the engine's
-- rect and pushes the shifts back.
module Viewer.GUI.ViewRect
  ( ViewRect(..)
  , centralKnown
  , viewRectFor
  , lensShiftsFor
  , wedgeEdges
  , wedgeBand
  ) where

-- | Window-pixel rectangle, corners (x0, y0) top-left and (x1, y1) bottom-right.
data ViewRect = ViewRect { vrX0 :: !Float, vrY0 :: !Float, vrX1 :: !Float, vrY1 :: !Float }
  deriving (Eq, Show)

finite :: Float -> Bool
finite v = not (isNaN v || isInfinite v)

{-# INLINE centralKnown #-}
-- | The engine's central node (x, y, w, h). Nothing while it is unknown (before the first in-world
-- UI frame, a zero/degenerate node or a non-finite read).
centralKnown :: (Float, Float, Float, Float) -> Maybe ViewRect
centralKnown (x, y, w, h)
  | all finite [x, y, w, h] && w > 1 && h > 1 = Just (ViewRect x y (x + w) (y + h))
  | otherwise = Nothing

{-# INLINE viewRectFor #-}
-- | The world rect. @leftEdge@ = the right edge of the open LEFT wedge panels, @rightEdge@ = the left
-- edge of the open RIGHT ones (Nothing = no wedge on that side). Unknown central = the whole window
-- (which gives zero shift on X, as before G2). A wedge can never collapse the rect: below 1 px the
-- wedge columns are ignored.
viewRectFor :: Float -> Float -> Maybe ViewRect -> Maybe Float -> Maybe Float -> ViewRect
viewRectFor winW winH central leftEdge rightEdge =
  case central of
    Nothing -> ViewRect 0 0 (max 0 winW) (max 0 winH)
    Just c ->
      let x0 = maybe (vrX0 c) (max (vrX0 c)) (leftEdge >>= keep)
          x1 = maybe (vrX1 c) (min (vrX1 c)) (rightEdge >>= keep)
      in if x1 - x0 >= 1 then c { vrX0 = x0, vrX1 = x1 } else c
  where keep v = if finite v then Just v else Nothing

{-# INLINE lensShiftsFor #-}
-- | (sx, sy) for proj[8] / proj[9]: the view axis lands on the rect's centre. Clamped to [-1, 1];
-- an unusable window gives (0, 0).
lensShiftsFor :: Float -> Float -> ViewRect -> (Float, Float)
lensShiftsFor winW winH (ViewRect x0 y0 x1 y1)
  | finite winW && finite winH && winW > 1 && winH > 1 =
      (clampS (1 - (x0 + x1) / winW), clampS (1 - (y0 + y1) / winH))
  | otherwise = (0, 0)
  where clampS s = if finite s then max (-1) (min 1 s) else 0

{-# INLINE wedgeEdges #-}
-- | From the open wedge panels' rects (isLeftSide, (x, y, w, h)): the left wedges' right edge and
-- the right wedges' left edge.
wedgeEdges :: [(Bool, (Float, Float, Float, Float))] -> (Maybe Float, Maybe Float)
wedgeEdges rects =
  ( maxM [ x + w | (True, (x, _, w, _)) <- rects ]
  , minM [ x | (False, (x, _, _, _)) <- rects ] )
  where
    maxM [] = Nothing
    maxM vs = Just (maximum vs)
    minM [] = Nothing
    minM vs = Just (minimum vs)

{-# INLINE wedgeBand #-}
-- | The corner-wedge band ((x0, x1), (top, bottom)): the central node's extent when it is known
-- (G2b), else the bar-to-bar band it always used across the whole window.
wedgeBand :: Float -> (Float, Float) -> Maybe ViewRect -> ((Float, Float), (Float, Float))
wedgeBand winW (barTop, barBot) central =
  case central of
    Just c | vrY1 c - vrY0 c > 1 && vrX1 c - vrX0 c > 1 -> ((vrX0 c, vrX1 c), (vrY0 c, vrY1 c))
    _ -> ((0, winW), (barTop, barBot))
