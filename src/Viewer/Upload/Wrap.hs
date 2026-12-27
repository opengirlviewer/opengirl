{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -fno-omit-yields #-}  -- a long loop must not hold up a garbage collection, for which all threads wait
-- | The few points that wrap a shape.
--
-- The server charges for every point of the wrap ("Viewer.Upload.Cost"), so there may be only so many of them, and they
-- have to be the ones that matter most. We look at the shape from 256 sides and take one point after another, always the
-- one that sticks out furthest from the wrap so far.
module Viewer.Upload.Wrap
  ( wrapOf
  ) where

import Data.List (nubBy)
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Unboxed as VU
import GHC.Float (double2Float)

import Viewer.Upload.Model (Vec3(..))
import Viewer.Upload.Shape

-- | At most so many points of a table, the most important ones first. It stops earlier when nothing sticks out any more:
-- a box gives its 8 corners. There are never under 4, unless the shape itself has fewer.
wrapOf :: Int -> VS.Vector Float -> VS.Vector Float
wrapOf limit points = case boxAround [points] of
  Nothing  -> VS.empty
  Just box ->
    let sides  = boxSides box
        factor = mapVec (\s -> if s < 1.0e-5 then 0 else 1 / s) sides
        -- Squeezed into a cube by its own box, so that every box looks like a cube and a floor keeps its thickness.
        shape  = eachRow (\p -> zipVec (*) factor (zipVec (-) p (boxMiddle box))) points
    in rows 3 (VU.fromList (atLeastFour shape (chosen (max 4 (min 256 limit)) sides factor shape))) points
{-# INLINABLE wrapOf #-}

-- | The numbers of the points: the two ends of the longest side, then one for the largest gap between the shape and the
-- wrap, again and again. A gap counts by its part of the diagonal of the box, once as the box is and once squeezed into
-- a cube, whichever is more. It ends when none is over a hundredth.
chosen :: Int -> Vec3 -> Vec3 -> VS.Vector Float -> [Int]
chosen limit sides factor shape = go [upper, lower] 2 (VU.zipWith max (seen lower) (seen upper))
  where
    looks  = directionsFor factor
    arrows = VU.fromList [ (double2Float x, double2Float y, double2Float z) | Vec3 x y z <- looks ]
    ends   = VU.map (furthest shape) arrows
    seen i = VU.map (\look -> along shape look i) arrows
    reach  = VU.zipWith (along shape) arrows ends
    worth  = VU.fromList (map (double2Float . worthOf sides factor) looks)
    end k  = fromMaybe 0 (ends VU.!? k)
    (lower, upper) = let axis = longest sides in (end (2 * axis), end (2 * axis + 1))
    go picked !count best
      | count >= limit || gap <= 1.0e-4 || (gap < 0.01 && count >= 4) = reverse picked
      | otherwise = go (end k : picked) (count + 1) (VU.zipWith max best (seen (end k)))
      where (gap, k) = largest (VU.zipWith3 (\whole now counts -> (whole - now) * counts) reach best worth)

-- | What a gap of 1 in the cube is worth in a direction, as a part of the diagonal.
worthOf :: Vec3 -> Vec3 -> Vec3 -> Double
worthOf sides factor look
  | way > 0   = max (1 / sqrt thick) (1 / (way * sqrt (square sides)))
  | otherwise = 0
  where
    way          = sqrt (square (zipVec (*) factor look))     -- a plane at this distance in the cube is 1 / way metres away
    Vec3 x y z   = mapVec signum factor
    thick        = x + y + z                                  -- axes along which the shape has a thickness

longest :: Vec3 -> Int
longest (Vec3 x y z)
  | x >= y && x >= z = 0
  | y >= z           = 1
  | otherwise        = 2

-- | The largest number and its place; 0 when none is above 0.
largest :: VU.Vector Float -> (Float, Int)
largest = VU.ifoldl' (\(most, place) k x -> if x > most then (x, k) else (most, place)) (0, 0)

-- | How far a point sticks out in a direction.
along :: VS.Vector Float -> (Float, Float, Float) -> Int -> Float
along shape (x, y, z) i = x * (shape `at` (3 * i)) + y * (shape `at` (3 * i + 1)) + z * (shape `at` (3 * i + 2))
{-# INLINE along #-}

-- | The point that sticks out furthest in a direction. Of several the one furthest from the middle, so that a flat side
-- is held at its corners; then the first.
furthest :: VS.Vector Float -> (Float, Float, Float) -> Int
furthest shape (!x, !y, !z) = go 0 0 (-1 / 0) 0
  where
    go !i !best !most !wide
      | 3 * i >= VS.length shape                   = best
      | out > most || (out == most && size > wide) = go (i + 1) i out size
      | otherwise                                  = go (i + 1) best most wide
      where
        px   = shape `at` (3 * i)
        py   = shape `at` (3 * i + 1)
        pz   = shape `at` (3 * i + 2)
        out  = x * px + y * py + z * pz
        size = px * px + py * py + pz * pz

-- | When fewer than 4 points stick out (a triangle, a needle), others of the shape make up the number, as long as they
-- lie somewhere else.
atLeastFour :: VS.Vector Float -> [Int] -> [Int]
atLeastFour shape picked
  | length picked >= 4 = picked
  | otherwise          = take 4 (nubBy same (picked ++ [0 .. VS.length shape `quot` 3 - 1]))
  where
    same i k = let Vec3 x y z = zipVec (-) (rowAt shape i) (rowAt shape k) in maximum [abs x, abs y, abs z] <= 1.0e-4

-- | The directions without the axes along which a shape has no thickness. What is left has length 1 again, or is 0.
directionsFor :: Vec3 -> [Vec3]
directionsFor factor = map (level . zipVec (\f x -> if f > 0 then x else 0) factor) directions
  where level v = if square v > 1.0e-12 then unit v else Vec3 0 0 0

-- | Towards the 6 sides, 12 edges and 8 corners of a cube, and 230 more spread evenly over a ball. Number 2a is the lower
-- end of axis a, number 2a + 1 the upper one.
directions :: [Vec3]
directions = map unit (sidesOf ++ edges ++ ball)
  where
    sidesOf = [Vec3 (-1) 0 0, Vec3 1 0 0, Vec3 0 (-1) 0, Vec3 0 1 0, Vec3 0 0 (-1), Vec3 0 0 1]
    edges   = [ Vec3 x y z | x <- [-1, 0, 1], y <- [-1, 0, 1], z <- [-1, 0, 1], abs x + abs y + abs z >= 2 ]
    ball    = [ Vec3 (r * cos turn) (r * sin turn) z | k <- [0 .. 229 :: Int]
              , let z = 1 - (2 * fromIntegral k + 1) / 230, let r = sqrt (1 - z * z), let turn = fromIntegral k * pi * (3 - sqrt 5) ]
