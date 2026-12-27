-- | How heavy a mesh is: two of the three weights that make its land impact. The server has the last word.
--
-- The download weight is the estimate of the Second Life Viewer (llmeshrepository.cpp:5361-5517; which version:
-- THIRD-PARTY-NOTICES.md). The physics weight was measured on 6,254 files of the grid (2026-12-21); for a shape of
-- exact triangles nobody but the server knows it.
module Viewer.Upload.Cost
  ( downloadWeight, downloadShares
  , wrapWeight, piecesWeight
  ) where

import Viewer.Upload.Model (Vec3(..))

-- | From the size of the object in metres and the compressed bytes of its levels: high, medium, low, lowest. 0 = the
-- asset does not have this level.
downloadWeight :: Vec3 -> (Int, Int, Int, Int) -> Double
downloadWeight size bytes = high + medium + low + lowest
  where (high, medium, low, lowest) = downloadShares size bytes
{-# INLINE downloadWeight #-}

-- | What each level adds to the weight.
--
-- Every level is seen from a ring of land around the object: the high one from close by, the next one from the ring
-- around that, the lowest from all the rest of the region. The wider its ring, the more people have to load a level,
-- so the more its triangles count. Triangles are guessed from the bytes: 16 each, after 384 that everybody gets for
-- free.
downloadShares :: Vec3 -> (Int, Int, Int, Int) -> (Double, Double, Double, Double)
downloadShares (Vec3 x y z) (high, medium, low, lowest) =
  (share high nearRing, share medium' mediumRing, share low' lowRing, share lowest' farRing)
  where
    -- A level that is not there: people load the next better one.
    medium'  = instead medium high
    low'     = instead low medium'
    lowest'  = instead lowest low'
    instead own better = if own > 0 then own else better

    radius     = sqrt (x * x + y * y + z * z) / 2
    region     = 102944
    disc far   = min region (pi * min (radius / far) 512 ^ (2 :: Int))
    ring       = max 1 . min region
    nearRing   = ring (disc 0.24)
    mediumRing = ring (disc 0.06 - disc 0.24)
    lowRing    = ring (disc 0.03 - disc 0.06)
    farRing    = ring (region - disc 0.03)
    rings      = nearRing + mediumRing + lowRing + farRing

    share bytes area = triangles bytes * area / rings / 250000 * 15000
    triangles bytes  = fromIntegral (max 16 (bytes - 384)) / 16
{-# INLINABLE downloadShares #-}

-- | The physics weight of a wrap with so many points: 0.2 for up to 4, and 0.04 for each one more.
wrapWeight :: Int -> Double
wrapWeight points = 0.2 + 0.04 * fromIntegral (max 0 (points - 4))
{-# INLINE wrapWeight #-}

-- | The physics weight of a shape made of pieces, from the points of each: the server adds them up.
piecesWeight :: [Int] -> Double
piecesWeight = sum . map wrapWeight
{-# INLINE piecesWeight #-}
