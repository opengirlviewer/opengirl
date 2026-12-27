{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -fno-omit-yields #-}  -- a long loop must not hold up a garbage collection, for which all threads wait
-- | What happens to the points and triangles of one part on the way from the file into the scene: strips and fans become
-- plain triangles, Y up becomes Z up, broken numbers are caught, and each point keeps its four strongest bones.
module Viewer.Upload.Corners
  ( cornersOf, turnedOver, allBelow, ownPoints
  , placePoints, realPoints, placeNormals, placeUvs
  , Grip, gripOf, Ties(..), tieToBones
  ) where

import Control.Monad (when)
import Control.Monad.ST (runST)
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Storable.Mutable as VSM
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word16, Word32)
import GHC.Float (double2Float, float2Double)

import Viewer.Upload.Model

-- | Three point numbers for each triangle, counter-clockwise seen from outside. Mode 5 is a strip (every second triangle
-- runs the other way), 6 a fan around the first point, everything else a plain list.
cornersOf :: Int -> VS.Vector Word32 -> VS.Vector Word32
cornersOf mode order = case mode of
  5 -> build (\t c -> if odd t && c > 0 then t + 3 - c else t + c)
  6 -> build (\t c -> if c == 2 then 0 else t + c + 1)
  _ -> VS.take (n - n `rem` 3) order
  where
    n = VS.length order
    build pick = VS.generate (3 * max 0 (n - 2)) (\i -> let (t, c) = i `quotRem` 3 in order VS.! pick t c)
{-# INLINABLE cornersOf #-}

-- | The same triangles seen from the other side.
turnedOver :: VS.Vector Word32 -> VS.Vector Word32
turnedOver v = VS.generate (VS.length v) $ \i -> case i `rem` 3 of
  1 -> v VS.! (i + 1)
  2 -> v VS.! (i - 1)
  _ -> v VS.! i
{-# INLINABLE turnedOver #-}

allBelow :: Int -> VS.Vector Word32 -> Bool
allBelow n = VS.all (\i -> fromIntegral i < n)
{-# INLINABLE allBelow #-}

-- | The points that these triangles use, in the order in which they come up, and the same triangles counted in them. There
-- are n points in all, and every corner has to be one of them ('allBelow').
ownPoints :: Int -> VS.Vector Word32 -> (VS.Vector Word32, VS.Vector Word32)
ownPoints n corners = runST $ do
  let many = VS.length corners
      none = maxBound :: Word32
  number <- VSM.replicate n none              -- the new number of each point that has come up
  own    <- VSM.new (min n many)
  turned <- VSM.new many
  let go !i !k
        | i >= many = pure k
        | otherwise = do
            let old = fromIntegral (corners VS.! i)
            known <- VSM.read number old
            if known /= none
              then VSM.write turned i known >> go (i + 1) k
              else do
                VSM.write number old (fromIntegral k)
                VSM.write own k (fromIntegral old)
                VSM.write turned i (fromIntegral k)
                go (i + 1) (k + 1)
  k <- go 0 (0 :: Int)
  rows  <- VS.unsafeFreeze own
  order <- VS.unsafeFreeze turned
  pure (VS.take k rows, order)
{-# INLINABLE ownPoints #-}

real :: Float -> Bool
real x = not (isNaN x || isInfinite x)
{-# INLINE real #-}

-- | Points in our axes, with a mirroring or skewing worked in.
placePoints :: Maybe Affine -> VS.Vector Float -> VS.Vector Float
placePoints baked = eachPoint (maybe id applyDirection baked . zUp)
{-# INLINABLE placePoints #-}

-- | glTF has Y up.
zUp :: Vec3 -> Vec3
zUp (Vec3 x y z) = Vec3 x (negate z) y
{-# INLINE zUp #-}

eachPoint :: (Vec3 -> Vec3) -> VS.Vector Float -> VS.Vector Float
eachPoint f v = VS.create $ do
  let n = VS.length v `quot` 3 * 3
      at i = float2Double (v VS.! i)
  out <- VSM.new n
  let go !i
        | i >= n    = pure ()
        | otherwise = do
            let Vec3 x y z = f (Vec3 (at i) (at (i + 1)) (at (i + 2)))
            VSM.write out i (double2Float x)
            VSM.write out (i + 1) (double2Float y)
            VSM.write out (i + 2) (double2Float z)
            go (i + 3)
  go 0
  pure out
{-# INLINE eachPoint #-}

-- | Nothing = a triangle uses a point that is not made of real numbers. Such a point that no triangle uses becomes 0,
-- so nobody after us has to ask again.
realPoints :: VS.Vector Word32 -> VS.Vector Float -> Maybe (VS.Vector Float)
realPoints corners v
  | VS.all real v          = Just v
  | VS.all usable corners  = Just (VS.map (\x -> if real x then x else 0) v)
  | otherwise              = Nothing
  where usable i = let k = 3 * fromIntegral i in real (v VS.! k) && real (v VS.! (k + 1)) && real (v VS.! (k + 2))
{-# INLINABLE realPoints #-}

-- | @placeNormals baked points triangles normals@: the normals in our axes, length 1, and whether some had to be made up.
-- They stand upright on the surface also after skewing, so they go through the inverse, transposed. The points and the
-- triangles are the finished ones.
placeNormals :: Maybe Affine -> VS.Vector Float -> VS.Vector Word32 -> VS.Vector Float -> (VS.Vector Float, Bool)
placeNormals baked points triangles v
  | VS.all real out = (out, False)
  | otherwise       = (mended points triangles out, True)
  where
    out = eachPoint (unit . upright . zUp) v
    unit (Vec3 x y z) = let n = sqrt (x * x + y * y + z * z) in Vec3 (x / n) (y / n) (z / n)
    upright = case inverse =<< baked of
      Just (Affine a b c _ d e f _ g h i _) -> applyDirection (Affine a d g 0  b e h 0  c f i 0)
      Nothing                               -> id
{-# INLINABLE placeNormals #-}

-- | A normal without a direction becomes the average of the triangles at its point, each counting by its size. Where they say
-- nothing either (no size, or no triangle), it points up. One bad normal must not cost the shading of the whole part.
mended :: VS.Vector Float -> VS.Vector Word32 -> VS.Vector Float -> VS.Vector Float
mended points triangles normals = VS.modify (\m -> do
    let put k (Vec3 x y z) = do
          VSM.write m (3 * k) (double2Float x)
          VSM.write m (3 * k + 1) (double2Float y)
          VSM.write m (3 * k + 2) (double2Float z)
        get k = do
          x <- VSM.read m (3 * k)
          y <- VSM.read m (3 * k + 1)
          z <- VSM.read m (3 * k + 2)
          pure (Vec3 (float2Double x) (float2Double y) (float2Double z))
        eachBad act = let go !k | k >= n    = pure ()
                                | bad k     = act k >> go (k + 1)
                                | otherwise = go (k + 1)
                      in go (0 :: Int)
        eachTriangle !i
          | i + 2 >= VS.length triangles = pure ()
          | otherwise = do
              let (a, b, c) = (corner i, corner (i + 1), corner (i + 2))
              when (bad a || bad b || bad c) $ do
                let Vec3 x y z = across (place a) (place b) (place c)
                    add k = when (bad k) (get k >>= \(Vec3 p q r) -> put k (Vec3 (p + x) (q + y) (r + z)))
                add a >> add b >> add c
              eachTriangle (i + 3)
    eachBad (\k -> put k (Vec3 0 0 0))
    eachTriangle 0
    eachBad (\k -> get k >>= put k . direction)) normals
  where
    n        = VS.length normals `quot` 3
    corner i = fromIntegral (triangles VS.! i) :: Int
    -- Asked of the normals as they came, which stay as they are while the new ones are made.
    bad k    = not (real (normals VS.! (3 * k)) && real (normals VS.! (3 * k + 1)) && real (normals VS.! (3 * k + 2)))
    place k  = Vec3 (float2Double (points VS.! (3 * k))) (float2Double (points VS.! (3 * k + 1))) (float2Double (points VS.! (3 * k + 2)))
    -- Upright on the triangle, as long as twice its area.
    across (Vec3 ax ay az) (Vec3 bx by bz) (Vec3 cx cy cz) =
      let (ux, uy, uz) = (bx - ax, by - ay, bz - az)
          (vx, vy, vz) = (cx - ax, cy - ay, cz - az)
      in Vec3 (uy * vz - uz * vy) (uz * vx - ux * vz) (ux * vy - uy * vx)
    direction (Vec3 x y z) =
      let l = sqrt (x * x + y * y + z * z)
      in if l > 0 && not (isInfinite l) then Vec3 (x / l) (y / l) (z / l) else Vec3 0 0 1
{-# INLINABLE mended #-}

-- | glTF counts V from the top of the picture, we count from the bottom.
placeUvs :: VS.Vector Float -> VS.Vector Float
placeUvs = VS.imap (\i x -> if not (real x) then 0 else if odd i then 1 - x else x)
{-# INLINABLE placeUvs #-}

-- | The bones of a skin as weights see them: how many there are, which of them are real, and the first real one. Blender
-- ties points without weight to a bone called neutral_bone that it adds itself; that is no real bone. Worked out once for
-- each skin, because ten thousand parts can be tied to it.
data Grip = Grip !Int !(VU.Vector Bool) !Int

gripOf :: Skin -> Grip
gripOf skin = Grip count bones (fromMaybe 0 (VU.findIndex id bones))
  where
    count = V.length (skinJoints skin)
    bones = VU.generate count (\j -> skinJoints skin V.! j /= "neutral_bone")
{-# INLINABLE gripOf #-}

-- | Four bones for each point.
data Ties = Ties
  { tiesJoints  :: !(VS.Vector Word16)
  , tiesWeights :: !(VS.Vector Float)
  , tiesNone    :: !Int   -- ^ points without any bone
  , tiesMany    :: !Int   -- ^ points that had more than four
  , tiesLost    :: !Int   -- ^ weights for a bone that the skin does not have
  }

-- | How many good weights a point had, how many pointed to no bone, and the four largest: bone, weight, bone, weight, ...
data Best = Best !Int !Int !Word32 !Float !Word32 !Float !Word32 !Float !Word32 !Float

-- | Keeps the four strongest weights of each point and makes their sum 1. A point without any follows the first bone, and
-- so does one that only follows neutral_bone. The numbers come one at a time (point, which of its four), because all of
-- them together would take more memory than the rest of the part.
tieToBones :: Int -> [(Int -> Int -> Word32, Int -> Int -> Float)] -> Grip -> Ties
tieToBones n sets (Grip count isBone first) = runST $ do
  joints  <- VSM.replicate (4 * n) (fromIntegral first)
  weights <- VSM.replicate (4 * n) 0
  let go !i !none !many !lost
        | i >= n    = pure (none, many, lost)
        | otherwise = do
            let Best good gone j1 w1 j2 w2 j3 w3 j4 w4 = foldl' (strongest i) nobody sets
                total = float2Double w1 + float2Double w2 + float2Double w3 + float2Double w4
                put c j w = do
                  VSM.write joints (4 * i + c) (fromIntegral j)
                  VSM.write weights (4 * i + c) (double2Float (float2Double w / total))
            if good == 0 then VSM.write weights (4 * i) 1
                         else put 0 j1 w1 >> put 1 j2 w2 >> put 2 j3 w3 >> put 3 j4 w4
            go (i + 1) (if good == 0 then none + 1 else none) (if good > 4 then many + 1 else many) (lost + gone)
  (none, many, lost) <- go (0 :: Int) (0 :: Int) (0 :: Int) (0 :: Int)
  js <- VS.unsafeFreeze joints
  ws <- VS.unsafeFreeze weights
  pure (Ties js ws none many lost)
  where
    nobody  = let f = fromIntegral first in Best 0 0 f 0 f 0 f 0 f 0
    strongest i best (js, ws) = foldl' (\b c -> keep b (js i c) (ws i c)) best [0 .. 3]
    keep best@(Best good gone j1 w1 j2 w2 j3 w3 j4 w4) j w
      | not (w > 0) || isInfinite w       = best
      | fromIntegral j >= count           = Best good (gone + 1) j1 w1 j2 w2 j3 w3 j4 w4
      | not (isBone VU.! fromIntegral j)  = best
      | w > w1    = Best (good + 1) gone j w j1 w1 j2 w2 j3 w3
      | w > w2    = Best (good + 1) gone j1 w1 j w j2 w2 j3 w3
      | w > w3    = Best (good + 1) gone j1 w1 j2 w2 j w j3 w3
      | w > w4    = Best (good + 1) gone j1 w1 j2 w2 j3 w3 j w
      | otherwise = Best (good + 1) gone j1 w1 j2 w2 j3 w3 j4 w4
{-# INLINABLE tieToBones #-}
