{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -fno-omit-yields #-}  -- a long loop must not hold up a garbage collection, for which all threads wait
-- | Small work on points and triangles that the writer of assets, the rig and the plan share.
--
-- A table is a flat vector of numbers: x y z x y z ... for points. Reading behind its end gives 0, so a mistake cannot
-- become a read of foreign memory.
module Viewer.Upload.Shape
  ( -- * Tables
    at, cornerAt, rowAt, rows, eachRow, eachNumbered, columnReach
    -- * Three numbers
  , mapVec, zipVec, unit, cross, square
    -- * Triangles
  , cleanPart, visibleParts, onlyUsed, keepTriangles, threeCorners, joined, nearlyFlat
    -- * Boxes
  , Box(..), boxAround, boxMiddle, boxSides
    -- * Whole meshes
  , bakeMesh, uprightOn, smoothNormals, smoothOver
    -- * What hangs together
  , samePlaces, firstInPiece, looseCards
  ) where

import Data.Bits (shiftR, (.&.))
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Storable.Mutable as VSM
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector.Unboxed.Mutable as VUM
import Data.Word (Word32, Word64)
import GHC.Float (castFloatToWord32, double2Float, float2Double)

import Viewer.Upload.Corners (turnedOver)
import Viewer.Upload.Model

-- ------------------------------------------------------------------------------------------------ tables

at :: VS.Vector Float -> Int -> Float
at v i = fromMaybe 0 (v VS.!? i)
{-# INLINE at #-}

cornerAt :: VS.Vector Word32 -> Int -> Int
cornerAt v i = maybe 0 fromIntegral (v VS.!? i)
{-# INLINE cornerAt #-}

-- | The same for our own unboxed tables.
pick :: (VU.Unbox a, Num a) => VU.Vector a -> Int -> a
pick v i = fromMaybe 0 (v VU.!? i)
{-# INLINE pick #-}

-- | Row number k of a table of points.
rowAt :: VS.Vector Float -> Int -> Vec3
rowAt v k = Vec3 (float2Double (v `at` (3 * k))) (float2Double (v `at` (3 * k + 1))) (float2Double (v `at` (3 * k + 2)))
{-# INLINE rowAt #-}

-- | The rows with these numbers, from a table with so many numbers in a row. An empty table stays empty.
rows :: (VS.Storable a, Num a) => Int -> VU.Vector Int -> VS.Vector a -> VS.Vector a
rows width wanted table
  | VS.null table = table
  | otherwise     = VS.generate (width * VU.length wanted) $ \i ->
      let (k, c) = i `quotRem` width in fromMaybe 0 (table VS.!? (width * pick wanted k + c))
{-# INLINE rows #-}

-- | A table of points with something done to each.
eachRow :: (Vec3 -> Vec3) -> VS.Vector Float -> VS.Vector Float
eachRow f = eachNumbered (const f)
{-# INLINE eachRow #-}

-- | The same when it matters which point it is.
eachNumbered :: (Int -> Vec3 -> Vec3) -> VS.Vector Float -> VS.Vector Float
eachNumbered f v = VS.create $ do
  out <- VSM.new (3 * n)
  let go !k
        | k >= n    = pure ()
        | otherwise = do
            let Vec3 x y z = f k (rowAt v k)
            VSM.write out (3 * k) (double2Float x)
            VSM.write out (3 * k + 1) (double2Float y)
            VSM.write out (3 * k + 2) (double2Float z)
            go (k + 1)
  go 0
  pure out
  where n = VS.length v `quot` 3
{-# INLINE eachNumbered #-}

-- | The smallest and the largest number in one column of some tables with so many columns.
columnReach :: Int -> [VS.Vector Float] -> Int -> (Float, Float)
columnReach width tables column = foldl' table (1 / 0, -1 / 0) tables
  where
    table (low, high) v = go column low high
      where
        go !i !least !most
          | i >= VS.length v = (least, most)
          | otherwise        = let x = v `at` i in go (i + width) (min least x) (max most x)
{-# INLINABLE columnReach #-}

-- ------------------------------------------------------------------------------------------------ three numbers

mapVec :: (Double -> Double) -> Vec3 -> Vec3
mapVec f (Vec3 x y z) = Vec3 (f x) (f y) (f z)
{-# INLINE mapVec #-}

zipVec :: (Double -> Double -> Double) -> Vec3 -> Vec3 -> Vec3
zipVec f (Vec3 a b c) (Vec3 x y z) = Vec3 (f a x) (f b y) (f c z)
{-# INLINE zipVec #-}

-- | The direction with length 1; upward when there is none.
unit :: Vec3 -> Vec3
unit (Vec3 x y z)
  | n > 0 && n < 1 / 0 = Vec3 (x / n) (y / n) (z / n)
  | otherwise          = Vec3 0 0 1
  where n = sqrt (x * x + y * y + z * z)
{-# INLINE unit #-}

cross :: Vec3 -> Vec3 -> Vec3
cross (Vec3 a b c) (Vec3 x y z) = Vec3 (b * z - c * y) (c * x - a * z) (a * y - b * x)
{-# INLINE cross #-}

-- | The square of the length.
square :: Vec3 -> Double
square (Vec3 x y z) = x * x + y * y + z * z
{-# INLINE square #-}

-- ------------------------------------------------------------------------------------------------ triangles

-- | The triangles for which something holds; it is asked with the place of the first corner.
keepTriangles :: (Int -> Bool) -> VS.Vector Word32 -> VS.Vector Word32
keepTriangles good corners
  | VU.length kept == count = VS.take (3 * count) corners
  | otherwise               = rows 3 kept corners
  where
    count = VS.length corners `quot` 3
    kept  = VU.filter (\t -> good (3 * t)) (VU.enumFromN 0 count)
{-# INLINE keepTriangles #-}

-- | Without the triangles that use one point twice.
threeCorners :: VS.Vector Word32 -> VS.Vector Word32
threeCorners corners = keepTriangles different corners
  where different i = let (a, b, c) = (cornerAt corners i, cornerAt corners (i + 1), cornerAt corners (i + 2)) in a /= b && b /= c && a /= c
{-# INLINABLE threeCorners #-}

-- | The numbers of the points that some triangle uses, lowest first, and the new number of each old one.
usedPoints :: Int -> VS.Vector Word32 -> (VU.Vector Int, VU.Vector Int)
usedPoints n corners = (VU.findIndices id used, VU.prescanl' (\k u -> if u then k + 1 else k) 0 used)
  where
    used = VU.create $ do
      marks <- VUM.replicate n False
      VS.forM_ corners (\c -> if fromIntegral c < n then VUM.write marks (fromIntegral c) True else pure ())
      pure marks

renumbered :: VU.Vector Int -> VS.Vector Word32 -> VS.Vector Word32
renumbered new = VS.map (\c -> fromIntegral (pick new (fromIntegral c)))

-- | A table of points and triangles over it, without the points that no triangle uses.
onlyUsed :: VS.Vector Float -> VS.Vector Word32 -> (VS.Vector Float, VS.Vector Word32)
onlyUsed points corners = (rows 3 used points, renumbered new corners)
  where (used, new) = usedPoints (VS.length points `quot` 3) corners
{-# INLINABLE onlyUsed #-}

-- | A part without triangles that use one point twice, and without points that no triangle uses.
cleanPart :: Part -> Part
cleanPart p
  | VU.length used == vertexCount p = p { partIndices = corners }
  | otherwise = p
      { partPositions = rows 3 used (partPositions p), partNormals = rows 3 used (partNormals p), partUvs = rows 2 used (partUvs p)
      , partJoints = rows 4 used (partJoints p), partWeights = rows 4 used (partWeights p), partIndices = renumbered new corners }
  where
    corners     = threeCorners (partIndices p)
    (used, new) = usedPoints (vertexCount p) corners
{-# INLINABLE cleanPart #-}

-- | The parts of a mesh that show something, each of them clean.
visibleParts :: Mesh -> [Part]
visibleParts = filter ((> 0) . triangleCount) . map cleanPart . meshParts
{-# INLINABLE visibleParts #-}

-- | The points and triangles of several parts as one.
joined :: [Part] -> (VS.Vector Float, VS.Vector Word32)
joined parts = (VS.concat (map partPositions parts), VS.concat (zipWith shifted (scanl (+) 0 (map vertexCount parts)) parts))
  where shifted start p = VS.map (+ fromIntegral start) (partIndices p)
{-# INLINABLE joined #-}

-- | Has a triangle of an exact physics shape so little area that it would be refused? Its corners are given in the cube
-- of side 1 around the shape. The rule is the one of the Second Life Viewer (llmodel.cpp:2141-2202, asked for in
-- llmodelpreview.cpp:2305-2354): in half that size, the square of twice the area under 0.0000001, and ten thousand
-- times less when no side is over ten times as long as another. We ask for a hundredth more, because others calculate
-- with fewer digits.
nearlyFlat :: Vec3 -> Vec3 -> Vec3 -> Bool
nearlyFlat a b c = square (cross ab ac) < 1.01 * (if maximum sides <= 100 * minimum sides then 1.0e-11 else 1.0e-7)
  where
    ab    = half b a
    ac    = half c a
    sides = [square ab, square ac, square (half c b)]
    half  = zipVec (\p q -> (p - q) / 2)
{-# INLINABLE nearlyFlat #-}

-- ------------------------------------------------------------------------------------------------ boxes

-- | The lowest and the highest corner.
data Box = Box !Vec3 !Vec3
  deriving (Show, Eq)

-- | The box around all points of these tables. Nothing = there are none.
boxAround :: [VS.Vector Float] -> Maybe Box
boxAround tables
  | all ((< 3) . VS.length) tables = Nothing
  | otherwise                      = Just (Box (Vec3 x0 y0 z0) (Vec3 x1 y1 z1))
  where
    (x0, x1) = side 0
    (y0, y1) = side 1
    (z0, z1) = side 2
    side c   = let (low, high) = columnReach 3 tables c in (float2Double low, float2Double high)
{-# INLINABLE boxAround #-}

boxMiddle, boxSides :: Box -> Vec3
boxMiddle (Box low high) = zipVec (\a b -> (a + b) / 2) low high
boxSides (Box low high)  = zipVec (-) high low
{-# INLINE boxMiddle #-}
{-# INLINE boxSides #-}

-- ------------------------------------------------------------------------------------------------ whole meshes

-- | The matrix for the normals of a surface that is moved by this one: its inverse, transposed. So they stay upright on
-- the surface.
uprightOn :: Affine -> Affine
uprightOn m = maybe (linearPart m) transposed (inverse m)
  where transposed (Affine a b c _ d e f _ g h i _) = Affine a d g 0  b e h 0  c f i 0
{-# INLINABLE uprightOn #-}

-- | A matrix worked into the points of a mesh. A mirror turns every triangle over, so that its front stays in front.
bakeMesh :: Affine -> Mesh -> Mesh
bakeMesh m mesh
  | m == identity = mesh
  | otherwise     = mesh { meshParts = map part (meshParts mesh) }
  where
    part p = p { partPositions = eachRow (applyPoint m) (partPositions p)
               , partNormals   = eachRow (unit . applyDirection upright) (partNormals p)
               , partIndices   = if determinant m < 0 then turnedOver (partIndices p) else partIndices p }
    upright = uprightOn m
{-# INLINABLE bakeMesh #-}

-- | Normals for the parts of a level that has none.
smoothNormals :: [Part] -> [VS.Vector Float]
smoothNormals parts = zipWith (\start p -> VS.take (3 * vertexCount p) (VS.drop (3 * start) normals)) (scanl (+) 0 (map vertexCount parts)) parts
  where normals = uncurry smoothOver (joined parts)
{-# INLINABLE smoothNormals #-}

-- | Normals for a table of points under these triangles: each triangle pulls the points at its corners into its own
-- direction, a large one more than a small one. Points at the same place are pulled together, so that no seam shows.
smoothOver :: VS.Vector Float -> VS.Vector Word32 -> VS.Vector Float
smoothOver points corners = normals
  where
    count   = VS.length points `quot` 3
    place   = samePlaces points
    pulls   = VU.create $ do
      sums <- VUM.replicate (3 * count) 0
      let pull k (Vec3 x y z) = let j = 3 * pick place k in
            if k < count then VUM.modify sums (+ x) j >> VUM.modify sums (+ y) (j + 1) >> VUM.modify sums (+ z) (j + 2) else pure ()
          go !i
            | i + 2 >= VS.length corners = pure ()
            | otherwise = do
                let (a, b, c) = (cornerAt corners i, cornerAt corners (i + 1), cornerAt corners (i + 2))
                    from      = zipVec subtract (rowAt points a)
                    push      = cross (from (rowAt points b)) (from (rowAt points c))
                pull a push >> pull b push >> pull c push
                go (i + 3)
      go 0
      pure sums
    normals = VS.generate (3 * count) $ \i ->
      let (k, c)     = i `quotRem` 3
          j          = 3 * pick place k
          Vec3 x y z = unit (Vec3 (pick pulls j) (pick pulls (j + 1)) (pick pulls (j + 2)))
      in double2Float (if c == 0 then x else if c == 1 then y else z)
{-# INLINABLE smoothOver #-}

-- ------------------------------------------------------------------------------------------------ what hangs together

-- | For each point the number of the first one at exactly the same place.
samePlaces :: VS.Vector Float -> VU.Vector Int
samePlaces points = VU.create $ do
  out   <- VUM.new n
  -- The first point of each place, in the slot that its three numbers lead to, or in the next one that was free. More than half of the
  -- table stays empty, so it takes one or two looks to find a place, and a model can have half a million points.
  table <- VUM.replicate room (-1)
  let go !i | i >= n    = pure ()
            | otherwise = settle i (slotOf i)
      settle !i !slot = do
        first <- VUM.read table slot
        if first < 0 then VUM.write table slot i >> VUM.write out i i >> go (i + 1)
          else if alike first i then VUM.write out i first >> go (i + 1)
          else settle i ((slot + 1) .&. (room - 1))
  go 0
  pure out
  where
    n    = VS.length points `quot` 3
    room = until (> 2 * n) (* 2) 16
    alike i k = bits 0 i == bits 0 k && bits 1 i == bits 1 k && bits 2 i == bits 2 k
    -- 0 and -0 are the same place.
    bits c i  = let x = points `at` (3 * i + c) in if x == 0 then 0 else fromIntegral (castFloatToWord32 x) :: Word64
    -- Places that lie in rows have to be scattered over the table, so each of the three goes through a large odd number.
    slotOf i  = let mixed = ((bits 0 i * 0x9E3779B97F4A7C15 + bits 1 i) * 0xC2B2AE3D27D4EB4F + bits 2 i) * 0x165667B19E3779F9
                in fromIntegral (mixed `shiftR` 32) .&. (room - 1)
{-# INLINABLE samePlaces #-}

-- | For each point the first one of its piece: what hangs together by its triangles. It gets the answer of 'samePlaces', because points at
-- the same place count as one: a seam or another material has them twice.
firstInPiece :: VU.Vector Int -> VS.Vector Word32 -> VU.Vector Int
firstInPiece places corners = VU.create $ do
  -- On the way there, each points to an earlier one of its piece or to itself.
  towards <- VUM.generate count id
  let first !i = do
        next <- VUM.read towards i
        if next == i then pure i else do
          further <- VUM.read towards next
          VUM.write towards i further
          first further
      tie i k = do
        a <- first (pick places i)
        b <- first (pick places k)
        VUM.write towards (max a b) (min a b)
      triangle !i
        | i + 2 >= VS.length corners = pure ()
        | otherwise = do
            tie (cornerAt corners i) (cornerAt corners (i + 1))
            tie (cornerAt corners i) (cornerAt corners (i + 2))
            triangle (i + 3)
  triangle 0
  mapM_ (\i -> first (pick places i) >>= VUM.write towards i) [0 .. count - 1]
  pure towards
  where count = VU.length places
{-# INLINABLE firstInPiece #-}

-- | The loose cards among these parts, like the leaves of a tree: pieces of at most four triangles that touch nothing else. How many
-- there are, and how many triangles they have together.
looseCards :: [Part] -> (Int, Int)
looseCards parts = VU.foldl' add (0, 0) sizes
  where
    (points, corners) = joined parts
    firsts = firstInPiece (samePlaces points) corners
    -- The triangles of each piece, at the number of its first point.
    sizes  = VU.accumulate (+) (VU.replicate (VU.length firsts) 0) (VU.generate (VS.length corners `quot` 3) (\t -> (pick firsts (cornerAt corners (3 * t)), 1)))
    add (!cards, !triangles) size = if size > 0 && size <= 4 then (cards + 1, triangles + size) else (cards, triangles)
{-# INLINABLE looseCards #-}
