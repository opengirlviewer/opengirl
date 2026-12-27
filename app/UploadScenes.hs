{-# LANGUAGE OverloadedStrings #-}
-- | Models for the tests of the mesh uploader: random ones, and simple ones whose numbers can be worked out by hand.
module UploadScenes
  ( -- * Random
    genScene, genWorld, genTurn, genPart, genPoint
    -- * Simple
  , sceneOf, partOf, boxPart, ball
    -- * Large
  , hills
  ) where

import Control.Monad (forM)
import Data.List (sortOn)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import Data.Word (Word16)
import GHC.Float (double2Float)
import Test.QuickCheck

import Viewer.Upload.Model

-- ------------------------------------------------------------------------------------------------ random

genScene :: Gen Scene
genScene = do
  meshes  <- vectorOf 3 (do { pool <- vectorOf 20 (genPoint 1 [1, 1, 1] [0.3, -0.2, 0.1]); parts <- choose (1, 3); Mesh "" <$> vectorOf parts (choose (-1, 2) >>= genPart pool 0) })
  worlds  <- vectorOf 3 genWorld
  count   <- choose (1, 6)
  objects <- forM [1 .. count :: Int] $ \i -> do
    mesh  <- choose (0, 2)
    -- Some objects are copies: the same turn and scale somewhere else.
    world <- elements worlds
    move  <- Vec3 <$> choose (-50, 50) <*> choose (-50, 50) <*> choose (0, 50)
    pure (Object ("thing-" <> T.pack (show i)) mesh (compose (translation move) world) (-1))
  pure (sceneOf (V.fromList meshes) objects)

-- | Turned, scaled, mirrored or skewed, but not moved.
genWorld :: Gen Affine
genWorld = do
  turn  <- genTurn
  sizes <- Vec3 <$> sized' <*> sized' <*> sized'
  skew  <- frequency [(3, pure identity), (1, (\t -> fromTRS (Vec3 0 0 0) t (Vec3 1 2 0.5)) <$> genTurn)]
  pure (compose skew (fromTRS (Vec3 0 0 0) turn sizes))
  where sized' = (*) <$> choose (0.2, 3) <*> elements [1, 1, 1, -1]

genTurn :: Gen Quat
genTurn = do
  q <- vectorOf 4 (choose (-1, 1)) `suchThat` ((> 0.01) . sum . map (\x -> x * x))
  pure (case map (/ sqrt (sum (map (\x -> x * x) q))) q of { [x, y, z, w] -> Quat x y z w; _ -> Quat 0 0 0 1 })

genPoint :: Double -> [Double] -> [Double] -> Gen [Float]
genPoint size squash middle = zipWith3 (\s m u -> double2Float (m + size * s * u)) squash middle <$> vectorOf 3 (choose (-0.5, 0.5))

genPart :: [[Float]] -> Int -> Int -> Gen Part
genPart pool joints material = do
  n       <- choose (3, 30)
  points  <- vectorOf n (elements pool)
  first   <- take 3 <$> shuffle [0 .. n - 1]
  more    <- choose (0, 20) >>= \k -> vectorOf (3 * k) (choose (0, n - 1))
  normals <- frequency [(4, vectorOf n genDirection), (1, pure [])]
  uvs     <- frequency [(4, genUvs n), (1, pure [])]
  ties    <- if joints == 0 then pure [] else vectorOf n (genTies joints)
  pure Part { partMaterial = material, partPositions = VS.fromList (concat points), partNormals = VS.fromList (concat normals), partUvs = VS.fromList uvs
            , partJoints = VS.fromList (concatMap fst ties), partWeights = VS.fromList (concatMap snd ties)
            , partIndices = VS.fromList (map fromIntegral (first ++ more)), partUnweighted = 0, partOverweight = 0 }

genDirection :: Gen [Float]
genDirection = do
  v <- vectorOf 3 (choose (-1, 1)) `suchThat` ((> 0.01) . sum . map (\x -> x * x))
  pure (map (double2Float . (/ sqrt (sum (map (\x -> x * x) v)))) v)

genUvs :: Int -> Gen [Float]
genUvs n = do
  reach <- elements [0.001, 1, 20, 500]
  start <- elements [0, -100, 37.5]
  vectorOf (2 * n) ((\u -> double2Float (start + reach * u)) <$> choose (0, 1))

-- | One to four joints of a point, strongest first, as the reader hands them out. Some are nearly nothing.
genTies :: Int -> Gen ([Word16], [Float])
genTies joints = do
  count <- choose (1, min 4 joints)
  start <- choose (0, joints - 1)
  raw   <- vectorOf count (frequency [(5, choose (1, 1000)), (1, choose (0.2, 2))])
  let weights = [ double2Float (w / sum raw) | w <- sortOn negate raw ]
  pure (take 4 ([ fromIntegral ((start + k) `rem` joints) | k <- [0 .. count - 1] ] ++ repeat 0), take 4 (weights ++ repeat 0))

-- ------------------------------------------------------------------------------------------------ simple

sceneOf :: V.Vector Mesh -> [Object] -> Scene
sceneOf meshes objects = Scene
  { sceneObjects = V.fromList objects, sceneMeshes = meshes, sceneMaterials = V.fromList (map plain' ["wood", "Brass", "fabric"]), sceneImages = V.empty, sceneSkins = V.empty
  , sceneUnused = Unused 0 0 0 0 0 0 0 }
  where plain' name = Material name (1, 1, 1, 1) 0 1 (Vec3 0 0 0) Opaque False (-1) (-1) (-1) (-1)

partOf :: Int -> [[Double]] -> [[Double]] -> [[Double]] -> [Int] -> Part
partOf material points normals uvs corners = Part
  { partMaterial = material, partPositions = table points, partNormals = table normals, partUvs = table uvs
  , partJoints = VS.empty, partWeights = VS.empty, partIndices = VS.fromList (map fromIntegral corners), partUnweighted = 0, partOverweight = 0 }
  where table = VS.fromList . map double2Float . concat

-- | A box with 8 points, its triangles counter-clockwise seen from outside.
boxPart :: Int -> [Double] -> [Double] -> Part
boxPart material middle sides = partOf material [ zipWith3 (\m s u -> m + s * u) middle sides [x, y, z] | x <- half, y <- half, z <- half ] [] []
  [0, 1, 3, 0, 3, 2, 4, 6, 7, 4, 7, 5, 0, 4, 5, 0, 5, 1, 2, 3, 7, 2, 7, 6, 0, 2, 6, 0, 6, 4, 1, 5, 7, 1, 7, 3]
  where half = [-0.5, 0.5]

-- | So many points spread evenly over a ball of 1 m.
ball :: Int -> Part
ball n = partOf 0 [ [r * cos turn, r * sin turn, z] | k <- [0 .. n - 1], let z = 1 - (2 * fromIntegral k + 1) / fromIntegral n, let r = sqrt (1 - z * z), let turn = 2.4 * fromIntegral k ]
  [] [] [ k | m <- [0 .. n - 3], k <- [m, m + 1, m + 2] ]

-- ------------------------------------------------------------------------------------------------ large

-- | Four hills of 51,200 triangles, with normals and UVs.
hills :: Mesh
hills = Mesh "" [ hill k | k <- [0 .. 3] ]
  where
    side = 161 :: Int
    hill k = Part
      { partMaterial = k, partPositions = VS.generate (3 * side * side) (point k), partNormals = VS.generate (3 * side * side) (\i -> if i `rem` 3 == 2 then 1 else 0)
      , partUvs = VS.generate (2 * side * side) (\i -> fromIntegral (if even i then i `quot` 2 `rem` side else i `quot` 2 `quot` side) / 20)
      , partJoints = VS.empty, partWeights = VS.empty, partIndices = VS.generate (6 * (side - 1) * (side - 1)) corner, partUnweighted = 0, partOverweight = 0 }
    point k i = let (n, c) = i `quotRem` 3; (y, x) = n `quotRem` side; (u, v) = (fromIntegral x / 160, fromIntegral y / 160) :: (Float, Float)
                in if c == 0 then u + fromIntegral k else if c == 1 then v else 0.2 * sin (9 * u) * cos (7 * v)
    corner i = let (q, c) = i `quotRem` 6; (y, x) = q `quotRem` (side - 1); at' dx dy = fromIntegral ((y + dy) * side + x + dx)
               in case c of { 0 -> at' 0 0; 1 -> at' 1 0; 2 -> at' 1 1; 3 -> at' 0 0; 4 -> at' 1 1; _ -> at' 0 1 }
