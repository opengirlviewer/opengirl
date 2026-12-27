{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
-- | The reader of model files (Viewer.Upload.Glb) and the checks (Viewer.Upload.Check).
--
-- 1. Random scenes, written as .glb by a small writer of our own (UploadGlbWriter; all kinds of numbers, strides, sparse tables,
--    strips, fans, shared and mirrored meshes, parents, skins), must come back with the same triangles in the same place.
-- 2. One hostile file for each rule must give the finding that names it, quickly and in little memory. Thousands of
--    randomly damaged files must never raise an exception.
-- 3. --set <folder>: files made by Blender itself against the numbers Blender measured on its own objects (truth.json).
-- 4. --neg-yup, --neg-mirror, --neg-noflipv, --neg-parent, --neg-weights: the result is bent the way a bug would bend it,
--    and the test must FAIL. Every plain run tries all five on random scenes, and with --set on Blender's files too.
--
-- --damaged <n>, --scenes <n>: other numbers than 20,000 damaged files and 1,500 random scenes. --words: also print what
-- the checks say about each file.
module Main (main) where

import Control.DeepSeq (force)
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (forM, forM_, unless, when)
import Data.Aeson (Value(..), object, (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.List (isPrefixOf, mapAccumL, sortBy, sortOn, transpose)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Ord (Down(..), comparing)
import Data.Scientific (toRealFloat)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Float (float2Double)
import GHC.Stats (getRTSStats, getRTSStatsEnabled, max_mem_in_use_bytes)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.FilePath ((</>))
import System.IO (hSetEncoding, stdout, utf8)
import System.Mem (performMajorGC)
import Test.QuickCheck
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)

import UploadGlbWriter
import Viewer.Upload.Asset (Levels(..), Source(..))
import Viewer.Upload.Bones (knownBones)
import Viewer.Upload.Check (checkScene)
import Viewer.Upload.Glb
import Viewer.Upload.Picture (pictureHeader)
import Viewer.Upload.Model hiding (Object(..))
import Viewer.Upload.Model (Object(objectMeshId, objectName, objectSkin, objectWorld))
import Viewer.Upload.Plan (Plan(..), Planned(..), makePlan)
import Viewer.Upload.Rig (usualRig)
import Viewer.Upload.Words (metres, tooBig, tooMany)

-- ------------------------------------------------------------------------------------------------ what an object looks like

-- | Everything about an object that does not depend on how a file stores it: measured over the corners of its triangles,
-- in the world, in metres.
data Look = Look
  { lookTriangles :: M.Map Text Int      -- ^ for each material
  , lookSolid     :: Solid
  , lookUv        :: Maybe Solid         -- ^ the same measures in the UV plane; the volume there is the signed area
  , lookNormals   :: Vec3                -- ^ the sum over all corners
  , lookWeights   :: M.Map Text Double   -- ^ the sum over all corners, for each bone
  } deriving Show

data Solid = Solid { solidArea, solidVolume :: !Double, solidMin, solidMax, solidSum :: !Vec3 }
  deriving Show

type Triangle = (Vec3, Vec3, Vec3)

solid :: [Triangle] -> Solid
solid = foldl' add (Solid 0 0 (Vec3 inf inf inf) (Vec3 (-inf) (-inf) (-inf)) (Vec3 0 0 0))
  where
    inf = 1 / 0
    add (Solid a v lo hi s) (p, q, r) =
      let n = cross (minus q p) (minus r p)
      in Solid (a + 0.5 * norm n) (v + dot p (cross q r) / 6) (each min lo (each min p (each min q r)))
               (each max hi (each max p (each max q r))) (each (+) s (each (+) p (each (+) q r)))

each :: (Double -> Double -> Double) -> Vec3 -> Vec3 -> Vec3
each f (Vec3 a b c) (Vec3 x y z) = Vec3 (f a x) (f b y) (f c z)

minus, cross :: Vec3 -> Vec3 -> Vec3
minus = each (-)
cross (Vec3 a b c) (Vec3 x y z) = Vec3 (b * z - c * y) (c * x - a * z) (a * y - b * x)

dot :: Vec3 -> Vec3 -> Double
dot (Vec3 a b c) (Vec3 x y z) = a * x + b * y + c * z

norm :: Vec3 -> Double
norm v = sqrt (dot v v)

scaled :: Double -> Vec3 -> Vec3
scaled k (Vec3 x y z) = Vec3 (k * x) (k * y) (k * z)

unitOf :: Vec3 -> Vec3
unitOf v = scaled (1 / norm v) v

-- | How the reader's scene shows one of its objects. A skinned one is posed by its bones, as they stand in the file.
lookOf :: Scene -> Object -> Look
lookOf s o = Look
  { lookTriangles = M.fromListWith (+) [ (materialOf p, triangleCount p) | p <- parts ]
  , lookSolid     = solid (concatMap (\p -> triangles p (corner p)) parts)
  , lookUv        = if any (VS.null . partUvs) parts then Nothing else Just (solidUv (concatMap (\p -> triangles p (uvAt p)) parts))
  , lookNormals   = foldl' (each (+)) (Vec3 0 0 0) (concatMap normalsOf parts)
  , lookWeights   = foldl' (\m (k, w) -> M.insertWith (+) k w m) M.empty (concatMap weightsOf parts)
  }
  where
    parts = meshParts (objectMesh s o)
    skin  = sceneSkins s V.!? objectSkin o
    bones = maybe V.empty (\k -> V.zipWith compose (skinRest k) (skinInverseBinds k)) skin
    materialOf p = maybe "None" materialName (sceneMaterials s V.!? partMaterial p)
    index p i = fromIntegral (partIndices p VS.! i)
    triangles p f = [ (f (index p t), f (index p (t + 1)), f (index p (t + 2))) | t <- [0, 3 .. VS.length (partIndices p) - 3] ]
    three v i = Vec3 (float2Double (v VS.! (3 * i))) (float2Double (v VS.! (3 * i + 1))) (float2Double (v VS.! (3 * i + 2)))
    ties p i = [ (fromIntegral (partJoints p VS.! k), float2Double (partWeights p VS.! k)) | k <- [4 * i .. 4 * i + 3] ]
    corner p i
      | V.null bones = applyPoint (objectWorld o) (three (partPositions p) i)
      | otherwise    = foldl' (each (+)) (Vec3 0 0 0) [ scaled w (applyPoint (bones V.! j) (three (partPositions p) i)) | (j, w) <- ties p i, w > 0 ]
    uvAt p i = Vec3 (float2Double (partUvs p VS.! (2 * i))) (float2Double (partUvs p VS.! (2 * i + 1))) 0
    upright = case inverse (linearPart (objectWorld o)) of
      Just (Affine a b c _ d e f _ g h i _) -> Affine a d g 0  b e h 0  c f i 0
      Nothing                               -> identity
    normalsOf p | VS.null (partNormals p) = []
                | otherwise = [ unitOf (applyDirection upright (three (partNormals p) (fromIntegral i))) | i <- VS.toList (partIndices p) ]
    weightsOf p | VS.null (partJoints p) = []
                | otherwise = [ (maybe "?" (V.! j) (skinJoints <$> skin), w) | i <- VS.toList (partIndices p), (j, w) <- ties p (fromIntegral i), w > 0 ]

-- | Measures in the UV plane: the area without sign, and in the place of the volume the area with sign.
solidUv :: [Triangle] -> Solid
solidUv ts = (solid ts) { solidVolume = sum [ 0.5 * z | (p, q, r) <- ts, let Vec3 _ _ z = cross (minus q p) (minus r p) ] }

-- | The differences that matter, in words. @near@ is the tolerance for lengths. @slack@ is for volumes that ought to be
-- 0: a thin triangle far from the middle gets a little volume from the rounding of its corners to Floats.
differences :: Double -> Double -> Look -> Look -> [String]
differences near slack want got = concat
  [ [ "triangles " ++ show (M.toList (lookTriangles got)) ++ " instead of " ++ show (M.toList (lookTriangles want)) | lookTriangles want /= lookTriangles got ]
  , solids "" (lookSolid want) (lookSolid got)
  , case (lookUv want, lookUv got) of
      (Just a, Just b)   -> solids "uv " a b
      (Nothing, Nothing) -> []
      (a, _)             -> [if isJust a then "the UV map is gone" else "a UV map out of nowhere"]
  , [ "normals " ++ show (lookNormals got) ++ " instead of " ++ show (lookNormals want) | norm (minus (lookNormals want) (lookNormals got)) > 1e-3 * corners ]
  , [ "bone " ++ show k ++ " " ++ show b ++ " instead of " ++ show a
    | (k, (a, b)) <- M.toList (M.unionWith (\(a, _) (_, b) -> (a, b)) (M.map (\a -> (a, 0)) (lookWeights want)) (M.map (\b -> (0, b)) (lookWeights got)))
    , abs (a - b) > 1e-3 * max 1 (abs a) ]
  ]
  where
    corners = fromIntegral (3 * sum (M.elems (lookTriangles want)))
    solids what a b
      | sum (M.elems (lookTriangles want)) == 0 = []
      | otherwise =
          let reach = maximum [ norm (solidMin a), norm (solidMax a), 1e-3 ]
          in [ what ++ "box " ++ show (solidMin b, solidMax b) ++ " instead of " ++ show (solidMin a, solidMax a)
             | not (norm (minus (solidMin a) (solidMin b)) <= near * max 1 reach && norm (minus (solidMax a) (solidMax b)) <= near * max 1 reach) ]
          ++ [ what ++ "area " ++ show (solidArea b) ++ " instead of " ++ show (solidArea a) | not (abs (solidArea a - solidArea b) <= 1e-4 * solidArea a + 1e-6 * reach * reach) ]
          ++ [ what ++ "volume " ++ show (solidVolume b) ++ " instead of " ++ show (solidVolume a)
             | not (abs (solidVolume a - solidVolume b) <= 1e-4 * abs (solidVolume a) + 2e-6 * solidArea a * reach + slack * reach * reach * reach + 1e-9) ]
          ++ [ what ++ "corner sum " ++ show (solidSum b) ++ " instead of " ++ show (solidSum a) | not (norm (minus (solidSum a) (solidSum b)) <= near * max 1 reach * corners) ]

-- ------------------------------------------------------------------------------------------------ 4. the bent results

data Bend = NoBend | YUp | NoFlip | NoFlipV | NoParent | RawWeights
  deriving (Show, Eq, Ord, Enum, Bounded)

bendArgs :: [(String, Bend)]
bendArgs = [("--neg-yup", YUp), ("--neg-mirror", NoFlip), ("--neg-noflipv", NoFlipV), ("--neg-parent", NoParent), ("--neg-weights", RawWeights)]

-- | What the test knows about an object: does its place mirror it, and what is its place without its parents (in our axes).
data Known = Known { knownMirrored :: Bool, knownAlone :: Maybe Affine }

bend :: Bend -> (Text -> Known) -> Scene -> Scene
bend b known s = case b of
  NoBend     -> s
  YUp        -> onParts (\p -> p { partPositions = backTurned (partPositions p) }) (onObjects (\o -> o { objectWorld = backTurnedPlace (objectWorld o) }) s)
  NoFlip     -> s { sceneMeshes = V.imap (\i m -> if i `elem` mirrored then m { meshParts = map turnBack (meshParts m) } else m) (sceneMeshes s) }
  NoFlipV    -> onParts (\p -> p { partUvs = VS.imap (\i x -> if odd i then 1 - x else x) (partUvs p) }) s
  NoParent   -> onObjects (\o -> maybe o (\m -> o { objectWorld = m }) (if objectSkin o < 0 then knownAlone (known (objectName o)) else Nothing)) s
  RawWeights -> onParts (\p -> p { partWeights = VS.map (* 1.25) (partWeights p) }) s
  where
    onParts f x   = x { sceneMeshes = V.map (\m -> m { meshParts = map f (meshParts m) }) (sceneMeshes x) }
    onObjects f x = x { sceneObjects = V.map f (sceneObjects x) }
    mirrored      = [ objectMeshId o | o <- V.toList (sceneObjects s), knownMirrored (known (objectName o)) ]
    turnBack p    = p { partIndices = VS.concat [ VS.fromList [a, c, d] | t <- [0, 3 .. VS.length (partIndices p) - 3], [a, d, c] <- [VS.toList (VS.slice t 3 (partIndices p))] ] }
    backTurned v  = VS.concat [ VS.fromList [x, z, negate y] | t <- [0, 3 .. VS.length v - 3], [x, y, z] <- [VS.toList (VS.slice t 3 v)] ]
    backTurnedPlace (Affine a b' c x d e f y g h i z) = Affine a c (-b') x  g i (-h) z  (-d) (-f) e (-y)

-- ------------------------------------------------------------------------------------------------ 1. random scenes

-- | What a raw number stands for.
meaning :: Raw -> Double -> Double
meaning r x
  | not (rawUnit r) = x
  | otherwise       = case rawCell r of
      5120 -> max (-1) (x / 127)
      5121 -> x / 255
      5122 -> max (-1) (x / 32767)
      5123 -> x / 65535
      _    -> x

values :: Raw -> [[Double]]
values r = map (map (meaning r)) (rawRows r)

apply :: M34 -> [Double] -> [Double]
apply m v = [ sum (zipWith (*) row (v ++ [1])) | row <- m ]

-- | (x, y, z) of the file is (x, -z, y) for us.
ours :: [Double] -> Vec3
ours [x, y, z] = Vec3 x (negate z) y
ours _         = Vec3 0 0 0

-- | The triangles of a primitive as rows of its tables.
corners3 :: Prim -> [[Int]]
corners3 p = case primMode p of
  5 -> [ if even i then [a, b, c] else [a, c, b] | (i, [a, b, c]) <- zip [0 :: Int ..] (windows order) ]
  6 -> case order of { hub : rest -> [ [b, c, hub] | (b, c) <- zip rest (drop 1 rest) ]; [] -> [] }
  _ -> chunk order
  where
    order = maybe [0 .. length (rawRows (primPoints p)) - 1] (map (round . head') . rawRows) (primOrder p)
    head' xs = case xs of { x : _ -> x; [] -> 0 }
    windows xs = [ w | w <- map (take 3) (takeWhile (not . null) (iterate (drop 1) xs)), length w == 3 ]
    chunk xs = case splitAt 3 xs of { (t, rest) | length t == 3 -> t : chunk rest; _ -> [] }

-- | Every object of a sample by name: how it has to look, and what a bug would need to know about it.
expected :: Sample -> [(Text, (Look, Known))]
expected s = concatMap (walk identityM) (sampleRoots s)
  where
    identityM = [[1, 0, 0, 0], [0, 1, 0, 0], [0, 0, 1, 0]]
    walk above n =
      let here = above `mul` matrixOf (nodePlace n)
      in [ (nodeName n, (lookAt' (if nodeSkinned n then identityM else here) (nodeSkinned n) (sampleMeshes s !! m), Known (not (nodeSkinned n) && det3 here < 0) (alone n above))) | Just m <- [nodeMesh n] ]
         ++ concatMap (walk here) (nodeKids n)
    alone n above = if above == identityM then Nothing else Just (affine (matrixOf (nodePlace n)))
    affine m = case m of
      [[a, b, c, x], [d, e, f, y], [g, h, i, z]] -> Affine a (-c) b x  (-g) i (-h) (-z)  d (-f) e y
      _ -> identity
    boneNames = map nodeName (chain (sampleBones s))
    chain ns = concatMap (\n -> n : chain (nodeKids n)) ns
    lookAt' m skinned prims = Look
      { lookTriangles = M.fromListWith (+) [ (materialText (primMaterial p), length (corners3 p)) | p <- prims ]
      , lookSolid     = solid (concatMap (\p -> triples p (\i -> ours (apply m (values (primPoints p) !! i)))) prims)
      , lookUv        = if all (isJust . primUvs) prims
                          then Just (solidUv (concat [ triples p (\i -> case values r !! i of { [u, v] -> Vec3 u (1 - v) 0; _ -> Vec3 0 0 0 }) | p <- prims, Just r <- [primUvs p] ]))
                          else Nothing
      , lookNormals   = foldl' (each (+)) (Vec3 0 0 0)
                          [ ours (unitL [ sum (zipWith (*) col (values r !! i)) | col <- transpose (inverse3 m) ]) | p <- prims, Just r <- [primNormals p], i <- concat (corners3 p) ]
      , lookWeights   = if not skinned then M.empty else M.fromListWith (+) [ (b, w) | p <- prims, i <- concat (corners3 p), (b, w) <- strongest p i ]
      }
      where
        flip' t = case t of { [a, b, c] | det3 m < 0 -> [a, c, b]; _ -> t }
        triples p f = [ (a, b, c) | [a, b, c] <- map (map f . flip') (corners3 p) ]
    unitL v = let n = sqrt (sum (map (^ (2 :: Int)) v)) in map (/ n) v
    strongest p i =
      let own  = [ (boneNames !! round j, w) | (js, ws) <- primTies p, (j, w) <- zip (rawRows js !! i) (values ws !! i), w > 0, boneNames !! round j /= "neutral_bone" ]
          best = take 4 (sortBy (comparing (Down . snd)) own)
          whole = sum (map snd best)
      in if null best then [(fromMaybe "?" (firstReal boneNames), 1)] else [ (b, w / whole) | (b, w) <- best ]
    firstReal names = case filter (/= "neutral_bone") names of { b : _ -> Just b; [] -> Nothing }

-- Generators. Numbers for float tables are multiples of 1/64, so that a Float holds them exactly.

rows :: Int -> Int -> Gen Double -> Gen [[Double]]
rows n w g = vectorOf n (vectorOf w g)

layout :: Int -> Int -> Bool -> [[Double]] -> Gen Raw
layout n cell unit rs = do
  gap    <- frequency [(2, pure 0), (1, choose (1, 24))]
  shift  <- choose (0, 7)
  sparse <- frequency [(3, pure []), (1, sublistOf [0 .. n - 1])]
  pure (Raw cell unit rs gap shift sparse)

rawPoints :: Int -> Gen Raw
rawPoints n = do
  (cell, unit, lo, hi) <- frequency
    [ (5, pure (5126, False, -320, 320)), (1, pure (5120, True, -128, 127)), (1, pure (5121, False, 0, 9)), (1, pure (5122, True, -32768, 32767)), (1, pure (5123, True, 0, 65535)) ]
  rs <- rows n 3 (fromIntegral <$> choose (lo :: Int, hi))
  layout n cell unit (if cell == 5126 then map (map (/ 64)) rs else rs)

rawNormals :: Int -> Gen Raw
rawNormals n = do
  (cell, most) <- elements [(5126, 64), (5120, 127), (5122, 32767)]
  rs <- vectorOf n (vectorOf 3 (fromIntegral <$> choose (-most :: Int, most)) `suchThat` any ((> 5) . abs))
  layout n cell (cell /= 5126) (if cell == 5126 then map (map (/ 64)) rs else rs)

rawUvs :: Int -> Gen Raw
rawUvs n = do
  (cell, lo, hi) <- elements [(5126, -640, 640), (5121, 0, 255), (5123, 0, 65535)]
  rs <- rows n 2 (fromIntegral <$> choose (lo :: Int, hi))
  layout n cell (cell /= 5126) (if cell == 5126 then map (map (/ 64)) rs else rs)

rawTies :: Int -> Int -> Gen [(Raw, Raw)]
rawTies n bones = do
  sets <- choose (1, 4 :: Int)
  (cell, most) <- elements [(5126, 1000), (5121, 255), (5123, 65535 :: Int)]
  -- All weights of a point differ, so that the four strongest are the same for everybody.
  ws <- vectorOf n (do { base <- shuffle [1 .. 16]; k <- choose (0, 16); shuffle (take k (map (\b -> fromIntegral (b * (most `quot` 17))) (base :: [Int])) ++ replicate (16 - k) 0) })
  js <- rows n 16 (fromIntegral <$> choose (0, bones - 1))
  jCell <- elements [5121, 5123]
  forM [0 .. sets - 1] $ \k -> do
    j <- layout n jCell False (map (take 4 . drop (4 * k)) js)
    w <- layout n cell (cell /= 5126) (map (map (if cell == 5126 then (/ 64) else id) . take 4 . drop (4 * k)) ws)
    pure (j, w)

-- | The parts of a mesh. In some meshes they all use the tables of the first one, each with triangles of its own.
genMesh :: Int -> Maybe Int -> Gen [Prim]
genMesh most bones = do
  prims <- choose (1, most) >>= \k -> vectorOf k (genPrim bones)
  share <- frequency [(2, pure False), (1, pure True)]
  case prims of
    first : rest | share -> (first :) <$> mapM (\p -> do
      order <- genOrder (length (rawRows (primPoints first)))
      pure first { primOrder = Just order, primMode = primMode p, primMaterial = primMaterial p }) rest
    _ -> pure prims

genOrder :: Int -> Gen Raw
genOrder n = do
  k    <- choose (3, 20)
  cell <- elements [5121, 5123, 5125]
  rs   <- vectorOf k (fmap (: []) (fromIntegral <$> choose (0, n - 1)))
  layout k cell False rs

genPrim :: Maybe Int -> Gen Prim
genPrim bones = do
  n    <- choose (3, 12)
  mode <- elements [4, 4, 5, 6]
  points <- rawPoints n
  normals <- frequency [(3, Just <$> rawNormals n), (1, pure Nothing)]
  uvs  <- frequency [(4, Just <$> rawUvs n), (1, pure Nothing)]
  order <- frequency [(1, pure Nothing), (4, Just <$> genOrder n)]
  material <- elements [Nothing, Just 0, Just 1]
  ties <- maybe (pure []) (rawTies n) bones
  pure (Prim mode points normals uvs order material ties)

genTurn :: Gen [Double]
genTurn = do
  q <- vectorOf 4 (fromIntegral <$> choose (-10 :: Int, 10)) `suchThat` any (/= 0)
  let n = sqrt (sum (map (^ (2 :: Int)) q))
  pure (map (/ n) q)

genPlace :: Gen Place
genPlace = do
  t <- vectorOf 3 ((/ 8) . fromIntegral <$> choose (-40 :: Int, 40))
  q <- genTurn
  s <- vectorOf 3 (do { k <- (/ 8) . fromIntegral <$> choose (2 :: Int, 20); up <- frequency [(4, pure True), (1, pure False)]; pure (if up then k else negate k) })
  frequency [ (3, pure (Parts t q s)), (1, do { q2 <- genTurn; pure (Matrix (matrixOf (Parts t q s) `mul` matrixOf (Parts [0, 0, 0] q2 (reverse s)))) }), (1, pure (Parts t [0, 0, 0, 1] [1, 1, 1])) ]

genSample :: Gen Sample
genSample = do
  meshes <- choose (1, 3) >>= \k -> vectorOf k (genMesh 3 Nothing)
  roots  <- choose (1, 3) >>= \k -> vectorOf k (genNode (length meshes) (2 :: Int))
  bones  <- frequency [(2, pure 0), (1, choose (1, 6 :: Int))]
  -- Bones move, turn and scale the same in all directions, as in real skeletons: a long chain of others could not be
  -- undone exactly by the inverse binds, which are stored as Floats.
  places <- vectorOf bones (do { p <- genPlace; k <- elements [1, 0.75, 1.5]; pure (case p of { Parts t q _ -> Parts t q [k, k, k]; _ -> Parts [0, 0.5, 0] [0, 0, 0, 1] [k, k, k] }) })
  neutral <- elements [Nothing, Just 0, Just (bones - 1)]
  let boneName i = if Just i == neutral && bones > 1 then "neutral_bone" else "bone-" <> T.pack (show i)
      chain = foldr (\(i, p) below -> [Node (boneName i) p Nothing False below]) [] (zip [0 :: Int ..] places)
  skinned <- if bones == 0 then pure [] else (: []) <$> genMesh 2 (Just bones)
  holder <- genPlace
  let body = [ Node "body" holder (Just (length meshes)) True [] | bones > 0 ]
      named = numbered (roots ++ body)
  Sample (meshes ++ skinned) named chain <$> arbitrary <*> arbitrary
  where
    genNode meshes depth = do
      place <- genPlace
      mesh  <- frequency [(4, Just <$> choose (0, meshes - 1)), (1, pure Nothing)]
      kids  <- if depth == 0 then pure [] else choose (0, 2) >>= \k -> vectorOf k (genNode meshes (depth - 1))
      pure (Node "" place mesh False kids)
    -- Every object gets a name of its own.
    numbered ns = snd (mapAccumL name (0 :: Int) ns)
    name i n = let (j, kids) = mapAccumL name (i + 1) (nodeKids n)
               in (j, n { nodeName = if nodeName n == "" then "object-" <> T.pack (show i) else nodeName n, nodeKids = kids })

-- | The whole circle: sample, bytes, reader, the same look.
comesBack :: Bend -> Sample -> [String]
comesBack how s = case readGlb defaultLimits (glbOf s) of
  Left f -> ["refused: " ++ show f]
  Right (scene0, notes) ->
    let want  = expected s
        known n = maybe (Known False Nothing) snd (lookup n want)
        scene = bend how known scene0
        got   = V.toList (sceneObjects scene)
    in [ "findings " ++ show notes | not (null notes) ]
       ++ [ "objects " ++ show (map objectName got) ++ " instead of " ++ show (map fst want) | map objectName got /= map fst want ]
       ++ concat [ [ T.unpack n ++ ": " ++ d | d <- differences 1e-5 1e-6 look (lookOf scene o) ] | (o, (n, (look, _))) <- zip got want ]

-- ------------------------------------------------------------------------------------------------ 2. hostile files

-- | A file that breaks one rule, exactly the findings that have to name it, and how to read it. None = nothing is wrong
-- with it.
data Case = Case { caseName :: String, caseKinds :: [Kind], caseFile :: BS.ByteString, caseRead :: BS.ByteString -> IO (Either Finding (Scene, [Finding])) }

-- | A small good model: a square with everything a file can hold, once plain ("Box") and once tied to two bones ("Body").
goodJson :: Value
goodJson = object
  [ "asset" .= object ["version" .= ("2.0" :: Text)], "scene" .= (0 :: Int), "scenes" .= [object ["nodes" .= [0, 1, 2 :: Int]]]
  , "nodes" .= [ object ["name" .= ("Box" :: Text), "mesh" .= (0 :: Int)], object ["name" .= ("Body" :: Text), "mesh" .= (1 :: Int), "skin" .= (0 :: Int)]
               , object ["name" .= ("mPelvis" :: Text), "children" .= [3 :: Int]], object ["name" .= ("mTorso" :: Text)] ]
  , "meshes" .= [mesh [], mesh ["JOINTS_0" .= (4 :: Int), "WEIGHTS_0" .= (5 :: Int)]]
  , "skins" .= [object ["joints" .= [2, 3 :: Int], "inverseBindMatrices" .= (6 :: Int)]]
  , "materials" .= [object ["name" .= ("Paint" :: Text), "pbrMetallicRoughness" .= object ["metallicFactor" .= (0 :: Int), "baseColorTexture" .= object ["index" .= (0 :: Int)]]]]
  , "textures" .= [object ["source" .= (0 :: Int)]], "images" .= [object ["name" .= ("picture" :: Text), "mimeType" .= ("image/png" :: Text), "bufferView" .= (7 :: Int)]]
  , "accessors" .= [ table 0 5126 4 "VEC3", table 1 5126 4 "VEC3", table 2 5126 4 "VEC2", table 3 5123 6 "SCALAR", table 4 5121 4 "VEC4", table 5 5126 4 "VEC4", table 6 5126 2 "MAT4" ]
  , "bufferViews" .= [ object ["buffer" .= (0 :: Int), "byteOffset" .= o, "byteLength" .= n] | (o, n) <- zip (scanl (+) 0 goodSizes) goodSizes ]
  , "buffers" .= [object ["byteLength" .= sum goodSizes]] ]
  where
    mesh more = object ["primitives" .= [object ["material" .= (0 :: Int), "indices" .= (3 :: Int), "attributes" .= object (["POSITION" .= (0 :: Int), "NORMAL" .= (1 :: Int), "TEXCOORD_0" .= (2 :: Int)] ++ more)]]]
    table :: Int -> Int -> Int -> Text -> Value
    table view cell n shape = object ["bufferView" .= view, "componentType" .= cell, "count" .= n, "type" .= shape]

-- | Bytes of each view: points, normals, UVs, triangles, bones, weights, inverse binds, picture.
goodSizes :: [Int]
goodSizes = [48, 48, 32, 12, 16, 64, 128, 33]

startOf :: Int -> Int
startOf view = sum (take view goodSizes)

goodBin :: BS.ByteString
goodBin = BS.concat
  [ floats [0, 0, 0, 1, 0, 0, 1, 1, 0, 0, 1, 0], floats (concat (replicate 4 [0, 0, 1])), floats [0, 0, 1, 0, 1, 1, 0, 1]
  , BS.concat (map (cellBytes 5123) [0, 1, 2, 0, 2, 3]), BS.pack [0, 1, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1]
  , floats [0.5, 0.5, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 0.25, 0.25, 0.25, 0.25], floats (concat (replicate 2 [1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1])), pngOf 64 32 ]

floats :: [Double] -> BS.ByteString
floats = BS.concat . map (cellBytes 5126)

-- | The head of a picture of this size.
pngOf :: Int -> Int -> BS.ByteString
pngOf w h = "\x89PNG\r\n\x1a\n\0\0\0\rIHDR" <> bytesOf (BB.word32BE (fromIntegral w) <> BB.word32BE (fromIntegral h)) <> "\8\6\0\0\0\0\0\0\0"

hostile :: [Case]
hostile =
  -- The file as a whole.
  [ file "no bytes at all" (Just NotAModel) ""
  , file "some other file" (Just NotAModel) "BLENDER-v503 and so on, not a glTF file"
  , file "only the first four bytes" (Just FileCutOff) "glTF"
  , file "container version 1" (Just OldFormat) ("glTF" <> le 1 <> le 20 <> le 0 <> le 0)
  , file "container version 7" (Just NotAModel) ("glTF" <> le 7 <> le 20 <> le 0 <> le 0)
  , file "the last 100 bytes are missing" (Just FileCutOff) (BS.dropEnd 100 good)
  , file "a chunk longer than the file" (Just FileCutOff) ("glTF" <> le 2 <> le 20 <> le 0xFFFFFFFF <> "JSON")
  , file "no JSON inside" (Just DamagedText) ("glTF" <> le 2 <> le 24 <> le 4 <> "BIN\0" <> "abcd")
  , file "a million empty chunks" (Just DamagedText) (let n = 1000000 in "glTF" <> le 2 <> le (12 + 8 * n) <> BS.concat (replicate n (le 0 <> "ZZZZ")))
  , file "bytes behind the end" Nothing (good <> "and more")
  , raw "broken JSON" (Just DamagedText) "{\"asset\":{\"version\":\"2.0\"},,}"
  , raw "JSON that is no object" (Just NotAModel) "[1,2,3]"
  , raw "100,000 brackets inside each other" (Just StrangeText) ("{\"a\":" <> BS.replicate 100000 0x5B)
  , raw "65 brackets inside each other" (Just StrangeText) ("{\"a\":" <> BS.replicate 64 0x5B <> BS.replicate 64 0x5D <> "}")
  , json "brackets inside a name" Nothing [(["nodes", "0", "name"], String (T.replicate 300 "[{\\\""))]
  , raw "five million numbers" (Just FileTooBig) ("{\"a\":[0" <> BS.concat (replicate 5000000 ",0") <> "]}")
  , raw "one value more than we read" (Just FileTooBig) (crowd ",\"extras\":[0" ",0" "]}" 1000001)
  , file "as many values as we read" Nothing (glbRaw False (crowd ",\"extras\":[0" ",0" "]}" 1000000) goodBin)
  , file "as many small objects as we read" Nothing (glbRaw False (crowd ",\"extras\":[{}" ",{}" "]}" 1000000) goodBin)
  , raw "a number of a million digits" (Just StrangeText) ("{\"a\":" <> BS.replicate 1000000 0x39 <> "}")
  , limited "a JSON part over the limit" (Just FileTooBig) (\l -> l { maxGlbText = 1000 })
  , Case "a .gltf over the limit for text" [FileTooBig] (BL.toStrict (A.encode goodJson)) (pure . readGltf defaultLimits { maxGltfText = 1000 } (const Nothing))
  , limited "a file over the limit" (Just FileTooBig) (\l -> l { maxFileBytes = 1000 })
  , json "glTF 1.0" (Just OldFormat) [(["asset", "version"], "1.0")]
  -- Compression and extensions.
  , json "Draco, demanded" (Just CompressedModel) [(["extensionsRequired"], toJSON' ["KHR_draco_mesh_compression"])]
  , json "Draco on one part only" (Just CompressedModel) [(["meshes", "0", "primitives", "0", "extensions", "KHR_draco_mesh_compression", "bufferView"], Number 0)]
  , json "Meshopt on one view (EXT)" (Just CompressedModel) [(["bufferViews", "0", "extensions", "EXT_meshopt_compression", "count"], Number 1)]
  , json "Meshopt on one view (KHR)" (Just CompressedModel) [(["bufferViews", "0", "extensions", "KHR_meshopt_compression", "count"], Number 1)]
  , json "an unknown extension, demanded" (Just NeedsExtension) [(["extensionsRequired"], toJSON' ["KHR_lights_punctual", "ACME_new_shapes"])]
  , json "an unknown extension with a name of a million letters" (Just NeedsExtension) [(["extensionsRequired"], toJSON' ["ACME\n\ESC[31m" <> T.replicate 1000000 "x"])]
  , json "a name that breaks the line and turns the words around" (Just FlatScale)
      [(["nodes", "0", "name"], "Bo\nx\ESC[31m\x202Egnp.elif"), (["nodes", "0", "scale"], Array (V.fromList [Number 1, Number 0, Number 1]))]
  , json "an unknown extension, only used" Nothing [(["extensionsUsed"], toJSON' ["ACME_new_shapes"])]
  , json "lights and quantized points, demanded" Nothing [(["extensionsRequired"], toJSON' ["KHR_lights_punctual", "KHR_mesh_quantization", "KHR_materials_unlit"])]
  -- Too much of something.
  , json "300,000 objects that take a name of 4,000 bytes from one mesh" (Just TooManyObjects)
      [(["scene"], Null), (["scenes"], Null), (["nodes"], many 300000 (object ["mesh" .= (0 :: Int)])), (["meshes", "0", "name"], String longName)]
  , json "60,000 bones that are one node with a name of 4,000 bytes" Nothing
      [(["skins", "0"], object ["joints" .= (replicate 60000 2 :: [Int])]), (["nodes", "2", "name"], String longName)]
  , json "40,000 parts tied to a skin of 60,000 bones" Nothing
      [ (["skins", "0"], object ["joints" .= (2 : 3 : replicate 59998 2 :: [Int])])
      , (["meshes", "1", "primitives"], many 40000 (object ["indices" .= (3 :: Int), "attributes" .= object ["POSITION" .= (0 :: Int), "JOINTS_0" .= (4 :: Int), "WEIGHTS_0" .= (5 :: Int)]])) ]
  , json "20,000 objects" (Just TooManyObjects) [(["nodes"], many 20000 (object ["mesh" .= (0 :: Int)])), (["scenes", "0", "nodes"], Array (V.generate 20000 (Number . fromIntegral)))]
  -- Every object draws its parts by itself. So a file of 1 MB can ask for 469 million of them, though the points of the mesh are counted once.
  , json "10,000 objects show one mesh of 46,875 parts" (Just TooManyObjects) (objectsOf 10000 46875)
  , json "10,000 objects show one mesh of 11 parts" (Just TooManyObjects) (objectsOf 10000 11)
  , json "10,000 objects show one mesh of 10 parts" Nothing (objectsOf 10000 10)
  -- What hangs on bones has points of its own for each object.
  , json "100 objects on bones show one mesh of 40,000 points" (Just TooManyPoints)
      [ (["accessors", "0"], zeros "VEC3" 40000), (["meshes", "1", "primitives", "0"], object ["attributes" .= object ["POSITION" .= (0 :: Int), "JOINTS_0" .= (4 :: Int), "WEIGHTS_0" .= (5 :: Int)]])
      , (["nodes"], Array (V.fromList ([worn, worn, object ["name" .= ("mPelvis" :: Text), "children" .= [3 :: Int]], object ["name" .= ("mTorso" :: Text)]] ++ replicate 98 worn)))
      , (["scenes", "0", "nodes"], toJSON'' ([0, 1, 2] ++ [4 .. 101])) ]
  , json "one table of 4 billion points, no data" (Just TooManyPoints) [(["accessors", "0"], object ["componentType" .= (5126 :: Int), "count" .= (4000000000 :: Int), "type" .= ("VEC3" :: Text)])]
  , json "100,000 parts share one table" (Just TooManyPoints) [ (["accessors", "0"], zeros "VEC3" 100000), (["meshes", "0", "primitives"], many 100000 (object ["attributes" .= object ["POSITION" .= (0 :: Int)]])) ]
  , json "400,000 empty parts" (Just TooManyPoints) [(["meshes", "0", "primitives"], many 400000 (object []))]
  -- A skewing goes into the points, so each of these needs points of its own. Of a mirrored object only the mirror does, so those need them once.
  , json "5,000 copies of 3,000 points, each skewed in another way" (Just TooManyPoints)
      (copies 5000 (\i -> ["matrix" .= [1, 0, 0, 0, 0.5 + fromIntegral i / 10000, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1 :: Double]]))
  , json "5,000 mirrored copies of 3,000 points, each of another size" Nothing (copies 5000 (\i -> ["scale" .= [-1, 1, 1 + fromIntegral i / 1000 :: Double]]))
  , json "a strip of 5 million triangles" (Just TooManyTriangles) [(["accessors", "3", "count"], Number 5000002), (["meshes", "0", "primitives", "0", "mode"], Number 5)]
  -- As much as the limits allow, from a file of 9 MB: only the normals have data, a table without any is all zeros.
  , file "3 million points with everything" Nothing (glbFile False (changed (extraView 8997000 ++
      [ (["accessors", "7"], object ["bufferView" .= (8 :: Int), "componentType" .= (5120 :: Int), "normalized" .= True, "count" .= (2999000 :: Int), "type" .= ("VEC3" :: Text)])
      , (["accessors", "8"], zeros "VEC3" 2999000), (["accessors", "9"], zeros "VEC2" 2999000), (["accessors", "10"], zeros "VEC4" 2999000)
      , (["accessors", "11"], object ["componentType" .= (5121 :: Int), "count" .= (2999000 :: Int), "type" .= ("VEC4" :: Text)])
      , (["meshes", "1", "primitives", "0"], object ["mode" .= (5 :: Int), "attributes" .= object
          ([ "POSITION" .= (8 :: Int), "NORMAL" .= (7 :: Int), "TEXCOORD_0" .= (9 :: Int) ] ++ [ K.fromText (what <> set') .= i | set' <- ["0", "1", "2", "3"], (what, i) <- [("JOINTS_", 11 :: Int), ("WEIGHTS_", 10)] ])]) ])) (goodBin <> BS.replicate 8997000 1))
  -- As many parts as we read, each object counted with all of its own: slow for anything that looks at each part of each object, or at the parts of one mesh again
  -- and again. Before there was a limit for parts, 200 million of them were read.
  , json "5 objects that share 20,000 parts, as many parts as we read" Nothing (sharing 5 20000)
  , json "10 objects that share 10,001 parts, ten more than we read" (Just TooManyObjects) (sharing 10 10001)
  , json "10,000 objects that share 20,000 parts" (Just TooManyObjects) (sharing 10000 20000)
  -- Equal meshes become one. These all have the same points and each has another triangle, so none is equal to another.
  , file "10,000 meshes that differ in nothing but their triangle" Nothing (glbFile False (changed (extraView 30000 ++
      [ (["accessors"], Array (V.cons (zeros "VEC3" 290) (V.generate 10000 (\i -> object
          ["bufferView" .= (8 :: Int), "byteOffset" .= (3 * i), "componentType" .= (5121 :: Int), "count" .= (3 :: Int), "type" .= ("SCALAR" :: Text)]))))
      , (["meshes"], Array (V.generate 10000 (\i -> object ["primitives" .= [object ["attributes" .= object ["POSITION" .= (0 :: Int)], "indices" .= (1 + i)]]])))
      , (["nodes"], Array (V.generate 10000 (\i -> object ["mesh" .= i]))), (["scenes", "0", "nodes"], Array (V.generate 10000 (Number . fromIntegral))) ]))
      (goodBin <> BS.pack (concat [ [fromIntegral (i `rem` 251), fromIntegral (i `quot` 251), 0] | i <- [0 .. 9999 :: Int] ])))
  , json "10,000 materials on a texture with 50,000 extensions" Nothing
      [ (["textures"], Array (V.singleton (object ["extensions" .= object [ K.fromText (T.pack ('x' : show n)) .= object [] | n <- [1 .. 50000 :: Int] ]])))
      , (["materials"], many 10000 (object ["normalTexture" .= object ["index" .= (0 :: Int)]])) ]
  , json "10,000 materials, the most we read" Nothing [(["materials"], many 10000 (object []))]
  , json "10,001 materials" (Just FileTooBig) [(["materials"], many 10001 (object []))]
  , json "100,000 bones in two skins, the most we read" Nothing [(["skins", "0"], object ["joints" .= (2 : 3 : replicate 49998 2 :: [Int])]), (["skins", "1"], object ["joints" .= (replicate 50000 2 :: [Int])])]
  , json "100,001 bones in two skins" (Just FileTooBig) [(["skins", "0"], object ["joints" .= (2 : 3 : replicate 49999 2 :: [Int])]), (["skins", "1"], object ["joints" .= (replicate 50000 2 :: [Int])])]
  , json "2,000 pictures" (Just TooManyPictures) [(["images"], many 2000 (object ["bufferView" .= (7 :: Int)]))]
  , json "300 parents above each other" (Just TreeTooDeep) [(["nodes"], Array (V.generate 300 (\i -> object ["children" .= [i + 1 | i < 299]]))), (["scenes", "0", "nodes"], toJSON'' [0])]
  -- Numbers that are no index, and tables that leave their view.
  , json "count = 1e1000000000" (Just DamagedPart) [(["accessors", "0", "count"], Number (read "1e1000000000"))]
  , json "index 1e-1000000000" (Just DamagedPart) [(["meshes", "0", "primitives", "0", "indices"], Number (read "1e-1000000000"))]
  , json "index -1" (Just DamagedPart) [(["meshes", "0", "primitives", "0", "indices"], Number (-1))]
  , json "index 1.5" (Just DamagedPart) [(["meshes", "0", "primitives", "0", "attributes", "POSITION"], Number 1.5)]
  , json "an index that is text" (Just DamagedPart) [(["meshes", "0", "primitives", "0", "attributes", "POSITION"], "0")]
  , json "a table that is not there" (Just DamagedPart) [(["meshes", "0", "primitives", "0", "attributes", "POSITION"], Number 99)]
  , json "no points" (Just DamagedPart) [(["meshes", "0", "primitives", "0", "attributes"], object [])]
  , json "mode 9" (Just DamagedPart) [(["meshes", "0", "primitives", "0", "mode"], Number 9)]
  , json "points of two numbers" (Just DamagedPart) [(["accessors", "0", "type"], "VEC2")]
  , json "component type 5124" (Just DamagedPart) [(["accessors", "0", "componentType"], Number 5124)]
  , json "triangles of kommas" (Just DamagedPart) [(["accessors", "3", "componentType"], Number 5126), (["accessors", "3", "count"], Number 3)]
  , json "a table one row too long" (Just DamagedPart) [(["accessors", "0", "count"], Number 5)]
  , json "a table that starts too late" (Just DamagedPart) [(["accessors", "0", "byteOffset"], Number 1)]
  , json "offset 4294967295" (Just DamagedPart) [(["accessors", "0", "byteOffset"], Number 4294967295)]
  , json "a view beyond the buffer" (Just DamagedPart) [(["bufferViews", "0", "byteLength"], Number 100000)]
  , json "a view of another buffer" (Just DamagedPart) [(["bufferViews", "0", "buffer"], Number 3)]
  , (json "a buffer shorter than it was" Nothing [(["buffers", "0", "byteLength"], Number 40)]) { caseKinds = everything }
  , json "stride 4 for rows of 12 bytes" (Just DamagedPart) [(["bufferViews", "0", "byteStride"], Number 4)]
  , json "stride 1000" (Just DamagedPart) [(["bufferViews", "0", "byteStride"], Number 1000), (["accessors", "0", "count"], Number 1)]
  , json "row 0 from a sparse table" Nothing [(["accessors", "0", "sparse"], sparse 1 5121 4)]                       -- view 4 starts with 0,
  , json "a sparse row that is not there" (Just DamagedPart) [(["accessors", "0", "sparse"], sparse 1 5121 7)]     -- view 7 with 137
  , json "more sparse rows than rows" (Just DamagedPart) [(["accessors", "0", "sparse"], sparse 5 5121 4)]
  , file "40,000 parts that name one table with 60,000 sparse rows" (Just DamagedDetail) (glbFile False (changed
      (extraView 180000 ++
      [ (["accessors", "7"], object [ "componentType" .= (5121 :: Int), "count" .= (4000000000 :: Int), "type" .= ("VEC3" :: Text), "sparse" .= object
          [ "count" .= (60000 :: Int), "indices" .= object ["bufferView" .= (8 :: Int), "componentType" .= (5121 :: Int)], "values" .= object ["bufferView" .= (8 :: Int)] ] ])
      , (["meshes", "0", "primitives"], many 40000 (object ["indices" .= (3 :: Int), "attributes" .= object ["POSITION" .= (0 :: Int), "NORMAL" .= (7 :: Int)]])) ])) (goodBin <> BS.replicate 180000 0))
  , bin "a triangle uses point 65535" (Just BadTriangles) (startOf 3) "\xFF\xFF"
  , bin "a triangle uses the point behind the last" (Just BadTriangles) (startOf 3) "\4\0"
  , bin "a position that is no number" (Just BadPositions) (startOf 0) (floats [0 / 0])
  , bin "a position that is infinite" (Just BadPositions) (startOf 0 + 4) (floats [1 / 0])
  , bin "a normal that is no number" (Just NormalsMended) (startOf 1) (floats [0 / 0])
  , bin "a normal without a direction" (Just NormalsMended) (startOf 1) (floats [0, 0, 0])
  , json "normals for three of four points" (Just DamagedDetail) [(["accessors", "1", "count"], Number 3)]
  , bin "a UV that is no number" Nothing (startOf 2) (floats [0 / 0, 1 / 0])
  , json "UVs for three of four points" (Just DamagedDetail) [(["accessors", "2", "count"], Number 3)]
  -- Objects and their places.
  , json "a node that is its own child" (Just DamagedTree) [(["nodes", "3", "children"], toJSON'' [3])]
  , json "two nodes that are each other's child" (Just DamagedTree) [(["nodes", "3", "children"], toJSON'' [2])]
  , json "a node with two parents" (Just DamagedTree) [(["nodes", "0", "children"], toJSON'' [3])]
  , json "a child that is not there" (Just DamagedTree) [(["nodes", "3", "children"], toJSON'' [77])]
  , json "300,000 children that are not there" (Just DamagedTree) [(["nodes", "3", "children"], many 300000 (Number 77))]
  , json "a circle without a root" (Just DamagedTree) [(["scene"], Null), (["nodes"], Array (V.fromList [object ["children" .= [1 :: Int]], object ["children" .= [0 :: Int]]]))]
  , json "copies of an object, written the short way" (Just CopiesMissing) [(["nodes", "0", "extensions", "EXT_mesh_gpu_instancing", "attributes", "TRANSLATION"], Number 0)]
  , json "a mesh that is not there" (Just DamagedPart) [(["nodes", "0", "mesh"], Number 5)]
  , json "a mesh that is text" (Just DamagedPart) [(["meshes", "0"], "mesh")]
  , json "a place of 1e999" (Just BadPlacement) [(["nodes", "0", "translation"], Array (V.fromList [Number (read "1e999"), Number 0, Number 0]))]
  , json "a matrix of 15 numbers" (Just BadPlacement) [(["nodes", "0", "matrix"], many 15 (Number 1))]
  , json "scale 1e200 on a child of scale 1e200" (Just BadPlacement) [(["nodes", "2", "scale"], many 3 (Number (read "1e200"))), (["nodes", "3", "scale"], many 3 (Number (read "1e200")))]
  , json "a skeleton of scale 1e200" (Just BadPlacement) [(["nodes", "2", "scale"], many 3 (Number (read "1e200")))]
  , json "scale 0" (Just FlatScale) [(["nodes", "0", "scale"], Array (V.fromList [Number 1, Number 0, Number 1]))]
  , json "a matrix whose axes lie in one plane" (Just FlatScale) [(["nodes", "0", "matrix"], Array (V.fromList (map Number [1, 0, 0, 0, 0, 1, 0, 0, 1, 1, 0, 0, 0, 0, 0, 1])))]
  -- Bones and pictures.
  , bin "a bone that the skin does not have" (Just DamagedBones) (startOf 4) "\9"
  , json "a skin that is not there" (Just DamagedBones) [(["nodes", "1", "skin"], Number 9)]
  , json "a skin without bones" (Just DamagedBones) [(["skins", "0", "joints"], toJSON'' [])]
  , json "a skin of 70,000 bones" (Just DamagedBones) [(["skins", "0"], object ["joints" .= (2 : 3 : replicate 69998 2 :: [Int])])]
  , json "a skeleton that the scene does not hold" (Just DamagedBones) [(["scenes", "0", "nodes"], toJSON'' [0, 1])]
  , json "a bone that is no node" (Just DamagedBones) [(["skins", "0", "joints", "1"], Number 99)]
  , json "weights without bones" (Just DamagedBones) [(["meshes", "1", "primitives", "0", "attributes", "JOINTS_0"], Null)]
  , json "fewer inverse binds than bones" (Just DamagedBones) [(["accessors", "6", "count"], Number 1)]
  , bin "an inverse bind that is no number" (Just DamagedBones) (startOf 6) (floats [0 / 0])
  , bin "weights that are no numbers" Nothing (startOf 5) (floats [0 / 0, 1 / 0, -1, 0])
  , json "a picture that is not there" (Just PictureMissing) [(["images", "0", "bufferView"], Number 99)]
  , json "a picture beside a .glb" (Just PictureMissing) [(["images", "0"], object ["uri" .= ("wood.png" :: Text)])]
  , bin "a picture of 2 billion pixels a side" Nothing (startOf 7) (pngOf 0x7FFFFFFF 0x7FFFFFFF)
  , file "999 pictures that share 10,000 filler bytes" Nothing
      (glbFile False (changed ((["images"], many 999 (object ["bufferView" .= (8 :: Int)])) : extraView 10002)) (goodBin <> "\xFF\xD8" <> BS.replicate 10000 0xFF))
  , text' "a picture made of 0xFF bytes" Nothing (const Nothing) [(["images", "0"], object ["uri" .= dataUri ("\xFF\xD8" <> BS.replicate 3000000 0xFF)])]
  -- .gltf with files beside it.
  , text' "data written into the text" Nothing (const Nothing) []
  , text' "data written into the text, without the = at its end" Nothing (const Nothing) [(["buffers", "0", "uri"], String (T.dropWhileEnd (== '=') (dataUri (goodBin <> "\0"))))]
  , (text' "data written into the text, one letter too long" Nothing (const Nothing) [(["buffers", "0", "uri"], String (dataUri goodBin <> "A"))]) { caseKinds = everything }
  , (text' "damaged data written into the text" Nothing (const Nothing) [(["buffers", "0", "uri"], "data:application/octet-stream;base64,AAAA*AAA")]) { caseKinds = everything }
  , text' "a data file that is missing" (Just DataFileMissing) (const Nothing) [(["buffers", "0", "uri"], "model.bin")]
  , text' "a data file in the folder above" (Just DataFileRefused) (const (Just goodBin)) [(["buffers", "0", "uri"], "..%2fmodel.bin")]
  , text' "a data file on another computer" (Just DataFileRefused) (const (Just goodBin)) [(["buffers", "0", "uri"], "\\\\host\\share\\model.bin")]
  , text' "a data file with a name of 20 million letters" (Just DataFileRefused) (const Nothing) [(["buffers", "0", "uri"], String (T.replicate 20000000 "a"))]
  , Case "a byte order mark and an empty line in front" [] ("\xEF\xBB\xBF\r\n" <> BL.toStrict (A.encode (changed [(["buffers", "0", "uri"], "model.bin")]))) (pure . readGltf defaultLimits (const (Just goodBin)))
  , text' "a data file beside it" Nothing (\n -> if n == "model.bin" then Just goodBin else Nothing) [(["buffers", "0", "uri"], "model.bin")]
  , text' "a picture in a folder beside it" Nothing (\n -> if n == "textures/my%20wood.png" then Just (pngOf 8 4) else Nothing) [(["images", "0"], object ["uri" .= ("textures/my%20wood.png" :: Text)])]
  , Case "a file that does not exist" [FileNotOpened] "" (const (readModelFile "no-such-folder/no-such-file.glb"))
  , Case "a folder" [FileNotOpened] "" (const (readModelFile "."))
  ] ++
  -- There is a good picture for each of these names, but none of them is asked for.
  [ text' ("a picture at " ++ T.unpack place) (Just PictureMissing) (const (Just (pngOf 8 4))) [(["images", "0"], object ["uri" .= place])]
  | place <- [ "../wood.png", "textures/../../wood.png", "textures/..%2f..%2fwood.png", "textures/%252e%252e/wood.png", "/wood.png", "textures//wood.png"
             , "//host/share/wood.png", "C:/wood.png", "textures\\wood.png", "textures/NUL.png", "textures/", "file:///C:/wood.png" ] ]
  where
    everything = [DamagedPart, DamagedBones, PictureMissing]     -- all of them lie in the one buffer
    -- So many more bytes behind the good ones, as view 8.
    extraView n = [ (["bufferViews", "8"], object ["buffer" .= (0 :: Int), "byteOffset" .= sum goodSizes, "byteLength" .= (n :: Int)])
                  , (["buffers", "0", "byteLength"], Number (fromIntegral (sum goodSizes + n))) ]
    -- The good model with as many more values as it takes to have this many brackets and commas.
    crowd start one end wanted =
      let text  = BL.toStrict (A.encode goodJson)
          items = BS.length . BS.filter (`BS.elem` "[{,")
          more  = (wanted - items text - items start) `quot` items one
      in BS.dropEnd 1 text <> start <> BS.concat (replicate more one) <> end
    kindsOf = maybe [] (: [])
    le n  = bytesOf (BB.word32LE (fromIntegral (n :: Int)))
    good  = glbFile False goodJson goodBin
    longName = T.replicate 1000 "\x1F600"
    file name kind bytes   = Case name (kindsOf kind) bytes (pure . readGlb defaultLimits)
    raw name kind bytes    = file name kind (glbRaw False bytes "")
    limited name kind less = Case name (kindsOf kind) good (pure . readGlb (less defaultLimits))
    json name kind changes = file name kind (glbFile False (changed changes) goodBin)
    bin name kind from new = file name kind (glbFile False goodJson (BS.take from goodBin <> new <> BS.drop (from + BS.length new) goodBin))
    text' name kind beside changes = Case name (kindsOf kind) (BL.toStrict (A.encode (changed ((["buffers", "0", "uri"], String (dataUri goodBin)) : changes)))) (pure . readGltf defaultLimits beside)
    dataUri b = TE.decodeUtf8 ("data:application/octet-stream;base64," <> B64.encode b)
    changed   = foldl' (\v (path, new) -> set path new v) goodJson
    many n v  = Array (V.replicate n v)
    toJSON' xs  = Array (V.fromList (map String xs))
    toJSON'' xs = Array (V.fromList (map (Number . fromIntegral) (xs :: [Int])))
    zeros shape n = object ["componentType" .= (5126 :: Int), "count" .= (n :: Int), "type" .= (shape :: Text)]
    worn = object ["mesh" .= (1 :: Int), "skin" .= (0 :: Int)]
    -- So many objects that show one mesh of so many parts, each of them one triangle.
    objectsOf n parts = [ (["accessors", "0"], zeros "VEC3" 3), (["meshes", "0", "primitives"], many parts (object ["attributes" .= object ["POSITION" .= (0 :: Int)]]))
                        , (["nodes"], many n (object ["mesh" .= (0 :: Int)])), (["scenes", "0", "nodes"], toJSON'' [0 .. n - 1]) ]
    -- The same with the points and the triangles of the good file.
    sharing n parts = [ (["meshes", "0", "primitives"], many parts (object ["indices" .= (3 :: Int), "attributes" .= object ["POSITION" .= (0 :: Int)]]))
                      , (["nodes"], many n (object ["mesh" .= (0 :: Int)])), (["scenes", "0", "nodes"], toJSON'' [0 .. n - 1]) ]
    -- So many objects that show one mesh of 3,000 points, each placed in its own way.
    copies n way  = [ (["accessors", "0"], zeros "VEC3" 3000), (["meshes", "0", "primitives", "0"], object ["attributes" .= object ["POSITION" .= (0 :: Int)]])
                    , (["nodes"], Array (V.generate n (\i -> object (("mesh" .= (0 :: Int)) : way i)))), (["scenes", "0", "nodes"], Array (V.generate n (Number . fromIntegral))) ]
    sparse n cell view = object ["count" .= (n :: Int), "indices" .= object ["bufferView" .= (view :: Int), "componentType" .= (cell :: Int)], "values" .= object ["bufferView" .= (0 :: Int)]]

-- | As many values as the limits allow, each with a name and all in one object: of all texts the one that takes the most
-- memory.
largestText :: Case
largestText = Case "a million names in one object" [] (glbRaw False
  (BS.dropEnd 1 text <> ",\"extras\":{" <> BS.intercalate "," [ "\"k" <> BC.pack (show k) <> "\":0" | k <- [1 .. 1000000 - used] ] <> "}}") goodBin) (pure . readGlb defaultLimits)
  where
    text = BL.toStrict (A.encode goodJson)
    used = BS.length (BS.filter (`BS.elem` "[{,") text) + 1

-- | What the checks have to say about small models that each have one thing wrong. The good model is a flat square, so
-- "no thickness" is always among them.
checked :: [(String, [Kind], [Finding])]
checked =
  [ small "the good model" [NoThickness] []
  , small "nothing in the scene" [NoTriangles, EmptyMaterial] [(["scenes", "0", "nodes"], Array V.empty)]
  , small "a material that nothing uses" [NoThickness, EmptyMaterial] [(["materials", "1"], object ["name" .= ("Never used" :: Text)])]
  , small "a strange picture that no material shows" [NoThickness] [(["images", "1"], object ["name" .= ("spare" :: Text), "bufferView" .= (3 :: Int)])]
  , small "a name of 70 letters" [NoThickness, LongNames] [(["nodes", "0", "name"], String (T.replicate 70 "n"))]
  , small "a name of 40 letters that take 80 bytes" [NoThickness, LongNames] [(["nodes", "0", "name"], String (T.replicate 40 "\252"))]
  , small "a name of 63 letters" [NoThickness] [(["nodes", "0", "name"], String (T.replicate 63 "n"))]
  , small "no UV map under a picture" [NoUvMap, NoThickness] [(["meshes", "0", "primitives", "0", "attributes", "TEXCOORD_0"], Null)]
  , small "a point that no triangle uses" [NoThickness, LoosePoints] [(["accessors", "3", "count"], Number 3)]
  , small "a picture that is scaled" [MovedPicture, NoThickness] [(mapping, object ["scale" .= [3, 3 :: Int], "offset" .= [0, -2 :: Int]])]
  , small "a picture that is turned" [MovedPicture, NoThickness] [(mapping, object ["rotation" .= (0.5 :: Double)])]
  , small "a picture that is moved by half its width" [MovedPicture, NoThickness] [(mapping, object ["offset" .= [0.5, 0 :: Double]])]
  , small "a picture that is moved by whole pictures" [NoThickness] [(mapping, object ["offset" .= [1, -2 :: Int], "scale" .= [1, 1 :: Int], "rotation" .= (0 :: Int)])]
  , small "a mapping that does nothing" [NoThickness] [(mapping, object [])]
  , small "a scaled picture on a material that nothing uses" [NoThickness, EmptyMaterial] [(["materials", "1"], object
      ["name" .= ("Spare" :: Text), "emissiveTexture" .= object ["index" .= (0 :: Int), "extensions" .= object ["KHR_texture_transform" .= object ["scale" .= [2, 2 :: Int]]]]])]
  , small "pictures on two UV maps" [SeveralUvMaps, NoThickness, OnlyColour, NotUsed]
      [ (["accessors", "7"], object ["componentType" .= (5126 :: Int), "count" .= (4 :: Int), "type" .= ("VEC2" :: Text)]), (["meshes", "0", "primitives", "0", "attributes", "TEXCOORD_1"], Number 7)
      , (["materials", "0", "normalTexture"], object ["index" .= (0 :: Int), "texCoord" .= (1 :: Int)]) ]
  , small "a shape key that is turned on" [ShapeKeysOn, NoThickness, NotUsed] (shapeKeys ++ [(["meshes", "0", "weights"], Array (V.fromList [Number 0, Number 0.5]))])
  , small "shape keys that are off" [NoThickness, NotUsed] (shapeKeys ++ [(["meshes", "0", "weights"], Array (V.fromList [Number 0, Number 0]))])
  , small "a shape key that the object turns off again" [NoThickness, NotUsed]
      (shapeKeys ++ [(["meshes", "0", "weights"], Array (V.fromList [Number 0, Number 0.5])), (["nodes", "0", "weights"], Array (V.fromList [Number 0, Number 0]))])
  -- The second one says nothing about metal, and then a glTF material is all metal.
  , small "two materials that share a table of points" [NoThickness, OnlyColour]
      [ (["accessors", "7"], object ["bufferView" .= (3 :: Int), "componentType" .= (5123 :: Int), "count" .= (3 :: Int), "type" .= ("SCALAR" :: Text)])
      , (["accessors", "8"], object ["bufferView" .= (3 :: Int), "byteOffset" .= (6 :: Int), "componentType" .= (5123 :: Int), "count" .= (3 :: Int), "type" .= ("SCALAR" :: Text)])
      , (["materials", "1"], object ["name" .= ("Other" :: Text)]), (["meshes", "0", "primitives", "0", "indices"], Number 7)
      , (["meshes", "0", "primitives", "1"], object ["material" .= (1 :: Int), "indices" .= (8 :: Int), "attributes" .= object ["POSITION" .= (0 :: Int), "NORMAL" .= (1 :: Int), "TEXCOORD_0" .= (2 :: Int)]]) ]
  , small "a bone nobody knows" [UnknownBones, NoThickness] [(["nodes", "3", "name"], "Tentacle.003")]
  , small "a bone nobody knows, and nothing follows it" [NoThickness]
      [ (["nodes", "4"], object ["name" .= ("IK-helper" :: Text)]), (["nodes", "3", "children"], Array (V.singleton (Number 4)))
      , (["skins", "0", "joints", "2"], Number 4), (["accessors", "6"], Null), (["skins", "0", "inverseBindMatrices"], Null) ]
  , small "70 m long" [TooLarge, NoThickness] [(["nodes", "0", "scale"], Array (V.fromList (map Number [70, 1, 1])))]
  , small "64 m long, but for the rounding" [NoThickness] [(["nodes", "0", "scale"], Array (V.fromList (map Number [64.0000005, 1, 1])))]
  -- An object is as long as its own side. Turned like this, the square reaches 85 m from corner to corner.
  , small "a mirrored square of 60 m that is turned by 45 degrees" [NoThickness]
      [(["nodes", "0", "scale"], Array (V.fromList (map Number [-60, 60, 1]))), (["nodes", "0", "rotation"], Array (V.fromList (map Number [0, 0, 0.38268343, 0.92387953])))]
  , small "3 mm long" [TooSmall, NoThickness] [(["nodes", "0", "scale"], Array (V.replicate 3 (Number 0.003)))]
  , binary "a WebP picture" [PictureFormat, NoThickness] (startOf 7) "RIFF\1\0\0\0WEBPVP8 "
  , binary "a picture of 4096 x 16" [NoThickness, PictureTooLarge] (startOf 7) (pngOf 4096 16)
  , binary "a picture of 16384 x 16" [PictureFormat, NoThickness] (startOf 7) (pngOf 16384 16)
  , ("70,002 points in one material", [MaterialTooHeavy], checkScene (scattered 70002))
  , ("40,002 points twice, two parts with one material", [], checkScene (more meshParts (scattered 40002)))
  , ("a flat thing with a front and a back", [], fromAs (more (map turned . meshParts)) (glbFile False goodJson goodBin))
  , ("70,000 points that no triangle uses", [LoosePoints], checkScene (withLoose 70000))
  , ("100 bones of the body and 15 others", [UnknownBones], checkScene (let s = boned 115 in s { sceneSkins = V.map (\k -> k { skinJoints = V.imap (\i n -> if i < 100 then n else "Helper " <> T.pack (show i)) (skinJoints k) }) (sceneSkins s) }))
  , ("111 bones on one object", [TooManyBones], checkScene (boned 111)), ("110 bones on one object", [], checkScene (boned 110))
  , ("a skeleton as tall as the body", [], checkScene (standing 1 1.607)), ("a back that is 6 cm longer", [], checkScene (standing 1 1.667))
  , ("a back that is 10 cm longer", [OtherSkeleton], checkScene (standing 1 1.707))
  , ("a skeleton 100 times too large", [SkeletonSize], checkScene (standing 100 1.607)), ("a skeleton 100 times too small", [SkeletonSize], checkScene (standing 0.01 1.607))
  , ("a physics shape may be flat and without UVs", [], checkScene (withShape (<> "_PHYS")))
  , ("a physics shape without its object", [LevelAlone, NoThickness, NoUvMap], checkScene (withShape (const "Soffa_PHYS")))
  , ("50,001 triangles", [ObjectHeavy], checkScene (heavy 50001)), ("50,000 triangles", [], checkScene (heavy 50000))
  , ("257 objects", [ManyObjects], checkScene (crowdOf 257 [""])), ("256 objects, each with a lower level and a physics shape", [], checkScene (crowdOf 256 ["", "_LOD0", "_PHYS"]))
  , ("257 objects, and one of them has no triangles", [], checkScene (let s = crowdOf 257 [""] in s { sceneObjects = V.imap (\i o -> if i == 0 then o { objectMeshId = 1 } else o) (sceneObjects s) })) ]
  where
    shapeKeys = [(["meshes", "0", "primitives", "0", "targets"], Array (V.replicate 2 (object [])))]
    mapping = ["materials", "0", "pbrMetallicRoughness", "baseColorTexture", "extensions", "KHR_texture_transform"]
    small name kinds changes  = (name, kinds, from (glbFile False (foldl' (\v (path, new) -> set path new v) goodJson changes) goodBin))
    binary name kinds place new = (name, kinds, from (glbFile False goodJson (BS.take place goodBin <> new <> BS.drop (place + BS.length new) goodBin)))
    from         = fromAs id
    fromAs f bytes = either (: []) (\(s, notes) -> notes ++ checkScene (f s)) (readGlb defaultLimits bytes)
    more parts s = s { sceneMeshes = V.map (\m -> m { meshParts = meshParts m ++ parts m }) (sceneMeshes s) }
    turned p     = p { partIndices = VS.generate (VS.length (partIndices p)) (\i -> partIndices p VS.! (i - i `rem` 3 + (3 - i `rem` 3) `rem` 3)) }

-- | A pyramid, and this many more points that belong to nothing.
withLoose :: Int -> Scene
withLoose n = s { sceneMeshes = V.map (\m -> m { meshParts = map more (meshParts m) }) (sceneMeshes s) }
  where
    s = boned 20
    more p = p { partPositions = partPositions p <> VS.replicate (3 * n) 0, partUvs = partUvs p <> VS.replicate (2 * n) 0
               , partJoints = partJoints p <> VS.replicate (4 * n) 0, partWeights = partWeights p <> VS.replicate (4 * n) 0.25 }

-- | So many points in one material, three for each triangle.
scattered :: Int -> Scene
scattered n = s { sceneMeshes = V.map (\m -> m { meshParts = map more (meshParts m) }) (sceneMeshes s) }
  where
    s = boned 20
    more p = p { partPositions = VS.generate (3 * n) at', partUvs = VS.replicate (2 * n) 0, partIndices = VS.generate (n - n `rem` 3) fromIntegral
               , partJoints = VS.generate (4 * n) (\i -> fromIntegral (i `rem` 4)), partWeights = VS.replicate (4 * n) 0.25 }
    -- Small slanted triangles in rows of a hundred, 10 cm apart.
    at' i = let (k, axis) = i `quotRem` 3
                (t, corner) = k `quotRem` 3
            in 0.1 * (case axis of
                 0 -> fromIntegral (t `rem` 100) + (if corner == 1 then 1 else 0)
                 1 -> fromIntegral (t `quot` 100) + (if corner == 2 then 1 else 0)
                 _ -> if corner == 2 then 1 else 0)

-- | A pyramid with this many triangles, most of them on top of each other.
heavy :: Int -> Scene
heavy n = s { sceneMeshes = V.map (\m -> m { meshParts = [ p { partIndices = VS.concat (partIndices p : replicate (n - triangleCount p) (VS.take 3 (partIndices p))) } | p <- meshParts m ] }) (sceneMeshes s) }
  where s = boned 20

-- | So many pyramids, each once with every one of these endings.
crowdOf :: Int -> [Text] -> Scene
crowdOf n endings = s { sceneObjects = V.concatMap (\o -> V.fromList [ o { objectName = "Pyramid " <> T.pack (show k) <> ending } | k <- [1 .. n], ending <- endings ]) (sceneObjects s) }
  where s = boned 3

-- | A pyramid tied to this many bones, all of them real.
boned :: Int -> Scene
boned n = Scene
  { sceneObjects = V.singleton (either (const (error "no object")) (\(s, _) -> (V.last (sceneObjects s)) { objectMeshId = 0 }) (readGlb defaultLimits (glbFile False goodJson goodBin)))
  , sceneMeshes = V.singleton (Mesh "m" [part]), sceneMaterials = V.empty, sceneImages = V.empty
  , sceneSkins = V.singleton (Skin (V.fromList names) (V.replicate n identity) (V.replicate n identity)), sceneUnused = Unused 0 0 0 0 0 0 0 }
  where
    -- Only bones, no attachment points: all of them stand in one place here, and then nothing is said about the size of the skeleton.
    names = take n (filter ("m" `T.isPrefixOf`) (S.toList knownBones))
    k     = 4 * ((n + 3) `quot` 4)
    points = [ [cos a, sin a, 0] | i <- [0 .. k - 2], let a = 2 * pi * fromIntegral i / fromIntegral (k - 1) ] ++ [[0, 0, 1]] :: [[Float]]
    part = Part { partMaterial = -1, partPositions = VS.fromList (concat points), partNormals = VS.empty, partUvs = VS.replicate (2 * k) 0
                , partJoints = VS.fromList [ fromIntegral ((4 * i + c) `rem` n) | i <- [0 .. k - 1], c <- [0 .. 3] ], partWeights = VS.replicate (4 * k) 0.25
                , partIndices = VS.fromList (concat [ [fromIntegral i, fromIntegral ((i + 1) `rem` (k - 1)), fromIntegral k - 1] | i <- [0 .. k - 2] ])
                , partUnweighted = 0, partOverweight = 0 }

-- | A pyramid and a flat triangle without UVs, which gets its name from that of the pyramid.
withShape :: (Text -> Text) -> Scene
withShape named = s { sceneObjects = objects <> V.map (\o -> o { objectName = named (objectName o), objectMeshId = 1, objectSkin = -1 }) objects, sceneMeshes = V.snoc (sceneMeshes s) (Mesh "flat" [flat]) }
  where
    s       = boned 3
    objects = sceneObjects s
    flat    = Part { partMaterial = -1, partPositions = VS.fromList [0, 0, 0, 1, 0, 0, 0, 1, 0], partNormals = VS.empty, partUvs = VS.empty
                   , partJoints = VS.empty, partWeights = VS.empty, partIndices = VS.fromList [0, 1, 2], partUnweighted = 0, partOverweight = 0 }

-- | A pyramid tied to the pelvis, the neck and the head, in a file where everything is so many times as large. In the body the neck is
-- 1.607 m above the ground.
standing :: Double -> Double -> Scene
standing times neck = s { sceneSkins = V.singleton (Skin (V.fromList ["mPelvis", "mNeck", "mHead"]) (V.fromList (map (place . negate) heights)) (V.fromList (map place heights))) }
  where
    s       = boned 3
    heights = [1.067, neck, neck + 0.076]
    place h = translation (Vec3 0 0 (times * h))

checkedProblems :: [String]
checkedProblems =
  [ name ++ ": says " ++ show (map findingKind fs) ++ " instead of " ++ show kinds | (name, kinds, fs) <- checked, map findingKind fs /= kinds ]
  ++ concat [ map ((name ++ ": ") ++) (badAdvice fs) | (name, _, fs) <- checked ]
  ++ [ "the bones are not the 159 of the skeleton" | not (all (`S.member` knownBones) ["mPelvis", "mHead", "mFaceTongueTip", "mHindLimb4Right", "BELLY", "R_FOOT", "Chest"])
                                                     || any (`S.member` knownBones) ["Bone", "Bone.001", "neutral_bone", ""] || S.size knownBones < 159 ]

-- | Single facts that the random scenes do not touch.
facts :: [(String, Bool)]
facts =
  [ ("a PNG says its size", pictureHeader (pngOf 640 480) == ("image/png", 640, 480))
  , ("a JPEG says its size, behind other markers", pictureHeader ("\xFF\xD8\xFF\xE0\0\6JFIF\xFF\xFF\xFE\0\4no\xFF\xC2\0\x11\8\0\xC8\1\x2C\3" <> BS.replicate 20 0) == ("image/jpeg", 300, 200))
  , ("half a PNG has no size", pictureHeader (BS.take 20 (pngOf 640 480)) == ("image/png", 0, 0))
  , ("the picture keeps its name, kind, size and bytes", [ (imageName i, imageMime i, imageWidth i, imageHeight i, imageBytes i) | i <- pictures [] ] == [("picture", "image/png", 64, 32, pngOf 64 32)])
  , ("UVs come from map 0", uvs [] == [0, 1, 1, 1, 1, 0, 0, 0])
  , ("UVs come from the map the picture names", uvs (second 1) == [0, 1, 0, 1, 0, 1, 0, 1])
  , ("a mapping can name another UV map", uvs ((["materials", "0", "pbrMetallicRoughness", "baseColorTexture", "extensions", "KHR_texture_transform", "texCoord"], Number 1) : second 0) == [0, 1, 0, 1, 0, 1, 0, 1])
  , ("UVs come from map 0 when the named one is not there", uvs (second 5) == [0, 1, 1, 1, 1, 0, 0, 0])
  -- The square lies in the plane that looks along -Y with us. Its first point belongs to both triangles.
  , ("a normal without a direction is worked out, the others stay", normals (floats [0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 1]) [] `near` [0, -1, 0, 1, 0, 0, 0, 0, 1, 0, -1, 0])
  , ("the same on a mirrored object", normals (floats (replicate 12 0)) [(["nodes", "0", "scale"], Array (V.fromList [Number (-1), Number 1, Number 1]))] `near` concat (replicate 4 [0, -1, 0]))
  , ("a large triangle counts more than a small one",
      take 3 (partNormalsOf (patched 0 (floats ([0, 0, 0, 2, 0, 0, 0, 1, 0, 0, 0, 1] ++ [0, 0, 0] ++ concat (replicate 3 [0, 0, 1])))) []) `near` [1 / sqrt 5, -2 / sqrt 5, 0])
  , ("a normal points up where the triangles say nothing", partNormalsOf (patched 0 (BS.replicate 96 0)) [] `near` concat (replicate 4 [0, 0, 1]))
  , ("everything a material says", take 1 (maybe [] (V.toList . sceneMaterials) (model everything)) ==
      [ Material { materialName = "Glass", materialColour = (0.5, 0.25, 1, 0), materialMetallic = 0.5, materialRoughness = 0.25, materialEmissive = Vec3 1 0 0.5, materialAlpha = Mask 0.3
                 , materialTwoSided = True, materialColourMap = 0, materialNormalMap = 0, materialRoughMap = -1, materialGlowMap = 0 } ])
  , ("one quiet line for what is not used", [ findingText f | Just s <- [model unusedStuff], f <- checkScene s, findingKind f == NotUsed ]
      == ["Not used by Second Life: 2 animations, 3 shape keys, 1 camera, 1 light, 1 set of vertex colours, 1 extra UV map, 1 group of loose lines or points."])
  , ("what stands in for levels that are missing", [ [ findingText f | f <- checkScene (withLevels 33 endings), findingKind f == NoLowerLevels ] | endings <- [[], ["_PHYS"], ["_LOD2", "_LOD1"], ["_LOD0"]] ]
      == [ [noLevels], [noLevels], ["1 object has no lowest level of detail. From far away Second Life then shows the next better one, and that raises the land impact."], [] ])
  , ("32 triangles need no lower levels, and what people wear has no land impact", null [ () | s <- [withLevels 32 [], heavy 33], f <- checkScene s, findingKind f == NoLowerLevels ])
  , ("one quiet line for what stays behind", [ (findingText f, findingWhere f) | Just s <- [model everything], f <- checkScene s, findingKind f == OnlyColour ]
      == [("Only the base colour of a material and its picture go up with a model. 1 material has more than that, and it stays behind: a normal map, emission, metal.", ["Glass"])])
  , ("a .gltf that is too long is told to become a .glb first of all, a .glb is not",
      map (map ("glTF Binary (.glb)" `T.isInfixOf`)) [ either findingFix (const []) (readGltf defaultLimits { maxGltfText = 100 } (const Nothing) (BL.toStrict (A.encode goodJson)))
                                                     , either findingFix (const []) (readGlb defaultLimits { maxGlbText = 100 } (glbFile False goodJson goodBin)) ] == [[True, False, False], [False, False]])
  , ("lengths as people say them", map metres [100.4, 64.05, 2.5, 1, 0.12, 0.0098, 0.004, 0.00001, 0 / 0] == ["100 m", "64.05 m", "2.5 m", "1 m", "12 cm", "9.8 mm", "4 mm", "less than 0.1 mm", "more than a million kilometres"])
  , ("a little more than the most is said to be more", map findingText [tooBig [] (512 * 1048576 + 1) (512 * 1048576), tooMany TooManyObjects 10001 10000 "objects", tooMany TooManyObjects 20000 10000 "objects"] ==
      [ "This model takes more than 512 MB on disk. The most we can open is 512 MB.", "This file has more than 10 thousand objects. The most we can open is 10 thousand."
      , "This file has 20 thousand objects. The most we can open is 10 thousand." ])
  , ("what is said about too many points, points without a bone, and nothing at all",
      [ [ w `T.isInfixOf` T.concat (findingText f : findingFix f) | f <- fs, findingKind f == kind ]
      | (kind, w, fs) <- [ (MaterialTooHeavy, "Blender shows fewer, because at seams and sharp edges a point counts again.", checkScene (scattered 70002))
                         , (PointsWithoutWeight, "2 points have no bone. They follow the first bone instead, so they can stretch or hang when the avatar moves."
                           , maybe [] checkScene (modelWith (patched (startOf 5) (BS.replicate 32 0)) []))
                         , (NoTriangles, "Was anything selected when you exported?", maybe [] checkScene (model [(["scenes", "0", "nodes"], Array V.empty)])) ] ] == [[True], [True], [True]])
  , ("objects whose bones are all strange are told that they will not be worn", map (told strange) [["Shirt"], ["Shirt", "Skirt"], ["Shirt", "Skirt", "Hat", "Belt"]]
      == [ [("Second Life knows none of the bones of " <> who <> " not as something worn on the body.", 1)]
         | who <- ["Shirt, so it goes up as an ordinary object and", "Shirt and Skirt, so they go up as ordinary objects and", "Shirt, Skirt and 2 more objects, so they go up as ordinary objects and"] ])
  , ("one strange bone among others is named", told [(["nodes", "3", "name"], "Tentacle.003")] ["Shirt"] == [("1 bone has a name Second Life does not know: Tentacle.003.", 2)])
  , ("many triangles are heavy, not forbidden", [ findingLevel f | f <- checkScene (heavy 50001), let t = findingText f, "heavy" `T.isInfixOf` t && "land impact" `T.isInfixOf` t && not ("allow" `T.isInfixOf` t) ] == [ShouldFix])
  , ("glass that lets light through", map materialAlpha (maybe [] (V.toList . sceneMaterials) (model [(["materials", "0", "alphaMode"], "BLEND")])) == [Blend])
  , ("a picture that only an extension names", map materialColourMap (maybe [] (V.toList . sceneMaterials) (model [(["textures", "0"], object ["extensions" .= object ["EXT_texture_webp" .= object ["source" .= (0 :: Int)]]])])) == [0])
  , ("a rotation of all zeros turns nothing", fmap (map objectWorld . take 1 . V.toList . sceneObjects) (model [(["nodes", "0", "rotation"], Array (V.replicate 4 (Number 0)))]) == Just [identity])
  , ("mirrored objects share one mesh, however they are turned and scaled, and a skewed one has its own", fmap meshesOf (model (placed
      [ turnedBy [0, 0, 0, 1] [-1, 1, 1], turnedBy [0, 1, 0, 0] [-1, 1, 1], turnedBy [0.6, 0, 0, 0.8] [2, -3, 1], ["matrix" .= [1, 0, 0, 0, 0.5, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1 :: Double]] ])) == Just [0, 1, 2, 2, 2, 3])
  -- Shift D in Blender makes a copy with a mesh of its own. Here that is mesh 2, and its object comes last.
  , ("a copy made with Shift D shows the mesh of the first one, and the list of meshes stays", fmap (\s -> (meshesOf s, V.length (sceneMeshes s))) (model (shiftD [square 0 []] [])) == Just ([0, 1, 0], 3))
  , ("with another material it keeps its own", fmap meshesOf (model ((["materials", "1"], object ["name" .= ("Other" :: Text)]) : shiftD [square 1 []] [])) == Just [0, 1, 2])
  , ("on the same bones it shares, on others it does not, so that the strange one among them is named",
      [ (meshesOf s, [ findingWhere f | f <- checkScene s, findingKind f == UnknownBones ])
      | bones <- [0, 1], Just s <- [model (shiftD [square 0 ["JOINTS_0" .= (4 :: Int), "WEIGHTS_0" .= (5 :: Int)]] ["skin" .= (bones :: Int)] ++ otherBones)] ] == [([0, 1, 1], []), ([0, 1, 2], [["Tentacle"]])])
  , ("what is wrong with the copy is told with its own name", either (const Nothing) (\(s, notes) -> Just (meshesOf s, [ (findingKind f, findingWhere f) | f <- notes ])) (readWith goodBin (shiftD [square 0 [], object []] []))
      == Just ([0, 1, 0], [(DamagedPart, ["Box.001"])]))
  , ("a copy has the lower levels of the first one, but a mirrored one is a mesh of its own and has none",
      [ (length (planPlacements p), [ isJust (levelLow (sourceLevels (plannedSource a))) | a <- planAssets p ]) | side <- [1, -1], Just s <- [model (lowLevel side)], let p = makePlan usualRig s ] == [(2, [True]), (2, [True, False])])
  , ("a flat matrix has no inverse", inverse (Affine 1 0 0 0  0 1 0 0  0 0 0 0) == Nothing)
  , ("a skewed matrix is no move, turn and scale", toTRS (Affine 1 0.5 0 0  0 1 0 0  0 0 1 0) == Nothing) ]
  where
    model          = modelWith goodBin
    modelWith bytes changes = either (const Nothing) (Just . fst) (readWith bytes changes)
    readWith bytes changes = readGlb defaultLimits (glbFile False (foldl' (\v (path, new) -> set path new v) goodJson changes) bytes)
    -- One more mesh with these parts, and an object that shows it.
    shiftD parts more = [ (["meshes", "2"], object ["primitives" .= (parts :: [Value])]), (["nodes", "4"], object (["name" .= ("Box.001" :: Text), "mesh" .= (2 :: Int)] ++ more)), (["scenes", "0", "nodes", "3"], Number 4) ]
    -- The square of the good model.
    square paint more = object ["material" .= (paint :: Int), "indices" .= (3 :: Int), "attributes" .= object (["POSITION" .= (0 :: Int), "NORMAL" .= (1 :: Int), "TEXCOORD_0" .= (2 :: Int)] ++ more)]
    -- A second skeleton: the first bone of the other one, and one that nobody knows.
    otherBones = [ (["nodes", "5"], object ["name" .= ("Tentacle" :: Text)]), (["nodes", "3", "children"], Array (V.singleton (Number 5)))
                 , (["skins", "1"], object ["joints" .= [2, 5 :: Int], "inverseBindMatrices" .= (6 :: Int)]) ]
    -- "Box" with a low level of one triangle, and beside it a copy without one: mirrored with -1. "Body" is left out.
    lowLevel :: Double -> [([Text], Value)]
    lowLevel side = shiftD [square 0 []] ["translation" .= [3, 0, 0 :: Double], "scale" .= [side, 1, 1]] ++
      [ (["accessors", "7"], object ["bufferView" .= (3 :: Int), "componentType" .= (5123 :: Int), "count" .= (3 :: Int), "type" .= ("SCALAR" :: Text)])
      , (["meshes", "3"], object ["primitives" .= [object ["material" .= (0 :: Int), "indices" .= (7 :: Int), "attributes" .= object ["POSITION" .= (0 :: Int)]]]])
      , (["nodes", "5"], object ["name" .= ("Box_LOD1" :: Text), "mesh" .= (3 :: Int)]), (["scenes", "0", "nodes"], Array (V.fromList [Number 0, Number 4, Number 5])) ]
    patched from new = BS.take from goodBin <> new <> BS.drop (from + BS.length new) goodBin
    -- The number of the mesh of each object.
    meshesOf s     = map objectMeshId (V.toList (sceneObjects s))
    -- More objects that show the first mesh, each placed in its own way.
    placed ways    = concat [ [ (["nodes", T.pack (show (4 + k))], object (["name" .= ("Box " <> T.pack (show k)), "mesh" .= (0 :: Int)] ++ way)), (["scenes", "0", "nodes", T.pack (show (3 + k))], Number (fromIntegral (4 + k))) ]
                            | (k, way) <- zip [0 :: Int ..] ways ]
    turnedBy turn sides = ["rotation" .= (turn :: [Double]), "scale" .= (sides :: [Double])]
    strange = [(["nodes", "2", "name"], "Bone"), (["nodes", "3", "name"], "Bone.001")]
    -- What is said about the bones of the good model when only "Body" is there, under these names, and in how many steps it is put right.
    told changes names = [ (findingText f, length (findingFix f)) | Just s <- [model changes], Just o <- [V.find ((== "Body") . objectName) (sceneObjects s)]
                                                                  , f <- checkScene s { sceneObjects = V.fromList [ o { objectName = n } | n <- names ] }, findingKind f == UnknownBones ]
    partNormalsOf bytes changes = maybe [] (concatMap (VS.toList . partNormals) . meshParts . V.head . sceneMeshes) (modelWith bytes changes)
    normals new    = partNormalsOf (patched (startOf 1) new)
    near xs ys     = length xs == length ys && and (zipWith (\a b -> abs (a - b) < 1e-6) xs ys)
    pictures       = maybe [] (V.toList . sceneImages) . model
    uvs changes    = maybe [] (concatMap (VS.toList . partUvs) . meshParts . V.head . sceneMeshes) (model changes)
    nothing n shape = object ["componentType" .= (5126 :: Int), "count" .= (n :: Int), "type" .= (shape :: Text)]
    second k = [ (["accessors", "7"], nothing 4 "VEC2"), (["meshes", "0", "primitives", "0", "attributes", "TEXCOORD_1"], Number 7)
               , (["materials", "0", "pbrMetallicRoughness", "baseColorTexture", "texCoord"], Number k) ]
    everything = [ (["materials", "0"], object
      [ "name" .= ("Glass" :: Text), "doubleSided" .= True, "alphaMode" .= ("MASK" :: Text), "alphaCutoff" .= (0.3 :: Double), "emissiveFactor" .= [2, -1, 0.5 :: Double]
      , "normalTexture" .= object ["index" .= (0 :: Int)], "emissiveTexture" .= object ["index" .= (0 :: Int)]
      , "pbrMetallicRoughness" .= object [ "baseColorFactor" .= [0.5, 0.25, 1, 0 :: Double], "metallicFactor" .= (0.5 :: Double), "roughnessFactor" .= (0.25 :: Double)
                                         , "baseColorTexture" .= object ["index" .= (0 :: Int)], "metallicRoughnessTexture" .= object ["index" .= (9 :: Int)] ] ]) ]
    noLevels = "1 object has no lower levels of detail. Second Life then shows the full model from any distance, and that raises the land impact."
    withLevels n endings = let s = heavy n in s { sceneObjects = V.concatMap (\o -> V.fromList [ o { objectSkin = -1, objectName = objectName o <> ending } | ending <- "" : endings ]) (sceneObjects s) }
    unusedStuff = second 0 ++
      [ (["animations"], Array (V.replicate 2 (object []))), (["cameras"], Array (V.singleton (object []))), (["extensions", "KHR_lights_punctual", "lights"], Array (V.singleton (object [])))
      , (["meshes", "0", "primitives", "0", "targets"], Array (V.replicate 3 (object []))), (["meshes", "0", "primitives", "0", "attributes", "COLOR_0"], Number 1)
      , (["meshes", "1", "primitives", "1"], object ["mode" .= (1 :: Int), "attributes" .= object ["POSITION" .= (0 :: Int)]]) ]

-- | Any place without skew comes apart into move, turn and scale, and back together; its inverse undoes it.
placesComeApart :: Property
placesComeApart = forAllBlind genPlace' $ \m ->
  let near' a b = and (zipWith (\x y -> abs (x - y) <= 1e-9 * 100) (numbers a) (numbers b))
      back = (\(t, q, s) -> fromTRS t q s) <$> toTRS m
  in counterexample (show (m, back)) (maybe False (near' m) back && maybe False (near' identity . compose m) (inverse m))
  where
    genPlace' = do { p <- genPlace; pure (case p of { Parts [x, y, z] [a, b, c, d] [k, l, n] -> fromTRS (Vec3 x y z) (Quat a b c d) (Vec3 k l n); _ -> identity }) }
    numbers (Affine a b c x d e f y g h i z) = [a, b, c, x, d, e, f, y, g, h, i, z]

-- | A .gltf with its data and picture beside it, on disk.
filesOnDisk :: IO [String]
filesOnDisk = do
  tmp <- getTemporaryDirectory
  let dir = tmp </> "opengirl-upload-read"
      json = set ["images", "0"] (object ["uri" .= ("my%20picture.png" :: Text)]) (set ["buffers", "0", "uri"] "model.bin" goodJson)
  createDirectoryIfMissing True dir
  BS.writeFile (dir </> "model.gltf") (BL.toStrict (A.encode json))
  BS.writeFile (dir </> "model.bin") goodBin
  BS.writeFile (dir </> "my picture.png") (pngOf 8 4)
  createDirectoryIfMissing True (dir </> "textures")
  BS.writeFile (dir </> "textures" </> "wood.png") (pngOf 8 4)
  BS.writeFile (dir </> "folder.gltf") (BL.toStrict (A.encode (set ["images", "0", "uri"] "textures/wood.png" json)))
  BS.writeFile (dir </> "elsewhere.gltf") (BL.toStrict (A.encode (set ["images", "0", "uri"] "../picture.png" json)))
  BS.writeFile (dir </> "gone.gltf") (BL.toStrict (A.encode (set ["images", "0", "uri"] "gone.png" json)))
  BS.writeFile (dir </> "broken.gltf") "{\"asset\":"
  BS.writeFile (dir </> "mixed.glb") (glbFile False (set ["images", "0"] (object ["uri" .= ("my%20picture.png" :: Text)]) goodJson) goodBin)
  got <- readModelFile (dir </> "model.gltf")
  let names = gltfFiles (BL.toStrict (A.encode json))
      text  = BL.length (A.encode json)
      kinds = either ((: []) . findingKind) (map findingKind . snd)
      says name most file want = (\r -> [ name ++ ": says " ++ show (kinds r) ++ " instead of " ++ show (want :: [Kind]) | kinds r /= want ]) <$> readModelFileWith defaultLimits { maxFileBytes = most } (dir </> file)
  others <- sequence
    [ says "a picture in the folder above" 1000000 "elsewhere.gltf" [PictureMissing], says "a picture that is gone" 1000000 "gone.gltf" [PictureMissing]
    , says "a .glb with its picture beside it" 1000000 "mixed.glb" [], says "a picture in a folder beside it" 1000000 "folder.gltf" []
    , says "broken text on disk" 1000000 "broken.gltf" [DamagedText], says "a file over the limit" 100 "model.gltf" [FileTooBig]
    , says "a model that is over the limit with its data file" (fromIntegral text + 100) "model.gltf" [FileTooBig], says "exactly at the limit" (fromIntegral text + BS.length goodBin + 33) "model.gltf" [] ]
  pure ([ "a .gltf on disk: " ++ either show (show . snd) got | either (const True) (\(s, notes) -> not (null notes) || map imageWidth (V.toList (sceneImages s)) /= [8] || V.length (sceneObjects s) /= 2) got ]
        ++ [ "the names a .gltf asks for: " ++ show names | names /= Right ["model.bin", "my%20picture.png"] ] ++ concat others)

-- | A finding that a creator could not use: no way to put it right, words from the inside of the file, the same kind twice,
-- a text without end, something out of the file that breaks the line.
badWords :: [Finding] -> [String]
badWords fs = [ "no fix for " ++ show (findingKind f) | f <- fs, findingLevel f /= GoodToKnow, null (findingFix f) ]
  ++ [ "the word " ++ T.unpack w ++ " in: " ++ T.unpack (findingText f) | f <- fs, w <- ["vert", "primitive", "accessor", "index", "json", "null", "node", "mesh", "joint"], w `T.isInfixOf` T.toLower (findingText f) ]
  ++ [ "a text of " ++ show n ++ " letters: " ++ T.unpack (T.take 60 t) | f <- fs, t <- findingText f : findingFix f, let n = T.length t, n > 600 ]
  ++ [ "a name of " ++ show n ++ " letters for " ++ show (findingKind f) | f <- fs, n <- [maximum (0 : map T.length (findingWhere f))], n > 1000 ]
  ++ [ "a sign that breaks the line, in " ++ show (findingKind f) | f <- fs, any (T.any (\c -> c < ' ' || c == '\x202E')) (findingText f : findingFix f ++ findingWhere f) ]
  ++ [ show n ++ " names for " ++ show (findingKind f) | f <- fs, n <- [length (findingWhere f)], n > 10000 ]
  ++ [ "a modifier that nobody tells to apply: " ++ T.unpack (T.take 60 t) | f <- fs, let t = T.unwords (findingFix f), "Add Modifier" `T.isInfixOf` t, not ("Apply" `T.isInfixOf` t) ]
  ++ [ "a new file that nobody tells to open: " ++ T.unpack (T.take 60 t) | f <- fs, t <- findingFix f, "glTF Binary" `T.isInfixOf` t, not ("open that file here" `T.isInfixOf` t) ]
  ++ [ "two findings of one kind" | let ks = map findingKind fs, S.size (S.fromList ks) /= length ks ]

-- | What is wrong with the advice about a file that we can read. Only what Second Life would refuse may stop its upload.
badAdvice :: [Finding] -> [String]
badAdvice fs = [ show (findingKind f) ++ " is " ++ show (findingLevel f) | f <- fs, (findingLevel f == MustFix) /= (findingKind f `elem` refused) ] ++ badWords fs
  where refused = [NoTriangles, TooManyMaterials, MaterialTooHeavy, TooLarge, TooManyBones]

-- | The same about the one thing we say when we cannot read a file.
badRefusal :: Finding -> [String]
badRefusal f = [ show (findingKind f) ++ " is all we say, and it is " ++ show (findingLevel f) | findingLevel f /= MustFix ] ++ badWords [f]

-- | Milliseconds, and what is wrong with the answer: another finding, a hang, more than so many megabytes. Each case is
-- measured alone: its file is made before the clock starts, and what the case before it used is given back. So the
-- complaints are worked out here and now; put off, they would keep the model of each case in memory until the end.
runCase :: Int -> Case -> IO (Int, [String])
runCase mostMemory c = do
  file <- evaluate (caseFile c)
  performMajorGC
  t0  <- getMonotonicTimeNSec
  got <- try (evaluate . force =<< caseRead c file)
  said <- try (evaluate (force (either (const []) (either (const []) (checkScene . fst)) (got :: Either SomeException (Either Finding (Scene, [Finding]))))))
  t1  <- getMonotonicTimeNSec
  top <- peakMegabytes
  let ms    = fromIntegral ((t1 - t0) `quot` 1000000) :: Int
      kinds = case got of
        Right (Left f)        -> [findingKind f]
        Right (Right (_, fs)) -> map findingKind fs
        Left _                -> []
  evaluate (force (ms, map ((caseName c ++ ": ") ++) (concat
    [ case got of { Left e -> ["exception " ++ take 200 (show e)]; Right (Right (s, notes)) -> unsound s ++ badAdvice notes; Right (Left f) -> badRefusal f }
    , either (\e -> ["exception in the checks " ++ take 200 (show (e :: SomeException))]) badAdvice said
    , [ "says " ++ show kinds ++ " instead of " ++ show (caseKinds c) | either (const False) (const True) got, kinds /= caseKinds c ]
      -- The goal is 2 seconds for any file, on a quiet machine. Here others may be at work, so this only finds a hang.
    , [ "takes " ++ show ms ++ " ms" | ms > 20000 ]
    , [ "has used " ++ show top ++ " MB" | top > mostMemory ] ])))

-- | The most memory this process has ever held; 0 when the program was started without +RTS -T.
peakMegabytes :: IO Int
peakMegabytes = do
  on <- getRTSStatsEnabled
  if on then (`quot` 1048576) . fromIntegral . max_mem_in_use_bytes <$> getRTSStats else pure 0

-- | What the reader promises about every scene it hands out.
unsound :: Scene -> [String]
unsound s = take 5 (concat (concatMap object' (V.toList (sceneObjects s)) : [ part joints p | (m, joints) <- shapes, p <- meshParts m ])
                    ++ [ "a picture that is not there" | m <- V.toList (sceneMaterials s), i <- [materialColourMap m, materialNormalMap m, materialRoughMap m, materialGlowMap m], i < -1 || i >= V.length (sceneImages s) ])
  where
    object' o = [ "a place that is no number" | not (isFinite (objectWorld o)) ] ++ [ "a mirrored place" | determinant (objectWorld o) <= 0 ]
             ++ [ "a mesh that is not there" | isNothing (sceneMeshes s V.!? objectMeshId o) ]
             ++ [ "a skin that is not there" | objectSkin o < -1 || objectSkin o >= V.length (sceneSkins s) ]
    -- Each mesh once for each skin it is used with, and how many bones that has. No skin = no bones.
    shapes = [ (m, maybe 0 (V.length . skinJoints) (sceneSkins s V.!? k))
             | (i, k) <- S.toList (S.fromList [ (objectMeshId o, objectSkin o) | o <- V.toList (sceneObjects s) ]), Just m <- [sceneMeshes s V.!? i] ]
    part :: Int -> Part -> [String]
    part joints p =
      let n    = vertexCount p
          fine = VS.all (\x -> not (isNaN x || isInfinite x))
          rowsOf w v = [ VS.slice i w v | i <- [0, w .. VS.length v - w] ]
          sizeOk w v = VS.null v || VS.length v == w * n
      in [ "points that are no numbers" | not (fine (partPositions p)) || VS.length (partPositions p) `rem` 3 /= 0 ]
         ++ [ "tables of different length" | not (sizeOk 3 (partNormals p) && sizeOk 2 (partUvs p) && sizeOk 4 (partWeights p) && VS.length (partJoints p) == VS.length (partWeights p)) ]
         ++ [ "a normal of another length than 1" | r <- rowsOf 3 (partNormals p), let l = VS.sum (VS.map (^ (2 :: Int)) r), not (abs (l - 1) < 1e-4) ]
         ++ [ "a UV that is no number" | not (fine (partUvs p)) ]
         ++ [ "weights that do not make 1" | r <- rowsOf 4 (partWeights p), not (abs (VS.sum r - 1) < 1e-4) || VS.any (< 0) r ]
         ++ [ "a bone that is not there" | VS.any ((>= joints) . fromIntegral) (partJoints p) ]
         ++ [ "a point that is not there" | VS.any ((>= n) . fromIntegral) (partIndices p) || VS.length (partIndices p) `rem` 3 /= 0 ]
         ++ [ "a material that is not there" | partMaterial p < -1 || partMaterial p >= V.length (sceneMaterials s) ]

-- | A good file with a few bytes changed, cut, added, or with values in its JSON replaced by nasty ones. Mostly the
-- container around it is made right again, so that the damage gets past the first check.
damaged :: Value -> BS.ByteString -> Gen BS.ByteString
damaged json bin = frequency
  [ (1, bytes (glbFile False json bin))
  , (2, (\j -> glbRaw False j bin) <$> bytes text), (1, glbRaw False text <$> bytes bin)
  , (3, (\j -> glbRaw False j bin) <$> digits text), (4, (\v -> glbFile False v bin) <$> nastyTimes) ]
  where
    text = BL.toStrict (A.encode json)
    nastyTimes = choose (1, 3 :: Int) >>= \k -> go k json where { go 0 v = pure v; go k v = nasty v >>= go (k - 1 :: Int) }
    bytes b = do
      k <- choose (0, BS.length b)
      n <- choose (1, 8)
      new <- BS.pack <$> vectorOf n (oneof [arbitrary, elements [0, 0xFF, 0x7F, 0x80]])
      elements [ BS.take k b, BS.take k b <> new <> BS.drop k b, BS.take k b <> new <> BS.drop (k + n) b, BS.take k b <> BS.drop (k + n) b ]
    digits b = do
      let places = BS.findIndices (\c -> c >= 0x30 && c <= 0x39) b
      i <- elements (if null places then [0] else places)
      c <- elements "0123456789-.eE"
      pure (BS.take i b <> BC.singleton c <> BS.drop (i + 1) b)
    nasty v = case v of
      Object o | not (KM.null o) -> do
        k <- elements (KM.keys o)
        new <- deeper (fromMaybe Null (KM.lookup k o))
        pure (Object (KM.insert k new o))
      Array a | not (V.null a) -> do
        i <- choose (0, V.length a - 1)
        new <- deeper (a V.! i)
        pure (Array (a V.// [(i, new)]))
      _ -> elements ([ Number n | n <- [-1, 0, 1, 2, 3, 0.5, 255, 65535, 4294967295, 9007199254740993, read "1e1000000000", read "-1e400", 5120, 5121, 5123, 5125, 5126, 252] ]
                     ++ [ Null, Bool True, String "", String "VEC3", String "SCALAR", String "data:;base64,AAAA", Array V.empty, object [] ])
    deeper v = frequency [(1, nasty Null), (6, nasty v)]

-- | So many damaged files. The answer: what went wrong, and how many of them could still be read.
damageRun :: Int -> IO ([String], Int)
damageRun total' = go 0 [] 0
  where
    sources = V.fromList ((goodJson, goodBin) : [ parts (unGen genSample (mkQCGen seed) 30) | seed <- [1 .. 40] ])
    parts s = let (j, b) = glbParts s in (j, b)
    go k wrong readable
      | k == total' || length wrong > 5 = pure (reverse wrong, readable)
      | otherwise = do
          let (j, b) = sources V.! (k `rem` V.length sources)
              file   = unGen (damaged j b) (mkQCGen (1000 + k)) 10
          got <- try (evaluate (force (fmap (\(s, notes) -> (s, notes, checkScene s)) (readGlb defaultLimits file))))
          let trouble = case got of
                Left e                       -> ["exception " ++ take 200 (show (e :: SomeException))]
                Right (Right (s, notes, said)) -> unsound s ++ badAdvice notes ++ badAdvice said
                Right (Left f)               -> badRefusal f
          go (k + 1) (map (("damaged file " ++ show k ++ ": ") ++) trouble ++ wrong) (if either (const False) (either (const False) (const True)) got then readable + 1 else readable)

-- ------------------------------------------------------------------------------------------------ 3. Blender's own numbers

-- | One line for each file. The answer is the number of files and of failures. Without a bend, every one of the bent results
-- is tried on the small files as well, and at least one file has to notice it.
blenderSet :: Bend -> Bool -> FilePath -> IO (Int, Int)
blenderSet how words' dir = do
  text <- BS.readFile (dir </> "truth.json")
  let truth = fromMaybe Null (A.decodeStrict text)
      files = [ (K.toText k, v) | Object fs <- [at "files" truth], (k, v) <- KM.toList fs ]
  results <- forM files $ \(name, v) -> do
    t0  <- getMonotonicTimeNSec
    got <- readModelFile (dir </> T.unpack (string (at "file" v)))
    t1  <- getMonotonicTimeNSec
    let ms = (t1 - t0) `quot` 1000000
        packed = name `elem` ["draco", "meshopt"]
        problems = case got of
          Left f | packed -> [ "says " ++ show (findingKind f) | findingKind f /= CompressedModel ]
                 | otherwise -> ["refused: " ++ show f]
          Right (scene, notes)
                 | packed -> ["read a compressed file"]
                 | otherwise -> (if copies then [] else compareAll how truths scene)
                                ++ [ "says " ++ show said ++ " instead of " ++ show wanted | let said = map findingKind (notes ++ checkScene scene), said /= wanted ]
                                ++ badAdvice (notes ++ checkScene scene)
        truths = list' (at "objects" v)
        wanted = fromMaybe [] (lookup name blenderFindings)
        copies = CopiesMissing `elem` wanted      -- the file shows one of twelve, and says so
        noticed = [ b | how == NoBend, not packed, not copies, Right (scene, _) <- [got], sum [ triangleCount p | m <- V.toList (sceneMeshes scene), p <- meshParts m ] < 20000
                      , (_, b) <- bendArgs, not (null (compareAll b truths scene)) ]
    putStrLn ((if null problems then "  ok    " else "  WRONG ") ++ T.unpack name ++ "  " ++ show ms ++ " ms  " ++ summaryOf got)
    when words' (mapM_ (putStrLn . ("          " ++) . T.unpack . findingText) (either (: []) (\(s, notes) -> notes ++ checkScene s) got))
    forM_ (take 6 problems) (putStrLn . ("          " ++) . take 300)
    pure (null problems, [ (b, [T.unpack name]) | b <- noticed ])
  let noticed = M.fromListWith (++) (concatMap snd results)
      missed  = [ b | how == NoBend, (_, b) <- bendArgs, M.notMember b noticed ]
  forM_ (M.toList noticed) (\(b, names) -> putStrLn ("  a result bent by " ++ show b ++ " is noticed in " ++ show (length names) ++ " files: " ++ unwords (take 4 (reverse names))))
  forM_ missed (\b -> putStrLn ("  WRONG no file notices a result bent by " ++ show b))
  pure (length results, length (filter (not . fst) results) + length missed)
  where
    summaryOf got = case got of
      Left f -> show (findingKind f)
      Right (s, _) -> show (V.length (sceneObjects s)) ++ " objects " ++ show (sum [ triangleCount p | o <- V.toList (sceneObjects s), p <- meshParts (objectMesh s o) ]) ++ " triangles"

-- | What the checks have to say about the files that were made with something wrong in them. The others are fine.
blenderFindings :: [(Text, [Kind])]
blenderFindings =
  [ ("nine_materials", [TooManyMaterials, NoLowerLevels]), ("no_uv", [NoLowerLevels, NoUvMap]), ("big_200k", [MaterialTooHeavy, NoLowerLevels]), ("messy", [EmptyTriangles]), ("flipped", [InsideOut])
  , ("moved_picture", [MovedPicture]), ("two_uv_maps", [SeveralUvMaps, OnlyColour, NotUsed]), ("gpu_instances", [CopiesMissing, NoLowerLevels]), ("instances", [NoLowerLevels]), ("mirrored", [NoLowerLevels])
  -- The shape key of "extras" was only added; Blender 5.3 turns a new one on by itself.
  , ("sizes", [TooLarge, TooSmall, EmptyTriangles]), ("big_texture", [PictureTooLarge]), ("extras", [ShapeKeysOn, NoLowerLevels, NotUsed]), ("shape_key_on", [ShapeKeysOn, NoLowerLevels, NotUsed]), ("six_weights", [WeightsCut])
  , ("unknown_bones", [UnknownBones, NoLowerLevels]), ("no_weight_vertices", [PointsWithoutWeight]) ]
  -- The chair has feet of brass. "chair_lods" brings two levels, but not the lowest.
  ++ [ (name, [NoLowerLevels, OnlyColour]) | name <- ["good_chair", "good_chair_separate", "chair_lods", "no_normals", "shared_accessors"] ]

compareAll :: Bend -> [Value] -> Scene -> [String]
compareAll how truths scene0 =
  [ "objects " ++ show (M.keys got) ++ " instead of " ++ show (M.keys want) | M.keys got /= M.keys want ]
  ++ concat [ map ((T.unpack n ++ ": ") ++) (one o t) | (n, (o, t)) <- M.toList (M.intersectionWith (,) got want) ]
  where
    want  = M.fromList [ (string (at "name" t), t) | t <- truths ]
    got   = M.fromList [ (objectName o, o) | o <- V.toList (sceneObjects scene) ]
    known n = maybe (Known False Nothing) (\t -> Known (number 0 (at "det" t) < 0) (alone t)) (M.lookup n want)
    -- Its place without its parents; only written for objects that have one.
    alone t = case map (map (number 0) . list') (list' (at "local" t)) of
      [[a, b, c, x], [d, e, f, y], [g, h, i, z]] -> Just (Affine a b c x d e f y g h i z)
      _                                          -> Nothing
    scene = bend how known scene0
    one o t =
      let look  = lookOf scene o
          tris  = M.fromList [ (K.toText k, round (number 0 v)) | Object m <- [at "material_triangles" t], (k, v) <- KM.toList m ]
          corners = 3 * sum (M.elems tris) :: Int
          stated = M.fromList [ (K.toText k, number 0 v) | Object m <- [at "corner_weights" t], (k, v) <- KM.toList m ]
          -- Corners without a weight in Blender follow the first bone here.
          missing = fromIntegral corners - sum (M.elems stated)
          weights = if M.null stated then M.empty else M.insertWith (+) (firstBone o) missing stated
          truth = Look { lookTriangles = tris
                       , lookSolid = Solid (number 0 (at "area" t)) (number 0 (at "volume" t)) (vec (at "min" t)) (vec (at "max" t)) (solidSum (lookSolid look))
                       , lookUv = if at "uv_area" t == Null then Nothing
                                    else Just (Solid (number 0 (at "uv_area" t)) (number 0 (at "uv_signed" t)) (vec (at "uv_min" t)) (vec (at "uv_max" t)) (maybe (Vec3 0 0 0) solidSum (lookUv look)))
                       , lookNormals = lookNormals look, lookWeights = M.filter (> 1e-9) weights }
      in differences 1e-4 0 truth look
         ++ [ "bone " ++ T.unpack b ++ " stands at " ++ show p ++ " instead of " ++ show q
            | Object m <- [at "bones" t], (k, v) <- KM.toList m, let b = K.toText k, let q = vec v
            , p <- [ maybe (Vec3 (1 / 0) 0 0) moveOf (restOf o b) ], not (norm (minus p q) <= 1e-4) ]
    firstBone o = fromMaybe "?" ((V.!? 0) . V.filter (/= "neutral_bone") . skinJoints =<< sceneSkins scene V.!? objectSkin o)
    restOf o b  = do { k <- sceneSkins scene V.!? objectSkin o; i <- V.elemIndex b (skinJoints k); skinRest k V.!? i }

at :: Text -> Value -> Value
at k v = case v of
  Object o -> fromMaybe Null (KM.lookup (K.fromText k) o)
  _        -> Null

list' :: Value -> [Value]
list' v = case v of { Array a -> V.toList a; _ -> [] }

string :: Value -> Text
string v = case v of { String t -> t; _ -> "" }

number :: Double -> Value -> Double
number d v = case v of { Number n -> toRealFloat n; _ -> d }

vec :: Value -> Vec3
vec v = case map (number 0) (list' v) of
  [x, y, z] -> Vec3 x y z
  [x, y]    -> Vec3 x y 0
  _         -> Vec3 0 0 0

-- ------------------------------------------------------------------------------------------------ the run

main :: IO ()
main = do
  hSetEncoding stdout utf8
  args <- getArgs
  let how   = case [ b | (a, b) <- bendArgs, a `elem` args ] of { b : _ -> b; [] -> NoBend }
      sets  = [ d | (a, d) <- zip args (drop 1 args), a == "--set" ]
      count name usual = case [ n | (a, d) <- zip args (drop 1 args), a == name, (n, "") <- reads d ] of { n : _ -> n; [] -> usual }
      damagedFiles = count "--damaged" 20000
      scenes = count "--scenes" 1500
      bad   = [ a | a <- args, "--" `isPrefixOf` a, a `notElem` ("--set" : "--words" : "--damaged" : "--scenes" : map fst bendArgs) ]
      run n b = quickCheckWithResult stdArgs { chatty = False, maxSuccess = n, maxShrinks = 0, maxSize = 50 } (forAllBlind genSample (\s -> let ds = comesBack b s in counterexample (unlines (take 6 ds)) (null ds)))
  unless (null bad) (putStrLn ("unknown switch " ++ unwords bad) >> exitFailure)
  -- The hostile files come first: the memory they use is the most the process has used so far.
  let measured c = (,) (caseName c) <$> runCase 300 c
  ran <- if how /= NoBend then pure [] else mapM measured hostile
  top <- peakMegabytes
  largest <- if how /= NoBend then pure [] else (: []) <$> measured largestText
  topLarge <- peakMegabytes
  let wrongCases = concatMap (snd . snd) (ran ++ largest)
  forM_ (take 1 (sortOn (Down . fst . snd) (ran ++ largest))) (\(name, (ms, _)) -> putStrLn ("  slowest of the hostile files: " ++ name ++ ", " ++ show ms ++ " ms"))
  forM_ wrongCases (putStrLn . ("UPLOAD_READ_SELFTEST FAIL hostile file: " ++))
  when ("--words" `elem` args) (putStrLn ("most memory: hostile files " ++ show top ++ " MB, the largest text we allow " ++ show topLarge ++ " MB"))
  (wrongDamage, readable) <- if how /= NoBend then pure ([], 0) else damageRun damagedFiles
  forM_ wrongDamage (putStrLn . ("UPLOAD_READ_SELFTEST FAIL " ++))
  r <- run scenes how
  unless (isSuccess r) (putStrLn ("UPLOAD_READ_SELFTEST FAIL random scenes: " ++ unwords (words (output r))))
  bent <- if how /= NoBend then pure [] else forM [ b | (_, b) <- bendArgs ] (\b -> (,) b . not . isSuccess <$> run 400 b)
  forM_ [ b | (b, False) <- bent ] (\b -> putStrLn ("UPLOAD_READ_SELFTEST FAIL a result bent by " ++ show b ++ " passes"))
  apart  <- quickCheckWithResult stdArgs { chatty = False, maxSuccess = 2000 } placesComeApart
  onDisk <- filesOnDisk
  let wrongChecks = if how /= NoBend then [] else checkedProblems ++ [ name | (name, False) <- facts ] ++ onDisk ++ [ output apart | not (isSuccess apart) ]
  forM_ wrongChecks (putStrLn . ("UPLOAD_READ_SELFTEST FAIL checks: " ++))
  sums <- mapM (blenderSet how ("--words" `elem` args)) sets
  let (files, wrong) = (sum (map fst sums), sum (map snd sums))
  when (wrong > 0) (putStrLn ("UPLOAD_READ_SELFTEST FAIL " ++ show wrong ++ " of " ++ show files ++ " Blender files"))
  unless (isSuccess r && all snd bent && wrong == 0 && null wrongCases && null wrongDamage && null wrongChecks) exitFailure
  putStrLn ("UPLOAD_READ_SELFTEST PASS scenes=" ++ show scenes ++ " bent=" ++ show (length bent) ++ " hostile=" ++ show (length ran + length largest) ++ " damaged=" ++ show damagedFiles
            ++ " checks=" ++ show (length checked + length facts) ++ " blender=" ++ show files ++ " (damaged files still readable: " ++ show readable ++ ")")
