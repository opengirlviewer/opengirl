{-# LANGUAGE OverloadedStrings #-}
-- | The choice of a physics shape, and the numbers and words of the upload window (Viewer.Upload.Solid).
--
-- 1. Random scenes, some with a lower level, with a shape from the file, or with their parts far apart. With every shape
--    the assets are proven, the levels keep their bytes, no point of an object lies outside of its shape, and the pieces
--    keep to the limits. One wrap after another shape is the old one again, byte for byte.
-- 2. Small models whose numbers were worked out by hand.
-- 3. The level that is seen from a distance, against the rule in llvovolume.cpp:1517-1671.
-- 4. --neg-...: a mistake that the test must notice by the rule that is there for it, so it must FAIL. A good run tries
--    all of them.
--
-- Exit 0 = good, 1 = something is wrong, 3 = this program crashed.
module Main (main) where

import qualified Codec.Compression.Zlib as Zlib
import Control.Exception (SomeException, catch, evaluate, fromException, throwIO)
import Control.Monad (forM_, unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.List (isInfixOf, isPrefixOf, nub, partition, sort)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Unboxed as VU
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Float (float2Double)
import Numeric (showFFloat)
import System.Environment (getArgs)
import System.Exit (ExitCode(..), exitWith)
import System.IO (hSetEncoding, stdout, utf8)
import Test.QuickCheck (choose)
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)

import LLCommon.LLSD (LLSD(..), llsdMap)
import LLCommon.LLSDSerialize (binaryHeader, deserializeBinary, deserializeBinaryConsumed, serializeBinary)
import UploadScenes
import Viewer.Skeleton (JointDef(..), defaultSkeleton)
import Viewer.Upload.Check (checkScene)
import Viewer.Upload.Encode
import Viewer.Upload.Model
import Viewer.Upload.Plan
import Viewer.Upload.Rig (usualRig)
import Viewer.Upload.Shape (joined, mapVec, samePlaces, unit, zipVec)
import Viewer.Upload.Shown (Detail(..), Impact(..), Solidity(..))
import Viewer.Upload.Solid

-- ------------------------------------------------------------------------------------------------ 4. mistakes

data Bend = NoBend | StaleLevel | MissingPart | SumOfAll
  deriving (Show, Eq, Enum, Bounded)

-- | The switch for each mistake, and the rule that has to notice it.
bends :: [(String, Bend, String)]
bends = [("--neg-stale-levels", StaleLevel, "levels"), ("--neg-missing-part", MissingPart, "parts"), ("--neg-sum", SumOfAll, "impact")]

-- | A plan with the mistake in it: the high level of another object, or one loose part without a piece. The second one is
-- made with the encoder itself, so the asset is proven and only the part is missing.
bend :: Bend -> Solidity -> Plan -> Plan
bend how solid plan = case how of
  StaleLevel | a : b : more <- planAssets plan -> plan { planAssets = a { plannedAsset = withHighOf (plannedAsset b) (plannedAsset a) } : b : more }
  MissingPart | solid == LooseParts -> plan { planAssets = map forgetful (planAssets plan) }
  _ -> plan
  where
    withHighOf other asset = withBlocks asset (M.alter (const (M.lookup "high_lod" (blocksIn other))) "high_lod" (blocksIn asset))
    forgetful planned = case sourcePhysics (plannedSource planned) of
      Pieces (_ : more) | not (null more) ->
        let source = (plannedSource planned) { sourcePhysics = Pieces more }
        in planned { plannedSource = source, plannedAsset = either (const (plannedAsset planned)) id (rewrapped source (plannedAsset planned)) }
      _ -> planned

-- | The land impact, or the sum of the three weights in its place.
impact :: Bend -> Plan -> Impact
impact how plan
  | how == SumOfAll = told { impactAbout = max 1 (floor (impactShape told + fromMaybe 0 (impactSolid told) + 0.5 * fromIntegral (length (planPlacements plan)) + 0.5)) }
  | otherwise       = told
  where told = impactOf plan

-- ------------------------------------------------------------------------------------------------ what is in an asset

-- | The blocks of an asset by name, compressed as they lie in the file. Written from the format, not with the code
-- under test.
blocksIn :: Asset -> M.Map String BS.ByteString
blocksIn asset = case deserializeBinaryConsumed (assetBytes asset) of
  Right (LLSDMap header, start) -> M.mapMaybe (cut start) header
  _                             -> M.empty
  where
    cut start entry = case entry of
      LLSDMap place | Just (LLSDInteger offset) <- M.lookup "offset" place, Just (LLSDInteger size) <- M.lookup "size" place ->
        Just (BS.take (fromIntegral size) (BS.drop (start + fromIntegral offset) (assetBytes asset)))
      _ -> Nothing

-- | The same asset with these blocks.
withBlocks :: Asset -> M.Map String BS.ByteString -> Asset
withBlocks asset blocks = asset { assetBytes = BS.concat (header : map snd inOrder), assetBlocks = [ (T.pack name, BS.length bytes) | (name, bytes) <- inOrder ] }
  where
    inOrder = [ (name, bytes) | block <- [minBound .. maxBound], let name = T.unpack (blockName block), Just bytes <- [M.lookup name blocks] ]
    starts  = scanl (+) 0 (map (BS.length . snd) inOrder)
    header  = BS.drop (BS.length binaryHeader) (serializeBinary (llsdMap [ (name, llsdMap [("offset", whole start), ("size", whole (BS.length bytes))]) | ((name, bytes), start) <- zip inOrder starts ]))
    whole n = LLSDInteger (fromIntegral n)

-- | Everything in an asset but its physics.
levelsIn :: Asset -> M.Map String BS.ByteString
levelsIn = M.delete "physics_convex" . M.delete "physics_mesh" . blocksIn

-- | The 6 bytes of a point, and where it is in the space of the mesh.
type Spot = (BS.ByteString, Vec3)

-- | The pieces of an asset, and the one wrap.
hullsIn :: Asset -> ([[Spot]], [Spot])
hullsIn asset = fromMaybe ([], []) $ do
  packed          <- M.lookup "physics_convex" (blocksIn asset)
  LLSDMap m       <- either (const Nothing) Just (deserializeBinary (BL.toStrict (Zlib.decompress (BL.fromStrict packed))))
  low             <- corner =<< M.lookup "Min" m
  high            <- corner =<< M.lookup "Max" m
  LLSDBinary wrap <- M.lookup "BoundingVerts" m
  let spots bytes = [ (point, place low high (map fromIntegral (BS.unpack point))) | i <- [0, 6 .. BS.length bytes - 6], let point = BS.take 6 (BS.drop i bytes) ]
      pieces      = case (M.lookup "HullList" m, M.lookup "Positions" m) of
        (Just (LLSDBinary counts), Just (LLSDBinary points)) -> cut [ if c == 0 then 256 else fromIntegral c | c <- BS.unpack counts ] (spots points)
        _                                                    -> []
  pure (pieces, spots wrap)
  where
    corner value = case value of
      LLSDArray numbers | [LLSDReal x, LLSDReal y, LLSDReal z] <- V.toList numbers -> Just (Vec3 x y z)
      _                                                                            -> Nothing
    cut :: [Int] -> [Spot] -> [[Spot]]
    cut (n : more) points = let (own, rest) = splitAt n points in own : cut more rest
    cut []         _      = []
    place :: Vec3 -> Vec3 -> [Double] -> Vec3
    place low high [a, b, c, d, e, f] = zipVec (+) (assetCentre asset) (zipVec (*) (assetSize asset) (zipVec (+) low (zipVec (*) (mapVec (/ 65535) (Vec3 (a + 256 * b) (c + 256 * d) (e + 256 * f))) (zipVec (-) high low))))
    place _   _    _                  = Vec3 0 0 0

-- ------------------------------------------------------------------------------------------------ what is in a mesh

-- | The corners of all triangles that use three different points.
trianglesOf :: Mesh -> [[Vec3]]
trianglesOf mesh = [ map (pointAt p) [a, b, c] | p <- meshParts mesh, (a, b, c) <- threes (map fromIntegral (VS.toList (partIndices p))), a /= b, b /= c, a /= c ]
  where
    threes (a : b : c : more) = (a, b, c) : threes more
    threes _                  = []

pointAt :: Part -> Int -> Vec3
pointAt p i = case map float2Double (VS.toList (VS.take 3 (VS.drop (3 * i) (partPositions p)))) of
  [x, y, z] -> Vec3 x y z
  _         -> Vec3 0 0 0

pointsIn :: Mesh -> [Vec3]
pointsIn = concat . trianglesOf

-- | The parts of a mesh that hang together, found the slow way: each triangle brings all parts together that it touches.
partsIn :: Mesh -> [[Vec3]]
partsIn = foldl' touch [] . trianglesOf
  where touch parts corners = let (near, away) = partition (any (`elem` corners)) parts in nub (corners ++ concat near) : away

dot :: Vec3 -> Vec3 -> Double
dot (Vec3 a b c) (Vec3 x y z) = a * x + b * y + c * z

-- | A hundred directions to look from: at the sides, edges and corners of a cube, and 74 more spread over a ball. They are
-- not those that the wrap is made with.
looks :: [Vec3]
looks = [ unit (Vec3 x y z) | x <- [-1, 0, 1], y <- [-1, 0, 1], z <- [-1, 0, 1], (x, y, z) /= (0, 0, 0) ]
  ++ [ Vec3 (r * cos turn) (r * sin turn) z | k <- [0 .. 73 :: Int], let z = 1 - (2 * fromIntegral k + 1) / 74, let r = sqrt (1 - z * z), let turn = 2 * fromIntegral k ]

-- | How far a point lies outside of a shape without dents, as a part of the size of that shape; 0 = inside. Where the shape
-- is thinner than a thousandth of the whole object, that would say nothing: there the point may lie another thousandth
-- away and no more.
outside :: Vec3 -> [Vec3] -> Vec3 -> Double
outside whole shape
  | null shape = const (1 / 0)
  | otherwise  = \p -> maximum (beside p : [ dot look (inBox p) - reach | (look, reach) <- reaches ])
  where
    low      = foldr1 (zipVec min) shape
    sides    = zipVec (-) (foldr1 (zipVec max) shape) low
    middle   = zipVec (+) low (mapVec (/ 2) sides)
    factor   = zipVec (\side size -> if side < 0.001 * size then 0 else 1 / side) sides whole
    inBox p  = zipVec (*) factor (zipVec (-) p middle)
    reaches  = [ (look, maximum (map (dot look . inBox) shape)) | look <- looks ]
    beside p = case zipVec (*) (mapVec (\k -> if k == 0 then 1 else 0) factor) (zipVec (/) (zipVec (-) (mapVec abs (zipVec (-) p middle)) (mapVec (/ 2) sides)) whole) of
      Vec3 x y z -> if maximum [x, y, z] > 0.001 then 1 / 0 else 0

-- | A wrap of a few points cannot hold everything. One that ended because nothing sticks out any more leaves less than
-- 0.018 of the size outside in the 256 directions it looks into, and up to 0.074 between them. One that used up all its 11
-- points leaves up to 0.19. (Measured on 2026-12-22 with a model of it, on 170,000 random clouds of 5 to 20 points.) We
-- allow more than half as much again; a part that was forgotten lies further out than that.
mayStickOut :: Int -> Int -> Double
mayStickOut most count = if count >= most then 0.35 else 0.12

-- ------------------------------------------------------------------------------------------------ 1. random scenes

-- | The scene with this number. Every second one has the parts of each mesh 3 m apart, and every third one a lower level
-- and a physics shape for its first object. That shape is sometimes far larger than the object.
sceneNumber :: Int -> Scene
sceneNumber seed = (if dressed seed then withLevels (even (seed `quot` 3)) else id) ((if even seed then scattered else id) (unGen genScene (mkQCGen seed) 30))

dressed :: Int -> Bool
dressed seed = seed `rem` 3 == 0

scattered :: Scene -> Scene
scattered scene = scene { sceneMeshes = V.map (\m -> m { meshParts = zipWith aside [0 ..] (meshParts m) }) (sceneMeshes scene) }
  where aside k p = p { partPositions = VS.imap (\i x -> if i `rem` 3 == 0 then x + 3 * k else x) (partPositions p) }

withLevels :: Bool -> Scene -> Scene
withLevels wide scene = case V.toList (sceneObjects scene) of
  first : _ -> scene { sceneMeshes = sceneMeshes scene <> V.fromList [ Mesh "" (take 1 (meshParts (objectMesh scene first))), Mesh "" [boxPart (-1) [0.3, -0.2, 0.1] (if wide then [12, 3, 2] else [0.5, 0.5, 0.5])] ]
                     , sceneObjects = sceneObjects scene <> V.fromList [ first { objectName = objectName first <> ending, objectMeshId = V.length (sceneMeshes scene) + k } | (k, ending) <- [(0, "_LOD1"), (1, "_PHYS")] ] }
  []        -> scene

-- | What is wrong with a scene, and the shapes it offers.
checkSeed :: Bend -> Int -> ([String], [Solidity])
checkSeed how seed = (offers ++ numbers ++ back ++ concatMap shape [minBound .. maxBound], choice)
  where
    scene   = sceneNumber seed
    plan    = makePlan usualRig scene
    choice  = offered scene plan
    loose   = any ((> 1) . length . filter ((> 2) . length) . partsIn . levelHigh . sourceLevels . plannedSource) (planAssets plan)
    wanted  = (if dressed seed then [FromFile, OneBox, OneWrap] else [OneWrap, OneBox]) ++ [ LooseParts | loose ] ++ [ ExactTriangles | not (dressed seed) ]
    offers  = [ "offer: " ++ show choice ++ " instead of " ++ show wanted | choice /= wanted ]
              ++ [ "offer: the usual shape is not the one that the plan has" | map (\solid -> withSolid solid scene plan) (take 1 choice) /= [plan] ]
              ++ [ "refused: " ++ show why | why <- planRefused plan ]
    back    = [ "back: one wrap after " ++ show solid ++ " is not the one that the plan had" | solid <- others, not (backAgain scene plan solid) ]
    shape solid =
      let new = bend how solid (withSolid solid scene plan)
      in map ((show solid ++ ": ") ++) (levelRules plan new ++ concat [ map T.unpack (prove (plannedSource p) (plannedAsset p)) ++ shapeRules solid p | p <- planAssets new ])
    -- Half way through each of the four rings.
    details = detailsOf plan
    from    = map detailFrom details
    middles = zipWith (\a b -> (a + b) / 2) from (drop 1 from ++ map (* 3) (drop 3 from))
    numbers = [ "details: " ++ show details | length details /= 4 || sort from /= from || abs (sum (map detailShare details) - 1) > 1.0e-9 ]
              ++ [ "details: from " ++ show metres ++ " m the only object shows " ++ show (blockAt metres) ++ ", and that is not " ++ show (detailTriangles d) ++ " triangles"
                 | [p] <- [planPlacements plan], planned : _ <- [planAssets plan], (metres, d) <- zip middles details
                 , let blockAt = levelAt plan p, fmap (length . trianglesOf) (lookup (blockAt metres) (levelList (sourceLevels (plannedSource planned)))) /= Just (detailTriangles d) ]

-- | The shapes that are always made new, and the way back from one of them: one wrap gives every byte again.
others :: [Solidity]
others = [OneBox, LooseParts, ExactTriangles]

backAgain :: Scene -> Plan -> Solidity -> Bool
backAgain scene plan solid = withSolid OneWrap scene (withSolid solid scene plan) == withSolid OneWrap scene plan

-- | Nothing but the physics may be new.
levelRules :: Plan -> Plan -> [String]
levelRules old new = concat
  [ [ "levels: asset " ++ show n ++ " does not have the bytes of its levels any more" | (n, a, b) <- both, levelsIn a /= levelsIn b ]
  , [ "places: the objects do not stand where they stood" | planPlacements old /= planPlacements new || planRefused old /= planRefused new || length (planAssets old) /= length (planAssets new) ]
  , [ "places: asset " ++ show n ++ " has another box or other faces" | (n, a, b) <- both, (assetCentre a, assetSize a, assetFaces a) /= (assetCentre b, assetSize b, assetFaces b) ] ]
  where both = zip3 [0 :: Int ..] (map plannedAsset (planAssets old)) (map plannedAsset (planAssets new))

-- | Is this the shape that was asked for, and is all of the object in it? The numbers come from the bytes.
shapeRules :: Solidity -> Planned -> [String]
shapeRules solid planned = case sourcePhysics (plannedSource planned) of
  OneHull most ->
    [ "kind: one wrap, and not the shape that was asked for" | solid `elem` [OneBox, LooseParts], length (nub points) > 2 ]
    ++ [ "wrap: a point lies " ++ share out ++ " of its size outside" | out <- take 1 (filter (> mayStickOut most (length wrap)) (map (outside size (map snd wrap)) points)) ]
  Pieces _
    | solid == OneBox -> [ "kind: the box has " ++ show (map length pieces) ++ " points" | map length pieces `notElem` [[4], [8]] ] ++ limits
        ++ [ "box: a point lies outside" | not (all inBox (concatMap (pointsIn . snd) (levelList levels))) ]
    | solid == LooseParts -> [ "parts: a point lies in no piece" | not (all inPiece points) ] ++ limits
        ++ [ "parts: " ++ show (length pieces) ++ " pieces for " ++ show hanging ++ " loose parts" | length pieces /= max 1 (min mostPieces hanging) ]
    | otherwise -> ["kind: pieces, and nobody asked for any"]
  Exact mesh -> [ "kind: exact triangles, and nobody asked for them" | solid `notElem` [FromFile, ExactTriangles] ]
    ++ [ "exact: these are not the triangles of the lowest level" | solid == ExactTriangles, trianglesOf mesh /= trianglesOf (snd (last (levelList levels))) ]
  where
    size           = assetSize (plannedAsset planned)
    levels         = sourceLevels (plannedSource planned)
    points         = pointsIn (levelHigh levels)
    (pieces, wrap) = hullsIn (plannedAsset planned)
    share x        = showFFloat (Just 3) x ""
    -- 256 points for a piece, and four that stay different in 16 bits (llmodel.cpp:1876-1896, 1999-2028).
    limits         = [ "pieces: " ++ show (map length pieces) ++ " points" | null pieces || length pieces > mostPieces || any (\piece -> length piece > 256 || length (nub (map fst piece)) < 4) pieces ]
    hanging        = length (filter ((> 2) . length) (partsIn (levelHigh levels)))
    holds          = [ (<= mayStickOut usualWrap (length piece)) . outside size (map snd piece) | piece <- pieces ]
    inPiece p      = any ($ p) holds
    -- 16 bits move a corner by less than a hundred-thousandth, and corners closer than a 16384th count as one.
    inBox (Vec3 x y z) = and
      [ least - 1.0e-4 * side <= at' && at' <= largest + 1.0e-4 * side
      | (at', axis, side) <- zip3 [x, y, z] [\(Vec3 a _ _) -> a, \(Vec3 _ b _) -> b, \(Vec3 _ _ c) -> c] (let Vec3 a b c = size in [a, b, c])
      , let along = map (axis . snd) (concat pieces), let least = minimum (1 / 0 : along), let largest = maximum (-1 / 0 : along) ]

-- | What is wrong with each scene, and what it offers. Each is worked out completely before the next one, so that no
-- scene stays in memory.
randomScenes :: Bend -> Int -> [([String], [Solidity])]
randomScenes how count = foldr (\seed more -> let result = one seed in result `seq` (result : more)) [] [1 .. count]
  where one seed = let (wrong, choice) = checkSeed how seed
                       said            = [ "scene " ++ show seed ++ ": " ++ w | w <- take 3 wrong ]
                   in length (concat said) `seq` length (show choice) `seq` (said, choice)

-- ------------------------------------------------------------------------------------------------ 2. small models

-- | Objects with a mesh of their own each, standing where their points are.
things :: [(Text, [Part])] -> Scene
things named = sceneOf (V.fromList [ Mesh "" parts | (_, parts) <- named ]) [ Object name k identity (-1) | (k, (name, _)) <- zip [0 ..] named ]

planOf :: Scene -> Plan
planOf = makePlan usualRig

-- | The plan of a scene with another shape.
shaped :: Solidity -> Scene -> Plan
shaped solid scene = withSolid solid scene (planOf scene)

offers' :: Scene -> [Solidity]
offers' scene = offered scene (planOf scene)

hullsOf :: Plan -> [[Int]]
hullsOf = map (assetHulls . plannedAsset) . planAssets

provenAll :: Plan -> Bool
provenAll plan = all (\p -> null (prove (plannedSource p) (plannedAsset p))) (planAssets plan)

-- | Several parts as one, so that they share a face.
onePart :: [Part] -> [Part]
onePart parts = let (points, corners) = joined parts in [ p { partPositions = points, partIndices = corners } | p <- take 1 parts ]

-- | All these numbers have only a few binary digits, so nothing is rounded: a box of 1 m; a seat on four legs; 20 pickets
-- in a row.
cube, chair, fence, sheet, nearly :: [Part]
cube  = [boxPart 0 [0, 0, 0.5] [1, 1, 1]]
chair = onePart (boxPart 0 [0, 0, 0.5] [0.5, 0.5, 0.0625] : [ boxPart 0 [x, y, 0.25] [0.0625, 0.0625, 0.5] | x <- [-0.1875, 0.1875], y <- [-0.1875, 0.1875] ])
fence = onePart [ boxPart 0 [0.25 * k, 0, 0.5] [0.125, 0.03125, 1] | k <- [0 .. 19] ]
sheet = [partOf 0 [[0, 0, 0], [2, 0, 0], [2, 1, 0], [0, 1, 0]] [] [] [0, 1, 2, 0, 2, 3]]
nearly = [partOf 0 [[0, 0, 0], [2, 0, 5.0e-6], [2, 1, 0], [0, 1, 0]] [] [] [0, 1, 2, 0, 2, 3]]

-- | A small triangle beside the box of 1 m, and one that is only a line.
flag, line :: [Part]
flag = [partOf 0 [[2, 0, 0], [2.5, 0, 0], [2, 0.5, 0.25]] [] [] [0, 1, 2]]
line = [partOf 0 [[2, 0, 0], [2.5, 0, 0], [2.5, 0, 0]] [] [] [0, 1, 2]]

-- | A shirt on a bone that every body has, and the same with a chair beside it.
shirt, dressedUp :: Scene
shirt = Scene { sceneObjects = V.singleton (Object "Shirt" 0 identity 0), sceneMeshes = V.singleton (Mesh "" (map tied (cube ++ flag))), sceneMaterials = V.empty, sceneImages = V.empty
              , sceneSkins = V.singleton (Skin (V.singleton "mChest") (V.singleton identity) (V.singleton identity)), sceneUnused = Unused 0 0 0 0 0 0 0 }
  where tied p = p { partJoints = VS.replicate (4 * vertexCount p) 0, partWeights = VS.generate (4 * vertexCount p) (\i -> if i `rem` 4 == 0 then 1 else 0) }
dressedUp = shirt { sceneObjects = V.snoc (sceneObjects shirt) (Object "Chair" 1 identity (-1)), sceneMeshes = V.snoc (sceneMeshes shirt) (Mesh "" chair) }

offerFacts :: [(String, Bool)]
offerFacts =
  [ ("offer: a box has no loose parts", offers' (things [("Box", cube)]) == [OneWrap, OneBox, ExactTriangles])
  , ("offer: a chair has", offers' (things [("Chair", chair)]) == [OneWrap, OneBox, LooseParts, ExactTriangles])
  , ("offer: one object with loose parts is enough", offers' (things [("Box", cube), ("Chair", chair)]) == [OneWrap, OneBox, LooseParts, ExactTriangles])
  , ("offer: the shape in the file comes first", offers' (things [("Chair", chair), ("Chair_PHYS", cube)]) == [FromFile, OneBox, OneWrap, LooseParts])
  , ("offer: 5,000 triangles are not too many, 5,001 are", map (\n -> ExactTriangles `elem` offers' (things [("Ball", [ball (n + 2)])])) [mostExact, mostExact + 1] == [True, False] && mostExact == 5000)
  , ("offer: only the lowest level counts for that", ExactTriangles `elem` offers' (things [("Ball", [ball 5100]), ("Ball_LOD0", [ball 100])]))
  , ("offer: a line without area is no loose part", offers' (things [("Box", cube ++ line)]) == [OneWrap, OneBox, ExactTriangles])
  , ("offer: nobody bumps into clothes", offers' shirt == [OneWrap] && offers' dressedUp == [OneWrap, OneBox, LooseParts, ExactTriangles])
  , ("offer: even a plan without objects has a shape", offered (things []) (Plan [] [] []) == [OneWrap]) ]

shapeFacts :: [(String, Bool)]
shapeFacts =
  [ ("shape: the box of a chair is one piece with 8 points", hullsOf (shaped OneBox (things [("Chair", chair)])) == [[8]])
  , ("shape: the box of a flat sheet has 4", hullsOf (shaped OneBox (things [("Sheet", sheet)])) == [[4]] && provenAll (shaped OneBox (things [("Sheet", sheet)])))
  , ("shape: also when it is not quite flat", hullsOf (shaped OneBox (things [("Sheet", nearly)])) == [[4]] && provenAll (shaped OneBox (things [("Sheet", nearly)])))
  , ("shape: a chair has a piece for its seat and one for each leg", hullsOf (shaped LooseParts (things [("Chair", chair)])) == [replicate 5 8])
  -- 5,000 points at 1,037 places. A map is slower, but nobody can get it wrong.
  , ("shape: the first point at each place, and -0 is 0", VU.toList (samePlaces (VS.fromList (concat spots))) == map (\spot -> M.findWithDefault (-1) spot firstAt) spots)
  , ("shape: 20 pickets share 12 pieces", hullsOf (shaped LooseParts (things [("Fence", fence)])) == [replicate 12 8])
  , ("shape: a single triangle gets a fourth point", hullsOf (shaped LooseParts (things [("Box", cube ++ flag)])) == [[8, 4]] && provenAll (shaped LooseParts (things [("Box", cube ++ flag)])))
  , ("shape: a line without area joins the box beside it", map length (hullsOf (shaped LooseParts (things [("Box", cube ++ line)]))) == [1])
  , ("shape: a box around a line has no inside, so it keeps one wrap", allWraps (shaped OneBox (things [("Line", line)])))
  , ("shape: and triangles without area are none", allWraps (shaped ExactTriangles (things [("Line", line)])))
  -- An axis without thickness counts as a hundredth of the longest one, and the encoder has to see that again in the finished asset.
  , ("shape: and back again, also for flat things", and [ backAgain scene (planOf scene) solid && withSolid OneWrap scene (shaped solid scene) == planOf scene | parts <- [cube, chair, sheet, line, flag], let scene = things [("Thing", parts)], solid <- others ])
  , ("shape: exact triangles are those of the lowest level", [ map (length . trianglesOf) [ mesh | Exact mesh <- [sourcePhysics (plannedSource p)] ] | p <- planAssets (shaped ExactTriangles withLow) ] == [[12]])
  , ("shape: what is worn keeps what it has", all (\solid -> let new = shaped solid dressedUp in take 1 (planAssets new) == take 1 (planAssets (planOf dressedUp)) && length (planAssets new) == 2) [minBound .. maxBound])
  , ("shape: and when all is worn, nothing changes", all (\solid -> shaped solid shirt == planOf shirt) [minBound .. maxBound])
  -- A ball beside 8 boxes gets 14 points (UploadEncodeSelftest). The shape in the file lies inside of it.
  , ("shape: one wrap is the same whether the file had a shape or not", planAssets (shaped OneWrap (things (("Ball", [ball 16]) : ("Ball_PHYS", [boxPart 0 [0, 0, 0] [0.5, 0.5, 0.5]]) : boxes 8))) == planAssets (planOf (things (("Ball", [ball 16]) : boxes 8)))
      && take 2 (hullsOf (planOf (things (("Ball", [ball 16]) : boxes 8)))) == [[14], [8]])
  , ("shape: a shape in the file that is wider than the chair leaves its box and its place alone", planPlacements (shaped OneBox wide) == planPlacements (planOf wide) && nearAll 1.0e-4 (cornersOf (shaped OneBox wide)) [-0.25, -0.25, 0, 0.25, 0.25, 0.53125]) ]
  where
    isWrap p = case sourcePhysics (plannedSource p) of { OneHull _ -> True; _ -> False }
    allWraps plan = not (null (planAssets plan)) && all isWrap (planAssets plan)
    spots    = [ [fromIntegral (k * 7 `rem` 61) - 30, fromIntegral (k * 11 `rem` 17) / 8, if even k then 0 else -0.0] | k <- [0 .. 4999 :: Int] ]
    firstAt  = M.fromListWith min (zip spots [0 ..])
    withLow  = things [("Chair", chair), ("Chair_LOD1", cube)]
    wide     = things [("Chair", chair), ("Chair_PHYS", [boxPart 0 [0, 0, 0.5] [4, 4, 1]])]
    -- The lowest and the highest corner of each piece, read from the bytes.
    cornersOf plan = [ w | p <- planAssets plan, piece <- fst (hullsIn (plannedAsset p)), end <- [min, max], let Vec3 x y z = foldr1 (zipVec end) (map snd piece), w <- [x, y, z] ]

-- | Boxes of 1 m in a row, each with a mesh of its own.
boxes :: Int -> [(Text, [Part])]
boxes n = [ ("Box " <> T.pack (show k), [boxPart 0 [2 * fromIntegral k, 5, 0.5] [1, 1, 1]]) | k <- [1 .. n] ]

nearAll :: Double -> [Double] -> [Double] -> Bool
nearAll most a b = length a == length b && and (zipWith (\x y -> abs (x - y) <= most) a b)

detailFacts :: [(String, Bool)]
detailFacts =
  -- Half its diagonal is 0.7525 m. That times 4.3307, 16.3236 and 30.3153.
  [ ("details: a chair of 0.85 x 0.80 x 0.95 m", nearAll 0.001 (from (things [("Chair", [boxPart 0 [0, 0, 0.475] [0.85, 0.8, 0.95]])])) [0, 3.2589, 12.2834, 22.8121])
  -- Its high level would end at 0.375 m; below 2 m Linden's viewer counts the distance for less.
  , ("details: close by a level reaches further", nearAll 0.001 (from (things [("Dice", [boxPart 0 [0, 0, 0.05] [0.1, 0.1, 0.1]])])) [0, 0.9129, 1.7724, 2.6254])
  , ("details: the largest object decides", nearAll 0.001 (from (things [("Dice", [boxPart 0 [0, 0, 0.05] [0.1, 0.1, 0.1]]), ("Box", cube)])) [0, 3.7505, 14.1366, 26.2538])
  , ("details: clothes count with their wearer", nearAll 0.001 (from shirt) [0, 10.8269, 40.809, 75.7881])
  -- The chair has 60 triangles, the box 12. The medium level is missing: the next lower one is shown, not the better one.
  , ("details: what is shown where a level is missing", map detailTriangles (detailsOf (planOf withLow)) == [60, 12, 12, 12] && map detailOwn (detailsOf (planOf withLow)) == [True, False, True, False])
  , ("details: and which one that is", [ map (levelAt (planOf withLow) p) [0, 1, 4, 20, 500] | p <- planPlacements (planOf withLow) ] == [[HighBlock, HighBlock, LowBlock, LowBlock, LowBlock]])
  , ("details: the triangles of all objects are added up", map detailTriangles (detailsOf (planOf (things [("Box", cube), ("Chair", chair)]))) == replicate 4 72)
  -- Rings of 40.9, 613.6, 1963.5 and 100,326 square metres, and every level has the least weight there is.
  , ("details: what each level of a box of 1 m adds", nearAll 1.0e-6 (map detailShare (detailsOf (planOf (things [("Box", cube)])))) [0.000397363, 0.005960448, 0.019073432, 0.974568757])
  , ("details: nothing to show", detailsOf (Plan [] [] []) == [ Detail 0 0 False False 0 | _ <- [1 .. 4 :: Int] ])
  , ("details: 2,000 distances against the rule", null [ (metres, sizes) | seed <- [1 .. 2000], let (metres, sizes) = unGen distance (mkQCGen seed) 30, not (agrees metres sizes) ]) ]
  where
    from    = map detailFrom . detailsOf . planOf
    withLow = things [("Chair", chair), ("Chair_LOD1", cube)]
    -- All four levels are there, so each distance has its own. Only the size of the object changes.
    four    = planOf (things [ ("Chair" <> ending, cube) | ending <- ["", "_LOD2", "_LOD1", "_LOD0"] ])
    distance = do
      metres <- exp <$> choose (log 0.05, log 900)
      sizes  <- (\k a b c -> Vec3 (k * a) (k * b) (k * c)) . exp <$> choose (log 0.3, log 40) <*> choose (0.5, 1) <*> choose (0.5, 1) <*> choose (0.5, 1)
      pure (metres, sizes)
    agrees metres sizes = and
      [ close || levelAt plan p metres == seenFrom (sqrt (dot sizes sizes) / 2) metres
      | p <- planPlacements plan, let close = any (\edge -> edge > 0 && abs (metres / edge - 1) < 0.06) (map detailFrom (detailsOf plan)) ]
      where plan = four { planPlacements = [ p { placementScale = sizes } | p <- planPlacements four ] }

-- | The level that is seen from a distance: the rule in llvovolume.cpp:1517-1671, with the usual detail setting (1). It
-- rounds the radius and the distance to centimetres, which we do not, so close to a border the two may disagree.
seenFrom :: Double -> Double -> Block
seenFrom radius metres
  | angle <= 3  = LowestBlock
  | angle <= 6  = LowBlock
  | angle <= 24 = MediumBlock
  | otherwise   = HighBlock
  where
    far          = 0.9 * metres
    counted      = (if far < 2 then far * far / 2 else far) * pi / 3
    angle        = hundredths (fromIntegral (hundredths radius) / fromIntegral (hundredths counted))
    hundredths :: Double -> Int
    hundredths x = floor (min 1.0e6 (x * 100) + 0.5)

impactFacts :: Bend -> [(String, Bool)]
impactFacts how =
  -- What it takes to load a box: 0.06, the least there is. Its wrap has 8 points: 0.2 + 4 * 0.04 = 0.36.
  [ ("impact: a box: 0.06, 0.36 and 0.5, and a half is rounded up", is (planOf (things (boxes 1))) 1 0.06 (Just 0.36))
  , ("impact: three boxes: 0.18, 1.08 and 1.5", is (planOf (things (boxes 3))) 2 0.18 (Just 1.08))
  , ("impact: five boxes: 0.30, 1.80 and 2.5", is (planOf (things (boxes 5))) 3 0.3 (Just 1.8))
  , ("impact: 20 pickets: 12 pieces of 8 points are 4.32", let plan = shaped LooseParts (things [("Fence", fence)]) in is plan (rounded' (max 4.32 (loaded plan))) (loaded plan) (Just 4.32))
  -- 64 points: 0.2 + 60 * 0.04 = 2.6. It costs far more to load.
  , ("impact: a ball without lower levels", let plan = planOf (things [("Ball", [ball 300])]) in loaded plan > 5 && is plan (rounded' (loaded plan)) (loaded plan) (Just 2.6))
  , ("impact: only the server knows what exact triangles weigh", is (shaped ExactTriangles (things (boxes 3))) 2 0.18 Nothing)
  , ("impact: nothing is free", is (Plan [] [] []) 1 0 (Just 0)) ]
  where
    is plan about shape solid = let i = impact how plan in impactAbout i == about && nearAll 1.0e-6 [impactShape i] [shape] && isJust (impactSolid i) == isJust solid
                                  && nearAll 1.0e-6 (maybe [] pure (impactSolid i)) (maybe [] pure solid)
    rounded' x = floor (x + 0.5) :: Int
    -- With one level only, all four rings show it. 0.06 for each 16 bytes after the first 384.
    loaded plan = sum [ 0.06 * fromIntegral (max 16 (high - 384)) / 16 | p <- planAssets plan, let (high, _, _, _) = levelBytes (plannedAsset p) ] :: Double

-- ------------------------------------------------------------------------------------------------ words

-- | One of each refusal, and some of them twice because the words differ.
refusals :: [(Refused, Kind)]
refusals =
  [ (EmptyLevel HighBlock, NoTriangles), (EmptyLevel LowBlock, LevelEmpty), (OverEightFaces 9, TooManyMaterials), (HeavyFace HighBlock "wood" 70000, MaterialTooHeavy)
  , (HeavyFace PhysicsBlock "" 70000, SolidTooHeavy), (LongFace MediumBlock "wood" 3000000, MaterialTooHeavy), (LongFace PhysicsBlock "" 3000000, SolidTooHeavy)
  , (UnknownMaterial MediumBlock "Wood.001", LevelMaterial), (ExtraFace LowBlock "wood", LevelParts), (MissingWeights HighBlock "wood", PartWithoutBone), (UnknownJoint HighBlock 7, DamagedBones)
  , (OverJointLimit 120, TooManyBones), (EmptyPhysics, SolidEmpty), (BadPiece 1 3, SolidPiece), (FlatBones, BonesFlat), (FlatObject, FlatScale), (SecondLevel LowestBlock, LevelTwice), (HeavyWhole, TooManyPoints)
  , (HeavyAsset 9000000, ObjectHeavy) ]

wordFacts :: [(String, Bool)]
wordFacts =
  [ ("words: all 16 refusals are among ours", length (nub (map (takeWhile (/= ' ') . show . fst) refusals)) == 16)
  , ("words: each of them has some", all (\(why, kind) -> case told [("Chair", why)] of
      [Finding k MustFix ["Chair"] text fix] -> k == kind && good "1 object" text && not (null fix) && all (not . T.null) fix && not (any impolite (text : fix))
      _                                      -> False) refusals)
  , ("words: and for two objects", all (\(why, kind) -> case told [("Chair", why), ("Table", why)] of
      [Finding k MustFix ["Chair", "Table"] text _] -> k == kind && good "2 objects" text && not ("1 object" `T.isInfixOf` text)
      _                                             -> False) refusals)
  , ("words: one finding for each reason", map (\f -> (findingKind f, findingWhere f)) (told [("A", FlatBones), ("B", UnknownMaterial LowBlock "x"), ("C", FlatBones), ("D", UnknownMaterial MediumBlock "y")])
      == [(LevelMaterial, ["B", "D"]), (BonesFlat, ["A", "C"])])
  , ("words: the levels and the materials are named", case told [("B", UnknownMaterial LowBlock "Wood.001"), ("D", UnknownMaterial MediumBlock "mat_default")] of
      [f] -> all (`T.isInfixOf` findingText f) ["low level (_LOD1) and medium level (_LOD2)", "\"Wood.001\"", "a part without any material"]
      _   -> False)
  , ("words: the largest number is told", case told [("A", OverEightFaces 9), ("B", OverEightFaces 12)] of { [f] -> "(12)" `T.isInfixOf` findingText f; _ -> False })
  -- That this is true: UploadReadSelftest, "a copy has the lower levels of the first one".
  , ("words: only mirrored copies need levels of their own", case told [("A", HeavyWhole)] of { [f] -> any (good "only mirrored copies need levels of their own") (findingFix f); _ -> False })
  , ("words: how much room the largest one takes, and never just the limit", [ good size (findingText f) | (more, size) <- [(1, "(more than 8 MB)"), (3000000, "(11 MB)")], f <- told [("A", HeavyAsset (mostBytes + 1)), ("B", HeavyAsset (mostBytes + more))] ] == [True, True])
  , ("words: no more than 10,000 names", case told [ (T.pack (show k), FlatObject) | k <- [1 .. 12000 :: Int] ] of { [f] -> length (findingWhere f) == 10000 && good "12 thousand objects" (findingText f); _ -> False })
  , ("words: nothing refused, nothing told", null (told []))
  -- An object of nothing but lines has no part with triangles. It stops the upload only when nothing else is left.
  , ("words: lines without a surface stay behind", case refusedFindings (planOf (things [("Box", cube), ("Guide", [])])) of
      [Finding NoTriangles ShouldFix ["Guide"] text fix] -> good "1 object" text && good "It stays behind." text && not (null fix)
      _                                                  -> False)
  , ("words: also two of them", case refusedFindings (planOf (things [("Guide", []), ("Box", cube), ("Path", [])])) of
      [Finding NoTriangles ShouldFix ["Guide", "Path"] text _] -> good "2 objects" text && good "They stay behind." text
      _                                                        -> False)
  -- A wall of 60 m whose physics shape is as long and lies so many metres further along. One of 70 m is a thing for the checks.
  , ("words: too large only together with the physics shape", map (\(long, away) -> [ (findingKind f, findingLevel f, findingWhere f, good "64 m together" (findingText f) && good "(65 m)" (findingText f)) | f <- refusedFindings (planOf (wall long away)) ])
      [(60, 5), (60, 3.5), (70, 5)] == [[(TooLarge, MustFix, ["Wall"], True)], [], []] && map (\long -> TooLarge `elem` kindsOf (checkScene (wall long 5))) [60, 70] == [False, True])
  , ("words: unless nothing else is left", map (\f -> (findingKind f, findingLevel f, findingWhere f)) (refusedFindings (planOf (things [("Guide", [])]))) == [(NoTriangles, MustFix, ["Guide"])])
  , ("words: everything else stops the upload, whatever else could go up", and [ map findingLevel (refusedFindings (planOf (things [("Box", cube)])) { planRefused = [("Chair", why)] }) == [MustFix] | (why, _) <- refusals, why /= EmptyLevel HighBlock ])
  -- The checks tell these three as well, and the window drops the double by its kind.
  , ("words: the same kind as in the checks", and [ kindsOf (refusedFindings (planOf scene)) == [kind] && kind `elem` kindsOf (checkScene scene) | (scene, kind) <- [(manyMaterials, TooManyMaterials), (things [("Ball", [ball 65600])], MaterialTooHeavy), (manyBones, TooManyBones)] ]) ]
  where
    told found = refusedFindings (Plan [] [] found)
    good start text = start `T.isInfixOf` text
    impolite text = any (`T.isInfixOf` text) ["Second Life cannot", "Second Life can not", "  "]
    kindsOf = map findingKind
    wall long away = things [("Wall", [boxPart 0 [0, 0, 0] [long, 1, 3]]), ("Wall_PHYS", [boxPart 0 [away, 0, 0] [long, 1, 3]])]
    manyMaterials = (things [("Shelf", [ boxPart k [2 * fromIntegral k, 0, 0] [1, 1, 1] | k <- [0 .. 8] ])])
      { sceneMaterials = V.generate 9 (\k -> Material ("wood " <> T.pack (show k)) (1, 1, 1, 1) 0 1 (Vec3 0 0 0) Opaque False (-1) (-1) (-1) (-1)) }
    -- One triangle for each of 111 bones of the body.
    bones     = V.fromList (map (T.pack . jdName) (take 111 (V.toList defaultSkeleton)))
    manyBones = shirt { sceneSkins = V.singleton (Skin bones (V.map (const identity) bones) (V.map (const identity) bones)), sceneMeshes = V.singleton (Mesh "" [tangle]) }
    tangle    = (partOf (-1) (concat [ [[k, 0, 0], [k + 0.5, 0, 0], [k, 0.5, 0.5]] | k <- map fromIntegral [0 .. 110 :: Int] ]) [] [] [0 .. 332])
      { partJoints = VS.generate (4 * 333) (\i -> if i `rem` 4 == 0 then fromIntegral (i `quot` 12) else 0), partWeights = VS.generate (4 * 333) (\i -> if i `rem` 4 == 0 then 1 else 0) }

-- ------------------------------------------------------------------------------------------------ speed

-- | Milliseconds for one object of 204,800 triangles: a box for it, its loose parts, and to find out what it offers.
speed :: IO [Double]
speed = do
  _ <- evaluate (weight plan)
  mapM timed [ weight (withSolid OneBox scene plan), weight (withSolid LooseParts scene plan), length (offered scene plan) ]
  where
    scene  = (things [("Hills", [])]) { sceneMeshes = V.singleton hills }
    plan   = planOf scene
    weight = sum . map (\p -> BS.length (assetBytes (plannedAsset p)) + sum (assetHulls (plannedAsset p))) . planAssets
    timed answer = do
      t0 <- getMonotonicTimeNSec
      _  <- evaluate answer
      t1 <- getMonotonicTimeNSec
      pure (fromIntegral (t1 - t0) / 1.0e6)

-- ------------------------------------------------------------------------------------------------ the run

main :: IO ()
main = run `catch` \e -> case fromException e of
  Just code -> throwIO (code :: ExitCode)
  Nothing   -> putStrLn ("UPLOAD_SOLID_SELFTEST CRASH " ++ take 400 (show (e :: SomeException))) >> exitWith (ExitFailure 3)

run :: IO ()
run = do
  hSetEncoding stdout utf8
  args <- getArgs
  let how     = case [ b | (a, b, _) <- bends, a `elem` args ] of { b : _ -> b; [] -> NoBend }
      count   = case [ n | (a, d) <- zip args (drop 1 args), a == "--scenes", (n, "") <- reads d ] of { n : _ -> n; [] -> 1000 }
      strange = [ a | a <- args, "--" `isPrefixOf` a, a `notElem` ("--scenes" : [ s | (s, _, _) <- bends ]) ]
  unless (null strange) (putStrLn ("UPLOAD_SOLID_SELFTEST unknown switch " ++ unwords strange) >> exitWith (ExitFailure 3))
  if how /= NoBend then finish (mistakes how) "" else do
    let results = randomScenes NoBend count
        scenes  = map ("random scenes: " ++) (concatMap fst results)
        facts   = concat [offerFacts, shapeFacts, detailFacts, impactFacts NoBend, wordFacts]
        with solid = length (filter ((solid `elem`) . snd) results)
        -- Each mistake has to be noticed, and first by the rule that is there for it.
        missed  = [ switch ++ " is not noticed by the rule for " ++ rule ++ ", but: " ++ show (take 1 noticed) | (switch, b, rule) <- bends, let noticed = mistakes b, not (any (hasRule rule) (take 1 noticed)) ]
        -- So that the scenes really try what they are there for.
        rare    = [ "too few scenes: " ++ show (with solid) ++ " with " ++ show solid | solid <- [FromFile, LooseParts], count >= 1000, with solid < 250 ]
    times <- speed
    putStrLn ("  204,800 triangles: " ++ concat (zipWith (\what t -> what ++ " " ++ showFFloat (Just 0) t " ms") ["a box", ", loose parts", ", the offer"] times))
    finish (scenes ++ [ "fact: " ++ name | (name, False) <- facts ] ++ map ("bent: " ++) missed ++ rare ++ [ "speed: a box for 204,800 triangles takes " ++ show t ++ " ms" | t <- take 1 times, t > 500 ])
           ("scenes=" ++ show count ++ " loose=" ++ show (with LooseParts) ++ " files=" ++ show (with FromFile) ++ " bent=" ++ show (length bends) ++ " facts=" ++ show (length facts))
  where
    -- A complaint reads "random scenes: scene 12: LooseParts: rule: what is wrong", or "fact: rule: what".
    hasRule rule complaint = (": " ++ rule ++ ": ") `isInfixOf` complaint
    mistakes how
      | how == SumOfAll = [ "fact: " ++ name | (name, False) <- impactFacts how ]
      | otherwise       = map ("random scenes: " ++) (concatMap fst (randomScenes how 60))

-- | One line at the end. A bad run lists what is wrong first, and the last line names the first of it.
finish :: [String] -> String -> IO ()
finish wrong told = case wrong of
  []        -> putStrLn ("UPLOAD_SOLID_SELFTEST PASS " ++ told)
  first : _ -> do
    forM_ (take 20 wrong) (putStrLn . ("  WRONG " ++) . take 300)
    putStrLn ("UPLOAD_SOLID_SELFTEST FAIL " ++ take 300 first)
    exitWith (ExitFailure 1)
