{-# LANGUAGE OverloadedStrings #-}
-- | The writer of mesh assets (Viewer.Upload.Encode) with its proof, the rig, the plan and the cost.
--
-- 1. Random models of all sizes, with and without normals, UVs, levels, bones and physics: the proof has nothing to say,
--    and no number is further from the right one than rounding explains.
-- 2. Small cases whose exact numbers were worked out by hand from the source of the Second Life Viewer.
-- 3. Random skeletons on the body that our viewer draws: every point lands where the file shows it. Random scenes: every
--    object lands where it stood, with the right side in front.
-- 4. --neg-...: the bytes are bent the way a bug would bend them, and the test must FAIL. A good run tries all of them.
-- 5. --set <folder>: files made by Blender, one line for each. --out <folder>: their assets and a plan.json for a checker
--    that does not know our code.
--
-- Exit 0 = good, 1 = something is wrong, 3 = this program crashed or the set is not there.
module Main (main) where

import qualified Codec.Compression.Zlib as Zlib
import Control.Exception (SomeException, catch, evaluate, fromException, throwIO)
import Control.Monad (forM, forM_, unless, when)
import Data.Bits (shiftR, xor, (.&.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.IntSet as IS
import Data.List (isInfixOf, isPrefixOf, nub, sort, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import Data.Word (Word16, Word8)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Float (double2Float, float2Double)
import Linear (M44, V3(..), V4(..))
import Numeric (showFFloat)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, listDirectory)
import System.Environment (getArgs)
import System.Exit (ExitCode(..), exitWith)
import System.FilePath (takeBaseName, takeExtension, (</>))
import System.IO (hSetEncoding, stdout, utf8)
import Test.QuickCheck hiding ((.&.))
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)

import LLCommon.LLSD (LLSD(..), llsdArray, llsdMap)
import LLCommon.LLSDSerialize (binaryHeader, deserializeBinary, deserializeBinaryConsumed, serializeBinary)
import Renderer.Types (PBRVertex(..))
import UploadScenes
import Viewer.MeshDecode (BoneWeight(..), MeshLOD(..), MeshSubmesh(..), SkinInfo(..), decodeMeshAssetSingleLOD)
import Viewer.Skeleton (JointDef(..), attachmentPelvisOffset, attachmentPointNames, defaultRestWorldMatricesCvScaled, defaultSkeleton, lookupJointIndex, lookupJointWorldPos)
import Viewer.Upload.Cost
import Viewer.Upload.Encode
import Viewer.Upload.Glb (Limits(maxPoints, maxTriangles), defaultLimits, readModelFile)
import Viewer.Upload.Model
import Viewer.Upload.Plan
import Viewer.Upload.Prove (Off(..), differences)
import Viewer.Upload.Rig
import Viewer.Upload.Shape (Box(..), boxAround, nearlyFlat, smoothNormals, zipVec)

-- ------------------------------------------------------------------------------------------------ 4. bent assets

data Bend = NoBend | Endian | Offsets | EndByte | SwapUv | OwnBox | FileOrder | NoFlip | TurnedBind | ShortWrap
  deriving (Show, Eq, Enum, Bounded)

-- | The switch for each bend, and the rule that has to notice it.
bends :: [(String, Bend, String)]
bends =
  [ ("--neg-endian", Endian, "positions"), ("--neg-offsets", Offsets, "offsets"), ("--neg-end-byte", EndByte, "weights"), ("--neg-swap-uv", SwapUv, "uvs")
  , ("--neg-own-box", OwnBox, "positions"), ("--neg-order", FileOrder, "faces"), ("--neg-winding", NoFlip, "winding"), ("--neg-bind", TurnedBind, "inverse binds")
  , ("--neg-wrap", ShortWrap, "physics") ]

-- | The blocks of an asset, unpacked, in the order of the file. Written from the format, not with the code under test.
rawBlocks :: Asset -> [(String, BS.ByteString)]
rawBlocks asset = case deserializeBinaryConsumed (assetBytes asset) of
  Right (LLSDMap header, start) ->
    [ (name, unzipped (BS.take (fromIntegral size) (BS.drop (start + fromIntegral offset) (assetBytes asset))))
    | name <- ["skin", "physics_convex"] ++ levelNames ++ ["physics_mesh"], Just (LLSDMap place) <- [M.lookup name header]
    , Just (LLSDInteger offset) <- [M.lookup "offset" place], Just (LLSDInteger size) <- [M.lookup "size" place] ]
  _ -> []
  where unzipped = BL.toStrict . Zlib.decompress . BL.fromStrict

apart :: Asset -> [(String, LLSD)]
apart asset = [ (name, value) | (name, bytes) <- rawBlocks asset, Right value <- [deserializeBinary bytes] ]

levelNames :: [String]
levelNames = ["lowest_lod", "low_lod", "medium_lod", "high_lod"]

-- | Blocks put together to an asset again. The header counts from its own end, or by mistake from the start of the file.
together :: Bool -> Asset -> [(String, LLSD)] -> Asset
together fromStart asset blocks = asset { assetBytes = BS.concat (header : map snd packed), assetBlocks = [ (T.pack name, BS.length b) | (name, b) <- packed ] }
  where
    packed   = [ (name, BL.toStrict (Zlib.compress (BL.fromStrict (unnamed value)))) | (name, value) <- blocks ]
    header   = headerWith (if fromStart then BS.length (headerWith 0) else 0)
    headerWith more = unnamed (llsdMap [ (name, llsdMap [("offset", whole (start + more)), ("size", whole (BS.length b))]) | ((name, b), start) <- zip packed (scanl (+) 0 (map (BS.length . snd) packed)) ])
    whole n  = LLSDInteger (fromIntegral n)

-- | Binary LLSD without the line that names the format.
unnamed :: LLSD -> BS.ByteString
unnamed = BS.drop (BS.length binaryHeader) . serializeBinary

bend :: Bend -> Source -> Asset -> Asset
bend how source asset = case how of
  NoBend     -> asset
  NoFlip     -> asset     -- this one is a mistake in the plan, see 'bendPlan'
  Offsets    -> together True asset blocks
  Endian     -> rebuilt (onFaces levelNames (M.adjust (onBytes (inGroups 2 reverse)) "Position"))
  EndByte    -> rebuilt (onFaces levelNames (M.adjust (onBytes (withoutMarks 0)) "Weights"))
  SwapUv     -> rebuilt (onFaces levelNames (M.adjust (onBytes (inGroups 4 (\b -> drop 2 b ++ take 2 b))) "TexCoord0" . M.adjust (onMap (M.map (onList reverse))) "TexCoord0Domain"))
  OwnBox     -> rebuilt (onFaces (take 3 levelNames) (M.adjust (onMap ownBox) "PositionDomain"))
  FileOrder  -> (rebuilt [ (name, if name `elem` levelNames then onList inFile value else value) | (name, value) <- blocks ]) { assetFaces = inFile (assetFaces asset) }
  ShortWrap  -> (rebuilt [ (name, if name == "physics_convex" then onMap (M.adjust (onBytes (\b -> take (length b - 6) b)) "BoundingVerts") value else value) | (name, value) <- blocks ])
                  { assetHulls = case assetHulls asset of { [n] -> [n - 1]; hulls -> hulls } }
  TurnedBind -> rebuilt [ (name, if name == "skin" then onMap (M.adjust (onList (map (onList turned))) "inverse_bind_matrix") value else value) | (name, value) <- blocks ]
  where
    blocks  = apart asset
    rebuilt = together False asset
    onFaces names f = [ (name, if name `elem` names then onList (map (onMap f)) value else value) | (name, value) <- blocks ]
    -- A level that was squeezed by its own box says that it fills the whole cube.
    ownBox d = case (M.lookup "Min" d, M.lookup "Max" d) of
      (Just (LLSDArray lows), Just (LLSDArray highs)) ->
        let fill end = llsdArray [ if low == high then low else LLSDReal end | (low, high) <- zip (V.toList lows) (V.toList highs) ]
        in M.fromList [("Min", fill (-0.5)), ("Max", fill 0.5)]
      _ -> d
    -- The place in the file of each face of the asset.
    places = map snd (sortOn (faceKey . fst) (zip (map (nameIn (sourceNames source) . partMaterial) (meshParts (levelHigh (sourceLevels source)))) [0 :: Int ..]))
    inFile :: [a] -> [a]
    inFile faces = map snd (sortOn fst (zip places faces))
    turned m = [ m !! (4 * c + r) | length m == 16, r <- [0 .. 3], c <- [0 .. 3] ]

onMap :: (M.Map String LLSD -> M.Map String LLSD) -> LLSD -> LLSD
onMap f v = case v of { LLSDMap m -> LLSDMap (f m); _ -> v }

onList :: ([LLSD] -> [LLSD]) -> LLSD -> LLSD
onList f v = case v of { LLSDArray a -> llsdArray (f (V.toList a)); _ -> v }

onBytes :: ([Word8] -> [Word8]) -> LLSD -> LLSD
onBytes f v = case v of { LLSDBinary b -> LLSDBinary (BS.pack (f (BS.unpack b))); _ -> v }

inGroups :: Int -> ([Word8] -> [Word8]) -> [Word8] -> [Word8]
inGroups n f bytes = case splitAt n bytes of
  (group, more) | length group == n -> f group ++ inGroups n f more
  _                                 -> []

-- | Weights without the mark that ends a point with fewer than four joints.
withoutMarks :: Int -> [Word8] -> [Word8]
withoutMarks count bytes = case bytes of
  _ | count == 4       -> withoutMarks 0 bytes
  0xFF : more          -> withoutMarks 0 more
  j : a : b : more     -> j : a : b : withoutMarks (count + 1) more
  _                    -> []

-- ------------------------------------------------------------------------------------------------ 1. random models

-- | A model of any size and shape. Its points come from a small pool, so that many of them lie at the same place.
genSource :: Gen Source
genSource = do
  size      <- elements [0.001, 0.05, 1, 3, 60]
  squash    <- vectorOf 3 (frequency [(6, choose (0.1, 1)), (1, pure 0), (1, pure 0.000001)])
  middle    <- frequency [(2, pure [0, 0, 0]), (1, vectorOf 3 (choose (-30, 30)))]
  pool      <- choose (3, 40) >>= \n -> vectorOf n (genPoint size squash middle)
  joints    <- frequency [(2, pure 0), (1, elements [1, 2, 5, 40, 110])]
  materials <- choose (1, 8) >>= \n -> vectorOf n (choose (-1, 5))
  names     <- vectorOf 6 (elements ["wood", "Wood", "Brass", "fabric", "fabric_2", "Fabric.001", "leather", "T\252r", ""])
  high      <- mapM (genPart pool joints) materials
  lower     <- vectorOf 3 (frequency [(1, pure Nothing), (2, Just <$> genLevel pool joints materials)])
  physics   <- genPhysics size middle
  worn      <- if joints == 0 then pure Nothing else Just <$> genSkin joints
  let level k = Mesh "" <$> (fromMaybe Nothing (lookup k (zip [0 :: Int ..] lower)))
  pure (Source (Levels (Mesh "" high) (level 0) (level 1) (level 2)) physics worn (V.fromList names))

-- | Some of the parts of the high level, with other triangles.
genLevel :: [[Float]] -> Int -> [Int] -> Gen [Part]
genLevel pool joints materials = do
  some <- sublistOf materials `suchThat` (not . null)
  n    <- choose (3, length pool)
  mapM (genPart (take n pool) joints) some

genSkin :: Int -> Gen WornSkin
genSkin count = do
  binds   <- vectorOf count genPlace
  offsets <- frequency [(1, Just . V.fromList <$> vectorOf count (Vec3 <$> choose (-1, 1) <*> choose (-1, 1) <*> choose (-1, 1))), (1, pure Nothing)]
  lock    <- arbitrary
  lift    <- choose (-3, 3)
  pure (WornSkin (V.generate count (\k -> "joint-" <> T.pack (show k))) (V.fromList binds) offsets (isJust offsets && lock) (if isJust offsets then lift else 0))

-- | A move, a turn and a scale, sometimes another one for each axis.
genPlace :: Gen Affine
genPlace = do
  move  <- Vec3 <$> choose (-5, 5) <*> choose (-5, 5) <*> choose (-5, 5)
  turn  <- genTurn
  k     <- choose (0.3, 2)
  sizes <- frequency [(1, pure (Vec3 k k k)), (1, Vec3 k <$> choose (0.3, 2) <*> choose (0.3, 2))]
  pure (fromTRS move turn sizes)

genPhysics :: Double -> [Double] -> Gen Physics
genPhysics size middle = frequency [(3, OneHull <$> elements [0, 4, 8, 11, 14, 30, 64, 1000]), (1, Pieces <$> (choose (1, 3) >>= \k -> vectorOf k piece)), (1, exact)]
  where
    piece = elements [4, 5, 60, 256] >>= \n -> VS.fromList . concat <$> vectorOf n (genPoint size [1, 1, 1] middle)
    -- One large triangle is always among them, because small ones may all be too flat.
    exact = do
      p <- (\pool -> genPart pool 0 (-1)) =<< vectorOf 12 (genPoint size [1, 1, 1] middle)
      let n     = vertexCount p
          large = [ zipWith (\m u -> double2Float (m + size * u)) middle c | c <- [[-0.5, -0.5, -0.5], [0.5, -0.5, 0], [0, 0.5, 0.5]] ]
      pure (Exact (Mesh "" [p { partPositions = partPositions p <> VS.fromList (concat large), partNormals = VS.empty, partUvs = VS.empty
                              , partIndices = partIndices p <> VS.fromList (map fromIntegral [n, n + 1, n + 2]) }]))

-- | What is wrong with a model that went through the writer, and how far its numbers are off.
checkSource :: Bend -> Source -> ([String], Off)
checkSource how source = case encode source of
  Left why    -> (["refused: " ++ show why], mempty)
  Right asset ->
    let bent = bend how source asset
        off  = foldMap snd (differences source bent)
    in (map T.unpack (prove source bent) ++ tooFar off, off)

-- | The bounds that rounding explains: half a step for positions and UVs; for a normal half a step on each axis, 0.00151
-- degrees; for a weight one of 65535 (all are rounded down, then some get one more).
tooFar :: Off -> [String]
tooFar off = [ rule ++ ": off by " ++ show x ++ ", " ++ show most ++ " is what rounding explains"
             | (rule, x, most) <- [("positions", offPosition off, 0.51), ("uvs", offUv off, 0.51), ("normals", offNormal off, 0.0016), ("weights", offWeight off, 1.05)], not (x <= most) ]

-- | What is wrong with each random model, and how far its numbers are off. Each is worked out completely before the next
-- one, so that no model stays in memory.
randomModels :: Bend -> Int -> [([String], Off)]
randomModels how count = foldr (\seed more -> let result = one seed in result `seq` (result : more)) [] [1 .. count]
  where one seed = let (wrong, off) = checkSource how (unGen genSource (mkQCGen seed) 30)
                       said         = [ "model " ++ show seed ++ ": " ++ w | w <- take 3 wrong ]
                   in foldr seq off (concat said) `seq` (said, off)

-- ------------------------------------------------------------------------------------------------ 2. exact numbers

solo :: [Part] -> Source
solo parts = Source (Levels (Mesh "" parts) Nothing Nothing Nothing) (OneHull usualWrap) Nothing (V.fromList ["wood", "Brass", "fabric"])

withLow :: [Part] -> Source -> Source
withLow parts s = s { sourceLevels = (sourceLevels s) { levelLow = Just (Mesh "" parts) } }

withPhysics :: Physics -> Source -> Source
withPhysics physics s = s { sourcePhysics = physics }

-- | A triangle of 2 x 4 m on the ground.
corner3 :: [[Double]]
corner3 = [[0, 0, 0], [2, 0, 0], [0, 4, 0]]

theTriangle :: Source
theTriangle = solo [partOf 0 corner3 (replicate 3 [0, 0, 1]) [[0, 0], [1, 0], [0, 1]] [0, 1, 2]]

-- | Its high level byte by byte, as llmodel.cpp:874-1103 writes it. The box is 2 x 4 m and has no height, so its
-- middle is (1, 2, 0) and its size (2, 4, 0.04); the points go to the corners of the cube, and all heights are 0.
triangleBytes :: BS.ByteString
triangleBytes = BS.concat
  [ "[\0\0\0\1", "{\0\0\0\7"
  , "k\0\0\0\6Normal", "b\0\0\0\x12", "\0\x80\0\x80\xFF\xFF", "\0\x80\0\x80\xFF\xFF", "\0\x80\0\x80\xFF\xFF"     -- 0 is 32768, 1 is 65535
  , "k\0\0\0\x0FNormalizedScale", "[\0\0\0\3", "r\x40\0\0\0\0\0\0\0", "r\x40\x10\0\0\0\0\0\0", "r\x3F\xA4\x7A\xE1\x47\xAE\x14\x7B", "]"
  , "k\0\0\0\8Position", "b\0\0\0\x12", "\0\0\0\0\0\0", "\xFF\xFF\0\0\0\0", "\0\0\xFF\xFF\0\0"
  , "k\0\0\0\x0EPositionDomain", "{\0\0\0\2", "k\0\0\0\3Max[\0\0\0\3", half, half, nought, "]", "k\0\0\0\3Min[\0\0\0\3", minusHalf, minusHalf, nought, "]", "}"
  , "k\0\0\0\9TexCoord0", "b\0\0\0\x0C", "\0\0\0\0", "\xFF\xFF\0\0", "\0\0\xFF\xFF"
  , "k\0\0\0\x0FTexCoord0Domain", "{\0\0\0\2", "k\0\0\0\3Max[\0\0\0\2", one, one, "]", "k\0\0\0\3Min[\0\0\0\2", nought, nought, "]", "}"
  , "k\0\0\0\x0CTriangleList", "b\0\0\0\6", "\0\0\1\0\2\0"
  , "}", "]" ]
  where
    one       = "r\x3F\xF0\0\0\0\0\0\0"
    half      = "r\x3F\xE0\0\0\0\0\0\0"
    minusHalf = "r\xBF\xE0\0\0\0\0\0\0"
    nought    = "r\0\0\0\0\0\0\0\0"

-- | The asset of a good model, or nothing.
made :: Source -> Maybe Asset
made = either (const Nothing) Just . encode

-- | The faces of one level of the asset; for a block that is a map, that map.
mapsIn :: String -> Source -> [M.Map String LLSD]
mapsIn name source = case lookup name . apart =<< made source of
  Just (LLSDArray faces) -> [ m | LLSDMap m <- V.toList faces ]
  Just (LLSDMap m)       -> [m]
  _                      -> []

bytesIn :: String -> M.Map String LLSD -> BS.ByteString
bytesIn key m = case M.lookup key m of { Just (LLSDBinary b) -> b; _ -> "" }

numbersIn :: LLSD -> [Double]
numbersIn v = case v of
  LLSDReal x  -> [x]
  LLSDArray a -> concatMap numbersIn (V.toList a)
  _           -> []

-- | The domain of the positions of each face, lowest corner first.
domainsIn :: String -> Source -> [[Double]]
domainsIn name source = [ concat [ maybe [] numbersIn (M.lookup end d) | end <- ["Min", "Max"] ] | m <- mapsIn name source, Just (LLSDMap d) <- [M.lookup "PositionDomain" m] ]

-- | Each point follows some joints with these weights.
tied :: [([Word16], [Float])] -> Part -> Part
tied ties p = p { partJoints = VS.fromList (concatMap (filled . fst) ties), partWeights = VS.fromList (concatMap (filled . snd) ties) }
  where filled xs = take 4 (xs ++ repeat 0)

-- | A skin with so many joints that all stand at 0.
plainSkin :: Int -> WornSkin
plainSkin n = WornSkin (V.generate n (\k -> "joint-" <> T.pack (show k))) (V.replicate n identity) Nothing False 0

-- | A round surface with so many points, all of them used.
fan :: Int -> Part
fan n = partOf 0 [ [cos a, sin a, 0] | k <- [0 .. n - 1], let a = 2 * pi * fromIntegral k / fromIntegral n ] (replicate n [0, 0, 1]) [] (concat [ [0, k, k + 1] | k <- [1 .. n - 2] ])

formatFacts :: [(String, Bool)]
formatFacts =
  [ ("the bytes of a triangle", (lookup "high_lod" . rawBlocks <$> made theTriangle) == Just (Just triangleBytes))
  , ("the header of a triangle", maybe False headerFits (made theTriangle))
  , ("the wrap of a triangle is its three points", [ sort (chunks 6 (bytesIn "BoundingVerts" m)) | m <- mapsIn "physics_convex" theTriangle ] == [["\0\0\0\0\0\0", "\0\0\xFF\xFF\0\0", "\xFF\xFF\0\0\0\0"]])
  , ("the blocks of a box have 159 and 537 bytes", (map (BS.length . snd) . rawBlocks <$> made (solo [cube])) == Just [159, 537])
  -- One box for everything (rule 1).
  , ("a level that has lost its right half stays on the left", placeOf' halved == Just (Vec3 1 1 1, Vec3 2 2 2)
      && domainsIn "high_lod" halved == [[-0.5, -0.5, -0.5, 0.5, 0.5, 0.5]] && domainsIn "low_lod" halved == [[-0.5, -0.5, -0.5, 0, 0.5, 0.5]])
  , ("a wide physics shape makes the box wide", placeOf' wide == Just (Vec3 1 1 1, Vec3 4 2 2) && domainsIn "high_lod" wide == [[-0.25, -0.5, -0.5, 0.25, 0.5, 0.5]])
  , ("the box of a sheet of 0.005 mm is a hundredth of its length thick", fmap (\(_, Vec3 _ _ z) -> z) (placeOf' sheet) == Just 0.04 && domainsIn "high_lod" sheet == [[-0.5, -0.5, 0, 0.5, 0.5, 0]])
  -- Normals (rule 2).
  , ("a slanted normal in a box of 2 x 4 x 1", map (bytesIn "Normal") (mapsIn "high_lod" (solo [partOf 0 corner3 (replicate 3 [sqrt 0.5, sqrt 0.5, 0]) [] [0, 1, 2]])) == [BS.concat (replicate 3 "\x3E\xB9\x7C\xF2\0\x80")])
  , ("normals that we make: a large triangle pulls more than a small one, and there is no seam", zipWith nearList (map (map float2Double . VS.toList) (smoothNormals roof))
      [[0, 2 / sqrt 5, 1 / sqrt 5, 0, 2 / sqrt 5, 1 / sqrt 5, 0, 0, 1], [0, 2 / sqrt 5, 1 / sqrt 5, 0, 1, 0, 0, 2 / sqrt 5, 1 / sqrt 5]] == [True, True])
  , ("without UVs all of them are 0", [ (bytesIn "TexCoord0" m, maybe [] numbersIn (M.lookup "Min" d), maybe [] numbersIn (M.lookup "Max" d)) | m <- mapsIn "high_lod" (solo [cube]), Just (LLSDMap d) <- [M.lookup "TexCoord0Domain" m] ]
      == [(BS.replicate 32 0, [0, 0], [0, 0])])
  -- Faces (rule 3).
  , ("faces lie in the order of their names", (assetFaces <$> made four) == Just [1, 1, 2, 0])
  , ("a letter comes before an underscore", (assetFaces <$> made (solo [cube, cube { partMaterial = 1 }]) { sourceNames = V.fromList ["a_", "ab"] }) == Just [1, 0])
  , ("a level keeps the places of faces that it does not show", map (M.member "NoGeometry") (mapsIn "low_lod" (withLow [cube { partMaterial = 2 }] four)) == [True, True, False, True])
  , ("two materials with one name keep apart", encode (withLow [tall, cube] twins) == encode (withLow [cube, tall] twins) && isJust (made (withLow [tall, cube] twins)) && proven (withLow [tall, cube] twins))
  , ("a level with a material of its own", encode (withLow [cube { partMaterial = 2 }] (solo [cube])) == Left (UnknownMaterial LowBlock "fabric"))
  , ("a level with a part too many", encode (withLow [cube, cube] (solo [cube])) == Left (ExtraFace LowBlock "wood"))
  , ("a level without a triangle", encode (withLow [cube { partIndices = VS.fromList [1, 1, 2] }] (solo [cube])) == Left (EmptyLevel LowBlock))
  , ("a model without a triangle", encode (solo []) == Left (EmptyLevel HighBlock))
  -- Limits, loose points, doubled corners (rule 4).
  , ("9 faces are one too many", encode (solo (replicate 9 cube)) == Left (OverEightFaces 9))
  , ("8 faces", (length . assetFaces <$> made (solo (replicate 8 cube))) == Just 8)
  , ("65,536 points are one too many", encode (solo [fan 65536]) == Left (HeavyFace HighBlock "wood" 65536))
  , ("65,535 points", proven (solo [fan 65535]))
  , ("an asset may have so many bytes and not one more", case made (solo [cube]) of
      Just a  -> let n = BS.length (assetBytes a) in [encodeWithin n (solo [cube]), encodeWithin (n - 1) (solo [cube])] == [Right a, Left (HeavyAsset n)]
      Nothing -> False)
  -- Eight full materials and a low level of one: about 10 MB, and nothing of it can be packed.
  , ("a model that takes more than 8 MB is refused", case encode (withLow [noise 0] (solo (map noise [0 .. 7]))) of { Left (HeavyAsset n) -> n > 8 * 1048576; _ -> False })
  -- Seven of them take 7.9 MB, and exact triangles as physics shape half a MB.
  , ("the same when only the physics shape has changed", let light = solo (map noise [0 .. 6]) in
      case made light >>= either Just (const Nothing) . rewrapped (withPhysics (Exact (Mesh "" [noise 7])) light) of { Just (HeavyAsset n) -> n > 8 * 1048576; _ -> False })
  , ("a loose point and a triangle that uses one point twice", [ (BS.length (bytesIn "Position" m), bytesIn "TriangleList" m) | m <- mapsIn "high_lod" (solo [loose]) ] == [(24, "\0\0\1\0\2\0\2\0\1\0\3\0")])
  -- Weights (rule 6): number of the joint, weight, 0xFF at the end if there are fewer than four.
  , ("the bytes of weights", map (bytesIn "Weights") (mapsIn "high_lod" weighted) == [BS.concat
      [ "\0\xFF\xFF\xFF", "\0\0\x80\1\xFF\x7F\xFF", "\0\0\x40\1\0\x40\2\0\x40\3\xFF\x3F", "\0\xFF\xFF\xFF", "\0\xBD\xFF\1\x42\0\xFF"
      , "\0\x66\x66\1\xCD\x4C\2\x33\x33\3\x99\x19", "\0\x33\xB3\1\x33\x33\2\x99\x19\xFF" ]])
  , ("111 joints are one too many", encode weighted { sourceSkin = Just (plainSkin 111) } == Left (OverJointLimit 111))
  , ("a joint that the skin does not have", encode weighted { sourceSkin = Just (plainSkin 3) } == Left (UnknownJoint HighBlock 3))
  , ("a worn model without weights", encode (solo [cube]) { sourceSkin = Just (plainSkin 3) } == Left (MissingWeights HighBlock "wood")) ]
  where
    cube   = boxPart 0 [1, 1, 1] [2, 2, 2]
    -- 65,535 points that lie anywhere, each used once.
    noise :: Int -> Part
    noise k = (partOf 0 [] [] [] []) { partPositions = anything 3 k, partNormals = VS.map (subtract 0.5) (anything 3 (k + 8)), partUvs = anything 2 (k + 16), partIndices = VS.generate 65535 fromIntegral }
    anything :: Int -> Int -> VS.Vector Float
    anything width k = VS.generate (width * 65535) $ \i ->
      let a = (i + 1000003 * k) * 6364136223846793005
          b = (a `xor` (a `shiftR` 31)) * 7046029254386353131
      in fromIntegral ((b `shiftR` 33) .&. 65535) / 65536
    halved = withLow [boxPart 0 [0.5, 1, 1] [1, 2, 2]] (solo [cube])
    wide   = withPhysics (Exact (Mesh "" [boxPart 0 [1, 1, 1] [4, 2, 2]])) (solo [cube])
    sheet  = solo [partOf 0 [[0, 0, 3], [2, 0, 3.000005], [0, 4, 3]] [] [] [0, 1, 2]]
    tall   = (boxPart 0 [1, 1, 5] [2, 2, 1]) { partMaterial = 1 }
    twins  = (solo [cube, tall]) { sourceNames = V.fromList ["same", "same"] }
    four   = solo [cube, cube { partMaterial = 1 }, cube { partMaterial = 2 }, cube { partMaterial = 1 }]
    loose  = partOf 0 [[0, 0, 0], [1, 0, 0], [0, 1, 0], [9, 9, 9], [1, 1, 0]] [] [] [0, 1, 2, 0, 0, 1, 2, 1, 4]
    -- The first triangle lies on the ground, the second stands on one of its sides and is twice as large.
    roof   = [partOf 0 [[0, 0, 0], [1, 0, 0], [0, 1, 0]] [] [] [0, 1, 2], partOf 1 [[0, 0, 0], [0, 0, 2], [1, 0, 0]] [] [] [0, 1, 2]]
    weighted = (solo [tied ties (partOf 0 (take 7 (cycle (corner3 ++ [[1, 1, 1]]))) [] [] [0, 1, 2, 3, 4, 5, 4, 5, 6])]) { sourceSkin = Just (plainSkin 4) }
    ties = [ ([0 .. fromIntegral (length ws) - 1], ws) | ws <- [[1], [0.5, 0.5], [0.25, 0.25, 0.25, 0.25], [0.9995, 0.0005], [0.999, 0.001], [0.4, 0.3, 0.2, 0.1], [0.7, 0.2, 0.1]] ]

-- | Two entries, each with a place and a size, and nothing else: 110 bytes.
headerFits :: Asset -> Bool
headerFits asset = case (deserializeBinaryConsumed (assetBytes asset), assetBlocks asset) of
  (Right (header, 110), [("physics_convex", convex), ("high_lod", high)]) ->
    header == llsdMap [("high_lod", place convex high), ("physics_convex", place 0 convex)] && BS.length (assetBytes asset) == 110 + convex + high
  _ -> False
  where
    place :: Int -> Int -> LLSD
    place start size = llsdMap [("offset", LLSDInteger (fromIntegral start)), ("size", LLSDInteger (fromIntegral size))]

placeOf' :: Source -> Maybe (Vec3, Vec3)
placeOf' source = (\a -> (assetCentre a, assetSize a)) <$> made source

proven :: Source -> Bool
proven source = maybe False (null . prove source) (made source)

chunks :: Int -> BS.ByteString -> [BS.ByteString]
chunks n b = if BS.null b then [] else let (first, more) = BS.splitAt n b in first : chunks n more

nearList :: [Double] -> [Double] -> Bool
nearList a b = length a == length b && and (zipWith (\x y -> abs (x - y) < 1.0e-6) a b)

-- | How many points the wrap of a shape has, for this limit. Nothing = the proof has something to say.
wrapFor :: Int -> Part -> Maybe [Int]
wrapFor limit part = if proven source then assetHulls <$> made source else Nothing
  where source = withPhysics (OneHull limit) (solo [part])

-- | A box whose sides are cut into 4 x 4 fields, so that many points lie on every side. The corners come last.
manyPoints :: [Double] -> Part
manyPoints sides = partOf 0 (sortOn (length . filter ((== 0.5) . abs)) grid `scaledBy` sides) [] [] [ k | n <- [0 .. length grid - 3], k <- [n, n + 1, n + 2] ]
  where
    grid = [ [x, y, z] | x <- steps', y <- steps', z <- steps', maximum (map abs [x, y, z]) == 0.5 ]
    steps' = [-0.5, -0.25, 0, 0.25, 0.5]
    scaledBy points by = map (zipWith (*) by) points

wrapFacts :: [(String, Bool)]
wrapFacts =
  [ ("a box is wrapped by its 8 corners, whatever its sides are", map (wrapFor usualWrap . boxPart 0 [3, 0, 1]) [[1, 1, 1], [10, 10, 0.05], [0.01, 3, 60], [10, 0.1, 0.1], [0.001, 0.001, 0.001]] == replicate 5 (Just [8]))
  , ("also when many points lie on its sides", map (wrapFor usualWrap . manyPoints) [[1, 1, 1], [10, 10, 0.05]] == replicate 2 (Just [8]))
  , ("a sheet by its 4 corners", wrapFor usualWrap (manyPoints [2, 1, 0]) == Just [4])
  , ("a triangle by its 3 points", wrapFor usualWrap (partOf 0 corner3 [] [] [0, 1, 2]) == Just [3])
  , ("points in one line: the ends and two others", wrapFor usualWrap (partOf 0 [ [k, 0, 0] | k <- [0, 1, 2, 3, 3] ] [] [] [0, 1, 2, 1, 2, 3, 2, 3, 4]) == Just [4])
  , ("a ball takes all it may have", map (`wrapFor` ball 2000) [4, 11, 14, 64] == map (Just . (: [])) [4, 11, 14, 64])
  , ("but never under 4 points", wrapFor 1 (ball 2000) == Just [4])
  , ("and it ends when nothing sticks out", maybe False (all (\n -> n > 64 && n < 200)) (wrapFor 256 (ball 2000)))
  , ("beside other physics the wrap is small", [ BS.length (bytesIn "BoundingVerts" m) | m <- mapsIn "physics_convex" (withPhysics (Exact (Mesh "" [ball 2000])) (solo [ball 2000])) ] == [6 * usualWrap])
  , ("another limit, and nothing else done again", all (\limit -> let source = withPhysics (OneHull limit) (solo [ball 2000]) in fmap Right (made (solo [ball 2000]) >>= either (const Nothing) Just . rewrapped source) == Just (encode source)) [4, 14, 64]) ]

physicsFacts :: [(String, Bool)]
physicsFacts =
  [ ("two pieces of 4 and 256 points", [ (bytesIn "HullList" m, BS.length (bytesIn "Positions" m)) | m <- mapsIn "physics_convex" (pieces [4, 256]) ] == [("\4\0", 6 * 260)] && proven (pieces [4, 256]))
  , ("a piece of 3 points", encode (pieces [5, 3]) == Left (BadPiece 2 3))
  , ("a piece of 257 points", encode (pieces [257]) == Left (BadPiece 1 257))
  , ("a piece of 4 points at 3 places", encode (withPhysics (Pieces [VS.fromList [0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 1, 0]]) box) == Left (BadPiece 1 3))
  , ("no pieces at all", encode (withPhysics (Pieces []) box) == Left EmptyPhysics)
  , ("an exact shape: places, normals and triangles, and none without area", map (\m -> (M.keys m, BS.length (bytesIn "TriangleList" m), BS.length (bytesIn "Position" m), bytesIn "Normal" m)) (mapsIn "physics_mesh" exact)
      == [(["Normal", "NormalizedScale", "Position", "PositionDomain", "TriangleList"], 12, 24, BS.concat (replicate 4 "\0\x80\0\x80\xFF\xFF"))] && proven exact)
  , ("the proof misses the normals of an exact shape", (any ("physics: " `T.isPrefixOf`) . prove exact . withoutNormals <$> made exact) == Just True)
  , ("an exact shape of nothing but slivers", encode (withPhysics (Exact (Mesh "" [sliver])) box) == Left EmptyPhysics)
  , ("the shape type of the request", map (fmap assetShape . made) [box, exact, pieces [4]] == [Just 2, Just 0, Just 0])
  -- Legs of a right-angled triangle; the shape is a cube of side 1 (llmodel.cpp:2141-2202).
  , ("what counts as flat", [ nearlyFlat (Vec3 0 0 0) (Vec3 a 0 0) (Vec3 0 b 0) | (a, b) <- [(0.01, 0.01), (0.5, 0.002), (0.5, 0.003), (0.003, 0.003), (0.004, 0.004), (0, 0)] ] == [False, True, False, True, False, True]) ]
  where
    box      = solo [boxPart 0 [0, 0, 0] [1, 1, 1]]
    pieces n = withPhysics (Pieces [ VS.fromList (concat [ [fromIntegral k / 256, fromIntegral (k * k `rem` 7) / 7, fromIntegral (k `rem` 3) / 3] | k <- [1 .. count :: Int] ]) | count <- n ]) box
    sliver   = partOf (-1) [[0, 0, 0], [0.5, 0, 0], [1, 0, 0]] [] [] [0, 1, 2]
    exact    = withPhysics (Exact (Mesh "" [sliver, partOf 0 [[0, 0, 0], [1, 0, 0], [1, 1, 0], [0, 1, 0]] [] [] [0, 1, 2, 0, 2, 3]])) box
    withoutNormals asset = together False asset [ (name, if name == "physics_mesh" then onList (map (onMap (M.delete "Normal"))) value else value) | (name, value) <- apart asset ]

skinFacts :: [(String, Bool)]
skinFacts =
  [ ("the matrices of a skin lie on their side", [ map numbersIn [ v | key <- ["bind_shape_matrix", "inverse_bind_matrix"], Just v <- [M.lookup key m] ] | m <- mapsIn "skin" plain' ]
      == [[[2, 0, 0, 0, 0, 4, 0, 0, 0, 0, 0.04, 0, 1, 2, 0, 1], [1, 5, 9, 0, 2, 6, 10, 0, 3, 7, 11, 0, 4, 8, 12, 1]]])
  , ("a skin without offsets has three keys", map M.keys (mapsIn "skin" plain') == [["bind_shape_matrix", "inverse_bind_matrix", "joint_names"]])
  , ("a skin with offsets", [ (maybe [] numbersIn (M.lookup "alt_inverse_bind_matrix" m), M.lookup "pelvis_offset" m, M.lookup "lock_scale_if_joint_position" m) | m <- mapsIn "skin" moved ]
      == [([1, 5, 9, 0, 2, 6, 10, 0, 3, 7, 11, 0, 7, 8, 9, 1], Just (LLSDReal 0.25), Just (LLSDBool True))])
  , ("both skins are proven", proven plain' && proven moved) ]
  where
    plain' = (solo [tied (replicate 3 ([0], [1])) (partOf 0 corner3 [] [] [0, 1, 2])]) { sourceSkin = Just skin }
    moved  = plain' { sourceSkin = Just skin { wornOffsets = Just (V.singleton (Vec3 7 8 9)), wornLockScale = True, wornPelvisOffset = 0.25 } }
    skin   = (plainSkin 1) { wornInverseBinds = V.singleton (Affine 1 2 3 4 5 6 7 8 9 10 11 12) }

-- | The numbers of the formula in llmeshrepository.cpp:5361-5517, worked out with another program.
costFacts :: [(String, Bool)]
costFacts =
  [ ("weight of a 1 m cube", near' 2.6378246166215042 (downloadWeight (Vec3 1 1 1) (20000, 8000, 3000, 1000)))
  , ("weight of a 10 m cube with one level", near' 73.56 (downloadWeight (Vec3 10 10 10) (20000, 0, 0, 0)))
  , ("weight of nearly nothing", near' 0.06 (downloadWeight (Vec3 0.1 0.1 0.1) (300, 0, 0, 0)))
  , ("weight of a wrap", and (zipWith near' [0.2, 0.2, 0.36, 0.48, 10.28] (map wrapWeight [3, 4, 8, 11, 256])))
  , ("weight of pieces", near' 0.76 (piecesWeight [4, 8, 3]) && piecesWeight [] == 0)
  , ("the lowest level costs most on a small thing, the high one on a large one", case (downloadShares (Vec3 1 1 1) bytes, downloadShares (Vec3 64 64 64) bytes) of
      ((a, _, _, d), (e, _, _, h)) -> near' 0.029230034907488284 a && near' 2.2512538287014268 d && near' 73.55785637269663 e && near' 2.243873060895412e-5 h) ]
  where
    bytes = (20000, 8000, 3000, 1000)
    near' a b = abs (a - b) <= 1.0e-9 * abs a

-- ------------------------------------------------------------------------------------------------ 3. bodies

affineOf :: M44 Float -> Affine
affineOf (V4 r0 r1 r2 _) = case map (map float2Double . four) [r0, r1, r2] of
  [[a, b, c, x], [d, e, f, y], [g, h, i, z]] -> Affine a b c x d e f y g h i z
  _                                          -> identity
  where four (V4 p q r s) = [p, q, r, s]

undone :: Affine -> Affine
undone = fromMaybe identity . inverse

times :: Double -> Vec3 -> Vec3
times k (Vec3 x y z) = Vec3 (k * x) (k * y) (k * z)

plus, minus :: Vec3 -> Vec3 -> Vec3
plus  = zipVec (+)
minus = zipVec (-)

far :: Vec3 -> Vec3 -> Double
far a b = let Vec3 x y z = minus a b in sqrt (x * x + y * y + z * z)

pointAt :: Part -> Int -> Vec3
pointAt p i = case map float2Double (VS.toList (VS.take 3 (VS.drop (3 * i) (partPositions p)))) of
  [x, y, z] -> Vec3 x y z
  _         -> Vec3 0 0 0

-- | The joints of a point with their weights.
tiesAt :: Part -> Int -> [(Int, Double)]
tiesAt p i = [ (fromIntegral j, float2Double w) | (j, w) <- zip (VS.toList (VS.take 4 (VS.drop (4 * i) (partJoints p)))) (VS.toList (VS.take 4 (VS.drop (4 * i) (partWeights p)))), w > 0 ]

-- | A point that follows several joints.
together' :: [(Double, Vec3)] -> Vec3
together' parts = foldl' plus (Vec3 0 0 0) [ times w v | (w, v) <- parts ]

usedPoints' :: Part -> [Int]
usedPoints' p = nub (map fromIntegral (VS.toList (partIndices p)))

-- | Names that a file may use: all joints of the body, a short name, an attachment point, and one that nobody knows.
jointNames :: [Text]
jointNames = map (T.pack . jdName) (V.toList defaultSkeleton) ++ ["Chest", "Left Ear", stranger]

stranger :: Text
stranger = "Bone.007"

-- | Where the thing with this name stands on the usual body, seen from the pelvis.
onBody :: Text -> Vec3
onBody name
  | name == stranger  = Vec3 0.3 0 0.1
  | name == "Left Ear" = maybe (Vec3 0 0 0) (\(x, y, z) -> Vec3 (float2Double x) (float2Double y) (float2Double z))
                               (attachmentPelvisOffset =<< lookup "Left Ear" [ (n, k) | (k, n) <- attachmentPointNames ])
  | otherwise          = maybe (Vec3 0 0 0) (\(V3 x y z) -> Vec3 (float2Double x) (float2Double y) (float2Double z)) (lookupJointWorldPos (T.unpack name))

-- | Second Life counts from the ground, our skeleton from the pelvis.
pelvis :: Vec3
pelvis = Vec3 0 0 1.067

-- | A skin whose joints stand where the usual body has them, each with axes of its own, and that shows its mesh at the
-- place that this matrix says.
skinAt :: Affine -> [(Text, Quat, Double)] -> Skin
skinAt shows' joints = Skin (V.fromList [ n | (n, _, _) <- joints ]) (V.fromList [ compose (undone rest) shows' | rest <- rests ]) (V.fromList rests)
  where rests = [ fromTRS (plus pelvis (onBody n)) turn (Vec3 k k k) | (n, turn, k) <- joints ]

genWorn :: Gen (Skin, Mesh, Affine)
genWorn = do
  names  <- choose (1, 12) >>= \n -> take n <$> shuffle jointNames
  joints <- forM names (\n -> (,,) n <$> genTurn <*> elements [1, 0.5, 2])
  shows' <- genPlace
  pool   <- vectorOf 12 (genPoint 1 [1, 1, 1] [0, 0, 0])
  part   <- genPart pool (length names) (-1)
  pure (skinAt shows' joints, Mesh "" [part], shows')

-- | Does our viewer draw the mesh on a body at rest where the file shows it? The joints of the body are the ones it draws
-- everybody with, with the turns and sizes of the collision volumes.
landsRight :: (Text -> Affine -> Affine) -> (Skin, Mesh, Affine) -> [String]
landsRight spoil (skin, mesh, shows') = case wornSkin usualRig skin [mesh] of
  Left why -> ["refused: " ++ show why]
  Right (worn, bake, unknown) ->
    let names  = V.toList (wornJoints worn)
        spaces = [ compose (viewerJoint name) (spoil name bind) | (name, bind) <- zip names (V.toList (wornInverseBinds worn)) ]
        pulled = nub [ skinJoints skin V.! j | p <- meshParts mesh, i <- usedPoints' p, (j, _) <- tiesAt p i ]
    in [ "place: point " ++ show i ++ " lands " ++ show off ++ " m away" | (before, after) <- zip (meshParts mesh) (meshParts (wearMesh skin worn bake mesh)), i <- usedPoints' before
          , let got = together' [ (w, applyPoint (spaces !! j) (pointAt after i)) | (j, w) <- tiesAt after i ]
          , let off = far got (minus (applyPoint shows' (pointAt before i)) pelvis), not (off <= 1.0e-4) ]
       ++ [ "names: " ++ show names | nub names /= names || any (`notElem` map (T.pack . jdName) (V.toList defaultSkeleton)) names ]
       ++ [ "unknown joints: " ++ show unknown | unknown /= filter (== stranger) pulled ]
  where viewerJoint name = maybe identity affineOf ((defaultRestWorldMatricesCvScaled V.!?) =<< lookupJointIndex (T.unpack name))

randomBodies :: Int -> [String]
randomBodies count = concat [ [ "body " ++ show seed ++ ": " ++ w | w <- take 2 (landsRight (const id) (unGen genWorn (mkQCGen seed) 30)) ] | seed <- [1 .. count] ]

rigFacts :: [(String, Bool)]
rigFacts =
  [ ("a point on a collision volume lands right", null (landsRight (const id) (tiedTo "CHEST")))
  , ("and it does not when the volume is taken for a bone", not (null (landsRight likeABone (tiedTo "CHEST"))))
  , ("only the joints that are used, in the order of the file", fmap (\(w, _, _) -> V.toList (wornJoints w)) (wornSkin usualRig (upright ["mTorso", "mHead", "mChest", "mNeck"]) [following [2, 0]]) == Right ["mTorso", "mChest"])
  , ("points that lose their joints follow the pelvis", fmap (\(w, _, u) -> (V.toList (wornJoints w), u)) (wornSkin usualRig (upright ["mChest", stranger]) [following [0, 1]]) == Right (["mChest", "mPelvis"], [stranger]))
  , ("111 joints", fmap (const ()) (wornSkin usualRig (upright everybody) [following [0 .. 110]]) == Left (OverJointLimit 111))
  , ("110 of 159 joints with offsets, the used ones first", fmap (\(w, _, _) -> (V.length (wornJoints w), take 2 (V.toList (wornJoints w)))) (wornSkin offsets (upright everybody) [following [150, 140]]) == Right (110, [everybody !! 140, everybody !! 150]))
  , ("offsets of the usual body", either (const False) (\(w, _, _) -> and (zipWith usual (V.toList (wornJoints w)) (maybe [] V.toList (wornOffsets w))) && fmap V.length (wornOffsets w) == Just 4)
      (wornSkin offsets (upright ["mPelvis", "mTorso", "mChest", "CHEST"]) [following [0]]))
  , ("the usual body has the usual build, wherever it stands and looks", all (\t -> built (turned t (upright everybody)) (\size (_, most) -> abs (size - 1) < 1.0e-5 && most < 1.0e-5)) (identity : translation (Vec3 3 0 (-1)) : quarters))
  , ("a skeleton 100 times as large", built (turned (Affine 100 0 0 0  0 100 0 0  0 0 100 0) (upright everybody)) (\size _ -> abs (size - 100) < 1.0e-3))
  , ("a body that looks another way is turned to the front", all (\t -> facingForward (turned t (upright everybody)) == upright everybody) quarters)
  , ("and with it what people wear", all (\t -> planAssets (dressed (turned t (upright everybody))) == planAssets (dressed (upright everybody))) quarters)
  , ("it stays when it has only a left side", all (\t -> let half = turned t (upright ["mPelvis", "mShoulderLeft", "mElbowLeft"]) in facingForward half == half) quarters)
  -- The other two stay where they are, so a third of the way counts as a move of all three.
  , ("a neck that is 6 cm too high", built (raised "mNeck" (upright ["mPelvis", "mChest", "mNeck"])) (\_ (name, most) -> name == "mNeck" && abs (most - 0.04) < 1.0e-6))
  , ("a single joint has no build", isNothing (otherBuild (raised "mNeck" (upright ["mPelvis", "mNeck"])) (IS.singleton 1)))
  , ("bones that squash the mesh flat", fmap (const ()) (wornSkin usualRig ((upright ["mChest"]) { skinRest = V.singleton (Affine 1 0 0 0 0 1 0 0 0 0 0 0) }) [following [0]]) == Left FlatBones)
  , ("a level on another skin", levelOnOther) ]
  where
    everybody = map (T.pack . jdName) (V.toList defaultSkeleton)
    offsets   = usualRig { choiceOffsets = True }
    built skin holds = maybe False (uncurry holds) (otherBuild skin (IS.fromList [0 .. V.length (skinJoints skin) - 1]))
    upright names = skinAt identity [ (n, Quat 0 0 0 1, 1) | n <- names ]
    -- Looking along -Y as in glTF, to the back, along Y.
    quarters  = [Affine 0 1 0 0 (-1) 0 0 0 0 0 1 0, Affine (-1) 0 0 0 0 (-1) 0 0 0 0 1 0, Affine 0 (-1) 0 0 1 0 0 0 0 0 1 0]
    turned t skin = skin { skinRest = V.map (compose t) (skinRest skin) }
    dressed skin  = makePlan usualRig (sceneOf (V.singleton (following [0])) [Object "Shirt" 0 identity 0]) { sceneSkins = V.singleton skin }
    raised name skin = skin { skinRest = V.zipWith (\n rest -> if n == name then compose (translation (Vec3 0 0 0.06)) rest else rest) (skinJoints skin) (skinRest skin) }
    -- One triangle for each of these joints, which all its points follow.
    following :: [Int] -> Mesh
    following joints = Mesh "" [ tied (replicate 3 ([fromIntegral j], [1])) (partOf (-1) [[1, 0, 1], [1, 1, 1], [1, 0, 2]] [] [] [0, 1, 2]) | j <- joints ]
    tiedTo name = (upright ["mChest", name], following [1], identity)
    likeABone name bind = maybe bind (\b -> compose (standing b (Vec3 0 0 0)) bind) (lookupJointIndex (T.unpack name))
    usual name (Vec3 x y z) = case [ jdRestPos j | j <- V.toList defaultSkeleton, T.pack (jdName j) == name ] of
      V3 a b c : _ -> far (Vec3 x y z) (if name == "mPelvis" then pelvis else Vec3 (float2Double a) (float2Double b) (float2Double c)) < 1.0e-6
      _            -> False

-- | A low level that hangs on a skeleton of its own, with its own mesh space and one joint more.
levelOnOther :: Bool
levelOnOther = case joinSkin here there (Mesh "" [part]) of
  (skin, Mesh _ [moved]) -> V.toList (skinJoints skin) == ["mPelvis", "mChest", "mHead"]
    && and [ far (seen skin moved i) (seen there part i) < 1.0e-5 | i <- [0 .. 2] ]
  _ -> False
  where
    here  = skinAt (fromTRS (Vec3 1 2 3) (Quat 0 0 0 1) (Vec3 2 2 2)) [("mPelvis", Quat 0 0 0 1, 1), ("mChest", Quat 1 0 0 0, 1)]
    there = skinAt (fromTRS (Vec3 0 1 0) (Quat 0 0 1 0) (Vec3 0.5 0.5 0.5)) [("mHead", Quat 0 1 0 0, 1), ("mChest", Quat 0 0 0 1, 2)]
    part  = tied [([0], [1]), ([1], [1]), ([0, 1], [0.5, 0.5])] (partOf (-1) corner3 [] [] [0, 1, 2])
    seen skin p i = together' [ (w, applyPoint (shownBy skin j) (pointAt p i)) | (j, w) <- tiesAt p i ]

-- ------------------------------------------------------------------------------------------------ 3. scenes

type Triangle = (Vec3, Vec3, Vec3)

-- | The triangles of an object in the world as the file shows them, for each material. The front of a mirrored object is
-- where the back of its triangles seems to be.
fromScene :: Scene -> Object -> M.Map Text [Triangle]
fromScene scene o = M.fromListWith (flip (++)) [ (called, triangles p) | p <- meshParts (objectMesh scene o), let called = maybe "None" materialName (sceneMaterials scene V.!? partMaterial p) ]
  where
    skin = sceneSkins scene V.!? objectSkin o
    mirrored = isNothing skin && determinant (objectWorld o) < 0
    corner p i = case skin of
      Nothing -> applyPoint (objectWorld o) (pointAt p i)
      Just k  -> together' [ (w, applyPoint (shownBy k j) (pointAt p i)) | (j, w) <- tiesAt p i ]
    triangles p = [ if mirrored then (corner p a, corner p c, corner p b) else (corner p a, corner p b, corner p c)
                  | [a, b, c] <- threes (map fromIntegral (VS.toList (partIndices p))), a /= b, b /= c, a /= c ]

threes :: [a] -> [[a]]
threes xs = case splitAt 3 xs of
  (t@[_, _, _], more) -> t : threes more
  _                   -> []

-- | The same as a viewer sees them in this level: the asset decoded and put where the plan says, or on a body whose joints
-- stand where the file's joints do.
fromPlan :: String -> Scene -> Object -> Placement -> Planned -> M.Map Text [Triangle]
fromPlan level scene o placement planned = case decodeMeshAssetSingleLOD (assetBytes asset) level of
  Just (_, _, info, lod) -> M.fromListWith (flip (++)) (zip names [ triangles info face | face <- filter (not . VS.null . msIndices) (mlSubmeshes lod) ])
  Nothing                -> M.empty
  where
    asset = plannedAsset planned
    names = [ fromMaybe "None" (sourceNames (plannedSource planned) V.!? k) | k <- assetFaces asset ]
    triangles info face = [ (at' a, at' b, at' c) | [a, b, c] <- threes (map fromIntegral (VS.toList (msIndices face))) ]
      where at' = seen info face (V.fromList (fromMaybe [] (msWeights face)))
    seen info face ties i = case (msVertices face VS.!? i, info) of
      (Nothing, _)      -> Vec3 (1 / 0) 0 0
      (Just v, Nothing) -> applyPoint (fromTRS (placementPosition placement) (placementTurn placement) (placementScale placement)) (place v)
      (Just v, Just k)  -> together' [ (w, applyPoint (compose (jointAt (siJointNames k) j) (compose (bindAt k j) (affineOf (siBindShapeMatrix k)))) (place v)) | (j, w) <- maybe [] influences (ties V.!? i) ]
    place v = let (x, y, z) = pvPos v in Vec3 (float2Double x) (float2Double y) (float2Double z)
    influences (BoneWeight (a, b, c, d) (p, q, r, s)) = [ (fromIntegral j, float2Double w) | (j, w) <- [(a, p), (b, q), (c, r), (d, s)], w > 0 ] :: [(Int, Double)]
    bindAt k j = case drop j (siInvBindMatrices k) of { m : _ -> affineOf m; [] -> identity }
    -- The joint of the body at the place of the joint in the file with this name.
    jointAt names' j = case drop j names' of
      name : _ -> let stands = do { k <- sceneSkins scene V.!? objectSkin o; i <- V.elemIndex (T.pack name) (skinJoints k); moveOf <$> skinRest k V.!? i }
                  in standing (fromMaybe 0 (lookupJointIndex name)) (fromMaybe pelvis stands)
      []       -> identity

-- | Every object of the plan beside the same one in the scene.
placedRight :: Scene -> Plan -> [String]
placedRight = placedRightIn "high_lod"

-- | The same for a level that has to show what the object shows.
placedRightIn :: String -> Scene -> Plan -> [String]
placedRightIn level scene plan = concat [ map ((T.unpack (placementName p) ++ ": ") ++) (one o p planned)
                                | p <- planPlacements plan, Just o <- [V.find ((== placementName p) . objectName) (sceneObjects scene)], planned : _ <- [drop (placementAsset p) (planAssets plan)] ]
  where
    one o p planned =
      let (want, got) = (fromScene scene o, fromPlan level scene o p planned)
          Vec3 a b c  = placementScale p
          -- Half a step of 16 bits on each axis, and what 32-bit numbers cannot hold far away from 0.
          slack       = 1.4e-5 * maximum [a, b, c] + 1.0e-6 * reachOf' (placementPosition p) + 1.0e-6
      in [ "places: other materials or numbers of triangles" | M.map length want /= M.map length got ]
         ++ [ "scale: " ++ show (placementScale p) | minimum [a, b, c] <= 0 ]
         ++ take 1 (concat [ wrong slack w g | (ws, gs) <- M.elems (M.intersectionWith (,) want got), (w, g) <- zip ws gs ])
    reachOf' v = far v (Vec3 0 0 0)
    wrong slack (a, b, c) (x, y, z)
      | same b y && same c z && same a x = []
      | same a x && same b z && same c y = ["winding: a triangle shows its back"]
      | otherwise                        = ["places: a triangle is " ++ show (maximum [far a x, far b y, far c z]) ++ " m away"]
      where same p q = far p q <= slack

-- | A scene of objects that hang on this skin, each with a mesh of its own.
hanging :: Skin -> [(Text, Mesh)] -> Scene
hanging skin things = (sceneOf (V.fromList (map snd things)) [ Object name k identity 0 | (k, (name, _)) <- zip [0 ..] things ]) { sceneSkins = V.singleton skin }

-- | A mesh on up to four bones that nobody knows. Each of them shows it somewhere else, so that every weight counts.
genStrange :: Gen Scene
genStrange = do
  count  <- choose (1, 4)
  places <- vectorOf count genPlace
  rests  <- vectorOf count genPlace
  pool   <- vectorOf 12 (genPoint 1 [1, 1, 1] [0, 0, 0])
  part   <- genPart pool count 0
  pure (hanging (Skin (V.generate count (\k -> "Bone." <> T.pack (show k))) (V.fromList (zipWith (compose . undone) rests places)) (V.fromList rests)) [("Shirt", Mesh "" [part])])

-- | A plan that forgets to turn the triangles of mirrored objects over.
bendPlan :: Bend -> Scene -> Plan -> Plan
bendPlan how scene plan
  | how /= NoFlip = plan
  | otherwise     = plan { planAssets = [ if n `elem` mirrored then planned { plannedAsset = back (plannedAsset planned) } else planned | (n, planned) <- zip [0 ..] (planAssets plan) ] }
  where
    mirrored = [ placementAsset p | p <- planPlacements plan, Just o <- [V.find ((== placementName p) . objectName) (sceneObjects scene)], determinant (objectWorld o) < 0 ]
    back asset = together False asset [ (name, if name `elem` levelNames then onList (map (onMap (M.adjust (onBytes (inGroups 6 (\t -> take 2 t ++ drop 4 t ++ take 2 (drop 2 t)))) "TriangleList"))) value else value) | (name, value) <- apart asset ]

checkScene' :: Bend -> Scene -> [String]
checkScene' how scene = [ "refused: " ++ show why | why <- planRefused plan ] ++ placedRight scene plan ++ concat [ map T.unpack (prove (plannedSource p) (plannedAsset p)) | p <- planAssets plan ]
  ++ [ "objects: " ++ show (length (planPlacements plan)) ++ " of " ++ show (V.length (sceneObjects scene)) | length (planPlacements plan) /= V.length (sceneObjects scene) ]
  ++ [ "sharing: " ++ show (length (planAssets plan)) ++ " assets instead of " ++ show shapes | length (planAssets plan) /= shapes ]
  where
    plan   = bendPlan how scene (makePlan usualRig scene)
    -- All mirrored objects with one mesh share, and so do all that are not mirrored. What is skewed shares only with what is skewed the same way.
    shapes = length (nub [ (objectMeshId o, determinant w < 0, if isSheared w then Just (linearPart w) else Nothing) | o <- V.toList (sceneObjects scene), let w = objectWorld o ])

randomScenes :: Bend -> Int -> [String]
randomScenes how count = concat [ [ "scene " ++ show seed ++ ": " ++ w | w <- take 2 (checkScene' how (unGen genScene (mkQCGen seed) 30)) ] | seed <- [1 .. count] ]

-- | Random things again, also turned, mirrored and skewed ones, and each brings a lowest level: the same mesh in the same
-- place. So both levels have to show the same. A level that is not mirrored together with its object lies on the wrong side.
randomPairs :: Int -> [String]
randomPairs count = concat [ [ "scene " ++ show seed ++ ": " ++ w | w <- take 2 (wrong (unGen genScene (mkQCGen seed) 30)) ] | seed <- [1 .. count] ]
  where
    wrong scene =
      let both = scene { sceneObjects = V.concatMap (\o -> V.fromList [o, o { objectName = objectName o <> "_LOD0" }]) (sceneObjects scene) }
          plan = makePlan usualRig both
      in [ "refused: " ++ show why | why <- planRefused plan ]
         ++ [ "objects: " ++ show (length (planPlacements plan)) ++ " of " ++ show (V.length (sceneObjects scene)) | length (planPlacements plan) /= V.length (sceneObjects scene) ]
         ++ placedRight both plan ++ map ("lowest level of " ++) (placedRightIn "lowest_lod" both plan)
         ++ concat [ map T.unpack (prove (plannedSource p) (plannedAsset p)) | p <- planAssets plan ]

planFacts :: [(String, Bool)]
planFacts =
  [ ("names", map ((\r -> (roleName r, roleNumber r, roleBlock r)) . roleOf) ["Chair", "Chair.001", "chair_lod1.002", "Chair.003_LOD2", "Chair_LOWEST", "Chair_High", "Chair_medium", "Chair_PHYSICS", "_LOD1", "Rev 2.5", "Fence_low_wall"]
      == [ ("chair", "", HighBlock), ("chair", "001", HighBlock), ("chair", "002", LowBlock), ("chair", "003", MediumBlock), ("chair", "", LowestBlock), ("chair", "", HighBlock), ("chair", "", MediumBlock)
         , ("chair", "", PhysicsBlock), ("_lod1", "", HighBlock), ("rev 2.5", "", HighBlock), ("fence_low_wall", "", HighBlock) ])
  , ("a level that stands 3 m beside the chair", boxesOf [thing "Chair" 0 (Vec3 0 0 0), thing "Chair_LOD1" 1 (Vec3 3 0 0)] == [(Just (Vec3 0 0 0.5), Nothing)])
  , ("a level in its place, a little lower", boxesOf [thing "Chair" 0 (Vec3 0 0 0), thing "Chair_LOD1" 1 (Vec3 0 0 (-0.125))] == [(Just (Vec3 0 0 0.375), Nothing)])
  , ("a physics shape that is only the seat", boxesOf [thing "Chair" 0 (Vec3 0 0 0), thing "Chair_PHYS" 2 (Vec3 0 0 0)] == [(Nothing, Just (Vec3 0 0 0.125))])
  , ("a physics shape that stands beside the chair", boxesOf [thing "Chair" 0 (Vec3 1 0 0), thing "Chair_PHYS" 2 (Vec3 6 0 0)] == [(Nothing, Just (Vec3 0 0 0.5))])
  , ("a level of half the size on an object of twice the size", boxesOf [thing "Chair" 0 (Vec3 0 0 0), (thing "Chair_LOD1" 3 (Vec3 0 0 0)) { objectWorld = fromTRS (Vec3 0 0 0) (Quat 0 0 0 1) (Vec3 2 2 2) }] == [(Just (Vec3 0 0 0.5), Nothing)])
  , ("two chairs, one of them with levels, share one asset", sizes [thing "Chair" 0 (Vec3 0 0 0), thing "Chair_LOD1" 1 (Vec3 3 0 0), thing "Chair.001" 0 (Vec3 9 0 0)] == (1, 2, 0))
  , ("two chairs, each with its own copies of the levels, share one asset", sizes [thing "Chair" 0 (Vec3 0 0 0), thing "Chair.001" 0 (Vec3 9 0 0), thing "Chair_LOD1.001" 1 (Vec3 12 0 0), thing "Chair_LOD1" 1 (Vec3 3 0 0)] == (1, 2, 0))
  , ("another thing with the same name keeps out of it", sizes [thing "Chair" 0 (Vec3 0 0 0), thing "Chair.001" 3 (Vec3 9 0 0), thing "Chair_LOD1" 1 (Vec3 3 0 0)] == (2, 2, 0))
  -- Only the mirror goes into the points. The turn and the size stay with the object.
  , ("four mirrored shells, turned four ways and of three sizes, share one asset", sizes shells == (1, 4, 0))
  , ("and each of them stands where it stood, with the right side in front", null (placedRight (sceneOf meshes shells) (planOf shells)))
  , ("a mirrored shell and one that is not are two", sizes (thing "Shell.004" 4 (Vec3 12 0 0) : shells) == (2, 5, 0))
  , ("two that are skewed, each in its own way, are two", sizes [ (thing name 4 (Vec3 0 0 0)) { objectWorld = Affine 1 k 0 0  0 1 0 0  0 0 1 0 } | (name, k) <- [("Shell", 0.5), ("Shell.001", -0.5)] ] == (2, 2, 0))
  , ("a copy that is turned and half as large has the levels of the first one", sizes [ thing "Chair" 0 (Vec3 0 0 0), thing "Chair_LOD1" 1 (Vec3 0 0 (-0.125))
                                                                                     , (thing "Chair.001" 0 (Vec3 0 0 0)) { objectWorld = fromTRS (Vec3 9 0 0) (Quat 0 0 1 0) (Vec3 0.5 0.5 0.5) } ] == (1, 2, 0))
  -- A chair and its low level have 8 points and 12 triangles each. Every level hangs 1 cm lower than the one before, so each chair is another asset.
  , ("a model that asks for one shape again and again stops at the limit", (\p -> (sizesOf p, planRefused p)) (makePlanWithin 200 usualRig (tenChairs 1)) == ((5, 5, 5), [ (numbered "Chair" k, HeavyWhole) | k <- [6 .. 10] ]))
  , ("within the limit it is the plan that it always was", makePlanWithin 400 usualRig (tenChairs 1) == makePlan usualRig (tenChairs 1) && sizesOf (makePlan usualRig (tenChairs 1)) == (10, 10, 0))
  , ("what cannot be made was work too, and counts", map snd (planRefused (makePlanWithin 200 usualRig (tenChairs 6))) == replicate 5 (UnknownMaterial LowBlock "Brass") ++ replicate 5 HeavyWhole)
  , ("a thousand copies count once", sizesOf (makePlanWithin 40 usualRig (sceneOf meshes (boxes 1000))) == (1, 1000, 0))
  , ("the largest model that we read would fit three times", mostTogether >= 3 * (maxPoints defaultLimits + maxTriangles defaultLimits))
  , ("a level without a main object", map placementName (planPlacements (planOf [thing "Fence_LOD1" 0 (Vec3 0 0 0)])) == ["Fence_LOD1"])
  , ("two objects for one level", planRefused (planOf [thing "Chair" 0 (Vec3 0 0 0), thing "Chair_LOD1" 1 (Vec3 0 0 0), thing "Chair_LOW" 1 (Vec3 0 0 0)]) == [("Chair_LOW", SecondLevel LowBlock)])
  -- Weights of physics: a box 0.36, a ball 0.48 with 11 points. Weights of download: 0.06 for a box, 0.12 for a ball of
  -- 16 points, 12 for one of 300 points without levels.
  , ("one ball alone gets 11 points", hullsOf [thing "Ball" 4 (Vec3 0 0 0)] == [[11]])
  -- 9 * 0.5 = 4.5; 8 * 0.36 + 0.48 = 3.36; the rest is 1.14 for 9 objects, 0.127 each: 3 points more.
  , ("beside 8 boxes it gets 14", hullsOf (thing "Ball" 4 (Vec3 0 0 0) : boxes 8) == [[14], [8]])
  -- 1.5 - (2 * 0.36 + 0.48) = 0.3 for 3 objects, 0.1 each: 2 points more.
  , ("beside 2 boxes it gets 13", hullsOf (thing "Ball" 4 (Vec3 0 0 0) : boxes 2) == [[13], [8]])
  , ("a ball that is so heavy to download that 64 points are free", hullsOf [thing "Ball" 5 (Vec3 0 0 0)] == [[64]])
  , ("no more than 11 beside an exact shape", hullsOf (thing "Ball" 4 (Vec3 0 0 0) : thing "Seat" 2 (Vec3 0 0 0) : thing "Seat_PHYS" 2 (Vec3 0 0 0) : boxes 8) == [[11], [], [8]])
  , ("the plan with more points is proven", all (\p -> null (prove (plannedSource p) (plannedAsset p))) (planAssets (planOf (thing "Ball" 4 (Vec3 0 0 0) : boxes 8))))
  , ("an object without any size", planRefused (planOf [(thing "Chair" 0 (Vec3 0 0 0)) { objectWorld = fromTRS (Vec3 0 0 0) (Quat 0 0 0 1) (Vec3 1 1 0) }]) == [("Chair", FlatObject)])
  -- A triangle on the ground whose bone tips it up by a quarter turn and lifts it by 1 m.
  , ("a mesh on bones that nobody knows is an ordinary object, and stands where the file shows it", case makePlan usualRig (hanging tipped [("Shirt", triangle)]) of
      Plan [p] [spot] [] -> isNothing (sourceSkin (plannedSource p)) && plannedUnknown p == [stranger] && placementTurn spot == Quat 0 0 0 1
        && far (placementPosition spot) (Vec3 1 0 3) < 1.0e-6 && far (placementScale spot) (Vec3 2 0.04 4) < 1.0e-6
        && map (nearList (concat (replicate 3 [0, -1, 0])) . map float2Double . VS.toList . partNormals) (meshParts (levelHigh (sourceLevels (plannedSource p)))) == [True]
      _ -> False)
  , ("one bone that the body has is enough to be worn, but something has to follow it", [ V.toList . wornJoints <$> sourceSkin (plannedSource p) | mesh <- [onBoth, triangle], p <- planAssets (makePlan usualRig (hanging halfKnown [("Shirt", mesh)])) ] == [Just ["mChest", "mPelvis"], Nothing])
  , ("the level and the physics shape of such a mesh come along", [ (isNothing (sourceSkin s), middleOf =<< levelLow (sourceLevels s), case sourcePhysics s of { Exact m -> middleOf m; _ -> Nothing })
                                                                  | s <- map plannedSource (planAssets (makePlan usualRig (withSeat (hanging lifted [("Shirt", onBone (chair 1)), ("Shirt_LOD1", onBone (chair 0.75))])))) ]
      == [(True, Just (Vec3 0 0 1.5), Just (Vec3 0 0 1.125))])
  , ("bones that nobody knows and that squash the mesh flat", planRefused (makePlan usualRig (hanging squashed [("Shirt", triangle)])) == [("Shirt", FlatBones)])
  , ("300 random meshes on bones that nobody knows", null (concat [ checkScene' NoBend scene ++ [ "it is worn" | p <- planAssets (makePlan usualRig scene), isJust (sourceSkin (plannedSource p)) ]
                                                                 | seed <- [1 .. 300], let scene = unGen genStrange (mkQCGen seed) 30 ])) ]
  where
    -- One bone each, standing at 0 when the mesh was bound to it, and here now. The last one has a second bone.
    tipped    = boneAt (fromTRS (Vec3 0 0 1) (Quat (sqrt 0.5) 0 0 (sqrt 0.5)) (Vec3 1 1 1))
    lifted    = boneAt (translation (Vec3 0 0 1))
    squashed  = boneAt (Affine 1 0 0 0  0 1 0 0  0 0 0 0)
    boneAt m  = Skin (V.singleton stranger) (V.singleton identity) (V.singleton m)
    halfKnown = Skin (V.fromList [stranger, "mChest"]) (V.replicate 2 identity) (V.replicate 2 identity)
    triangle  = Mesh "" [tied [([0], [1]), ([0], [1]), ([0], [1])] (partOf 0 corner3 (replicate 3 [0, 0, 1]) [] [0, 1, 2])]
    onBoth    = Mesh "" [tied [([0], [1]), ([1], [1]), ([0, 1], [0.5, 0.5])] (partOf 0 corner3 [] [] [0, 1, 2])]
    chair k   = boxPart 0 [0, 0, 0.5] [k, k, k]
    onBone p  = Mesh "" [tied (replicate (vertexCount p) ([0], [1])) p]
    -- A seat that hangs on no bone, placed in the world by itself.
    withSeat s = s { sceneMeshes = V.snoc (sceneMeshes s) (Mesh "" [boxPart 0 [0, 0, 0.125] [0.5, 0.5, 0.25]])
                   , sceneObjects = V.snoc (sceneObjects s) (Object "Shirt_PHYS" (V.length (sceneMeshes s)) (translation (Vec3 0 0 1)) (-1)) }
    -- A chair of 1 m, the same a little smaller, a seat, a chair of half the size, two balls, and the smaller chair made of brass.
    meshes  = V.fromList (map (Mesh "" . (: [])) [boxPart 0 [0, 0, 0.5] [1, 1, 1], boxPart 0 [0, 0, 0.5] [0.75, 0.75, 0.75], boxPart 0 [0, 0, 0.125] [0.5, 0.5, 0.25], boxPart 0 [0, 0, 0.25] [0.5, 0.5, 0.5]
                                                 , ball 16, ball 300, boxPart 1 [0, 0, 0.5] [0.75, 0.75, 0.75]])
    boxes n = [ thing ("Box " <> T.pack (show k)) 0 (Vec3 (fromIntegral k) 5 0) | k <- [1 .. n :: Int] ]
    -- The ball of 16 points, which looks different in a mirror.
    shells  = [ Object name 4 (fromTRS (Vec3 x 0 0) way large) (-1)
              | (name, x, way, large) <- [ ("Shell", 0, Quat 0 0 0 1, Vec3 (-1) 1 1), ("Shell.001", 3, Quat 0 0 1 0, Vec3 (-1) 1 1), ("Shell.002", 6, Quat 0.6 0 0 0.8, Vec3 2 (-1) 0.5)
                                         , ("Shell.003", 9, Quat 0.5 0.5 0.5 0.5, Vec3 (-1) (-1) (-3)) ] ]
    hullsOf = map (assetHulls . plannedAsset) . planAssets . planOf
    thing name mesh move = Object name mesh (translation move) (-1)
    planOf  = makePlan usualRig . sceneOf meshes
    sizes objects = sizesOf (planOf objects)
    sizesOf p = (length (planAssets p), length (planPlacements p), length (planRefused p))
    numbered name k = name <> "." <> T.justifyRight 3 '0' (T.pack (show (k :: Int)))
    tenChairs low = sceneOf meshes (concat [ [thing (numbered "Chair" k) 0 (Vec3 (3 * fromIntegral k) 0 0), thing (numbered "Chair_LOD1" k) low (Vec3 (3 * fromIntegral k) 0 (-0.01 * fromIntegral k))] | k <- [1 .. 10] ])
    middleOf m = (\(Box low high) -> times 0.5 (plus low high)) <$> boxAround (map partPositions (meshParts m))
    -- For each asset the middle of its low level and of its physics shape.
    boxesOf objects = [ (middleOf =<< levelLow (sourceLevels s), case sourcePhysics s of { Exact m -> middleOf m; _ -> Nothing }) | s <- map plannedSource (planAssets (planOf objects)) ]

-- ------------------------------------------------------------------------------------------------ speed

-- | Milliseconds for 204,800 triangles: before compression, and for the whole asset. The best of three, because other
-- programs run on the same computer.
speed :: IO (Double, Double)
speed = do
  times' <- forM [1 .. 3 :: Int] $ \k -> do
    -- Another model each time, so that no answer can be used twice.
    let source = (solo (meshParts hills)) { sourceNames = V.fromList (map (T.pack . (: show k)) "abcd") }
    _ <- evaluate (sum [ VS.foldl' (+) 0 (partPositions p) | p <- meshParts (levelHigh (sourceLevels source)) ])
    t0 <- getMonotonicTimeNSec
    _  <- evaluate (either (const 0) (sum . map (BS.length . plain . snd) . laidBlocks) (layOut source))
    t1 <- getMonotonicTimeNSec
    _  <- evaluate (either (const 0) (BS.length . assetBytes) (encode source))
    t2 <- getMonotonicTimeNSec
    pure (fromIntegral (t1 - t0) / 1.0e6, fromIntegral (t2 - t1) / 1.0e6)
  pure (minimum (map fst times'), minimum (map snd times'))

-- | Milliseconds for the plan of 4,000 copies of a box. Only the first one brings a low level, a hill of 51,200 triangles, and
-- the others use it too. So it has to be measured once. Once for each copy took many seconds.
crowd :: IO Double
crowd = do
  t0 <- getMonotonicTimeNSec
  _  <- evaluate (length (planPlacements (makePlan usualRig scene)))
  t1 <- getMonotonicTimeNSec
  pure (fromIntegral (t1 - t0) / 1.0e6)
  where
    scene    = sceneOf (V.fromList [Mesh "" [boxPart 0 [0.5, 0.5, 0] [1, 1, 0.5]], Mesh "" (take 1 (meshParts hills))])
      (Object "Hill_LOD1" 1 (translation (Vec3 0 0 0.0625)) (-1) : [ Object ("Hill" <> ending k) 0 (translation (Vec3 (2 * fromIntegral k) 0 0)) (-1) | k <- [0 .. 3999] ])
    ending k = if k == 0 then "" else "." <> T.justifyRight 3 '0' (T.pack (show (k :: Int)))

-- ------------------------------------------------------------------------------------------------ 5. files from Blender

-- | What the plan must refuse in the files that were made too large on purpose, and the files that nobody can read.
expectedRefusals :: [(String, [Refused])]
expectedRefusals = [("nine_materials", [OverEightFaces 9])]

unreadable :: [String]
unreadable = ["draco", "meshopt"]

-- | One line for each file: how many files, how many of them are wrong, and the largest differences.
setRun :: Maybe FilePath -> FilePath -> IO (Int, Int, Off)
setRun out dir = do
  there <- doesDirectoryExist dir
  unless there (putStrLn ("UPLOAD_ENCODE_SELFTEST no such folder: " ++ dir) >> exitWith (ExitFailure 3))
  files <- sort . filter ((`elem` [".glb", ".gltf"]) . takeExtension) <$> listDirectory dir
  when (null files) (putStrLn ("UPLOAD_ENCODE_SELFTEST no models in " ++ dir) >> exitWith (ExitFailure 3))
  results <- mapM (oneFile out dir) files
  twins   <- shirts dir
  forM_ twins (putStrLn . ("  WRONG the two shirts: " ++))
  pure (length results, length (filter (not . fst) results) + length (take 1 twins), foldMap snd results)

oneFile :: Maybe FilePath -> FilePath -> FilePath -> IO (Bool, Off)
oneFile out dir file = do
  got <- readModelFile (dir </> file)
  case got of
    Left finding -> do
      let good = name `elem` unreadable
      putStrLn (mark good ++ name ++ "  not read: " ++ show (findingKind finding))
      pure (good, mempty)
    Right (scene, _) -> do
      let plan    = makePlan usualRig scene
          refused = map snd (planRefused plan)
          heavy   = [ () | HeavyFace HighBlock _ n <- refused, n > mostPoints ]
          wrong   = [ "refused " ++ show refused | refused /= fromMaybe [] (lookup name expectedRefusals), not (name == "big_200k" && length heavy == 1 && length refused == 1) ]
                    ++ concat [ map T.unpack (prove (plannedSource p) (plannedAsset p)) | p <- planAssets plan ] ++ placedRight scene plan ++ tooFar off
          off     = foldMap (\p -> foldMap snd (differences (plannedSource p) (plannedAsset p))) (planAssets plan)
          bytes   = sum [ BS.length (assetBytes (plannedAsset p)) | p <- planAssets plan ]
      putStrLn (mark (null wrong) ++ name ++ "  " ++ show (length (planPlacements plan)) ++ " objects, " ++ show (length (planAssets plan)) ++ " assets, " ++ show bytes ++ " bytes"
                ++ (if null refused then "" else ", refused " ++ show refused) ++ (if null (planAssets plan) then "" else ", " ++ worst off))
      forM_ (take 5 wrong) (putStrLn . ("          " ++) . take 300)
      forM_ out (writePlan plan . (</> name))
      pure (null wrong, off)
  where
    name = takeBaseName file
    mark good = if good then "  ok    " else "  WRONG "

writePlan :: Plan -> FilePath -> IO ()
writePlan plan folder = do
  createDirectoryIfMissing True folder
  forM_ (zip [0 :: Int ..] (planAssets plan)) (\(n, p) -> BS.writeFile (folder </> show n ++ ".llmesh") (assetBytes (plannedAsset p)))
  BS.writeFile (folder </> "plan.json") (planJson plan)

-- | One shirt, rigged twice: once with bones that lie along the limbs, once with bones that all point the same way. It has
-- to come out the same.
shirts :: FilePath -> IO [String]
shirts dir = do
  got <- forM ["rigged_sl.glb", "rigged_along.glb"] (readModelFile . (dir </>))
  pure (case [ skin | Right (scene, _) <- got, p <- take 1 (planAssets (makePlan usualRig scene)), Just skin <- [sourceSkin (plannedSource p)] ] of
    [a, b] -> [ "other joints: " ++ show (wornJoints a, wornJoints b) | wornJoints a /= wornJoints b ]
              ++ [ "another inverse bind of " ++ T.unpack name | (name, m, n) <- zip3 (V.toList (wornJoints a)) (V.toList (wornInverseBinds a)) (V.toList (wornInverseBinds b)), not (nearList' m n) ]
    _      -> ["one of them is missing"])
  where
    nearList' m n = and (zipWith (\x y -> abs (x - y) <= 1.0e-5) (numbers m) (numbers n))
    numbers (Affine a b c x d e f y g h i z) = [a, b, c, x, d, e, f, y, g, h, i, z]

-- ------------------------------------------------------------------------------------------------ the run

worst :: Off -> String
worst off = "worst: positions " ++ shown (offPosition off) ++ " uvs " ++ shown (offUv off) ++ " steps, normals " ++ showFFloat (Just 5) (offNormal off) "" ++ " degrees, weights " ++ shown (offWeight off)
  where shown x = showFFloat (Just 3) x ""

main :: IO ()
main = run `catch` \e -> case fromException e of
  Just code -> throwIO (code :: ExitCode)
  Nothing   -> putStrLn ("UPLOAD_ENCODE_SELFTEST CRASH " ++ take 400 (show (e :: SomeException))) >> exitWith (ExitFailure 3)

run :: IO ()
run = do
  hSetEncoding stdout utf8
  args <- getArgs
  let how      = case [ b | (a, b, _) <- bends, a `elem` args ] of { b : _ -> b; [] -> NoBend }
      after a  = [ d | (x, d) <- zip args (drop 1 args), x == a ]
      count    = case [ n | d <- after "--sources", (n, "") <- reads d ] of { n : _ -> n; [] -> 1500 }
      switches = ["--set", "--out", "--sources"] ++ [ a | (a, _, _) <- bends ]
      strange  = [ a | a <- args, "--" `isPrefixOf` a, a `notElem` switches ]
  unless (null strange) (putStrLn ("UPLOAD_ENCODE_SELFTEST unknown switch " ++ unwords strange) >> exitWith (ExitFailure 3))
  let results = randomModels how count
      models  = concatMap fst results
      off     = foldl' (<>) mempty (map snd results)
      scenes  = randomScenes how 300
  if how /= NoBend then finish (map ("random models: " ++) (take 3 models) ++ map ("random scenes: " ++) (take 3 scenes)) "" else do
    let bodies = randomBodies 300
        pairs  = randomPairs 300
        facts  = concat [formatFacts, wrapFacts, physicsFacts, skinFacts, costFacts, rigFacts, planFacts]
        -- Each bend has to be noticed, and by the rule that is there for it.
        missed = [ switch ++ " is not noticed by the rule for " ++ rule ++ ", but: " ++ show (take 1 noticed)
                 | (switch, b, rule) <- bends, let noticed = if b == NoFlip then randomScenes b 100 else concatMap fst (randomModels b 300), not (any (hasRule rule) (take 1 noticed)) ]
    (laid, whole) <- speed
    copied <- crowd
    putStrLn ("  204,800 triangles: " ++ showFFloat (Just 0) laid "" ++ " ms before compression, " ++ showFFloat (Just 0) whole "" ++ " ms with it")
    putStrLn ("  a plan with 4,000 copies: " ++ showFFloat (Just 0) copied "" ++ " ms")
    putStrLn ("  " ++ worst off)
    sets <- mapM (setRun (case after "--out" of { d : _ -> Just d; [] -> Nothing })) (after "--set")
    let (files, wrongFiles) = (sum [ n | (n, _, _) <- sets ], sum [ n | (_, n, _) <- sets ])
    finish (map ("random models: " ++) models ++ map ("random bodies: " ++) bodies ++ map ("random scenes: " ++) scenes ++ map ("random pairs: " ++) pairs ++ [ "fact: " ++ name | (name, False) <- facts ]
            ++ map ("bent: " ++) missed ++ [ "speed: 204,800 triangles take " ++ show laid ++ " ms" | laid > 1500 ] ++ [ "speed: a plan with 4,000 copies takes " ++ show copied ++ " ms" | copied > 2000 ] ++ [ "files: " ++ show wrongFiles ++ " of " ++ show files | wrongFiles > 0 ])
           ("sources=" ++ show count ++ " bodies=300 scenes=300 bent=" ++ show (length bends) ++ " facts=" ++ show (length facts) ++ " files=" ++ show files)
  where
    -- A complaint reads "model 12: rule: what is wrong".
    hasRule rule complaint = (": " ++ rule ++ ": ") `isInfixOf` complaint

-- | One line at the end. A bad run lists what is wrong first, and the last line names the first of it.
finish :: [String] -> String -> IO ()
finish wrong told = case wrong of
  []        -> putStrLn ("UPLOAD_ENCODE_SELFTEST PASS " ++ told)
  first : _ -> do
    forM_ (take 20 wrong) (putStrLn . ("  WRONG " ++) . take 300)
    putStrLn ("UPLOAD_ENCODE_SELFTEST FAIL " ++ take 300 first)
    exitWith (ExitFailure 1)
