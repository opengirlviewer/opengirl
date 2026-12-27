{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
-- | The proof that an asset holds what it was made from. It reads the bytes back with the decoder that draws every mesh
-- of the grid, and compares corner by corner with the model. It also applies the strictest of all readers' rules to the
-- raw numbers (llvolume.cpp:2445-2857 and llmodel.cpp:1631-1940 of the Second Life Viewer), because our own decoder
-- forgives some mistakes that others refuse.
--
-- It is run before every upload, so it must never fail with an exception. It does not use the code that wrote the bytes.
module Viewer.Upload.Prove
  ( prove
    -- * For the test
  , Off(..), differences
  ) where

import qualified Codec.Compression.Zlib.Internal as Z
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.List (mapAccumL, nubBy, sort, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Unboxed as VU
import GHC.Float (float2Double)
import Linear (V4(..))
import Numeric (showFFloat)

import LLCommon.LLSD (LLSD(..))
import LLCommon.LLSDSerialize (deserializeBinaryConsumedStrict)
import Renderer.Types (PBRVertex(..))
import Viewer.MeshDecode (BoneWeight(..), MeshLOD(..), MeshSubmesh(..), SkinInfo(..), decodeMeshAssetSingleLOD, decodeSubmeshCapped)
import Viewer.Upload.Asset
import Viewer.Upload.Model
import Viewer.Upload.Shape (at, cornerAt, mapVec, rowAt, unit, zipVec)

-- | What is wrong with the asset. Nothing = every reader sees what the creator made. Each line begins with the rule that
-- was broken.
prove :: Source -> Asset -> [Text]
prove source asset = take 20 $ case opened (assetBytes asset) of
  Left why     -> ["header: " <> why]
  Right header -> concat
    [ headerRules asset header, faceRules source asset
    , concat [ levelRules source asset header block mesh | (block, mesh) <- levelList (sourceLevels source) ]
    , [ "levels: nobody asked for " <> blockName b | b <- [LowestBlock .. HighBlock], isJust (lookup (blockName b) (headerBlocks header))
                                                   , b `notElem` map fst (levelList (sourceLevels source)) ]
    , physicsRules source asset header, skinRules source asset header ]
{-# INLINABLE prove #-}

number :: Int -> Text
number = T.pack . show

decimal :: Double -> Text
decimal x = T.pack (showFFloat (Just 3) x "")

-- ------------------------------------------------------------------------------------------------ the header

-- | How long the header is, and for each block where it starts behind the header and how long it is.
data Header = Header { headerLength :: !Int, headerBlocks :: [(Text, (Int, Int))] }

opened :: BS.ByteString -> Either Text Header
opened bytes = case deserializeBinaryConsumedStrict bytes of
  Left why                      -> Left (T.pack why)
  Right (LLSDMap entries, used) -> Header used <$> mapM entry (M.toList entries)
  Right _                       -> Left "it is no map"
  where
    entry (name, LLSDMap m)
      | M.size m == 2, Just (LLSDInteger offset) <- M.lookup "offset" m, Just (LLSDInteger size) <- M.lookup "size" m
      = Right (T.pack name, (fromIntegral offset, fromIntegral size))
    entry (name, _) = Left ("the key " <> T.pack name <> " does not belong there")

headerRules :: Asset -> Header -> [Text]
headerRules asset (Header len blocks) = concat
  [ [ "header: it has " <> number len <> " bytes, and readers fetch 4096" | len >= 4096 ]
  , [ "header: there is no " <> blockName b | b <- [ConvexBlock, HighBlock], isNothing (lookup (blockName b) blocks) ]
  , [ "header: nobody knows a block called " <> name | (name, _) <- blocks, name `notElem` names ]
  , [ "offsets: " <> name <> " starts at " <> number offset <> " instead of " <> number start
    | ((name, (offset, size)), start) <- zip inOrder starts, offset /= start || size <= 0 ]
  , [ "offsets: the blocks do not end where the file ends" | len + sum sizes /= BS.length (assetBytes asset) ]
  , [ "header: the blocks have other sizes than we were told" | assetBlocks asset /= zip (map fst inOrder) sizes ] ]
  where
    names   = map blockName [minBound .. maxBound]
    inOrder = [ (name, place) | name <- names, Just place <- [lookup name blocks] ]
    sizes   = map (snd . snd) inOrder
    starts  = scanl (+) 0 sizes

-- | What a block holds. Nothing = the asset does not have it.
content :: Asset -> Header -> Block -> Maybe (Either Text LLSD)
content asset header block = do
  (offset, size) <- lookup (blockName block) (headerBlocks header)
  Just $ do
    bytes <- BS.concat <$> unpacked (BS.take size (BS.drop (headerLength header + offset) (assetBytes asset)))
    (value, used) <- either (Left . T.pack) Right (deserializeBinaryConsumedStrict bytes)
    if used == BS.length bytes then Right value else Left "there is something behind its end"
  where
    unpacked = Z.foldDecompressStreamWithInput (\piece -> fmap (piece :)) (\rest -> if BL.null rest then Right [] else Left "there is something behind its last byte")
                 (Left . T.pack . show) (Z.decompressST Z.zlibFormat Z.defaultDecompressParams) . BL.fromStrict

-- | Two or three numbers under one name.
numbersAt :: String -> M.Map String LLSD -> [Double]
numbersAt key m = case M.lookup key m of
  Just (LLSDArray values) | all isReal values -> [ x | LLSDReal x <- V.toList values ]
  _                                           -> []
  where isReal v = case v of { LLSDReal _ -> True; _ -> False }

threeAt :: String -> M.Map String LLSD -> Maybe Vec3
threeAt key m = case numbersAt key m of
  [x, y, z] -> Just (Vec3 x y z)
  _         -> Nothing

-- | The lowest and the highest corner under one name.
domainAt :: String -> M.Map String LLSD -> ([Double], [Double])
domainAt key m = case M.lookup key m of
  Just (LLSDMap d) -> (numbersAt "Min" d, numbersAt "Max" d)
  _                -> ([], [])

bytesAt :: String -> M.Map String LLSD -> Maybe BS.ByteString
bytesAt key m = case M.lookup key m of
  Just (LLSDBinary b) -> Just b
  _                   -> Nothing

-- ------------------------------------------------------------------------------------------------ faces

-- | The points of all triangles that use three different ones, three for each triangle.
cornersOf :: Part -> VU.Vector Int
cornersOf p = VU.concatMap triangle (VU.enumFromN 0 (triangleCount p))
  where
    triangle t = let (a, b, c) = (corner (3 * t), corner (3 * t + 1), corner (3 * t + 2))
                 in if a == b || b == c || a == c then VU.empty else VU.fromListN 3 [a, b, c]
    corner = cornerAt (partIndices p)

-- | The parts of a level that show something.
shownIn :: Mesh -> [(Part, VU.Vector Int)]
shownIn mesh = [ (p, corners) | p <- meshParts mesh, let corners = cornersOf p, not (VU.null corners) ]

faceRules :: Source -> Asset -> [Text]
faceRules source asset = concat
  [ [ "faces: they do not lie in the order of their materials' names" | or (zipWith (>) keys (drop 1 keys)) ]
  , [ "faces: they are not the materials of the high level" | sort faces /= sort (map (partMaterial . fst) (shownIn (levelHigh (sourceLevels source)))) ]
  , [ "faces: there are " <> number (length faces) | null faces || length faces > mostFaces ] ]
  where
    faces = assetFaces asset
    keys  = map (faceKey . nameIn (sourceNames source)) faces

-- | One face of one level: its name for a complaint, the part it was made from, and what the bytes say.
data Pair = Pair
  { pairName    :: Text
  , pairPart    :: Part
  , pairCorners :: VU.Vector Int
  , pairRaw     :: M.Map String LLSD
  , pairSeen    :: MeshSubmesh
  }

hasUvs :: Pair -> Bool
hasUvs pair = VS.length (partUvs (pairPart pair)) == 2 * vertexCount (pairPart pair)

-- | Every face of a level beside the part that belongs there, and what is wrong with the list itself.
pairsOf :: Source -> Asset -> Header -> Block -> Mesh -> ([Text], [Pair])
pairsOf source asset header block mesh = case content asset header block of
  Nothing                          -> (["levels: " <> blockName block <> " is not there"], [])
  Just (Left why)                  -> (["levels: " <> blockName block <> ": " <> why], [])
  Just (Right (LLSDArray entries))
    | V.length entries /= length wanted -> ([ "faces: " <> blockName block <> " has " <> number (V.length entries) <> " places instead of " <> number (length wanted) ], [])
    | otherwise -> let (wrong, pairs) = beside (zip3 [0 ..] (V.toList entries) wanted) (seen entries)
                   in ([ "faces: a part of " <> blockName block <> " has no place" | not (null left) ] ++ wrong, pairs)
  Just (Right _)                   -> (["levels: " <> blockName block <> " is no list"], [])
  where
    called         = nameIn (sourceNames source)
    -- As in 'Viewer.Upload.Encode.matchFaces': the number of the material comes before its name.
    (left, wanted) = mapAccumL byName (fst sure) (zip (assetFaces asset) (snd sure))
    sure = mapAccumL (\rest face -> give ((== face) . partMaterial . fst) rest) (shownIn mesh) (assetFaces asset)
    byName rest (face, found) = maybe (give ((== called face) . called . partMaterial . fst) rest) (\p -> (rest, Just p)) found
    give fits rest = case break fits rest of
      (before, p : after) -> (before ++ after, Just p)
      _                   -> (rest, Nothing)
    -- Our decoder leaves empty faces out, or gives them without triangles; that is a setting of the viewer.
    -- It reads a level in one piece and stops at 65,536 points for all faces together. Second Life lets every face have so many, so
    -- a level with more of them is read face by face.
    seen :: V.Vector LLSD -> [MeshSubmesh]
    seen entries = filter (not . VS.null . msIndices) (if sum (map (vertexCount . fst) (shownIn mesh)) > 65536
      then mapMaybe (decodeSubmeshCapped 65536) (V.toList entries)
      else case decodeMeshAssetSingleLOD (assetBytes asset) (T.unpack (blockName block)) of
        Just (_, _, _, lod) -> mlSubmeshes lod
        Nothing             -> [])

    beside :: [(Int, LLSD, Maybe (Part, VU.Vector Int))] -> [MeshSubmesh] -> ([Text], [Pair])
    beside [] rest = ([ "faces: " <> blockName block <> " shows more than it should" | not (null rest) ], [])
    beside ((k, entry, want) : more) rest = case (entry, want, rest) of
      (LLSDMap m, Nothing, _) | M.member "NoGeometry" m -> beside more rest
      (LLSDMap m, Just (p, corners), now : later) | not (M.member "NoGeometry" m) ->
        let (wrong, pairs) = beside more later in (wrong, Pair (place k) p corners m now : pairs)
      _ -> ([ "faces: " <> place k <> (if isJust want then " should show something" else " should be empty") ], [])
    place k = blockName block <> " face " <> number k

levelRules :: Source -> Asset -> Header -> Block -> Mesh -> [Text]
levelRules source asset header block mesh = wrong ++ sameDomain ++ concatMap (pairRules source asset) pairs
  where
    (wrong, pairs) = pairsOf source asset header block mesh
    domains        = S.fromList (map (domainAt "PositionDomain" . pairRaw) pairs)
    sameDomain     = [ "positions: the faces of " <> blockName block <> " have different domains" | S.size domains > 1 ]

pairRules :: Source -> Asset -> Pair -> [Text]
pairRules source asset pair = rawRules source asset pair ++ case pairOff source asset pair of
  Nothing  -> [ "triangles: " <> pairName pair <> " has " <> number (VS.length (msIndices (pairSeen pair)) `quot` 3) <> " instead of " <> number (VU.length (pairCorners pair) `quot` 3) ]
  Just off -> concat
    [ says "positions" (offPosition off) 0.52 " steps of its 16 bits", says "uvs" (offUv off) 0.52 " steps of its 16 bits"
    , says "normals" (offNormal off) 0.002 " degrees", says "weights" (offWeight off) 1.6 " of 65535" ]
  where says rule off most what = [ rule <> ": " <> pairName pair <> " is wrong by " <> decimal off <> what | not (off <= most) ]

-- | The rules of the strictest reader, on the numbers as they are stored.
rawRules :: Source -> Asset -> Pair -> [Text]
rawRules source asset pair@(Pair name _ _ m seen) = concat
  [ [ "positions: " <> name <> " has " <> number points <> " points" | points < 1 || points > mostPoints || sizeOf "Position" /= Just (6 * points) ]
  , [ "positions: " <> name <> " leaves the cube" | not (length lows == 3 && length highs == 3 && and (zipWith (<=) lows highs) && all (>= -0.500001) lows && all (<= 0.500001) highs) ]
  , [ "positions: " <> name <> " has another size than the object" | threeAt "NormalizedScale" m /= Just (assetSize asset) ]
  , [ "triangles: " <> name <> " has half a triangle" | maybe True (\n -> n == 0 || n `rem` 6 /= 0) (sizeOf "TriangleList") ]
  , [ "triangles: " <> name <> " uses a point that is not there" | VS.any ((>= points) . fromIntegral) (msIndices seen) ]
  , [ "normals: " <> name <> " has too few" | sizeOf "Normal" /= Just (6 * points) ]
  , [ "uvs: " <> name <> " has too few" | sizeOf "TexCoord0" /= Just (4 * points) ]
  , [ "uvs: " <> name <> " does not say where they lie" | (length uvLows, length uvHighs) /= (2, 2) ]
  , [ "uvs: " <> name <> " has some that are not 0, and nobody gave any" | not (hasUvs pair), any (/= 0) (uvLows ++ uvHighs) ]
  , case (sourceSkin source, bytesAt "Weights" m) of
      (Nothing, Nothing)      -> []
      (Just skin, Just bytes) -> [ "weights: " <> name <> " " <> why | Just why <- [tieTrouble (V.length (wornJoints skin)) points bytes] ]
      (_, given)              -> [ "weights: " <> name <> (if isJust given then " has some, and nobody gave any" else " has none") ] ]
  where
    points            = maybe 0 (`quot` 6) (sizeOf "Position")
    sizeOf key        = BS.length <$> bytesAt key m
    (lows, highs)     = domainAt "PositionDomain" m
    (uvLows, uvHighs) = domainAt "TexCoord0Domain" m

-- | Reads the weights of so many points without forgiving anything.
tieTrouble :: Int -> Int -> BS.ByteString -> Maybe Text
tieTrouble joints points bytes = go 0 0
  where
    go :: Int -> Int -> Maybe Text
    go !i !from
      | i >= points = if from == BS.length bytes then Nothing else Just "do not end with the last point"
      | otherwise   = either Just (go (i + 1)) (point from 0 65535)
    point :: Int -> Int -> Int -> Either Text Int
    point !from !count !before = case BS.unpack (BS.take 3 (BS.drop from bytes)) of
      _ | count == 4             -> Right from
      0xFF : _ | count > 0       -> Right (from + 1)
               | otherwise       -> Left "leave a point without a joint"
      [joint, low, high]
        | fromIntegral joint >= joints  -> Left "name a joint that the skin does not have"
        | share > before                -> Left "do not begin with the strongest"
        | share < faintest && count > 0 -> Left "hold one that readers would make stronger"
        | otherwise                     -> point (from + 3) (count + 1) share
        where share = fromIntegral low + 256 * fromIntegral high
      _                          -> Left "end in the middle of a point"

-- ------------------------------------------------------------------------------------------------ how far off

-- | The largest differences between a face and the part it was made from. Positions and UVs in steps of their 16 bits
-- (0.5 is what rounding costs), normals in degrees, weights in 65535ths. What a 32-bit number cannot hold is not counted.
data Off = Off { offPosition, offUv, offNormal, offWeight :: !Double }
  deriving (Show, Eq)

instance Semigroup Off where
  Off a b c d <> Off w x y z = Off (max a w) (max b x) (max c y) (max d z)

instance Monoid Off where
  mempty = Off 0 0 0 0

-- | The same for every face of every level that could be read.
differences :: Source -> Asset -> [(Text, Off)]
differences source asset = case opened (assetBytes asset) of
  Left _       -> []
  Right header -> [ (pairName pair, off) | (block, mesh) <- levelList (sourceLevels source), pair <- snd (pairsOf source asset header block mesh)
                                         , Just off <- [pairOff source asset pair] ]
{-# INLINABLE differences #-}

-- | A distance in steps, after taking off what the numbers themselves cannot hold. Without end for what is no number.
inSteps :: Double -> Double -> Double -> Double
inSteps step noise miss
  | miss <= noise           = 0
  | miss > noise, step > 0  = (miss - noise) / step
  | otherwise               = 1 / 0

-- | Nothing = another number of triangles.
pairOff :: Source -> Asset -> Pair -> Maybe Off
pairOff source asset pair@(Pair _ p corners m seen)
  | VU.length corners /= VS.length (msIndices seen) = Nothing
  | otherwise = Just (VU.ifoldl' (\off i a -> off <> cornerOff a (maybe 0 fromIntegral (msIndices seen VS.!? i))) mempty corners)
  where
    cornerOff a b = case msVertices seen VS.!? b of
      Nothing -> Off (1 / 0) (1 / 0) (1 / 0) (1 / 0)
      Just v  -> Off (positionOff a (pvPos v)) (uvOff a (pvTexCoord v)) (normalOff a (pvNormal v)) (weightOff a b)

    reach         = let (lows, highs) = domainAt "PositionDomain" m in zipWith (-) highs lows
    Vec3 sx sy sz = assetSize asset
    Vec3 cx cy cz = assetCentre asset
    positionOff a (x, y, z) = case reach of
      [rx, ry, rz] -> let Vec3 px py pz = rowAt (partPositions p) a
                      in maximum [positionOn rx sx cx x px, positionOn ry sy cy y py, positionOn rz sz cz z pz]
      _            -> 1 / 0
    -- Along an axis without thickness everything lies in the middle; it may have been up to 0.01 mm thick.
    positionOn far size centre got want = inSteps (far * size / 65535) (1.5e-7 * size + (if far == 0 && got == 0 then 5.1e-6 else 0))
                                                  (abs (float2Double got * size + centre - want))

    (uvLows, uvHighs) = domainAt "TexCoord0Domain" m
    uvReach           = zipWith (-) uvHighs uvLows
    uvNoise           = 1.5e-7 * (1 + maximum (0 : map abs (uvLows ++ uvHighs)))
    -- Without UVs all of them have to be 0.
    uvAt k = if hasUvs pair then float2Double (partUvs p `at` k) else 0
    uvOff a (u, v) = case uvReach of
      -- Our decoder counts V from the top of the picture, the asset and the model from the bottom.
      [ru, rv] -> max (uvOn ru u (uvAt (2 * a))) (uvOn rv v (1 - uvAt (2 * a + 1)))
      _        -> 1 / 0
    uvOn far got want = inSteps (far / 65535) uvNoise (abs (float2Double got - want))

    normalOff a (x, y, z)
      | VS.length (partNormals p) /= VS.length (partPositions p) = 0
      | miss >= 0 = sqrt miss * 180 / pi
      | otherwise = 1 / 0
      where
        Vec3 nx ny nz = unit (zipVec (*) (assetSize asset) (rowAt (partNormals p) a))
        miss = (float2Double x - nx) ^ (2 :: Int) + (float2Double y - ny) ^ (2 :: Int) + (float2Double z - nz) ^ (2 :: Int)

    ties = V.fromList (fromMaybe [] (msWeights seen))
    weightOff a b
      | isNothing (sourceSkin source) = 0
      | otherwise = maybe (1 / 0) (weightsBeside (wantedTies p a)) (ties V.!? b)

-- | The joints that a point should follow, with their weights: without the ones that are too faint.
wantedTies :: Part -> Int -> [(Int, Double)]
wantedTies p a = case (strong, sortOn (negate . snd) own) of
  ([], strongest : _) -> [strongest]
  ([], [])            -> [(0, 1)]
  (some, _)           -> some
  where
    own    = [ (maybe 0 fromIntegral (partJoints p VS.!? k), float2Double w) | k <- [4 * a .. 4 * a + 3], let w = partWeights p `at` k, w > 0 ]
    strong = [ tie | tie@(_, w) <- own, w * 65535 + 0.5 >= fromIntegral faintest ]

weightsBeside :: [(Int, Double)] -> BoneWeight -> Double
weightsBeside want (BoneWeight (j0, j1, j2, j3) (w0, w1, w2, w3)) = maximum (0 : map beside want ++ strangers) * 65535
  where
    got   = [ (fromIntegral j, float2Double w) | (j, w) <- [(j0, w0), (j1, w1), (j2, w2), (j3, w3)] ]
    total = sum (map snd want)
    of' j ties' = sum [ w | (k, w) <- ties', k == j ]
    beside (j, _) = let miss = abs (of' j got - of' j want / total) in if miss >= 0 then miss else 1 / 0
    strangers = [ w | (j, w) <- got, j `notElem` map fst want ]

-- ------------------------------------------------------------------------------------------------ physics

physicsRules :: Source -> Asset -> Header -> [Text]
physicsRules source asset header = shapeRule ++ exactRules ++ case content asset header ConvexBlock of
  Nothing                -> []     -- the rules for the header have said it
  Just (Left why)        -> ["physics: " <> why]
  Just (Right (LLSDMap m)) -> case (threeAt "Min" m, threeAt "Max" m, bytesAt "BoundingVerts" m) of
    (Just low, Just high, Just wrap) -> wrapRules source asset low high wrap ++ pieceRules source asset low high m ++ hullRule wrap (bytesAt "HullList" m)
    _                                -> ["physics: there is no wrap around the shape"]
  Just (Right _)         -> ["physics: the block is no map"]
  where
    -- 2 = one wrap, 0 = what the asset says (llmeshrepository.cpp:2801-2809).
    shapeRule  = [ "physics: the request would name shape type " <> number (assetShape asset) | assetShape asset /= (case sourcePhysics source of { OneHull _ -> 2; _ -> 0 }) ]
    -- Nothing reads them, but Linden's uploader sends them for every shape.
    withNormals block = case block of
      Just (Right (LLSDArray faces)) -> and [ sized "Normal" == sized "Position" && isJust (sized "Normal") | LLSDMap m <- V.toList faces, let sized key = BS.length <$> bytesAt key m ]
      _                              -> False
    -- What the server will charge for.
    hullRule wrap counts = [ "physics: the hulls have other numbers of points than we were told" | assetHulls asset /= (case sourcePhysics source of
      OneHull _ -> [BS.length wrap `quot` 6]
      Pieces _  -> maybe [] hullCounts counts
      Exact _   -> []) ]
    exactRules = case sourcePhysics source of
      Exact mesh -> trianglesRules asset mesh ++ [ "physics: " <> blockName PhysicsBlock <> " has no normal for each point" | not (withNormals (content asset header PhysicsBlock)) ]
      _          -> [ "physics: nobody asked for " <> blockName PhysicsBlock | isJust (lookup (blockName PhysicsBlock) (headerBlocks header)) ]

-- | Points of 6 bytes between two corners, back in mesh space.
pointsIn :: Asset -> Vec3 -> Vec3 -> BS.ByteString -> [Vec3]
pointsIn asset low high bytes = [ placed (Vec3 (short i) (short (i + 2)) (short (i + 4))) | i <- [0, 6 .. BS.length bytes - 6] ]
  where
    byte i   = maybe 0 fromIntegral (bytes BS.!? i) :: Double
    short i  = (byte i + 256 * byte (i + 1)) / 65535
    placed v = zipVec (+) (assetCentre asset) (zipVec (*) (assetSize asset) (zipVec (+) low (zipVec (*) v (zipVec (-) high low))))

-- | How far a point may be from where it should be: so many steps, and what is lost along an axis without thickness.
allowed :: Asset -> Double -> Vec3 -> Vec3 -> Vec3
allowed asset steps low high = zipVec (\size reach -> steps * reach * size / 65535 + 3.0e-7 * size + (if reach == 0 then 5.1e-6 else 0)) (assetSize asset) (zipVec (-) high low)

near :: Vec3 -> Vec3 -> Vec3 -> Bool
near (Vec3 a b c) (Vec3 x y z) (Vec3 p q r) = abs (x - p) <= a && abs (y - q) <= b && abs (z - r) <= c

-- | The points of what the wrap goes around: some tables, and which of their rows count.
bumped :: Source -> [(VS.Vector Float, VU.Vector Int)]
bumped source = case sourcePhysics source of
  OneHull _     -> cornersIn (levelHigh (sourceLevels source))
  Pieces pieces -> [ (piece, VU.enumFromN 0 (VS.length piece `quot` 3)) | piece <- pieces ]
  Exact mesh    -> cornersIn mesh
  where cornersIn mesh = [ (partPositions p, corners) | (p, corners) <- shownIn mesh ]

dot :: Vec3 -> Vec3 -> Double
dot (Vec3 a b c) (Vec3 x y z) = a * x + b * y + c * z

-- | The wrap has no more points than it may have, and no fewer than 4 if the shape has 4. None is there twice, and each
-- is a point of the shape. Nothing sticks out of it, unless all the points it may have are used up.
wrapRules :: Source -> Asset -> Vec3 -> Vec3 -> BS.ByteString -> [Text]
wrapRules source asset low high wrap = concat
  [ [ "physics: the wrap has " <> number count <> " points, and it may have " <> number (wrapLimit (sourcePhysics source)) | count > wrapLimit (sourcePhysics source) || BS.length wrap /= 6 * count ]
  , [ "physics: the wrap has only " <> number count <> " points" | count < length (take 4 (nubBy (near together) (concat [ map (rowAt table) (VU.toList numbers) | (table, numbers) <- shape ]))) ]
  , [ "physics: the wrap has a point twice" | S.size (S.fromList [ BS.take 6 (BS.drop i wrap) | i <- [0, 6 .. BS.length wrap - 6] ]) /= count ]
  , [ "physics: the wrap has a point that the shape does not have" | not (all (\v -> any (\(table, numbers) -> VU.any (near slack v . rowAt table) numbers) shape) points) ]
  , [ "physics: the shape sticks out of its wrap by " <> decimal gap <> " of its size" | count < wrapLimit (sourcePhysics source), not (gap <= 0.0175) ] ]
  where
    count    = BS.length wrap `quot` 6
    points   = pointsIn asset low high wrap
    slack    = allowed asset 0.6 low high
    shape    = bumped source
    reach v  = maximum (-1 / 0 : [ VU.foldl' (\far a -> max far (dot v (rowAt table a))) (-1 / 0) numbers | (table, numbers) <- shape ])
    sides    = Vec3 (reach (Vec3 1 0 0) + reach (Vec3 (-1) 0 0)) (reach (Vec3 0 1 0) + reach (Vec3 0 (-1) 0)) (reach (Vec3 0 0 1) + reach (Vec3 0 0 (-1)))
    -- Points this close may become one when they are rounded to 16 bits.
    together = mapVec (\s -> if s < 1.0e-5 then 1 else 2.0e-4 * s) sides
    -- Seen towards the sides, edges and corners of its box, with every side of the box taken as 1. (The wrap ends when a
    -- gap is under a hundredth of the diagonal, and that is 1.732 then.)
    factor   = mapVec (\s -> if s < 1.0e-5 then 0 else 1 / s) sides
    gap      = maximum [ reach look - maximum (-1 / 0 : map (dot look) points)
                       | x <- [-1, 0, 1], y <- [-1, 0, 1], z <- [-1, 0, 1], (x, y, z) /= (0, 0, 0)
                       , let look = zipVec (*) factor (unit (zipVec (\f way -> if f > 0 then way else 0) factor (Vec3 x y z))) ]

-- | One byte for each piece; 0 stands for 256.
hullCounts :: BS.ByteString -> [Int]
hullCounts counts = [ if c == 0 then 256 else fromIntegral c | c <- BS.unpack counts ]

pieceRules :: Source -> Asset -> Vec3 -> Vec3 -> M.Map String LLSD -> [Text]
pieceRules source asset low high m = case (sourcePhysics source, bytesAt "HullList" m, bytesAt "Positions" m) of
  (Pieces pieces, Just counts, Just points) ->
    let stated = hullCounts counts
        want   = [ rowAt piece k | piece <- pieces, k <- [0 .. VS.length piece `quot` 3 - 1] ]
        slack  = allowed asset 0.52 low high
    in [ "physics: the pieces have other numbers of points" | stated /= map ((`quot` 3) . VS.length) pieces || 6 * sum stated /= BS.length points ]
       ++ [ "physics: the pieces are not where they should be" | not (and (zipWith (near slack) (pointsIn asset low high points) want)) ]
  (Pieces _, _, _)      -> ["physics: the pieces are not there"]
  (_, Nothing, Nothing) -> []
  _                     -> ["physics: there are pieces, and nobody gave any"]

-- | The triangles of an exact shape in their order. Only slivers without area may be missing.
trianglesRules :: Asset -> Mesh -> [Text]
trianglesRules asset mesh = case decodeMeshAssetSingleLOD (assetBytes asset) (T.unpack (blockName PhysicsBlock)) of
  Just (_, _, _, lod) | [face] <- mlSubmeshes lod -> walk (triangles (seenCorner face) (VS.length (msIndices face))) wanted
  _ -> ["physics: " <> blockName PhysicsBlock <> " cannot be read"]
  where
    wanted = concat [ triangles (\i -> rowAt (partPositions p) (fromMaybe 0 (corners VU.!? i))) (VU.length corners) | (p, corners) <- shownIn mesh ]
    triangles corner n = [ (corner i, corner (i + 1), corner (i + 2)) | i <- [0, 3 .. n - 3] ]
    seenCorner face i = case msVertices face VS.!? maybe 0 fromIntegral (msIndices face VS.!? i) of
      Just v  -> let (x, y, z) = pvPos v in zipVec (+) (assetCentre asset) (zipVec (*) (assetSize asset) (Vec3 (float2Double x) (float2Double y) (float2Double z)))
      Nothing -> Vec3 (1 / 0) 0 0
    slack = allowed asset 0.52 (Vec3 (-0.5) (-0.5) (-0.5)) (Vec3 0.5 0.5 0.5)
    slack' = zipVec max slack (Vec3 5.1e-6 5.1e-6 5.1e-6)
    walk got [] = [ "physics: there are more triangles than there should be" | not (null got) ]
    walk ((a, b, c) : got) ((p, q, r) : want) | near slack' a p && near slack' b q && near slack' c r = walk got want
    walk got ((p, q, r) : want)
      | sliver p q r = walk got want
      | otherwise    = ["physics: a triangle is missing or in another place"]
    sliver p q r = let Vec3 ax ay az = inCube q p; Vec3 bx by bz = inCube r p
                       (nx, ny, nz) = (ay * bz - az * by, az * bx - ax * bz, ax * by - ay * bx)
                   in nx * nx + ny * ny + nz * nz < 5.0e-7
    inCube v from = zipVec (/) (zipVec (-) v from) (zipVec (*) (Vec3 2 2 2) (assetSize asset))

-- ------------------------------------------------------------------------------------------------ skin

skinRules :: Source -> Asset -> Header -> [Text]
skinRules source asset header = case (sourceSkin source, content asset header SkinBlock) of
  (Nothing, Nothing)                  -> []
  (Nothing, Just _)                   -> ["skin: there is one, and nobody gave any"]
  (Just _, Nothing)                   -> ["skin: it is not there"]
  (Just _, Just (Left why))           -> ["skin: " <> why]
  (Just skin, Just (Right (LLSDMap m))) -> case decodeMeshAssetSingleLOD (assetBytes asset) (T.unpack (blockName HighBlock)) of
    Just (_, _, Just info, _) -> jointRules skin info ++ bindRules asset skin info ++ offsetRules skin info m
    _                         -> ["skin: our decoder cannot read it"]
  (Just _, Just (Right _))            -> ["skin: it is no map"]

jointRules :: WornSkin -> SkinInfo -> [Text]
jointRules skin info = concat
  [ [ "joints: other names than we gave" | map T.pack (siJointNames info) /= V.toList (wornJoints skin) ]
  , [ "joints: there are " <> number count <> ", and 110 are possible" | count < 1 || count > mostJoints ]
  , [ "joints: not each of them has one inverse bind" | length (siInvBindMatrices info) /= count || V.length (wornInverseBinds skin) /= count ] ]
  where count = V.length (wornJoints skin)

bindRules :: Asset -> WornSkin -> SkinInfo -> [Text]
bindRules asset skin info =
  [ "inverse binds: the one of " <> name <> " is wrong" | (name, want, got) <- zip3 (V.toList (wornJoints skin)) (V.toList (wornInverseBinds skin)) (siInvBindMatrices info), not (sameMatrix want got) ]
  ++ [ "bind shape: it does not undo the cube" | not (sameMatrix (Affine sx 0 0 cx  0 sy 0 cy  0 0 sz cz) (siBindShapeMatrix info)) ]
  where
    Vec3 sx sy sz = assetSize asset
    Vec3 cx cy cz = assetCentre asset

-- | Offsets only count when every joint has one. Their 3x3 part is that of the inverse bind.
offsetRules :: WornSkin -> SkinInfo -> M.Map String LLSD -> [Text]
offsetRules skin info m = case (wornOffsets skin, siAltInvBindMats info) of
  (Nothing, Nothing) -> [ "offsets of joints: a key that needs them is there without them" | any (`M.member` m) ["alt_inverse_bind_matrix", "pelvis_offset", "lock_scale_if_joint_position"] ]
  (Just want, Just got) -> concat
    [ [ "offsets of joints: not every joint has one" | length got /= V.length (wornJoints skin) || V.length want /= V.length (wornJoints skin) ]
    , [ "offsets of joints: the one of " <> name <> " is wrong"
      | (name, place, bind, seen) <- zip4' (V.toList (wornJoints skin)) (V.toList want) (V.toList (wornInverseBinds skin)) got, not (sameMatrix (movedTo place bind) seen) ]
    , [ "offsets of joints: the lift of the pelvis is wrong" | M.lookup "pelvis_offset" m /= Just (LLSDReal (wornPelvisOffset skin)) ]
    , [ "offsets of joints: the lock of the scale is wrong" | M.lookup "lock_scale_if_joint_position" m /= (if wornLockScale skin then Just (LLSDBool True) else Nothing) ] ]
  _ -> ["offsets of joints: they are there or not, but not as we asked"]
  where
    movedTo (Vec3 x y z) (Affine a b c _ d e f _ g h i _) = Affine a b c x d e f y g h i z
    zip4' (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4' as bs cs ds
    zip4' _ _ _ _ = []

-- | Our decoder has turned the matrix so that it multiplies a column, like ours.
sameMatrix :: Affine -> V4 (V4 Float) -> Bool
sameMatrix (Affine a b c x d e f y g h i z) (V4 r0 r1 r2 r3) =
  and (zipWith (\p q -> abs (p - float2Double q) <= 1.0e-6 * (1 + abs p)) [a, b, c, x, d, e, f, y, g, h, i, z, 0, 0, 0, 1] (concatMap four [r0, r1, r2, r3]))
  where four (V4 p q r s) = [p, q, r, s]
