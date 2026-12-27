{-# LANGUAGE OverloadedStrings #-}
-- | Writes a checked model as the bytes of a Second Life mesh asset, so that Linden's viewer, ours and the server read
-- exactly what the creator made. In the order in which it happens:
--
--   1. the faces: one for each material, the same ones in every level;
--   2. one box around everything, squeezed into a cube of side 1. Position and size of the object undo that later;
--   3. the numbers of each level, the physics shape and the skin;
--   4. the blocks compressed, and in front of them a header that says where each one lies.
--
-- Where a rule was looked up in the source of the Second Life Viewer, the comment names the file and the lines (which
-- version: THIRD-PARTY-NOTICES.md). "Viewer.Upload.Prove" reads the bytes back.
module Viewer.Upload.Encode
  ( module Viewer.Upload.Asset
  , encode, rewrapped, prove
    -- * For the test
  , Laid(..), layOut, plain, encodeWithin
  ) where

import qualified Codec.Compression.Zlib as Zlib
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.List (mapAccumL, sortOn)
import Data.Maybe (catMaybes, isJust)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word32)
import GHC.Float (float2Double)

import LLCommon.LLSD (LLSD(..), llsdArray, llsdMap)
import LLCommon.LLSDSerialize (binaryHeader, serializeBinary)
import Viewer.Upload.Asset
import Viewer.Upload.Model
import Viewer.Upload.Pack
import Viewer.Upload.Prove (prove)
import Viewer.Upload.Shape
import Viewer.Upload.Wrap

encode :: Source -> Either Refused Asset
encode = encodeWithin mostBytes
{-# INLINABLE encode #-}

-- | The same with another limit for its bytes.
encodeWithin :: Int -> Source -> Either Refused Asset
encodeWithin most source = lightEnough most . pressed =<< layOut source
{-# INLINABLE encodeWithin #-}

-- | How many bytes an asset has is only known once it is packed.
lightEnough :: Int -> Asset -> Either Refused Asset
lightEnough most asset
  | bytes > most = Left (HeavyAsset bytes)
  | otherwise    = Right asset
  where bytes = BS.length (assetBytes asset)

-- | An asset before its blocks are compressed.
data Laid = Laid
  { laidCube   :: Cube
  , laidFaces  :: [Int]
  , laidShape  :: Int
  , laidHulls  :: [Int]
  , laidBlocks :: [(Block, LLSD)]     -- ^ in the order of the file
  }

layOut :: Source -> Either Refused Laid
layOut source = do
  let called = nameIn (sourceNames source) . partMaterial
      worn   = sourceSkin source
      levels = sourceLevels source
  high  <- highFaces called (levelHigh levels)
  lower <- mapM (\(block, mesh) -> (,) block <$> matchFaces called block high mesh) (drop 1 (levelList levels))
  let shown = (HighBlock, map Just high) : lower
  mapM_ (\(block, faces) -> mapM_ (checkFace called worn block) (catMaybes faces)) shown
  mapM_ checkJoints worn
  solid <- solidOf (sourcePhysics source)
  cube  <- maybe (Left (EmptyLevel HighBlock)) (Right . cubeAround)
             (boxAround (solidPoints solid ++ [ partPositions p | (_, faces) <- shown, Just p <- faces ]))
  (hulls, bumped) <- solidData cube (wrapLimit (sourcePhysics source)) high solid
  Right Laid
    { laidCube = cube, laidFaces = map partMaterial high, laidShape = shapeType solid, laidHulls = hulls
    , laidBlocks = sortOn fst ([ (SkinBlock, skinData cube skin) | Just skin <- [worn] ] ++ bumped
        ++ [ (block, levelData cube (isJust worn) faces) | (block, faces) <- shown ]) }
{-# INLINABLE layOut #-}

-- ------------------------------------------------------------------------------------------------ 1. faces

-- | The faces of the asset: the parts of the high level in the order of their materials' names; parts with the same
-- name stay in the order of the file.
highFaces :: (Part -> Text) -> Mesh -> Either Refused [Part]
highFaces called mesh
  | null faces               = Left (EmptyLevel HighBlock)
  | length faces > mostFaces = Left (OverEightFaces (length faces))
  | otherwise                = Right faces
  where faces = sortOn (faceKey . called) (visibleParts mesh)

-- | For each face the part of a lower level that shows it; Nothing = this level does not. Viewers draw face 3 of a level
-- with texture 3, so every level needs all places; an empty one says NoGeometry (llmodel.cpp:896-899). When a file has
-- two parts with one material, the first belongs to the first and the second to the second. The number of the material comes before its
-- name, because a file can hold two materials with one name.
matchFaces :: (Part -> Text) -> Block -> [Part] -> Mesh -> Either Refused [Maybe Part]
matchFaces called block high mesh = case visibleParts mesh of
  []    -> Left (EmptyLevel block)
  parts -> case mapAccumL byName (fst (sure parts)) (zip high (snd (sure parts))) of
    ([], faces) -> Right faces
    (extra : _, _)
      | called extra `elem` names -> Left (ExtraFace block (called extra))
      | otherwise                 -> Left (UnknownMaterial block (called extra))
  where
    names = map called high
    sure parts = mapAccumL (\rest face -> choose ((== partMaterial face) . partMaterial) rest) parts high
    byName rest (face, found) = maybe (choose ((== called face) . called) rest) (\p -> (rest, Just p)) found
    choose fits rest = case break fits rest of
      (before, p : after) -> (before ++ after, Just p)
      _                   -> (rest, Nothing)

checkFace :: (Part -> Text) -> Maybe WornSkin -> Block -> Part -> Either Refused ()
checkFace called worn block p
  | vertexCount p > mostPoints      = Left (HeavyFace block (called p) (vertexCount p))
  | triangleCount p > mostTriangles = Left (LongFace block (called p) (triangleCount p))
  | otherwise                       = maybe (Right ()) follows worn
  where
    ties = 4 * vertexCount p
    follows skin
      | VS.length (partJoints p) /= ties || VS.length (partWeights p) /= ties = Left (MissingWeights block (called p))
      | highest >= V.length (wornJoints skin)                                 = Left (UnknownJoint block highest)
      | otherwise                                                             = Right ()
    highest = VS.ifoldl' (\most i j -> if partWeights p `at` i > 0 then max most (fromIntegral j) else most) (-1) (partJoints p)

checkJoints :: WornSkin -> Either Refused ()
checkJoints skin
  | count > mostJoints = Left (OverJointLimit count)
  | otherwise          = Right ()
  where count = V.length (wornJoints skin)

-- ------------------------------------------------------------------------------------------------ 2. the cube

-- | How the box around everything is squeezed into a cube of side 1 around 0.
data Cube = Cube
  { cubeCentre, cubeSize :: !Vec3
  , cubeFactor           :: !Vec3     -- ^ what a distance from the centre is multiplied with
  }

-- | One box for all levels and the physics shape. Linden's uploader squeezes each level by its own box, so a level that
-- has lost an arm is stretched until it fills the place of the arm; ours stays where it was. An axis thinner than a
-- hundredth of a millimetre gets a hundredth of the longest one, with everything in the middle. Linden's uploader takes 1 m
-- (llmodel.cpp:257-272). But an object can be scaled by 100, and then its box would be 100 m thick, and far too dear.
cubeAround :: Box -> Cube
cubeAround box = Cube (boxMiddle box) (mapVec (\s -> if thin s then flat else s) sides) (mapVec (\s -> if thin s then 0 else 1 / s) sides)
  where
    sides@(Vec3 a b c) = boxSides box
    thin s  = s < 1.0e-5
    longest = maximum [a, b, c]
    flat    = if thin longest then 1 else longest / 100     -- never 0: a reader refuses that (llvolume.cpp:5875)

-- | The cube of an asset again, from the box around all its levels: they say whether an axis has no thickness.
-- Then everything lies in its middle.
cubeOf :: Asset -> Box -> Cube
cubeOf asset (Box low high) = Cube centre size (zipVec (\s far -> if far < 5.0e-6 then 0 else 1 / s) size reach)
  where
    centre = assetCentre asset
    size   = assetSize asset
    reach  = zipVec max (away low) (away high)
    away v = mapVec abs (zipVec (-) v centre)

squeeze :: Cube -> VS.Vector Float -> VS.Vector Float
squeeze cube points = eachRow (\p -> zipVec (\k d -> if k > 0 then k * d else 0) (cubeFactor cube) (zipVec (-) p (cubeCentre cube))) points

-- ------------------------------------------------------------------------------------------------ 3. levels

-- | One level: an entry for each face (llmodel.cpp:874-1103).
levelData :: Cube -> Bool -> [Maybe Part] -> LLSD
levelData cube worn faces = llsdArray (snd (mapAccumL next surfaces faces))
  where
    parts    = catMaybes faces
    points   = map (squeeze cube . partPositions) parts
    reach    = reachOf 3 points
    -- Readers take a missing normal as (0, 0, 0), so there always has to be one.
    normals  = zipWith (\p made -> if VS.length (partNormals p) == VS.length (partPositions p) then partNormals p else made) parts (smoothNormals parts)
    surfaces = zipWith3 (faceData cube reach worn) parts points normals
    next (s : more) (Just _) = (more, s)
    next left _              = (left, llsdMap [("NoGeometry", LLSDBool True)])

faceData :: Cube -> Reach -> Bool -> Part -> VS.Vector Float -> VS.Vector Float -> LLSD
faceData cube reach worn p points normals = llsdMap (
  surface cube reach points normals (partIndices p)
  ++ [ ("TexCoord0Domain", llsdMap (edges uvReach)), ("TexCoord0", LLSDBinary (packColumns uvReach uvs)) ]
  ++ [ ("Weights", LLSDBinary (packTies (partJoints p) (partWeights p))) | worn ])
  where
    -- Every level on the grid has UVs. Without any all of them are 0.
    uvs     = if VS.length (partUvs p) == 2 * vertexCount p then partUvs p else VS.replicate (2 * vertexCount p) 0
    uvReach = reachOf 2 [uvs]

-- | What every list of triangles needs, seen or not: points in the cube, their normals as they stand on the shape in its
-- true size, and the triangles.
surface :: Cube -> Reach -> VS.Vector Float -> VS.Vector Float -> VS.Vector Word32 -> [(String, LLSD)]
surface cube reach points normals corners =
  [ ("PositionDomain", llsdMap (edges reach)), ("NormalizedScale", three (cubeSize cube))
  , ("Position", LLSDBinary (packColumns reach points)), ("TriangleList", LLSDBinary (packCorners corners))
  , ("Normal", LLSDBinary (packDirections (eachRow (unit . zipVec (*) (cubeSize cube)) normals))) ]

-- | Between which numbers a table lies.
edges :: Reach -> [(String, LLSD)]
edges reach = [("Min", numbers (reachLow reach)), ("Max", numbers (reachHigh reach))]
  where numbers = llsdArray . map (LLSDReal . float2Double) . VU.toList

three :: Vec3 -> LLSD
three (Vec3 x y z) = llsdArray (map LLSDReal [x, y, z])

-- ------------------------------------------------------------------------------------------------ 3. physics

-- | The physics shape, checked as far as that is possible before the box around everything is known.
data Solid = Wrap | InPieces [VS.Vector Float] | Triangles (VS.Vector Float) (VS.Vector Word32)

solidOf :: Physics -> Either Refused Solid
solidOf physics = case physics of
  OneHull _     -> Right Wrap
  Pieces []     -> Left EmptyPhysics
  Pieces pieces -> InPieces pieces <$ mapM_ checkPiece (zip [1 ..] pieces)
  Exact mesh    -> case joined (visibleParts mesh) of
    (points, corners) | VS.null corners -> Left EmptyPhysics
                      | otherwise       -> Right (Triangles points corners)

-- | A piece needs 4 different points to have an inside, and one byte has to hold how many there are.
checkPiece :: (Int, VS.Vector Float) -> Either Refused ()
checkPiece (number, points)
  | count > 256   = Left (BadPiece number count)
  | different < 4 = Left (BadPiece number different)
  | otherwise     = Right ()
  where
    count     = VS.length points `quot` 3
    different = S.size (S.fromList [ (points `at` i, points `at` (i + 1), points `at` (i + 2)) | i <- [0, 3 .. 3 * count - 3] ])

-- | Every point of the shape. None = it is made from the high level.
solidPoints :: Solid -> [VS.Vector Float]
solidPoints solid = case solid of
  Wrap               -> []
  InPieces pieces    -> pieces
  Triangles points _ -> [points]

solidPieces :: Solid -> [VS.Vector Float]
solidPieces solid = case solid of
  InPieces pieces -> pieces
  _               -> []

-- | What the upload request has to call it (llmeshrepository.cpp:2801-2809, llviewerobject.h:778-783).
shapeType :: Solid -> Int
shapeType solid = case solid of
  Wrap -> 2
  _    -> 0

-- | Everything that others bump into: the points of each hull that the server charges for, and the blocks. The wrap may have
-- so many points. It goes around the shape, and if there is none of its own, around these faces of the high level.
solidData :: Cube -> Int -> [Part] -> Solid -> Either Refused ([Int], [(Block, LLSD)])
solidData cube limit high solid = do
  exact <- exactData cube solid
  let bumped          = if null (solidPoints solid) then map partPositions high else solidPoints solid
      wrap            = squeeze cube (wrapOf limit (VS.concat bumped))
      (convex, hulls) = convexData solid wrap (map (squeeze cube) (solidPieces solid))
  Right (hulls, (ConvexBlock, convex) : [ (PhysicsBlock, triangles) | Just triangles <- [exact] ])

-- | The block that has to be there in every asset (strings.xml:4368): the wrap around the shape, and its pieces. Also
-- the points of each hull that the server charges for.
convexData :: Solid -> VS.Vector Float -> [VS.Vector Float] -> (LLSD, [Int])
convexData solid wrap pieces = (block, hulls)
  where
    block = llsdMap (
      edges reach
      ++ [ ("BoundingVerts", LLSDBinary wrapped) ]
      -- One byte for each count: 256 becomes 0, as it has to (llmodel.cpp:1999-2028).
      ++ concat [ [("HullList", LLSDBinary (BS.pack (map fromIntegral counts))), ("Positions", LLSDBinary (BS.concat (map (packColumns reach) pieces)))] | not (null pieces) ])
    reach   = reachOf 3 (wrap : pieces)
    wrapped = withoutRepeats (packColumns reach wrap)
    counts  = map ((`quot` 3) . VS.length) pieces
    hulls   = case solid of
      Wrap          -> [BS.length wrapped `quot` 6]
      InPieces _    -> counts
      Triangles _ _ -> []

-- | Points of 6 bytes, each of them once.
withoutRepeats :: BS.ByteString -> BS.ByteString
withoutRepeats = BS.concat . go S.empty
  where
    go seen bytes
      | BS.null bytes        = []
      | S.member point seen = go seen more
      | otherwise            = point : go (S.insert point seen) more
      where (point, more) = BS.splitAt 6 bytes

-- | The triangles of an exact physics shape, as one face. Nobody needs normals to bump into it, but Linden's uploader
-- always sends them, so that is what the server knows. UVs may be missing: it leaves them out of any face that has none
-- (llmodel.cpp:874-1103).
exactData :: Cube -> Solid -> Either Refused (Maybe LLSD)
exactData cube solid = case solid of
  Triangles points corners -> triangles (withoutFlat 8 (squeeze cube points) corners)
  _                        -> Right Nothing
  where
    triangles (points, corners)
      | VS.null corners       = Left EmptyPhysics
      | count > mostPoints    = Left (HeavyFace PhysicsBlock "" count)
      | total > mostTriangles = Left (LongFace PhysicsBlock "" total)
      | otherwise             = Right (Just (llsdArray [llsdMap (surface cube (reachOf 3 [points]) points normals corners)]))
      where
        count   = VS.length points `quot` 3
        total   = VS.length corners `quot` 3
        normals = smoothOver (eachRow (zipVec (*) (cubeSize cube)) points) corners

-- | Without the triangles that the server would call flat. It sees the points after they went through 16 bits, so that
-- is how we look at them. Leaving some out can make the shape smaller, which moves the others a little: then we look
-- again, but not for ever.
withoutFlat :: Int -> VS.Vector Float -> VS.Vector Word32 -> (VS.Vector Float, VS.Vector Word32)
withoutFlat rounds points corners
  | rounds <= 1 || VS.length left == VS.length corners || reachOf 3 [fewer] == reach = (fewer, over)
  | otherwise = withoutFlat (rounds - 1) fewer over
  where
    reach         = reachOf 3 [points]
    corner i      = readBack reach points (cornerAt corners i)
    left          = keepTriangles (\i -> not (nearlyFlat (corner i) (corner (i + 1)) (corner (i + 2)))) corners
    (fewer, over) = onlyUsed points left

-- ------------------------------------------------------------------------------------------------ 3. skin

-- | How the mesh hangs on the body (llmodel.cpp:1721-1788). The bind shape undoes the squeezing and no more.
skinData :: Cube -> WornSkin -> LLSD
skinData cube skin = llsdMap (
  [ ("joint_names", llsdArray (map (LLSDString . T.unpack) (V.toList (wornJoints skin))))
  , ("inverse_bind_matrix", llsdArray (map matrix binds))
  , ("bind_shape_matrix", matrix (Affine sx 0 0 cx  0 sy 0 cy  0 0 sz cz)) ]
  ++ maybe [] skeleton (wornOffsets skin))
  where
    binds         = V.toList (wornInverseBinds skin)
    Vec3 sx sy sz = cubeSize cube
    Vec3 cx cy cz = cubeCentre cube
    -- Not an inverse, whatever its name says: only its move counts, and that is the place of the joint
    -- (llgltfloader.cpp:1446-1455).
    skeleton offsets =
      [ ("alt_inverse_bind_matrix", llsdArray (zipWith (\m p -> matrix (movedTo p m)) binds (V.toList offsets)))
      , ("pelvis_offset", LLSDReal (wornPelvisOffset skin)) ]
      ++ [ ("lock_scale_if_joint_position", LLSDBool True) | wornLockScale skin ]
    movedTo (Vec3 x y z) (Affine a b c _ d e f _ g h i _) = Affine a b c x d e f y g h i z

-- | 16 numbers. Linden's viewer multiplies a row of numbers with a matrix, not a matrix with a column, so theirs lies on
-- its side: the three axes first, the move at the end (llmodel.cpp:1743).
matrix :: Affine -> LLSD
matrix (Affine a b c x d e f y g h i z) = llsdArray (map LLSDReal [a, d, g, 0, b, e, h, 0, c, f, i, 0, x, y, z, 1])

-- ------------------------------------------------------------------------------------------------ 4. the file

pressed :: Laid -> Asset
pressed laid = assembled laid [ (block, compressed (plain content)) | (block, content) <- laidBlocks laid ]

-- | The asset of a model again after nothing but its physics shape has changed. The levels and the skin are cut out of the
-- old asset, because compressing them is what takes the time. They are written in its cube, so that one stays, and the new
-- shape has to lie inside: every shape that is made from the levels does.
rewrapped :: Source -> Asset -> Either Refused Asset
rewrapped source old = do
  high  <- highFaces (nameIn (sourceNames source) . partMaterial) (levelHigh levels)
  solid <- solidOf (sourcePhysics source)
  cube  <- maybe (Left (EmptyLevel HighBlock)) (Right . cubeOf old)
             (boxAround (map partPositions (high ++ concatMap (visibleParts . snd) (drop 1 (levelList levels)))))
  (hulls, bumped) <- solidData cube (wrapLimit (sourcePhysics source)) high solid
  let laid = Laid { laidCube = cube, laidFaces = assetFaces old, laidShape = shapeType solid, laidHulls = hulls, laidBlocks = bumped }
  lightEnough mostBytes (assembled laid (sortOn fst (kept ++ [ (block, compressed (plain content)) | (block, content) <- bumped ])))
  where
    levels         = sourceLevels source
    (names, sizes) = unzip (assetBlocks old)
    front          = BS.length (assetBytes old) - sum sizes
    whole          = zip names [ BS.take size (BS.drop start (assetBytes old)) | (size, start) <- zip sizes (scanl (+) front sizes) ]
    kept           = [ (block, bytes) | block <- SkinBlock : [LowestBlock .. HighBlock], Just bytes <- [lookup (blockName block) whole] ]
{-# INLINABLE rewrapped #-}

-- | Header and compressed blocks. The header counts from its own end, and it is not compressed
-- (llmodel.cpp:1121-1195).
assembled :: Laid -> [(Block, BS.ByteString)] -> Asset
assembled laid packed = Asset
  { assetBytes  = BS.concat (header : map snd packed)
  , assetCentre = cubeCentre (laidCube laid)
  , assetSize   = cubeSize (laidCube laid)
  , assetFaces  = laidFaces laid
  , assetShape  = laidShape laid
  , assetHulls  = laidHulls laid
  , assetBlocks = [ (blockName block, BS.length bytes) | (block, bytes) <- packed ] }
  where
    starts = scanl (+) 0 (map (BS.length . snd) packed)
    header = plain (llsdMap [ (T.unpack (blockName block), llsdMap [("offset", whole start), ("size", whole (BS.length bytes))]) | ((block, bytes), start) <- zip packed starts ])
    whole n = LLSDInteger (fromIntegral n)

-- | Binary LLSD without the line in front that names the format: neither the header nor a block has one
-- (llsdserialize.h:851-855).
plain :: LLSD -> BS.ByteString
plain = BS.drop (BS.length binaryHeader) . serializeBinary
{-# INLINABLE plain #-}

compressed :: BS.ByteString -> BS.ByteString
compressed = BL.toStrict . Zlib.compressWith Zlib.defaultCompressParams { Zlib.compressLevel = Zlib.bestCompression } . BL.fromStrict
