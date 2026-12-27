{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -fno-omit-yields #-}  -- a loop over 16 million pixels must not hold up a garbage collection, for which all threads wait
-- | Pictures of a model for the upload window. engine/upload_preview.cpp draws them into plain memory, without the
-- graphics card; this module gives it the model and brings the picture back.
--
-- PIN class of the draw: FREE (plain data in, plain data out, any thread). A picture can take 100 ms, so it belongs on a
-- thread that nobody waits for. The other Haskell threads go on meanwhile.
module Viewer.Upload.Preview
  ( -- * What is drawn
    PreviewPart(..), Look(..), PreviewMaterial(..), Texture(..)
  , sceneParts, objectParts, planParts, readMaterials, readPicture, pieceColours
    -- * From where
  , PreviewView(..), Lens(..), PreviewFlag(..), usualView
    -- * The picture
  , fitPreview, drawPreview, PreviewResult(..), PreviewStats(..)
  , Cancel, newCancel, cancelDrawing, isCancelled
    -- * For the test
  , partSize, materialSize, viewSize, statsSize, pokePart, pokeMaterial, pokeView, peekStats
  , Spot(..), hullOf
  ) where

import qualified Codec.Compression.Zlib.Internal as Z
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.DeepSeq (NFData)
import Control.Exception (SomeException, evaluate, mask, onException, throwIO, try)
import Control.Monad (join)
import Data.Bits ((.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Containers.ListUtils (nubOrd)
import Data.Int (Int32, Int64)
import qualified Data.IntSet as IS
import Data.List (find, partition)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import Data.Word (Word32, Word8)
import Foreign.C.Types (CInt(..))
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtr, mallocForeignPtrBytes, withForeignPtr)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (Storable, peek, peekByteOff, poke, pokeByteOff)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Float (double2Float)
import GHC.Generics (Generic)

import LLCommon.LLSD (LLSD(..))
import LLCommon.LLSDSerialize (deserializeBinaryConsumedStrict)
import Viewer.MeshDecode (MeshLOD(..), MeshSubmesh(..), decodeMeshAssetSingleLOD, decodeSubmeshCapped)
import Viewer.Upload.Asset hiding (mostTriangles)
import Viewer.Upload.Model
import Viewer.Upload.Plan
import Viewer.Upload.Rig (atRest, shownBy, strangersOnly)
import Viewer.Upload.Shape (Box(..), boxAround)

-- ------------------------------------------------------------------------------------------------ what is drawn

-- | Triangles in one place that look the same. The tables are those of the model, nothing is copied.
data PreviewPart = PreviewPart
  { previewPositions :: !(VS.Vector Float)    -- ^ x y z for each point
  , previewNormals   :: !(VS.Vector Float)    -- ^ x y z for each point; or empty
  , previewUvs       :: !(VS.Vector Float)    -- ^ u v for each point, V = 0 is the bottom row of a texture; or empty
  , previewIndices   :: !(VS.Vector Word32)   -- ^ 3 for each triangle
  , previewWorld     :: !Affine               -- ^ from these points to the world; it may mirror
  , previewLook      :: !Look
  , previewWorn      :: !Bool                 -- ^ it hangs on the body: then there is neither figure nor floor
  } deriving (Show, Eq, Generic, NFData)

data Look
  = Surface !Int                              -- ^ with this material of the list, -1 = none
  | Overlay                                   -- ^ see-through over everything else and blue: the physics shape
  | OverlayIn !Float !Float !Float            -- ^ the same in a colour of its own, linear
  deriving (Show, Eq, Ord, Generic, NFData)

-- | Back sides are never drawn, whatever the file says: Second Life does not show them either.
data PreviewMaterial = PreviewMaterial
  { previewColour    :: !(Float, Float, Float, Float)   -- ^ linear, and how solid it is
  , previewGlow      :: !(Float, Float, Float)          -- ^ linear
  , previewMetallic  :: !Float
  , previewRoughness :: !Float
  , previewAlpha     :: !Alpha
  , previewTexture   :: !(Maybe Texture)
  } deriving (Show, Eq, Generic, NFData)

data Texture = Texture
  { textureWidth  :: !Int
  , textureHeight :: !Int
  , textureBytes  :: !(VS.Vector Word8)       -- ^ red green blue alpha, the top row first
  } deriving (Show, Eq, Generic, NFData)

-- | Eight colours that can be told apart when they lie side by side, for the pieces of a physics shape.
pieceColours :: [Look]
pieceColours = [ OverlayIn 0.10 0.42 0.95, OverlayIn 0.95 0.55 0.08, OverlayIn 0.12 0.70 0.38, OverlayIn 0.75 0.22 0.85
               , OverlayIn 0.90 0.20 0.30, OverlayIn 0.10 0.70 0.80, OverlayIn 0.60 0.75 0.10, OverlayIn 0.45 0.30 0.95 ]

-- ------------------------------------------------------------------------------------------------ the model as it was read

-- | The file as its creator sees it, and its materials, still without textures ('readMaterials' reads them). Levels and
-- physics shapes that belong to another object are left out: they mostly lie inside of it.
sceneParts :: Scene -> ([PreviewPart], [PreviewMaterial])
sceneParts scene = (concatMap (objectParts scene) shown, materialsWith (const Nothing) scene)
  where
    objects = [ (o, roleOf (objectName o)) | o <- V.toList (sceneObjects scene) ]
    mains   = S.fromList [ roleName role | (_, role) <- objects, roleBlock role == HighBlock ]
    shown   = [ o | (o, role) <- objects, roleBlock role == HighBlock || S.notMember (roleName role) mains ]
{-# INLINABLE sceneParts #-}

objectParts :: Scene -> Object -> [PreviewPart]
objectParts scene o =
  [ PreviewPart (partPositions p) (partNormals p) (partUvs p) (partIndices p) place (Surface (partMaterial p)) worn | p <- meshParts mesh, triangleCount p > 0 ]
  where
    -- The plan sends a mesh on bones that nobody knows as an ordinary object.
    worn          = maybe False (\skin -> null (strangersOnly skin (objectMesh scene o))) (sceneSkins scene V.!? objectSkin o)
    (mesh, place) = standing scene o
{-# INLINABLE objectParts #-}

-- | An object at rest: its mesh, and where that goes. Mostly all joints agree about the place. When the file shows its
-- body in another pose than the one the mesh was made for, every point goes where its own joints take it.
standing :: Scene -> Object -> (Mesh, Affine)
standing scene o = case sceneSkins scene V.!? objectSkin o of
  Just skin | not (agreed skin), Right moved <- atRest skin mesh -> (moved, identity)
  _                                                              -> (mesh, restPlacement scene o)
  where
    mesh = objectMesh scene o
    agreed skin = case boxAround (map partPositions (meshParts mesh)) of
      Nothing                                  -> True
      Just (Box low@(Vec3 a b c) (Vec3 d e f)) ->
        let corners = [low, Vec3 d b c, Vec3 a e c, Vec3 a b f]
            first   = map (applyPoint (shownBy skin 0)) corners
            reach   = maximum (0 : [ apart p q | p <- first, q <- first ])
        in and [ apart p (applyPoint (shownBy skin j) corner) <= 0.0005 * reach | j <- [1 .. V.length (skinJoints skin) - 1], (p, corner) <- zip first corners ]
    apart (Vec3 x y z) (Vec3 p q r) = maximum [abs (x - p), abs (y - q), abs (z - r)]

-- | The materials of 'sceneParts' with their pictures. Reading them takes longer than drawing, so the first picture is
-- better drawn without them. The thread can be ended at any time.
readMaterials :: Scene -> IO [PreviewMaterial]
readMaterials scene = do
  end      <- (+ patience) <$> getMonotonicTimeNSec
  textures <- V.imapM (\k image -> if IS.member k wanted then before end (readTexture image) else pure Nothing) (sceneImages scene)
  pure (materialsWith (\k -> join (textures V.!? k)) scene)
  where
    -- Each picture has its own limit, but 64 bad ones would take half an hour. The window says which ones it does not show.
    patience = 60000000000
    before end work = do
      now <- getMonotonicTimeNSec
      if now > end then pure Nothing else work
    -- 64 textures take 256 MB; a file can name a thousand.
    wanted = IS.fromList (take 64 (nubOrd (filter (>= 0) (map materialColourMap (V.toList (sceneMaterials scene))))))
{-# INLINABLE readMaterials #-}

-- | In the order of the scene, so that a number means the same material here and there. Only the base colour and its picture
-- go up with a model (llgltfloader.cpp:590-699 of the Second Life Viewer), so that is all we show: a normal map, metal,
-- roughness and emission would promise too much.
-- 'Viewer.Upload.Check' tells the creator (OnlyColour).
materialsWith :: (Int -> Maybe Texture) -> Scene -> [PreviewMaterial]
materialsWith texture = map material . V.toList . sceneMaterials
  where
    material m = let (r, g, b, a) = materialColour m in PreviewMaterial
      { previewColour = (double2Float r, double2Float g, double2Float b, double2Float a), previewGlow = (0, 0, 0), previewMetallic = 0, previewRoughness = 1
      , previewAlpha = materialAlpha m, previewTexture = texture (materialColourMap m) }

-- | No side of a texture is longer than this. Its smaller copies are made again for every picture, so this is what keeps
-- the view fluid while somebody turns the model.
mostSide :: Int
mostSide = 1024

readTexture :: Image -> IO (Maybe Texture)
readTexture image = readPicture image >>= maybe (pure Nothing) (fmap Just . evaluate . smaller)

-- | Nothing for bytes that are no PNG or JPEG, for damaged ones, and for more than 4096 x 4096 pixels, which would need
-- over 200 MB for a moment. Somebody else may have made the file: engine/stb_image_impl.cpp says what is done about that.
-- The engine cannot see that somebody ends this thread. So it works in another one, and is told to stop.
readPicture :: Image -> IO (Maybe Texture)
readPicture image
  | w <= 0 || h <= 0 || w > 16384 || h > 16384 || w * h > 4096 * 4096 = pure Nothing
  | otherwise = do
      there <- mallocForeignPtrBytes size
      stop@(Cancel flag) <- newCancel
      answer <- newEmptyMVar
      let work = withForeignPtr there $ \rgba -> withForeignPtr flag $ \stopped -> unsafeUseAsCStringLen (imageBytes image) $ \(bytes, count) ->
                   c_readPicture (castPtr bytes) (fromIntegral count) (fromIntegral w) (fromIntegral h) stopped rgba (fromIntegral size)
      done <- mask $ \restore -> do
        _ <- forkIO (try work >>= putMVar answer)
        restore (takeMVar answer) `onException` cancelDrawing stop
      case done of
        Left trouble -> throwIO (trouble :: SomeException)
        Right code   -> pure (if code == 0 then Just (Texture w h (VS.unsafeFromForeignPtr0 there size)) else Nothing)
  where
    (w, h) = (imageWidth image, imageHeight image)
    size   = 4 * w * h
{-# INLINABLE readPicture #-}

-- | Half the size, again and again, until no side is too long.
smaller :: Texture -> Texture
smaller whole@(Texture w h bytes)
  | max w h <= mostSide = whole
  | otherwise           = smaller (Texture w' h' (VS.generate (4 * w' * h') mixed))
  where
    w' = max 1 (w `quot` 2)
    h' = max 1 (h `quot` 2)
    mixed i = fromIntegral ((byte x y + byte (x + 1) y + byte x (y + 1) + byte (x + 1) (y + 1) + 2) `quot` 4)
      where
        (k, c)   = i `quotRem` 4
        (y2, x2) = k `quotRem` w'
        (x, y)   = (2 * x2, 2 * y2)
        byte :: Int -> Int -> Int
        byte p q = maybe 0 fromIntegral (bytes VS.!? (4 * (min (h - 1) q * w + min (w - 1) p) + c))

-- ------------------------------------------------------------------------------------------------ the model as it will be sent

-- | What will be sent, read back from the bytes of the assets and put where each object goes: a level of detail as Second
-- Life shows it, or the physics shape as an overlay (PhysicsBlock). The materials are those of the scene that the plan
-- was made from.
planParts :: Plan -> Block -> Either Text [PreviewPart]
planParts plan block = concat <$> mapM placed (planPlacements plan)
  where
    -- Each asset is read once, however many objects use it.
    assets = V.fromList (map (assetParts block) (planAssets plan))
    placed p = case assets V.!? placementAsset p of
      Just parts -> map (\part -> part { previewWorld = fromTRS (placementPosition p) (placementTurn p) (placementScale p) }) <$> parts
      Nothing    -> Left ("The model for " <> placementName p <> " is missing.")
{-# INLINABLE planParts #-}

-- | The parts of an asset, still in its cube of side 1.
assetParts :: Block -> Planned -> Either Text [PreviewPart]
assetParts block planned
  | block == PhysicsBlock || block == ConvexBlock = physicsParts asset
  | block == SkinBlock                            = Right []
  | otherwise                                     = levelParts asset block
  where asset = plannedAsset planned

-- | One level. If the asset does not have it, Second Life shows the next lower one, and if there is none, the next higher
-- one (llmeshrepository.cpp:3529-3550).
levelParts :: Asset -> Block -> Either Text [PreviewPart]
levelParts asset wanted = do
  blocks <- blocksOf asset
  block  <- maybe (Left "The model has no level of detail that can be shown.") Right
              (listToMaybe [ b | b <- [wanted, pred wanted .. LowestBlock] ++ [succ wanted .. HighBlock], M.member (blockName b) blocks ])
  value  <- contentOf asset blocks block
  -- One face at a time: when it reads a whole level our decoder stops at 65,536 points, because this viewer draws a level in one
  -- piece. Second Life lets every face have so many.
  let worn   = M.member (blockName SkinBlock) blocks
      filled = case value of
        LLSDArray faces | V.length faces == length (assetFaces asset) -> [ (LLSDMap face, material) | (LLSDMap face, material) <- zip (V.toList faces) (assetFaces asset), not (M.member "NoGeometry" face) ]
        _                                                             -> []
      seen   = [ (fromSubmesh points) { previewLook = Surface material, previewWorn = worn }
               | (face, material) <- filled, Just points <- [decodeSubmeshCapped 65536 face], not (VS.null (msIndices points)) ]
  if null filled || length filled /= length seen then Left "The faces of the model cannot be read back." else Right seen

submeshes :: Asset -> Block -> Either Text (Bool, [MeshSubmesh])
submeshes asset block = case decodeMeshAssetSingleLOD (assetBytes asset) (T.unpack (blockName block)) of
  Just (worn, _, _, level) -> Right (worn, filter (not . VS.null . msIndices) (mlSubmeshes level))
  Nothing                  -> Left "A level of the model cannot be read back."

-- | A point of the decoder is 13 numbers: position, normal, UV, tangent and colour. It turns V over for the graphics card.
fromSubmesh :: MeshSubmesh -> PreviewPart
fromSubmesh face = PreviewPart
  { previewPositions = columns' 3 0, previewNormals = columns' 3 3, previewUvs = VS.imap (\i x -> if odd i then 1 - x else x) (columns' 2 6)
  , previewIndices = VS.map fromIntegral (msIndices face), previewWorld = identity, previewLook = Surface (-1), previewWorn = False }
  where
    numbers = VS.unsafeCast (msVertices face) :: VS.Vector Float
    columns' width from = VS.generate (width * VS.length (msVertices face)) (\i -> let (k, c) = i `quotRem` width in fromMaybe 0 (numbers VS.!? (13 * k + from + c)))

-- | The shape that others bump into: its exact triangles, or its pieces in one colour each, or the one wrap.
physicsParts :: Asset -> Either Text [PreviewPart]
physicsParts asset = do
  blocks <- blocksOf asset
  let worn = M.member (blockName SkinBlock) blocks
  if M.member (blockName PhysicsBlock) blocks
    then map (\face -> (fromSubmesh face) { previewLook = Overlay, previewWorn = worn }) . snd <$> submeshes asset PhysicsBlock
    else do
      value <- contentOf asset blocks ConvexBlock
      case value of
        LLSDMap m | Just low <- corner "Min" m, Just high <- corner "Max" m, Just wrap <- bytes "BoundingVerts" m ->
          let solid look points = (solidPart low high look (spotsIn points)) { previewWorn = worn }
          in Right (case (bytes "HullList" m, bytes "Positions" m) of
               (Just counts, Just points) | BS.length counts > 1 -> zipWith solid (cycle pieceColours) (pieces (BS.unpack counts) points)
                                          | BS.length counts == 1 -> [solid Overlay points]
               _                                                  -> [solid Overlay wrap])
        _ -> Left "The physics shape cannot be read back."
  where
    corner key m = case M.lookup key m of
      Just (LLSDArray numbers) | [LLSDReal x, LLSDReal y, LLSDReal z] <- V.toList numbers -> Just (Vec3 x y z)
      _                                                                                   -> Nothing
    bytes key m = case M.lookup key m of { Just (LLSDBinary b) -> Just b; _ -> Nothing }
    -- One byte says how many points a piece has; 0 stands for 256.
    pieces (n : more) points = let (own, rest) = BS.splitAt (6 * (if n == 0 then 256 else fromIntegral n)) points in own : pieces more rest
    pieces []         _      = []

-- | Points as they are stored: three numbers of 16 bits, the low byte first.
spotsIn :: BS.ByteString -> [Spot]
spotsIn bytes = [ Spot (short i) (short (i + 2)) (short (i + 4)) | i <- [0, 6 .. BS.length bytes - 6] ]
  where
    short i = byte i + 256 * byte (i + 1)
    byte i  = maybe 0 fromIntegral (bytes BS.!? i)

-- | The outside of some points between two corners of the cube.
solidPart :: Vec3 -> Vec3 -> Look -> [Spot] -> PreviewPart
solidPart (Vec3 a b c) (Vec3 d e f) look spots = PreviewPart
  { previewPositions = VS.fromList (concat [ [between a d x, between b e y, between c f z] | Spot x y z <- V.toList own ])
  , previewNormals = VS.empty, previewUvs = VS.empty
  , previewIndices = VS.fromList (concat [ map fromIntegral [p, q, r] | (p, q, r) <- hullOf own ])
  , previewWorld = identity, previewLook = look, previewWorn = False }
  where
    own = V.fromList (S.toList (S.fromList spots))
    between low high x = double2Float (low + (high - low) * fromIntegral x / 65535)

-- | Where each block of an asset lies.
blocksOf :: Asset -> Either Text (M.Map Text (Int, Int))
blocksOf asset = case deserializeBinaryConsumedStrict (assetBytes asset) of
  Right (LLSDMap entries, start) -> Right (M.fromList [ (T.pack name, (start + fromIntegral offset, fromIntegral size))
    | (name, LLSDMap m) <- M.toList entries, Just (LLSDInteger offset) <- [M.lookup "offset" m], Just (LLSDInteger size) <- [M.lookup "size" m], size > 0 ])
  _ -> Left "The model cannot be read back."

contentOf :: Asset -> M.Map Text (Int, Int) -> Block -> Either Text LLSD
contentOf asset blocks block = case M.lookup (blockName block) blocks of
  Nothing            -> Left ("The model has no " <> blockName block <> ".")
  Just (start, size) -> do
    bytes <- BS.concat <$> unpacked (BS.take size (BS.drop start (assetBytes asset)))
    either (const damaged) (Right . fst) (deserializeBinaryConsumedStrict bytes)
  where
    damaged :: Either Text a
    damaged  = Left "A block of the model cannot be read back."
    unpacked = Z.foldDecompressStreamWithInput (\piece -> fmap (piece :)) (const (Right [])) (const damaged) (Z.decompressST Z.zlibFormat Z.defaultDecompressParams) . BL.fromStrict

-- ------------------------------------------------------------------------------------------------ the outside of some points

-- | A point with whole numbers.
data Spot = Spot !Int !Int !Int
  deriving (Show, Eq, Ord)

-- | The outside of different points as triangles that look outwards, by the numbers of the points. The points come from
-- numbers of 16 bits, so every product fits and nothing is rounded: no point is ever judged in two ways. Points in one
-- plane give the outline of that plane, points in one line give nothing.
hullOf :: V.Vector Spot -> [(Int, Int, Int)]
hullOf spots = case start of
  Just (a, b, c, Just d)  -> foldl' wrap (four a b c d) every
  Just (a, b, c, Nothing) -> [ t | t@(p, q, r) <- hullOf (V.snoc spots (beside a b c)), maximum [p, q, r] < V.length spots ]
  Nothing                 -> []
  where
    every = [0 .. V.length spots - 1]
    at' i = fromMaybe (Spot 0 0 0) (spots V.!? i)
    -- Three points that are not in one line, and one beside their plane.
    start = do
      c <- find (\k -> across 0 1 k /= Spot 0 0 0) every
      pure (0, 1, c, find (\k -> ahead (0, 1, c) k /= 0) every)

    -- Square to the plane of three points.
    across a b c = let (Spot ax ay az, Spot bx by bz, Spot cx cy cz) = (at' a, at' b, at' c)
                       (ux, uy, uz, vx, vy, vz) = (bx - ax, by - ay, bz - az, cx - ax, cy - ay, cz - az)
                   in Spot (uy * vz - uz * vy) (uz * vx - ux * vz) (ux * vy - uy * vx)
    -- Above 0 = the point lies in front of the triangle.
    ahead (a, b, c) p = let (Spot nx ny nz, Spot ax ay az, Spot px py pz) = (across a b c, at' a, at' p)
                        in nx * (px - ax) + ny * (py - ay) + nz * (pz - az)
    -- One step out of the plane.
    beside a b c = let Spot x y z = at' a in case across a b c of
      Spot nx ny _ | nx /= 0 -> Spot (x + 1) y z
                   | ny /= 0 -> Spot x (y + 1) z
      _                      -> Spot x y (z + 1)

    four a b c d = let (p, q, r) = if ahead (a, b, c) d > 0 then (a, c, b) else (a, b, c) in [(p, q, r), (q, p, d), (r, q, d), (p, r, d)]
    -- The triangles that see the point go, and their rim is tied to it.
    wrap faces p
      | null seen = faces
      | otherwise = hidden ++ [ (a, b, p) | (a, b) <- S.toList edges, S.notMember (b, a) edges ]
      where
        (seen, hidden) = partition (\t -> ahead t p > 0) faces
        edges          = S.fromList [ e | (a, b, c) <- seen, e <- [(a, b), (b, c), (c, a)] ]
{-# INLINABLE hullOf #-}

-- ------------------------------------------------------------------------------------------------ from where

data PreviewView = PreviewView
  { viewYaw      :: !Double         -- ^ radians: 0 = from the front, a quarter turn = from +X
  , viewPitch    :: !Double         -- ^ radians, up is positive
  , viewDistance :: !Double         -- ^ metres from the eye to the target
  , viewTarget   :: !Vec3
  , viewLens     :: !Lens
  , viewWidth    :: !Int
  , viewHeight   :: !Int
  , viewSamples  :: !Int            -- ^ 4 at rest, 1 while somebody turns the model
  , viewThreads  :: !Int
  , viewFlags    :: ![PreviewFlag]
  } deriving (Show, Eq)

data Lens
  = FieldOfView !Double             -- ^ from top to bottom, in radians
  | FocalPixels !Double             -- ^ so many pixels for 1 m seen from 1 m away
  deriving (Show, Eq)

data PreviewFlag
  = WithFigure        -- ^ the figure of 1.9 m beside the model; never beside something that is worn
  | WithGround        -- ^ floor and shadow; never under something that is worn
  | WithWire          -- ^ the edges of the triangles
  | WithDensity       -- ^ colours that show where the triangles are
  | WithInsideOut     -- ^ every back side that can be seen, in a warning colour
  | WithoutBackground -- ^ alpha = how much of the pixel is covered
  | LastTriangleWins  -- ^ for the test only
  deriving (Show, Eq, Enum, Bounded)

flagBit :: PreviewFlag -> Int32
flagBit flag = case flag of
  WithFigure        -> 1
  WithGround        -> 2
  WithWire          -> 4
  WithDensity       -> 8
  WithInsideOut     -> 16
  WithoutBackground -> 32
  LastTriangleWins  -> 1073741824

-- | From the front, a little from the right and from above. 'fitPreview' finds the distance.
usualView :: Int -> Int -> PreviewView
usualView width height = PreviewView 0.6 0.32 1 (Vec3 0 0 0) (FieldOfView (pi / 6)) width height 4 4 [WithFigure, WithGround]
{-# INLINABLE usualView #-}

-- ------------------------------------------------------------------------------------------------ the picture

data PreviewResult = PreviewResult
  { resultWidth   :: !Int
  , resultHeight  :: !Int
  , resultPixels  :: !(VS.Vector Word8)       -- ^ red green blue alpha, the top row first
  , resultLeftOut :: !Int                     -- ^ parts that are not in the picture because it was full
  , resultStats   :: !PreviewStats
  } deriving (Show, Eq)

data PreviewStats = PreviewStats
  { statsTotalMs, statsPrepareMs, statsLightMs, statsSortMs, statsDrawMs :: !Double
  , statsSeen    :: !Int64                    -- ^ triangles in front of the eye that face it
  , statsSkipped :: !Int64                    -- ^ triangles with broken positions
  , statsLow, statsHigh :: !Vec3              -- ^ the box around the model, turned with the view
  } deriving (Show, Eq)

-- | Another thread can end a drawing early with this. It stays set: every drawing takes a new one.
newtype Cancel = Cancel (ForeignPtr Int32)

newCancel :: IO Cancel
newCancel = do
  flag <- mallocForeignPtr
  withForeignPtr flag (`poke` 0)
  pure (Cancel flag)
{-# INLINABLE newCancel #-}

cancelDrawing :: Cancel -> IO ()
cancelDrawing (Cancel flag) = withForeignPtr flag (`poke` 1)
{-# INLINABLE cancelDrawing #-}

isCancelled :: Cancel -> IO Bool
isCancelled (Cancel flag) = (/= 0) <$> withForeignPtr flag peek
{-# INLINABLE isCancelled #-}

-- | Moves the view so that the parts, and the figure if it is wanted, fill the picture. It needs no materials.
fitPreview :: PreviewView -> [PreviewPart] -> IO (Either Text PreviewView)
fitPreview view parts = case troubles view parts Nothing of
  why : _ -> pure (Left why)
  []      -> withParts drawn (const (-1)) $ \p count ->
    allocaBytes viewSize $ \v -> do
      pokeView v (flagged parts view)
      code <- c_fit p count v
      if code /= 0 then pure (Left (sentence code)) else do
        distance <- peekByteOff v 16
        target   <- threeAt v 24
        pure (Right view { viewDistance = distance, viewTarget = target })
  where (drawn, _) = roomFor parts
{-# INLINABLE fitPreview #-}

-- | Draws the parts. Everything it reads stays in its place until it is done. Left = why there is no picture; if somebody
-- stopped it, 'isCancelled' says so. A model of a million large triangles on one spot takes minutes, so set a limit.
drawPreview :: Cancel -> PreviewView -> [PreviewPart] -> [PreviewMaterial] -> IO (Either Text PreviewResult)
drawPreview (Cancel flag) view parts materials = case troubles view parts (Just materials) of
  why : _ -> pure (Left why)
  []      -> do
    picture <- mallocForeignPtrBytes size
    withForeignPtr flag $ \cancel -> withForeignPtr picture $ \rgba -> withParts drawn number $ \p count -> withMaterials (materials ++ map tinted (S.toList tints)) $ \m kinds ->
      allocaBytes viewSize $ \v -> allocaBytes statsSize $ \s -> do
        pokeView v (flagged parts view)
        code <- c_draw p count m kinds v cancel rgba (fromIntegral size) s
        if code /= 0 then pure (Left (sentence code)) else
          Right . PreviewResult (viewWidth view) (viewHeight view) (VS.unsafeFromForeignPtr0 picture size) left <$> peekStats s
  where
    size          = 4 * viewWidth view * viewHeight view
    (drawn, left) = roomFor parts
    -- For the C side a colour of an overlay is one more material.
    tints       = S.fromList [ look | part <- drawn, look@OverlayIn {} <- [previewLook part] ]
    own         = length materials
    number look = case look of
      Surface k    -> fromIntegral k
      Overlay      -> -1
      OverlayIn {} -> fromIntegral (own + fromMaybe 0 (S.lookupIndex look tints))
    tinted look = PreviewMaterial (case look of { OverlayIn r g b -> (r, g, b, 1); _ -> (1, 1, 1, 1) }) (0, 0, 0) 0 1 Opaque Nothing
{-# INLINABLE drawPreview #-}

-- | The figure is a scale for things that stand on the floor. Something worn is drawn where the body is, above any floor.
flagged :: [PreviewPart] -> PreviewView -> PreviewView
flagged parts view = if any previewWorn parts then view { viewFlags = filter (`notElem` [WithFigure, WithGround]) (viewFlags view) } else view

-- | Triangles, points and parts of one picture. A file can place one mesh ten thousand times.
mostTriangles, mostVertices, mostParts :: Int
mostTriangles = 8000000
mostVertices  = 8000000
mostParts     = 100000

-- | The parts that a picture has room for, in their order, and how many are left out.
roomFor :: [PreviewPart] -> ([PreviewPart], Int)
roomFor parts = (map fst fitting, length parts - length fitting)
  where
    fitting = takeWhile within (zip parts (drop 1 (scanl more (0, 0, 0) parts)))
    more (t, p, n) part = let (t', p', n') = (t + VS.length (previewIndices part) `quot` 3, p + VS.length (previewPositions part) `quot` 3, n + 1)
                          in t' `seq` p' `seq` n' `seq` (t', p', n' :: Int)
    within (_, (t, p, n)) = t <= mostTriangles && p <= mostVertices && n <= mostParts

-- | What the C side cannot see for itself: it is told how many points there are, and has to believe it.
troubles :: PreviewView -> [PreviewPart] -> Maybe [PreviewMaterial] -> [Text]
troubles view parts materials = concat
  [ [ "The picture would have " <> number w <> " x " <> number h <> " pixels. Each side can have 1 to 8192." | w < 1 || h < 1 || w > 8192 || h > 8192 ]
  , [ "A part of the model is damaged: its lists do not belong together." | any mixedUp parts ]
  , [ "A part of the model has material number " <> number k <> ", and there are only " <> number (length kinds) <> "."
    | Just kinds <- [materials], Surface k <- map previewLook parts, k < -1 || k >= length kinds ]
  , [ "A texture is damaged: it does not have as many pixels as it says." | Just kinds <- [materials], Just (Texture tw th bytes) <- map previewTexture kinds
    , tw < 1 || th < 1 || tw > 16384 || th > 16384 || VS.length bytes /= 4 * tw * th ] ]
  where
    (w, h) = (viewWidth view, viewHeight view)
    number = T.pack . show
    mixedUp part = points `rem` 3 /= 0 || VS.length (previewIndices part) `rem` 3 /= 0
                   || VS.length (previewNormals part) `notElem` [0, points] || VS.length (previewUvs part) `notElem` [0, 2 * (points `quot` 3)]
      where points = VS.length (previewPositions part)

sentence :: CInt -> Text
sentence code = case code of
  -2 -> "A triangle of the model names a point that is not there."
  -3 -> "A part of the model has a material that cannot be used."
  -4 -> "The picture was stopped before it was ready."
  -5 -> "There was not enough memory for the picture."
  -7 -> "Seen from here, too many of its triangles lie over each other."
  _  -> "The picture cannot be drawn with these settings."

-- ------------------------------------------------------------------------------------------------ to C and back
-- The structs of engine/upload_preview.h. Their offsets stand there; the test compares them with what the C++ compiler says.

foreign import ccall safe "upload_preview_draw"
  c_draw :: Ptr () -> Int32 -> Ptr () -> Int32 -> Ptr () -> Ptr Int32 -> Ptr Word8 -> Int64 -> Ptr () -> IO CInt

foreign import ccall safe "upload_preview_fit"
  c_fit :: Ptr () -> Int32 -> Ptr () -> IO CInt

foreign import ccall safe "upload_preview_read_picture"
  c_readPicture :: Ptr Word8 -> Int64 -> Int32 -> Int32 -> Ptr Int32 -> Ptr Word8 -> Int64 -> IO CInt

partSize, materialSize, viewSize, statsSize :: Int
partSize     = 152
materialSize = 64
viewSize     = 88
statsSize    = 104

-- | All parts in a row. Their tables are held until the work is done.
withParts :: [PreviewPart] -> (Look -> Int32) -> (Ptr () -> Int32 -> IO a) -> IO a
withParts parts number act = allocaBytes (partSize * max 1 count) (\start -> fill start parts (act start (fromIntegral count)))
  where
    count = length parts
    fill _ [] go = go
    fill p (part : more) go = pokePart p part (number (previewLook part)) (fill (p `plusPtr` partSize) more go)

withMaterials :: [PreviewMaterial] -> (Ptr () -> Int32 -> IO a) -> IO a
withMaterials materials act = allocaBytes (materialSize * max 1 count) (\start -> fill start materials (act start (fromIntegral count)))
  where
    count = length materials
    fill _ [] go = go
    fill p (m : more) go = pokeMaterial p m (fill (p `plusPtr` materialSize) more go)

-- | Writes one part, and holds its tables while the last argument runs.
pokePart :: Ptr () -> PreviewPart -> Int32 -> IO a -> IO a
pokePart p part material go =
  table (previewPositions part) $ \positions -> table (previewNormals part) $ \normals -> table (previewUvs part) $ \uvs -> table (previewIndices part) $ \indices -> do
    pokeByteOff p 0 positions
    pokeByteOff p 8 normals
    pokeByteOff p 16 uvs
    pokeByteOff p 24 indices
    pokeByteOff p 32 (fromIntegral (VS.length (previewPositions part) `quot` 3) :: Int64)
    pokeByteOff p 40 (fromIntegral (VS.length (previewIndices part) `quot` 3) :: Int64)
    let Affine a b c x d e f y g h i z = previewWorld part
    doublesAt p 48 [a, b, c, x, d, e, f, y, g, h, i, z]
    pokeByteOff p 144 material
    pokeByteOff p 148 (case previewLook part of { Surface _ -> 0; _ -> 1 } :: Int32)
    go

pokeMaterial :: Ptr () -> PreviewMaterial -> IO a -> IO a
pokeMaterial p m go = table (maybe VS.empty textureBytes (previewTexture m)) $ \picture -> do
  let (r, g, b, a)    = previewColour m
      (r', g', b')    = previewGlow m
      (mode, cut)     = case previewAlpha m of { Opaque -> (0, 0.5); Mask least -> (1, double2Float least); Blend -> (2, 0.5) } :: (Int32, Float)
      size side       = maybe 0 (fromIntegral . side) (previewTexture m) :: Int32
  pokeByteOff p 0 picture
  pokeByteOff p 8 (size textureWidth)
  pokeByteOff p 12 (size textureHeight)
  floatsAt p 16 [r, g, b, a, r', g', b', previewMetallic m, previewRoughness m, cut]
  pokeByteOff p 56 mode
  pokeByteOff p 60 (0 :: Int32)       -- never the back side
  go

pokeView :: Ptr () -> PreviewView -> IO ()
pokeView p view = do
  let Vec3 x y z     = viewTarget view
      (angle, focal) = case viewLens view of { FieldOfView a -> (a, 0); FocalPixels f -> (0, f) }
  doublesAt p 0 [viewYaw view, viewPitch view, viewDistance view, x, y, z, angle, focal]
  intsAt p 64 [ fromIntegral (viewWidth view), fromIntegral (viewHeight view), fromIntegral (viewSamples view), fromIntegral (max 0 (min 64 (viewThreads view)))
              , foldl' (.|.) 0 (map flagBit (viewFlags view)), 0 ]

peekStats :: Ptr () -> IO PreviewStats
peekStats p = PreviewStats <$> peekByteOff p 0 <*> peekByteOff p 8 <*> peekByteOff p 16 <*> peekByteOff p 24 <*> peekByteOff p 32
  <*> peekByteOff p 40 <*> peekByteOff p 48 <*> threeAt p 56 <*> threeAt p 80

threeAt :: Ptr () -> Int -> IO Vec3
threeAt p from = Vec3 <$> peekByteOff p from <*> peekByteOff p (from + 8) <*> peekByteOff p (from + 16)

doublesAt :: Ptr () -> Int -> [Double] -> IO ()
doublesAt p from = mapM_ (uncurry (pokeByteOff p)) . zip [from, from + 8 ..]

floatsAt :: Ptr () -> Int -> [Float] -> IO ()
floatsAt p from = mapM_ (uncurry (pokeByteOff p)) . zip [from, from + 4 ..]

intsAt :: Ptr () -> Int -> [Int32] -> IO ()
intsAt p from = mapM_ (uncurry (pokeByteOff p)) . zip [from, from + 4 ..]

-- | A table for the C side; an empty one is a null pointer.
table :: Storable a => VS.Vector a -> (Ptr a -> IO b) -> IO b
table numbers act = if VS.null numbers then act nullPtr else VS.unsafeWith numbers act
{-# INLINE table #-}
