{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
-- | Decoder for Second Life mesh asset binary format.
-- Mesh assets contain an LLSD binary header with LOD offset/size entries,
-- followed by zlib-compressed LLSD binary arrays of submesh data.
-- Each submesh has U16-quantized position/normal/texcoord arrays and U16 indices.
module Viewer.MeshDecode
  ( MeshLOD(..)
  , MeshSubmesh(..)
  , SkinInfo(..)
  , MeshAllLODs(..)
  , decodeMeshAsset
  , decodeMeshAssetAll
  , decodeMeshAssetSingleLOD
  , decodeLOD
  , decodeSubmeshCapped
  , BoneWeight(..)
  , defaultBoneWeight
  , rowMajorToM44
  , decodeWeightsBlob
  , decodeSkinInfo
  , computeTangents
  , meshTangentWSign
  , BindShapeDirs(..)
  , bindShapeDirs
  , turnDirs
  , wornNormalsBound
  ) where

import Control.Applicative ((<|>))
import Control.DeepSeq (NFData(..), force)
import Control.Exception (SomeException, try, evaluate)
import Data.Maybe (fromMaybe, fromJust)
import qualified Codec.Compression.Zlib as Zlib
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.ByteString (ByteString)
import Data.Word (Word8, Word16)
import Data.Bits (shiftL)
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import qualified Data.Vector.Mutable as MV
import qualified Data.Vector.Storable as VS
import GHC.Float (double2Float, float2Double)
import System.IO.Unsafe (unsafePerformIO)
import System.Environment (lookupEnv)
import Linear (V4(..), M44)

import LLCommon.LLSD
import LLCommon.LLSDSerialize (deserializeBinary, deserializeBinaryConsumed)
import Renderer.Types (PBRVertex(..))

-- | A decoded LOD level containing multiple submeshes (one per face).
data MeshLOD = MeshLOD
  { mlSubmeshes       :: ![MeshSubmesh]
  , mlIsRigged        :: !Bool           -- ^ True if mesh has a skin block (rigged mesh)
  , mlBindShapeMatrix :: !(Maybe (M44 Float))  -- ^ bind_shape_matrix from skin block (mesh→bind-pose)
  , mlSkinInfo        :: !(Maybe SkinInfo)     -- ^ Full skin info (joint names, inv bind matrices)
  } deriving (Show)

-- | All available LOD levels for a mesh asset. High is always present.
data MeshAllLODs = MeshAllLODs
  { malHigh    :: !MeshLOD
  -- perf-scene-resolve-BoxName (decode-alloc Cut 2): LAZY lower-LOD fields. These
  -- were strict, so decodeMeshAssetAll force-decoded all 4 LODs for EVERY mesh —
  -- but only populateRiggedLowerLODs (RIGGED meshes) ever reads them; non-rigged
  -- meshes keep dmMediumLOD/Low/Lowest = Nothing, so their 3 lower-LOD decodes
  -- were pure waste (computed then discarded). Measured: lodN/decN = 4.0× (every
  -- mesh decoded 4 LODs). Lazy ⇒ non-rigged meshes decode only the high LOD;
  -- rigged behaviour unchanged (populateRiggedLowerLODs still forces them on the
  -- decode thread). Output byte-identical (non-rigged already had Nothing here).
  , malMedium  :: Maybe MeshLOD
  , malLow     :: Maybe MeshLOD
  , malLowest  :: Maybe MeshLOD
  } deriving (Show)

-- | Full skin block info: bind shape matrix, joint names, and inverse bind matrices.
-- alt_inverse_bind_matrix: custom joint positions from mesh creator (Gianni, Maitreya, etc.)
data SkinInfo = SkinInfo
  { siBindShapeMatrix  :: !(M44 Float)
  , siJointNames       :: ![String]
  , siInvBindMatrices  :: ![M44 Float]
  , siAltInvBindMats   :: !(Maybe [M44 Float])  -- ^ Custom joint positions (alt_inverse_bind_matrix)
  } deriving (Show)

instance NFData SkinInfo where
  rnf (SkinInfo bsm jn ibm aibm) =
    rnf bsm `seq` rnf jn `seq` rnf ibm `seq` rnf aibm

-- | A single submesh (face) with decoded vertices and indices.
data MeshSubmesh = MeshSubmesh
  { msVertices :: !(VS.Vector PBRVertex)
  , msIndices  :: !(VS.Vector Word16)
  , msWeights  :: !(Maybe [BoneWeight])  -- ^ Per-vertex bone weights (if rigged)
  , msNormalizedScale :: !(Float, Float, Float)  -- ^ Patch 21: per-face
                                                  -- NormalizedScale from LLM
                                                  -- blob (default (1,1,1)).
                                                  -- Apply at oracle-emit only
                                                  -- (render path uses raw).
  } deriving (Show)

-- | Per-vertex bone weight data: up to 4 joint influences.
data BoneWeight = BoneWeight
  { bwJointIndices :: !(Word8, Word8, Word8, Word8)
  , bwWeights      :: !(Float, Float, Float, Float)
  } deriving (Show, Eq)

-- | Default bone weight: bone 0, full weight on first influence.
defaultBoneWeight :: BoneWeight
defaultBoneWeight = BoneWeight (0, 0, 0, 0) (1, 0, 0, 0)

-- | Convert a 16-element row-major float list (C++ convention: translation
-- at indices 12,13,14) to a Linear M44 (column-major, translation in column 3).
-- This is a transpose operation.  Returns identity if the list length is not 16.
rowMajorToM44 :: [Float] -> M44 Float
rowMajorToM44 xs
  | length xs /= 16 = identity44
  | otherwise       = transpose44 xs
  where
    identity44 = V4 (V4 1 0 0 0) (V4 0 1 0 0) (V4 0 0 1 0) (V4 0 0 0 1)
    -- Row-major to column-major = transpose
    transpose44 [r00,r01,r02,r03
                ,r10,r11,r12,r13
                ,r20,r21,r22,r23
                ,r30,r31,r32,r33] =
      V4 (V4 r00 r10 r20 r30)
         (V4 r01 r11 r21 r31)
         (V4 r02 r12 r22 r32)
         (V4 r03 r13 r23 r33)
    transpose44 _ = identity44

-- | Decode a binary bone weight blob for a given number of vertices.
-- Wire format per vertex: repeat up to 4 times: U8 joint (0xFF = terminator),
-- U16_LE weight (value / 65535.0).  If 4 influences are read, no terminator is
-- needed.  Weights are clamped to [0.001, 0.999] and normalized to sum to 1.0.
-- If the blob is empty or too short for a vertex, that vertex gets defaultBoneWeight.
decodeWeightsBlob :: ByteString -> Int -> [BoneWeight]
decodeWeightsBlob _blob nv | nv <= 0 = []
decodeWeightsBlob blob nv = go 0 0 []
  where
    blen = BS.length blob

    go idx off acc
      | idx >= nv = reverse acc
      | otherwise =
          let (bw, off') = decodeOneVertex off
          in go (idx + 1) off' (bw : acc)

    decodeOneVertex off = readInfluences off 0 [] []

    -- Read up to 4 influences for one vertex
    readInfluences off count js ws
      | count >= 4 = finalize (reverse js) (reverse ws) off
      | off >= blen = finalize (reverse js) (reverse ws) off  -- ran out of data
      | otherwise =
          let joint = BS.index blob off
          in if joint == 0xFF
             then finalize (reverse js) (reverse ws) (off + 1)  -- terminator, skip it
             else if off + 2 >= blen
                  then finalize (reverse js) (reverse ws) off  -- not enough bytes for weight
                  else
                    let w16 = getU16LE blob (off + 1)
                        wf  = fromIntegral w16 / 65535.0
                    in readInfluences (off + 3) (count + 1) (joint : js) (wf : ws)

    finalize joints weights off
      | null joints = (defaultBoneWeight, off)
      | otherwise =
          let -- R2-22: clamp + normalize ONLY the real influences, THEN pad to 4
              -- with a literal 0.0 (joint 0, no influence). The old code padded
              -- the weight list with zeros BEFORE clamping, so `max 0.001`
              -- lifted each padding slot to 0.001 and ~0.1-0.3% phantom weight
              -- bled onto joint 0 after normalization (QC's sum≈1 missed it).
              clampedReal = map (max 0.001 . min 0.999) weights
              s = sum clampedReal
              normedReal = if s > 0 then map (/ s) clampedReal else [1.0]
              ws = take 4 (normedReal ++ repeat 0.0)
              js = take 4 (joints ++ repeat 0)
              [w0, w1, w2, w3] = ws
              [j0, j1, j2, j3] = js
          in (BoneWeight (j0, j1, j2, j3) (w0, w1, w2, w3), off)

-- | Decode a mesh asset blob. Returns the high LOD if available,
-- falling back to medium, low, lowest in order.
-- The asset starts with an LLSD binary header (uncompressed),
-- followed by compressed LOD blocks at offsets relative to header end.
decodeMeshAsset :: ByteString -> Maybe MeshLOD
decodeMeshAsset asset = do
  -- Find header end: parse LLSD binary header
  (header, headerSize) <- parseLLSDBinaryWithSize asset
  -- Detect skin block and parse bind_shape_matrix + full skin info.
  -- Non-rigged meshes may have the "skin" key but with size=0.
  let (hasSkin, bindShapeMat, skinInfo) = case getSubMap "skin" header of
        Just skinHdr -> case getInt "size" skinHdr of
          Just sz | sz > 0 -> case getInt "offset" skinHdr of
            Just off ->
              let start = headerSize + off
                  end   = start + sz
                  skinBytes = BS.take sz (BS.drop start asset)
              in if off >= 0 && end <= BS.length asset  -- R2-24: reject negative offset
                 then (True, decodeSkinBindShape skinBytes, decodeSkinInfo skinBytes)
                 else (True, Nothing, Nothing)
            Nothing -> (True, Nothing, Nothing)
          _ -> (False, Nothing, Nothing)
        Nothing -> (False, Nothing, Nothing)
  -- Try LODs in quality order
  let tryLOD name = do
        lodInfo <- getSubMap name header
        offset <- getInt "offset" lodInfo
        size   <- getInt "size" lodInfo
        let start = headerSize + offset
            end   = start + size
        if offset >= 0 && end <= BS.length asset && size > 0  -- R2-24: reject negative offset
          then decodeLOD (BS.take size (BS.drop start asset))
          else Nothing
      setRigged lod = lod { mlIsRigged = hasSkin
                           , mlBindShapeMatrix = bindShapeMat
                           , mlSkinInfo = skinInfo }
  case tryLOD "high_lod" of
    Just lod -> Just (setRigged lod)
    Nothing -> case tryLOD "medium_lod" of
      Just lod -> Just (setRigged lod)
      Nothing -> case tryLOD "low_lod" of
        Just lod -> Just (setRigged lod)
        Nothing -> fmap setRigged (tryLOD "lowest_lod")

-- | Decode ALL available LODs from a mesh asset (for distance-based LOD selection).
-- Returns Nothing if no LOD can be decoded at all.
decodeMeshAssetAll :: ByteString -> Maybe MeshAllLODs
decodeMeshAssetAll asset = do
  (header, headerSize) <- parseLLSDBinaryWithSize asset
  let (hasSkin, bindShapeMat, skinInfo) = case getSubMap "skin" header of
        Just skinHdr -> case getInt "size" skinHdr of
          Just sz | sz > 0 -> case getInt "offset" skinHdr of
            Just off ->
              let start = headerSize + off
                  end   = start + sz
                  skinBytes = BS.take sz (BS.drop start asset)
              in if off >= 0 && end <= BS.length asset  -- R2-24: reject negative offset
                 then (True, decodeSkinBindShape skinBytes, decodeSkinInfo skinBytes)
                 else (True, Nothing, Nothing)
            Nothing -> (True, Nothing, Nothing)
          _ -> (False, Nothing, Nothing)
        Nothing -> (False, Nothing, Nothing)
      tryLOD name = do
        lodInfo <- getSubMap name header
        offset <- getInt "offset" lodInfo
        size   <- getInt "size" lodInfo
        let start = headerSize + offset
            end   = start + size
        if offset >= 0 && end <= BS.length asset && size > 0  -- R2-24: reject negative offset
          then decodeLOD (BS.take size (BS.drop start asset))
          else Nothing
      setRigged lod = lod { mlIsRigged = hasSkin
                           , mlBindShapeMatrix = bindShapeMat
                           , mlSkinInfo = skinInfo }
      high   = tryLOD "high_lod"
      medium = tryLOD "medium_lod"
      low    = tryLOD "low_lod"
      lowest = tryLOD "lowest_lod"
      -- Need at least one LOD
      bestLOD = high <|> medium <|> low <|> lowest
  case bestLOD of
    Nothing -> Nothing
    Just _ -> Just MeshAllLODs
      { malHigh   = setRigged (fromMaybe (fromJust bestLOD) high)
      , malMedium = fmap setRigged medium
      , malLow    = fmap setRigged low
      , malLowest = fmap setRigged lowest
      }

-- | Decode ONE named LOD ("high_lod"/"medium_lod"/"low_lod"/"lowest_lod") plus the
-- skin block, WITHOUT forcing the (strict, expensive) HIGH decode that
-- 'decodeMeshAssetAll' always performs (malHigh is a strict field). For the
-- render-thread decode-on-demand LOD swaps of the per-LOD atlas-residency
-- reconciler: re-decode a single target LOD from the disk-cached raw asset cheaply
-- (a low LOD is a few hundred verts → sub-ms). Returns
-- @(rigged, bindShapeMatrix, skinInfo, lod)@ — the first three feed
-- 'decodeMeshLODSimple', the @lod@'s submesh count is the binding guard. Returns
-- 'Nothing' when the named LOD is absent or the header/skin parse fails.
decodeMeshAssetSingleLOD :: ByteString -> String -> Maybe (Bool, Maybe (M44 Float), Maybe SkinInfo, MeshLOD)
decodeMeshAssetSingleLOD asset name = do
  (header, headerSize) <- parseLLSDBinaryWithSize asset
  let (hasSkin, bindShapeMat, skinInfo) = case getSubMap "skin" header of
        Just skinHdr -> case getInt "size" skinHdr of
          Just sz | sz > 0 -> case getInt "offset" skinHdr of
            Just off ->
              let start = headerSize + off
                  end   = start + sz
                  skinBytes = BS.take sz (BS.drop start asset)
              in if off >= 0 && end <= BS.length asset  -- R2-24: reject negative offset
                 then (True, decodeSkinBindShape skinBytes, decodeSkinInfo skinBytes)
                 else (True, Nothing, Nothing)
            Nothing -> (True, Nothing, Nothing)
          _ -> (False, Nothing, Nothing)
        Nothing -> (False, Nothing, Nothing)
  lodInfo <- getSubMap name header
  offset  <- getInt "offset" lodInfo
  size    <- getInt "size" lodInfo
  let start = headerSize + offset
      end   = start + size
  if offset >= 0 && end <= BS.length asset && size > 0  -- R2-24: reject negative offset
    then do
      lod0 <- decodeLOD (BS.take size (BS.drop start asset))
      let lod = lod0 { mlIsRigged = hasSkin
                     , mlBindShapeMatrix = bindShapeMat
                     , mlSkinInfo = skinInfo }
      Just (hasSkin, bindShapeMat, skinInfo, lod)
    else Nothing

-- | T1 adaptive-LOD: when set (env OPENGIRL_ADAPTIVE_LOD, same gate as the decode-time
-- LOD selector), preserve a submesh slot for EVERY array entry (emptySubmesh placeholder
-- for NoGeometry/degenerate/missing faces) so every LOD keeps the same submesh count +
-- order as the asset's face list. The SL mesh format guarantees all LODs have equal
-- per-LOD submesh-array length with NoGeometry placeholders, so this makes lower-LOD
-- submesh count == HIGH (the decode-time LOD guard then passes) AND keeps the per-submesh
-- TE-texture binding (draw path indexes textures by submesh position) aligned. Default
-- (off): drop empties exactly as before, so the HIGH decode is byte-identical. NOINLINE CAF.
{-# NOINLINE preserveSubmeshSlots #-}
preserveSubmeshSlots :: Bool
preserveSubmeshSlots = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_ADAPTIVE_LOD"
  pure $! case v of
    Just "1"    -> True
    Just "true" -> True
    _           -> False

-- | Empty submesh placeholder: zero geometry (draws nothing — a no-op Vulkan draw),
-- holds the positional slot so a NoGeometry/degenerate face doesn't shift later faces.
emptySubmesh :: MeshSubmesh
emptySubmesh = MeshSubmesh VS.empty VS.empty Nothing (1, 1, 1)

-- | Decode a single LOD block (zlib-compressed LLSD binary array of submeshes).
decodeLOD :: ByteString -> Maybe MeshLOD
decodeLOD compressed = do
  let decompressed = safeDecompress compressed
  case decompressed of
    Nothing -> Nothing
    Just bytes -> case deserializeBinary bytes of
      Left _err -> Nothing
      Right (LLSDArray arr) ->
        -- T1: with slot-preservation on, keep one slot per array entry (empty for
        -- NoGeometry/degenerate) so every LOD has identical submesh count+order;
        -- off = drop empties as before (HIGH path unchanged).
        let rawDecodes = decodeSubmeshesCapped (V.toList arr)
            submeshes = if preserveSubmeshSlots
                          then map (fromMaybe emptySubmesh) rawDecodes
                          else [sm | Just sm <- rawDecodes]
        in if null submeshes then Nothing else Just (MeshLOD submeshes False Nothing Nothing)
      Right _ -> Nothing  -- expected array

-- | Decode the skin block to extract bind_shape_matrix.
-- The skin block is zlib-compressed LLSD containing joint_names, inverse_bind_matrix,
-- and bind_shape_matrix (flat 16-float row-major array).
decodeSkinBindShape :: ByteString -> Maybe (M44 Float)
decodeSkinBindShape compressed = do
  bytes <- safeDecompress compressed
  case deserializeBinary bytes of
    Right (LLSDMap m) -> case Map.lookup "bind_shape_matrix" m of
      Just (LLSDArray arr) | V.length arr >= 16 ->
        -- Fix#3 Path A: force the float list spine + elements at decode-time
        -- so the resulting M44 carries no lazy asReal thunks retaining arr.
        let !floats = force (map (\i -> realToFrac (asReal (arr V.! i))) [0..15])
        in Just (rowMajorToM44 floats)
      _ -> Nothing
    _ -> Nothing

-- | Decode the full skin block: bind_shape_matrix, joint_names, and inverse_bind_matrix[].
-- Returns Nothing if the block can't be decompressed or lacks required fields.
decodeSkinInfo :: ByteString -> Maybe SkinInfo
decodeSkinInfo compressed = do
  bytes <- safeDecompress compressed
  case deserializeBinary bytes of
    Right (LLSDMap m) -> do
      -- bind_shape_matrix (required)
      -- Fix#3 Path A: force float-list spine + elements at decode-time
      -- so asReal thunks don't survive into SkinInfo's cache entries.
      bsm <- case Map.lookup "bind_shape_matrix" m of
        Just (LLSDArray arr) | V.length arr >= 16 ->
          let !floats = force (map (\i -> realToFrac (asReal (arr V.! i))) [0..15])
          in Just (rowMajorToM44 floats)
        _ -> Nothing
      -- joint_names (required for weight remapping)
      -- Fix#3 Path A: force [String] spine + each String's [Char] spine.
      let !jointNames = force $ case Map.lookup "joint_names" m of
            Just (LLSDArray arr) ->
              [asString (arr V.! i) | i <- [0 .. V.length arr - 1]]
            _ -> []
      -- inverse_bind_matrix (array of 16-float row-major arrays).
      -- C-6 root fix: emit one matrix PER JOINT in index order, padding with
      -- identity for missing/malformed entries instead of DROPPING them. The
      -- old filtered comprehension dropped any entry whose float list wasn't
      -- exactly 16 elements, which (a) shifted every later joint's matrix
      -- (names↔matrices misalignment) and (b) left the list shorter than
      -- joint_names — driving a C-side OOB heap read in withSkinInfoC. Keeping
      -- length == joint count keeps names↔matrices aligned and the marshalling
      -- in bounds. Fix#3 Path A: inner float spine still forced at decode-time.
      let nJoints = length jointNames
          identityM44 = rowMajorToM44 [1,0,0,0, 0,1,0,0, 0,0,1,0, 0,0,0,1]
          decodeBindMat arr i
            | i < V.length arr =
                let !floats = force $ case arr V.! i of
                      LLSDArray inner | V.length inner >= 16 ->
                        map (\j -> realToFrac (asReal (inner V.! j))) [0..15]
                      _ -> []
                in if length floats == 16 then rowMajorToM44 floats else identityM44
            | otherwise = identityM44
          -- Key present ⇒ align to nJoints (pad short/malformed entries with
          -- identity, keeping joint weight-indices valid). Key absent ⇒ []
          -- (matches the original behaviour); withSkinInfoC then clamps count
          -- to 0 ⇒ the mesh is created unskinned rather than fabricating data.
          invBindMats = case Map.lookup "inverse_bind_matrix" m of
            Just (LLSDArray arr) -> [ decodeBindMat arr i | i <- [0 .. nJoints - 1] ]
            _                    -> []
      -- alt_inverse_bind_matrix: custom joint positions from mesh creator.
      -- C-6 root fix: same per-joint, identity-padded, no-drop alignment so the
      -- alt list (when present) is also length nJoints and index-aligned. Only
      -- produce Just when at least one entry is well-formed (≥16 floats) —
      -- preserving the original "all-malformed ⇒ Nothing" fallback exactly.
      let altWellFormed arr = any (\i -> case arr V.! i of
                                           LLSDArray inner -> V.length inner >= 16
                                           _               -> False)
                                  [0 .. V.length arr - 1]
          altInvBindMats = case Map.lookup "alt_inverse_bind_matrix" m of
            Just (LLSDArray arr) | altWellFormed arr ->
              Just [ decodeBindMat arr i | i <- [0 .. nJoints - 1] ]
            _ -> Nothing
      if null jointNames
        then Nothing
        else Just (SkinInfo bsm jointNames invBindMats altInvBindMats)
    _ -> Nothing

-- | [MESH-VCAP]: the merged-LOD vertex limit. Must equal the H16 guard in
-- Viewer.MeshCache.decodeMeshLOD / decodeMeshLODSimple (VS.length allVerts > 65536 ->
-- reject: the engine has Word16 indices only).
meshMergedVertexCap :: Int
meshMergedVertexCap = 65536

-- | Decode a LOD's submeshes, never decoding more than 'meshMergedVertexCap' + 1
-- vertices in total. A LOD within the cap decodes exactly as before (every per-submesh
-- cap is then at least its real count). A LOD over the cap is still rejected by both
-- merge guards, because the decoded total is exactly cap + 1.
decodeSubmeshesCapped :: [LLSD] -> [Maybe MeshSubmesh]
decodeSubmeshesCapped = go meshMergedVertexCap
  where
    go _ [] = []
    go left (x:xs) =
      let cap  = if left < 0 then 0 else left + 1
          r    = decodeSubmeshCapped cap x
          used = maybe 0 (VS.length . msVertices) r
      in r : go (left - used) xs

-- | Decode one submesh from an LLSD map, decoding at most @vcap@ vertices
-- ([MESH-VCAP]; was decodeSubmesh with no cap).
decodeSubmeshCapped :: Int -> LLSD -> Maybe MeshSubmesh
decodeSubmeshCapped vcap (LLSDMap m) = do
  -- Check for NoGeometry flag
  case Map.lookup "NoGeometry" m of
    Just (LLSDBool True) -> Nothing
    _ -> pure ()

  -- Get binary blobs
  posBytes <- getBinary "Position" m
  idxBytes <- getBinary "TriangleList" m

  -- Position domain (defaults to [-0.5, 0.5])
  let (posMin, posMax) = getPositionDomain m

  -- TexCoord domain (defaults to [0, 1])
  let (tcMin, tcMax) = getTexCoordDomain m

  -- Optional normals and texcoords
  let normBytes = getBinary "Normal" m
      tcBytes   = getBinary "TexCoord0" m

  -- perf-scene-resolve-BoxName (decode-alloc lane): parse straight into Vectors
  -- (built once, O(1)-indexed) instead of boxed lists. The old code built
  -- positions/normals/texcoords/indices/tangents as [..] lists, then
  -- computeTangents RE-converted them via V.fromList/VS.fromList, then zip4 +
  -- VS.fromList re-traversed — at -O0 (no fusion) every intermediate list was
  -- fully materialized (cons cells + boxed tuples). Mechanically equivalent:
  -- V.generate evaluates 0..n-1 in the same order with identical values, so the
  -- output PBRVertex/index vectors are byte-identical. (decodeSubmesh measured
  -- as the dominant slice of the ~207 MB/mesh decode transient.)
  -- Decode positions: 6 bytes per vertex (3 x U16 LE)
  let numVerts = min vcap (BS.length posBytes `div` 6)
      posV = V.generate numVerts $ \i ->
               dequantizePos posMin posMax
                 (getU16LE posBytes (i*6))
                 (getU16LE posBytes (i*6+2))
                 (getU16LE posBytes (i*6+4))

  -- Decode normals
  let normV = case normBytes of
        Just nb | BS.length nb >= numVerts * 6 ->
          V.generate numVerts $ \i ->
            dequantizeNormal
              (getU16LE nb (i*6))
              (getU16LE nb (i*6+2))
              (getU16LE nb (i*6+4))
        _ -> V.replicate numVerts (0, 1, 0)  -- default up

  -- Decode texcoords
  let tcV = case tcBytes of
        Just tb | BS.length tb >= numVerts * 4 ->
          V.generate numVerts $ \i ->
            dequantizeTC tcMin tcMax
              (getU16LE tb (i*4))
              (getU16LE tb (i*4+2))
        _ -> V.replicate numVerts (0, 0)

  -- Decode indices: 2 bytes per index (U16 LE), rounded down to a multiple of 3
  let numIdx = BS.length idxBytes `div` 2
      triIdx = (numIdx `div` 3) * 3
      rawIdxVec = VS.generate triIdx $ \i -> getU16LE idxBytes (i*2)
      -- [MESH-IDXRANGE]: every index must be one of this submesh's own vertices.
      -- Drop just the triangles that are not. Checked against the REAL vertex count
      -- (not the [MESH-VCAP] cap), so an over-cap LOD is still rejected as before.
      -- A submesh whose indices are all in range (every well-formed mesh) is unchanged.
      realVerts = BS.length posBytes `div` 6
      indicesVec
        | VS.all (\ix -> fromIntegral ix < realVerts) rawIdxVec = rawIdxVec
        | otherwise = VS.fromList
            [ ix | t <- [0 .. VS.length rawIdxVec `div` 3 - 1]
                 , let tri = [rawIdxVec VS.! (t*3 + k) | k <- [0, 1, 2]]
                 , all (\i -> fromIntegral i < realVerts) tri
                 , ix <- tri ]

  -- Compute tangent vectors from UV gradients (consumes the parsed Vectors)
  let tangV = computeTangents posV normV tcV indicesVec numVerts

  -- Decode per-vertex bone weights (optional, present in rigged meshes)
  let weights = case getBinary "Weights" m of
        Just wb | BS.length wb > 0 ->
          Just (decodeWeightsBlob wb numVerts)
        _ -> Nothing

  -- Build PBRVertex vector by indexing the parsed vectors (no zip4 list)
  let vertices = VS.generate numVerts $ \i ->
        PBRVertex (posV V.! i) (normV V.! i) (tcV V.! i) (tangV V.! i) (255, 255, 255, 255)

  -- Patch 21: per-face NormalizedScale (default (1,1,1) if absent)
  let normalizedScale = getNormalizedScale m

  if VS.null vertices || VS.null indicesVec
    then Nothing
    else Just (MeshSubmesh vertices indicesVec weights normalizedScale)

decodeSubmeshCapped _ _ = Nothing

-- | Zip four lists together.
zip4 :: [a] -> [b] -> [c] -> [d] -> [(a,b,c,d)]
zip4 (a:as) (b:bs) (c:cs) (d:ds) = (a,b,c,d) : zip4 as bs cs ds
zip4 _ _ _ _ = []

-- | Compute per-vertex tangent vectors from triangle UV gradients.
-- Uses accumulated per-triangle tangents averaged per vertex.
-- All input data is converted to O(1)-indexed vectors before the loop.
-- perf-scene-resolve-BoxName (decode-alloc lane): takes the already-parsed
-- position/normal/texcoord boxed Vectors + Storable index Vector directly, so
-- it no longer rebuilds them via V.fromList/VS.fromList (the caller built them
-- once). Returns a boxed Vector of (tx,ty,tz,w) per vertex. Logic unchanged.
computeTangents :: V.Vector (Float,Float,Float) -> V.Vector (Float,Float,Float)
               -> V.Vector (Float,Float) -> VS.Vector Word16 -> Int
               -> V.Vector (Float,Float,Float,Float)
computeTangents posV normV tcV idxV numVerts =
  unsafePerformIO $ do
    -- Accumulate tangent/bitangent per vertex
    tanAccum <- MV.replicate numVerts (0::Float, 0::Float, 0::Float)
    bitAccum <- MV.replicate numVerts (0::Float, 0::Float, 0::Float)

    let numTris = VS.length idxV `div` 3

    -- Process triangles
    let processTri triIdx = do
          let i0 = fromIntegral (idxV VS.! (triIdx * 3))
              i1 = fromIntegral (idxV VS.! (triIdx * 3 + 1))
              i2 = fromIntegral (idxV VS.! (triIdx * 3 + 2))
          if i0 >= numVerts || i1 >= numVerts || i2 >= numVerts
            then pure ()
            else do
              let (p0x,p0y,p0z) = posV V.! i0
                  (p1x,p1y,p1z) = posV V.! i1
                  (p2x,p2y,p2z) = posV V.! i2
                  (u0,v0) = tcV V.! i0
                  (u1,v1) = tcV V.! i1
                  (u2,v2) = tcV V.! i2
                  -- Edge vectors
                  e1x = p1x-p0x; e1y = p1y-p0y; e1z = p1z-p0z
                  e2x = p2x-p0x; e2y = p2y-p0y; e2z = p2z-p0z
                  -- UV deltas
                  du1 = u1-u0; dv1 = v1-v0
                  du2 = u2-u0; dv2 = v2-v0
                  det = du1*dv2 - du2*dv1
                  r = if abs det > 1e-10 then 1.0 / det else 0.0
                  -- Tangent and bitangent for this triangle
                  tx = r * (dv2*e1x - dv1*e2x)
                  ty = r * (dv2*e1y - dv1*e2y)
                  tz = r * (dv2*e1z - dv1*e2z)
                  bx = r * (du1*e2x - du2*e1x)
                  by = r * (du1*e2y - du2*e1y)
                  bz = r * (du1*e2z - du2*e1z)
              -- Accumulate to each vertex
              let addT vi = do
                    (ax,ay,az) <- MV.read tanAccum vi
                    MV.write tanAccum vi (ax+tx, ay+ty, az+tz)
                    (bax,bay,baz) <- MV.read bitAccum vi
                    MV.write bitAccum vi (bax+bx, bay+by, baz+bz)
              addT i0; addT i1; addT i2

    mapM_ processTri [0..numTris-1]

    -- Orthogonalize and normalize per vertex → boxed Vector (no result list)
    V.generateM numVerts (\vi -> do
      (tx,ty,tz) <- MV.read tanAccum vi
      (bx,by,bz) <- MV.read bitAccum vi
      let (nx,ny,nz) = normV V.! vi
          -- Gram-Schmidt: t' = t - n*(n·t)
          ndott = nx*tx + ny*ty + nz*tz
          ox = tx - nx*ndott
          oy = ty - ny*ndott
          oz = tz - nz*ndott
          len = sqrt (ox*ox + oy*oy + oz*oz)
          (fx,fy,fz) = if len > 1e-10 then (ox/len, oy/len, oz/len) else (1,0,0)
          -- Handedness: sign of dot(cross(n,t), b), then the green-up sign
          -- ('meshTangentWSign'), exactly as mesh_decode.cpp's call site.
          cx = ny*tz - nz*ty
          cy = nz*tx - nx*tz
          cz = nx*ty - ny*tx
          w = if cx*bx + cy*by + cz*bz < 0 then (-1.0) else 1.0
      pure (fx, fy, fz, meshTangentWSign * w)
      )

-- | Green-up tangent handedness (lane-MAT PRIMTAN, 2026-10-17; DEFAULT ON).
-- The shader builds B = cross(N, T) * w. The raw handedness above puts B along
-- +dP/dv of the STORED v, which is image-down (world textures upload with row 0
-- at v = 0, no flip), so a normal map's bright green pointed down: inverted
-- against SL's documented "bright green is up" (measured, PT1 144FB62B). -1 puts
-- B along -dP/dv_stored = image-up. Every mesh, rigged copy, decimated band and
-- prim (Volume.hs uses this function) follows; sculpts already build B = -dP/dv
-- (SculptCache, N = dv x du) and are unchanged. OPENGIRL_TANGENT_GREEN_UP=0
-- restores the old sign (the fix oracle's mesh NEG arm). mesh_decode.cpp reads
-- the same variable; both must agree, and the band/ladder cache keys carry it.
{-# NOINLINE meshTangentWSign #-}
meshTangentWSign :: Float
meshTangentWSign = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_TANGENT_GREEN_UP"
  pure $! if v == Just "0" then 1.0 else (-1.0)

-- | [WORNNRM] (lane-LOOK 2026-12-22) What the bind shape does to a worn vertex's normal and tangent. A mesh file stores
-- worn vertices in a squashed and sometimes turned box; the bind shape M brings the positions back
-- (Viewer.MeshCache.applyBSMToVertex). The directions used to be copied raw, so every worn mesh was lit as if it still
-- stood in that box. Now: normal' = the inverse transpose of M3 (Linden: llface.cpp:1565-1577), taken as
-- sign(det) * cofactor(M3); tangent' = M3 * tangent, squared against normal'; a mirrored M turns w round.
-- 'KeepDirs' = nothing changes, bit for bit: M3 is a positive multiple of the identity, or flat, or not finite.
-- Twin of engine/mesh_decode.cpp bindShapeDirs / turnDirs: the same operations in the same order.
data BindShapeDirs
  = KeepDirs
  | TurnDirs !Float !Float !Float !Float !Float !Float !Float !Float !Float   -- rows of sign(det) * cofactor(M3), largest 1
             !Float !Float !Float !Float !Float !Float !Float !Float !Float   -- rows of M3, largest 1
             !Float                                                           -- sign(det)

-- NOINLINE: once per mesh. (GHC takes plain arithmetic for cheap and would move it into the loop over the vertices.)
{-# NOINLINE bindShapeDirs #-}
bindShapeDirs :: M44 Float -> BindShapeDirs
bindShapeDirs (V4 (V4 f0 f1 f2 _) (V4 f3 f4 f5 _) (V4 f6 f7 f8 _) _)
  | not wornNormalsBound = KeepDirs
  | m1 == 0 && m2 == 0 && m3 == 0 && m5 == 0 && m6 == 0 && m7 == 0 && m0 == m4 && m4 == m8 && m0 > 0 = KeepDirs
  | not (abs det > 1.0e-6 * box) = KeepDirs     -- flat, or not a number
  | otherwise = TurnDirs (n c0) (n c1) (n c2) (n c3) (n c4) (n c5) (n c6) (n c7) (n c8)
                         (t m0) (t m1) (t m2) (t m3) (t m4) (t m5) (t m6) (t m7) (t m8)
                         (if det < 0 then -1 else 1)
  where
    m0 = float2Double f0; m1 = float2Double f1; m2 = float2Double f2
    m3 = float2Double f3; m4 = float2Double f4; m5 = float2Double f5
    m6 = float2Double f6; m7 = float2Double f7; m8 = float2Double f8
    c0 = m4*m8 - m5*m7; c1 = m5*m6 - m3*m8; c2 = m3*m7 - m4*m6      -- row y x row z
    c3 = m7*m2 - m8*m1; c4 = m8*m0 - m6*m2; c5 = m6*m1 - m7*m0      -- row z x row x
    c6 = m1*m5 - m2*m4; c7 = m2*m3 - m0*m5; c8 = m0*m4 - m1*m3      -- row x x row y
    det = m0*c0 + m1*c1 + m2*c2
    box = sqrt ((m0*m0 + m1*m1 + m2*m2) * (m3*m3 + m4*m4 + m5*m5) * (m6*m6 + m7*m7 + m8*m8))
    cMax = maximum (map abs [c0, c1, c2, c3, c4, c5, c6, c7, c8])
    mMax = maximum (map abs [m0, m1, m2, m3, m4, m5, m6, m7, m8])
    s = if det < 0 then -1 else 1 :: Double
    n c = double2Float (s * c / cMax)
    t m = double2Float (m / mMax)

-- | The directions of one vertex through 'bindShapeDirs'. A normal without a length keeps normal and tangent.
turnDirs :: BindShapeDirs -> PBRVertex -> PBRVertex
turnDirs KeepDirs v = v
turnDirs (TurnDirs n0 n1 n2 n3 n4 n5 n6 n7 n8 t0 t1 t2 t3 t4 t5 t6 t7 t8 w) v
  | not (ln > 1.0e-10) = v
  | otherwise = v { pvNormal = (hx, hy, hz)
                  , pvTangent = if lt > 1.0e-10 then (ox / lt, oy / lt, oz / lt, w * tw) else (tx, ty, tz, w * tw) }
  where
    (nx, ny, nz) = pvNormal v
    (tx, ty, tz, tw) = pvTangent v
    ax = n0*nx + n1*ny + n2*nz
    ay = n3*nx + n4*ny + n5*nz
    az = n6*nx + n7*ny + n8*nz
    ln = sqrt (ax*ax + ay*ay + az*az)
    hx = ax / ln; hy = ay / ln; hz = az / ln
    bx = t0*tx + t1*ty + t2*tz
    by = t3*tx + t4*ty + t5*tz
    bz = t6*tx + t7*ty + t8*tz
    hb = hx*bx + hy*by + hz*bz
    ox = bx - hx*hb; oy = by - hy*hb; oz = bz - hz*hb
    lt = sqrt (ox*ox + oy*oy + oz*oz)

-- | DEFAULT ON; OPENGIRL_WORN_NORMALS=0 = the raw copy (the before arm of a picture pair, the test's NEG arm).
-- mesh_decode.cpp reads the same variable; the band and ladder cache keys carry it.
{-# NOINLINE wornNormalsBound #-}
wornNormalsBound :: Bool
wornNormalsBound = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_WORN_NORMALS"
  pure $! v /= Just "0"

-- ================================================================
-- Dequantization
-- ================================================================

-- | Dequantize position: pos = posMin + (raw / 65535) * (posMax - posMin)
dequantizePos :: (Float, Float, Float) -> (Float, Float, Float)
             -> Word16 -> Word16 -> Word16
             -> (Float, Float, Float)
dequantizePos (minX, minY, minZ) (maxX, maxY, maxZ) rx ry rz =
  let x = minX + (fromIntegral rx / 65535.0) * (maxX - minX)
      y = minY + (fromIntegral ry / 65535.0) * (maxY - minY)
      z = minZ + (fromIntegral rz / 65535.0) * (maxZ - minZ)
  in (x, y, z)

-- | Dequantize normal: n = (raw / 65535) * 2 - 1, then renormalize.
dequantizeNormal :: Word16 -> Word16 -> Word16 -> (Float, Float, Float)
dequantizeNormal rx ry rz =
  let x = fromIntegral rx / 65535.0 * 2.0 - 1.0
      y = fromIntegral ry / 65535.0 * 2.0 - 1.0
      z = fromIntegral rz / 65535.0 * 2.0 - 1.0
      len = sqrt (x*x + y*y + z*z)
  in if len > 1e-10 then (x/len, y/len, z/len) else (0, 1, 0)

-- | Dequantize texcoord: tc = tcMin + (raw / 65535) * (tcMax - tcMin)
-- V coordinate is flipped (1-v) to convert from SL/OpenGL V-up to Vulkan V-down.
dequantizeTC :: (Float, Float) -> (Float, Float)
             -> Word16 -> Word16
             -> (Float, Float)
dequantizeTC (minU, minV) (maxU, maxV) ru rv =
  let u = minU + (fromIntegral ru / 65535.0) * (maxU - minU)
      v = minV + (fromIntegral rv / 65535.0) * (maxV - minV)
  in (u, 1.0 - v)

-- ================================================================
-- LLSD Binary Header Parsing (with size tracking)
-- ================================================================

-- | Parse LLSD binary from the start of a ByteString.
-- Returns the parsed value and the number of bytes consumed (header size).
-- The mesh header does NOT have the "<? LLSD/Binary ?>\n" prefix — it starts
-- directly with the binary-encoded map.
parseLLSDBinaryWithSize :: ByteString -> Maybe (LLSD, Int)
parseLLSDBinaryWithSize bs = do
  -- Mesh assets may or may not have the LLSD binary header prefix
  let stripped = if BS.isPrefixOf "<? LLSD/Binary ?>" bs
                 then let afterHeader = BS.drop 1 $ snd $ BS.breakSubstring "\n" bs
                      in afterHeader
                 else bs
      prefixLen = BS.length bs - BS.length stripped
  -- R2-23: use the deserializer's true bytes-consumed (runGetOrFail position)
  -- instead of recomputing via llsdBinarySize, which under-counts on a header
  -- map with duplicate keys and shifts every LOD/skin offset.
  case deserializeBinaryConsumed stripped of
    Right (val, consumed) -> Just (val, prefixLen + consumed)
    Left _ -> Nothing

-- | Compute the serialized size of an LLSD binary value (without header prefix).
llsdBinarySize :: LLSD -> Int
llsdBinarySize LLSDUndefined     = 1       -- '!'
llsdBinarySize (LLSDBool _)      = 1       -- '0' or '1'
llsdBinarySize (LLSDInteger _)   = 5       -- 'i' + 4
llsdBinarySize (LLSDReal _)      = 9       -- 'r' + 8
llsdBinarySize (LLSDString s)    = 5 + length s  -- 's' + 4-byte len + data
llsdBinarySize (LLSDUUID _)      = 17      -- 'u' + 16
llsdBinarySize (LLSDDate _)      = 9       -- 'd' + 8
llsdBinarySize (LLSDURI u)       = 5 + length u  -- 'l' + 4-byte len + data
llsdBinarySize (LLSDBinary b)    = 5 + BS.length b  -- 'b' + 4-byte len + data
llsdBinarySize (LLSDMap m)       =
  1 + 4  -- '{' + count
  + sum [ 5 + length k + llsdBinarySize v  -- 'k' + 4-byte keylen + key + value
        | (k, v) <- Map.toList m ]
  + 1    -- '}'
llsdBinarySize (LLSDArray a)     =
  1 + 4  -- '[' + count
  + sum (map llsdBinarySize (V.toList a))
  + 1    -- ']'

-- ================================================================
-- Helpers
-- ================================================================

-- | Safe zlib decompress. Uses unsafePerformIO to catch zlib exceptions.
-- | R2-26: zlib decompression-bomb ceiling. Mesh IDs come from untrusted
-- ObjectUpdate, so a hostile/buggy sim can serve a small asset that inflates to
-- gigabytes. zlib decompress is lazy/incremental, so taking cap+1 bytes off the
-- lazy stream only ever materializes that much — a bomb can't blow up off-heap
-- memory. 64 MiB is far above any legitimate decompressed mesh block.
maxDecompressedBytes :: Int
maxDecompressedBytes = 64 * 1024 * 1024

safeDecompress :: ByteString -> Maybe ByteString
safeDecompress bs =
  case unsafeDecompressE bs of
    Right r  -> Just r
    Left _   -> Nothing
  where
    unsafeDecompressE b = unsafePerformIO $ do
      result <- try (evaluate (BL.toStrict
                  (BL.take (fromIntegral maxDecompressedBytes + 1)
                    (Zlib.decompress (BL.fromStrict b)))))
                :: IO (Either SomeException ByteString)
      case result of
        Right r | BS.length r > maxDecompressedBytes ->
                    pure (Left "decompressed size exceeds cap")
                | otherwise -> pure (Right r)
        Left e   -> pure (Left (show e))

-- | Get a sub-map from an LLSD map by key.
getSubMap :: String -> LLSD -> Maybe LLSD
getSubMap key (LLSDMap m) = case Map.lookup key m of
  Just v@(LLSDMap _) -> Just v
  _ -> Nothing
getSubMap _ _ = Nothing

-- | Get an integer value from an LLSD map.
getInt :: String -> LLSD -> Maybe Int
getInt key (LLSDMap m) = case Map.lookup key m of
  Just (LLSDInteger i) -> Just (fromIntegral i)
  _ -> Nothing
getInt _ _ = Nothing

-- | Get a binary value from an LLSD map.
getBinary :: String -> Map.Map String LLSD -> Maybe ByteString
getBinary key m = case Map.lookup key m of
  Just (LLSDBinary b) -> Just b
  _ -> Nothing

-- | Extract position domain from submesh map.
getPositionDomain :: Map.Map String LLSD -> ((Float,Float,Float), (Float,Float,Float))
getPositionDomain m =
  case Map.lookup "PositionDomain" m of
    Just (LLSDMap dm) ->
      let minV = getVec3 "Min" dm (-0.5, -0.5, -0.5)
          maxV = getVec3 "Max" dm ( 0.5,  0.5,  0.5)
      in (minV, maxV)
    _ -> ((-0.5, -0.5, -0.5), (0.5, 0.5, 0.5))

-- | Patch 21 (2026-05-20 per Sub-agent C H3): extract NormalizedScale
-- from submesh map. FS parses at llvolume.cpp:2430-2437 + divides
-- positions by it at line 5841 (mPositions[i].mul(inv_scale)). BG
-- previously didn't read this field; positions were in mesh-encoded
-- frame while FS positions are in normalized frame -> diff floor.
-- Defaults to (1,1,1) when absent (FS line 2434-2437 same default).
-- Per A/ greenlight Option A: divide applied at decode-time, with
-- the divided result stored on the oracle-emit cache field (not the
-- render-path dmStaticVerts/dmSkinnedVerts) -> render unchanged.
--
-- Patch 23 (2026-05-20 per A/-PROBE-v4): handle BOTH LLSD-Array AND
-- LLSD-Map encoding variants. FS LLVector3::setValue() accepts both;
-- LLM blob may encode either form depending on serializer. Falling
-- through to default (1,1,1) when only one variant matches silently
-- masks parser-miss and makes Patch 21 a no-op.
--
-- Empirical diagnostic finding (smoke-8, 2026-05-20): 27/30 BG-cached
-- submeshes lack "NormalizedScale" key entirely; 3/30 have it as
-- LLSD-Array(3) with non-default values. BG vs FS blob-data divergence
-- suspected; this parser refactor handles both forms but does not fix
-- the upstream blob-data class.
getNormalizedScale :: Map.Map String LLSD -> (Float, Float, Float)
getNormalizedScale m =
  case Map.lookup "NormalizedScale" m of
    -- LLSD-Array form: [x, y, z] — confirmed empirically on 3/30 blobs
    Just (LLSDArray a) | V.length a >= 3 ->
      let !x = realToFrac (asReal (a V.! 0))
          !y = realToFrac (asReal (a V.! 1))
          !z = realToFrac (asReal (a V.! 2))
      in (x, y, z)
    -- LLSD-Map form: { "x":x, "y":y, "z":z } or { "0":x, "1":y, "2":z }
    -- Defensive: not observed empirically but handles upstream variants.
    Just (LLSDMap sm) ->
      let getF k = case Map.lookup k sm of
            Just v  -> realToFrac (asReal v)
            Nothing -> 1.0
          x' = getF "x"; y' = getF "y"; z' = getF "z"
          !x = if x' == 1.0 then getF "0" else x'
          !y = if y' == 1.0 then getF "1" else y'
          !z = if z' == 1.0 then getF "2" else z'
      in (x, y, z)
    _ -> (1.0, 1.0, 1.0)

-- | Extract texcoord domain from submesh map.
-- TexCoord0Domain Min/Max are 2-element arrays [U, V], not 3-element Vec3.
getTexCoordDomain :: Map.Map String LLSD -> ((Float,Float), (Float,Float))
getTexCoordDomain m =
  case Map.lookup "TexCoord0Domain" m of
    Just (LLSDMap dm) ->
      let minTC = getVec2 "Min" dm (0, 0)
          maxTC = getVec2 "Max" dm (1, 1)
      in (minTC, maxTC)
    _ -> ((0, 0), (1, 1))

-- | Get a Vec2 from an LLSD array inside a map (for TexCoord0Domain).
-- Fix#3 Path A: force each asReal thunk before tuple construction so the
-- returned Float pair holds no references back to the LLSD parse-tree.
getVec2 :: String -> Map.Map String LLSD -> (Float, Float) -> (Float, Float)
getVec2 key m def =
  case Map.lookup key m of
    Just (LLSDArray a) | V.length a >= 2 ->
      let !x = realToFrac (asReal (a V.! 0))
          !y = realToFrac (asReal (a V.! 1))
      in (x, y)
    _ -> def

-- | Get a Vec3 from an LLSD array inside a map.
-- Fix#3 Path A: same force-at-decode as getVec2.
-- Patch 24 (2026-05-20 per Path B-2 finding): handle both LLSD-Array AND
-- LLSD-Map encoding variants of vec3 values. PositionDomain.Min/Max may
-- be encoded as LLSDMap { "x":x, "y":y, "z":z } in the LLM blob, causing
-- getVec3 (Array-only) to fall through to default (-0.5, 0.5). This
-- silently produced unit-cube PosDomain on BG side regardless of actual
-- blob content, while FS side handled both forms — yielding asymmetric
-- local-frame decode (BG LOCAL (1,1,1) unit cube vs FS LOCAL (2, 0.103, 2)
-- source-frame for ff8f666c).
getVec3 :: String -> Map.Map String LLSD -> (Float, Float, Float) -> (Float, Float, Float)
getVec3 key m def =
  case Map.lookup key m of
    Just (LLSDArray a) | V.length a >= 3 ->
      let !x = realToFrac (asReal (a V.! 0))
          !y = realToFrac (asReal (a V.! 1))
          !z = realToFrac (asReal (a V.! 2))
      in (x, y, z)
    Just (LLSDMap sm) ->
      let getF k = case Map.lookup k sm of
            Just v  -> Just (realToFrac (asReal v))
            Nothing -> Nothing
          (dx, dy, dz) = def
          !x = case getF "x" of { Just v -> v; Nothing -> case getF "0" of { Just v -> v; Nothing -> dx } }
          !y = case getF "y" of { Just v -> v; Nothing -> case getF "1" of { Just v -> v; Nothing -> dy } }
          !z = case getF "z" of { Just v -> v; Nothing -> case getF "2" of { Just v -> v; Nothing -> dz } }
      in (x, y, z)
    _ -> def

-- | Read U16 little-endian from ByteString at offset.
getU16LE :: ByteString -> Int -> Word16
getU16LE bs off =
   fromIntegral (BS.index bs off)
  + (fromIntegral (BS.index bs (off + 1)) `shiftL` 8)
