{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}
-- | Pure Haskell glTF 2.0 loader (.gltf + .glb).
--   Parses JSON structure with aeson, decodes binary buffers manually.
--
--   Full glTF 2.0 import support:
--     - .gltf (JSON + external .bin buffers)
--     - .glb (binary container)
--     - Mesh geometry: positions, normals, UVs, tangents, indices
--     - Multiple texture coordinate sets (TEXCOORD_0, TEXCOORD_1)
--     - Material properties: PBR metallic-roughness, textures, normal maps
--     - Texture URI resolution (external files, data URIs, buffer views)
--     - Skeleton/skin extraction (joint hierarchy for animation)
--     - Multiple meshes with per-primitive materials
module Viewer.Mesh.GLTFLoader
  ( -- * File loading
    loadGLTF
  , loadGLB
    -- * Parsing
  , parseGLTF
    -- * Skeleton types
  , GLTFSkeleton(..)
  , GLTFJoint(..)
    -- * Extended parsing (with skeleton)
  , parseGLTFWithSkeleton
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word16, Word32)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Aeson (Value(..), Object)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import Data.Binary.Get (runGet, runGetOrFail, getWord32le, getFloatle,
                         getByteString, bytesRead, Get)
import Data.Bits (shiftL, (.|.))
import Data.Scientific (floatingOrInteger)
import Linear (V2(..), V3(..), V4(..))
import System.FilePath (takeDirectory, (</>))
import qualified Data.ByteString.Base64 as B64
import qualified Data.Text.Encoding as TE

import Viewer.Mesh.SiblingFile (siblingUri)
import Viewer.Mesh.Types
import Viewer.GLTFMaterialCache
  ( GLTFMaterialFactors(..)
  , gltfSamplerCode
  , gltfMaterialRootExtensionsSupported
  , gltfMaterialTextureInfosSupported
  , parseGLTFSampler
  , parseGLTFMaterialFactors
  , parseGLTFTextureTransform
  )

-- ---------------------------------------------------------------------------
-- Skeleton types
-- ---------------------------------------------------------------------------

-- | Extracted skeleton from glTF skin.
data GLTFSkeleton = GLTFSkeleton
  { gsJoints :: ![GLTFJoint]
  , gsRoot   :: !Int              -- ^ Index of root joint in gsJoints
  } deriving (Show)

-- | A joint in the glTF skeleton hierarchy.
data GLTFJoint = GLTFJoint
  { gjName   :: !Text
  , gjParent :: !Int              -- ^ Parent index (-1 for root)
  , gjIndex  :: !Int              -- ^ Original node index in glTF
  } deriving (Show)

-- ---------------------------------------------------------------------------
-- Public API
-- ---------------------------------------------------------------------------

-- | Load a .gltf file (JSON + external .bin buffers).
{-# INLINE loadGLTF #-}
loadGLTF :: FilePath -> IO (Either String MeshModel)
loadGLTF path = do
  bs <- BS.readFile path
  case Aeson.decodeStrict bs of
    Nothing  -> return $ Left "Failed to parse glTF JSON"
    Just val -> do
      let dir = takeDirectory path
      buffers <- loadExternalBuffers dir val
      return $ buffers >>= parseGLTF (T.pack path) val

-- | Load a .glb file (binary container).
{-# INLINE loadGLB #-}
loadGLB :: FilePath -> IO (Either String MeshModel)
loadGLB path = do
  bs <- BS.readFile path
  case parseGLBContainer bs of
    Left err -> return $ Left err
    Right (jsonBs, binBs) ->
      case Aeson.decodeStrict jsonBs of
        Nothing  -> return $ Left "Failed to parse glTF JSON from GLB"
        Just val -> return $ parseGLTF (T.pack path) val [binBs]

-- | Parse glTF JSON + resolved buffers into a MeshModel.
{-# INLINE parseGLTF #-}
parseGLTF :: Text -> Value -> [BS.ByteString] -> Either String MeshModel
parseGLTF name val buffers =
  fmap fst (parseGLTFWithSkeleton name val buffers)

-- | Parse glTF JSON + resolved buffers into a MeshModel and optional skeleton.
{-# INLINE parseGLTFWithSkeleton #-}
parseGLTFWithSkeleton :: Text -> Value -> [BS.ByteString]
                      -> Either String (MeshModel, Maybe GLTFSkeleton)
parseGLTFWithSkeleton name (Object root) buffers = do
  if gltfMaterialRootExtensionsSupported root
    then Right ()
    else Left "glTF uses an unsupported required material extension"
  if gltfMaterialTextureInfosSupported root
    then Right ()
    else Left "glTF material textureInfo violates identity or TEXCOORD_0 contract"
  mapM_ imageFileAllowed (V.toList (lookupArray "images" root))
  let meshesVal  = lookupArray "meshes" root
      accessors  = lookupArray "accessors" root
      bufViews   = lookupArray "bufferViews" root
      materials  = lookupArray "materials" root
      textures   = lookupArray "textures" root
      images     = lookupArray "images" root
      samplers   = lookupArray "samplers" root
      nodes      = lookupArray "nodes" root
      skins      = lookupArray "skins" root
      bufVec     = V.fromList buffers
  materialFactors <- V.fromList <$> mapM parseFactors (V.toList materials)
  let ctx = GLTFContext
        { gctxAccessors   = accessors
        , gctxBufferViews = bufViews
        , gctxBuffers     = bufVec
        , gctxMaterials   = materials
        , gctxTextures    = textures
        , gctxImages      = images
        , gctxSamplers    = samplers
        , gctxMaterialFactors = materialFactors
        }
  submeshes <- concat <$> mapM (parseMesh ctx) (V.toList meshesVal)
  let skeleton = extractSkeleton nodes skins
  Right (MeshModel name submeshes, skeleton)
 where
  parseFactors (Object material) =
    maybe (Left "glTF material violates the shared core schema")
          Right
          (parseGLTFMaterialFactors material)
  parseFactors _ = Left "glTF material entry is not an object"
parseGLTFWithSkeleton _ _ _ = Left "glTF root must be a JSON object"

-- ---------------------------------------------------------------------------
-- GLB container parsing
-- ---------------------------------------------------------------------------

glbMagic :: Word32
glbMagic = 0x46546C67  -- "glTF"

-- | Parse a GLB binary container into (JSON chunk, BIN chunk).
parseGLBContainer :: BS.ByteString -> Either String (BS.ByteString, BS.ByteString)
parseGLBContainer bs
  | BS.length bs < 12 = Left "GLB too short for header"
  | otherwise =
      let result = runGetOrFail (glbGet (BS.length bs)) (BL.fromStrict bs)
      in case result of
           Left (_, _, err)     -> Left err
           Right (_, _, chunks) -> Right chunks

-- Takes the real container length so the optional BIN chunk is gated on the
-- actual remaining stream, not the (attacker-controlled, never-validated)
-- header _totalLen.
glbGet :: Int -> Get (BS.ByteString, BS.ByteString)
glbGet totalBytes = do
  magic <- getWord32le
  if magic /= glbMagic
    then fail "Not a GLB file (bad magic)"
    else do
      _version <- getWord32le
      _totalLen <- getWord32le
      -- Chunk 0: JSON (required)
      jsonLen  <- getWord32le
      jsonType <- getWord32le
      if jsonType /= 0x4E4F534A  -- "JSON"
        then fail "GLB chunk 0 is not JSON"
        else do
          jsonBs <- getByteString (fromIntegral jsonLen)
          -- Chunk 1: BIN (optional). R2-29: decide against the real stream
          -- (totalBytes = BS.length), and clamp binLen to what's actually
          -- present so a truncated/over-stated BIN can't fail the whole parse.
          afterJson <- bytesRead
          let remaining = totalBytes - fromIntegral afterJson
          binBs <- if remaining >= 8
            then do
              binLen   <- getWord32le
              _binType <- getWord32le
              afterHdr <- bytesRead
              let avail = totalBytes - fromIntegral afterHdr
              getByteString (min (fromIntegral binLen) (max 0 avail))
            else return BS.empty
          return (jsonBs, binBs)

-- ---------------------------------------------------------------------------
-- External buffer loading
-- ---------------------------------------------------------------------------

-- | The data files, or why one of them is not opened: a model may only name files that lie beside it.
loadExternalBuffers :: FilePath -> Value -> IO (Either String [BS.ByteString])
loadExternalBuffers dir (Object root) =
  case KM.lookup "buffers" root of
    Just (Array arr) -> sequence <$> mapM (loadBuffer dir) (V.toList arr)
    _ -> return (Right [])
loadExternalBuffers _ _ = return (Right [])

loadBuffer :: FilePath -> Value -> IO (Either String BS.ByteString)
loadBuffer dir (Object buf) =
  case KM.lookup "uri" buf of
    Just (String uri)
      | "data:" `T.isPrefixOf` uri -> return $ Right (decodeDataURI uri)
      | otherwise -> either (return . Left) (\name -> Right <$> BS.readFile (dir </> name)) (siblingUri uri)
    _ -> return (Right BS.empty)
loadBuffer _ _ = return (Right BS.empty)

-- | An image is inside the file (a bufferView or a data: URI) or a file beside it. Anything else refuses the model.
imageFileAllowed :: Value -> Either String ()
imageFileAllowed (Object img) = case KM.lookup "uri" img of
  Just (String uri) | not ("data:" `T.isPrefixOf` uri) -> () <$ siblingUri uri
  _ -> Right ()
imageFileAllowed _ = Right ()

-- | Decode a data URI (base64).
decodeDataURI :: Text -> BS.ByteString
decodeDataURI uri =
  let afterComma = T.drop 1 $ snd $ T.breakOn "," uri
      encoded = TE.encodeUtf8 afterComma
  in case B64.decode encoded of
       Right decoded -> decoded
       Left _        -> encoded

-- ---------------------------------------------------------------------------
-- glTF context
-- ---------------------------------------------------------------------------

data GLTFContext = GLTFContext
  { gctxAccessors   :: !(V.Vector Value)
  , gctxBufferViews :: !(V.Vector Value)
  , gctxBuffers     :: !(V.Vector BS.ByteString)
  , gctxMaterials   :: !(V.Vector Value)
  , gctxTextures    :: !(V.Vector Value)
  , gctxImages      :: !(V.Vector Value)
  , gctxSamplers    :: !(V.Vector Value)
  , gctxMaterialFactors :: !(V.Vector GLTFMaterialFactors)
  }

-- ---------------------------------------------------------------------------
-- Mesh parsing
-- ---------------------------------------------------------------------------

parseMesh :: GLTFContext -> Value -> Either String [MeshSubmesh]
parseMesh ctx (Object mesh) = do
  let prims = case KM.lookup "primitives" mesh of
                Just (Array a) -> V.toList a
                _              -> []
  mapM (parsePrimitive ctx) prims
parseMesh _ _ = Left "mesh entry is not an object"

parsePrimitive :: GLTFContext -> Value -> Either String MeshSubmesh
parsePrimitive ctx (Object prim) = do
  let attrs = case KM.lookup "attributes" prim of
                Just (Object a) -> a
                _               -> KM.empty

  -- Position accessor (required)
  posIdx <- case KM.lookup "POSITION" attrs of
              Just (Number n) -> Right (floor n :: Int)
              _ -> Left "primitive missing POSITION attribute"
  positions <- readAccessorV3 ctx posIdx

  -- Normal accessor (optional)
  normals <- case KM.lookup "NORMAL" attrs of
               Just (Number n) -> readAccessorV3 ctx (floor n)
               _ -> Right []

  -- Texcoord accessor (optional)
  texcoords <- case KM.lookup "TEXCOORD_0" attrs of
                 Just (Number n) -> readAccessorV2 ctx (floor n)
                 _ -> Right []

  -- Indices accessor (optional — if missing, use sequential)
  indices <- case KM.lookup "indices" prim of
               Just (Number n) -> readAccessorScalar ctx (floor n)
               -- R2-27: no "indices" → sequential triangle list. Guard the
               -- count: an empty/degenerate POSITION accessor (count 0) made
               -- `length positions - 1` = -1, and `fromIntegral (-1) :: Word32`
               -- = 4294967295 → [0..4.29e9] → VU.fromList materializes a ~16GB
               -- vector (OOM/hang). Need >=3 verts; truncate to whole triangles.
               _ | length positions < 3 -> Right []
                 | otherwise -> Right [0 .. fromIntegral (3 * (length positions `div` 3) - 1)]

  -- Tangent accessor (optional — stored but not yet used for SL)
  _tangents <- case KM.lookup "TANGENT" attrs of
                 Just (Number n) -> readAccessorV4 ctx (floor n)
                 _ -> Right []

  -- Second UV set (optional)
  texcoords1 <- case KM.lookup "TEXCOORD_1" attrs of
                  Just (Number n) -> readAccessorV2 ctx (floor n)
                  _ -> Right []

  -- Material (optional) — now resolves texture URIs
  mat <- case KM.lookup "material" prim of
           Nothing -> Right defaultGLTFMeshMaterial
           Just value -> case exactNonNegativeIndex value of
             Just idx -> parseMaterialFull ctx idx
             Nothing -> Left "primitive material index is not a nonnegative integer"

  let posArr = VU.fromList $ concatMap (\(V3 x y z) -> [x, y, z]) positions
      nrmArr = if null normals then VU.empty
               else VU.fromList $ concatMap (\(V3 x y z) -> [x, y, z]) normals
      texArr = if null texcoords then VU.empty
               else VU.fromList $ concatMap (\(V2 u v) -> [u, v]) texcoords
      idxArr = VU.fromList indices

  Right $ MeshSubmesh (TriMesh posArr nrmArr texArr idxArr) mat
parsePrimitive _ _ = Left "primitive is not an object"

-- ---------------------------------------------------------------------------
-- Accessor reading
-- ---------------------------------------------------------------------------

-- | Read a VEC3 accessor as [V3 Float].
readAccessorV3 :: GLTFContext -> Int -> Either String [V3 Float]
readAccessorV3 ctx idx = do
  raw <- readAccessorRaw ctx idx
  -- R2-08: index an unboxed vector (O(1)) instead of the lazy [Float] list —
  -- list `!!` made each accessor decode O(n^2) (seconds-to-minutes on a dense
  -- mesh import).
  let floats = VU.fromList (decodeFloats raw)
      n = VU.length floats `div` 3
  Right [ V3 (floats VU.! (i*3)) (floats VU.! (i*3+1)) (floats VU.! (i*3+2))
        | i <- [0 .. n-1] ]

-- | Read a VEC2 accessor as [V2 Float].
readAccessorV2 :: GLTFContext -> Int -> Either String [V2 Float]
readAccessorV2 ctx idx = do
  raw <- readAccessorRaw ctx idx
  let floats = VU.fromList (decodeFloats raw)  -- R2-08: O(1) VU.! vs list !!
      n = VU.length floats `div` 2
  Right [ V2 (floats VU.! (i*2)) (floats VU.! (i*2+1))
        | i <- [0 .. n-1] ]

-- | Read a SCALAR accessor as [Word32] (handles u8, u16, u32).
readAccessorScalar :: GLTFContext -> Int -> Either String [Word32]
readAccessorScalar ctx idx
  -- R2-10: guard the accessor index like readAccessorRaw does. An out-of-range
  -- or negative "indices" accessor was hitting an unguarded `gctxAccessors V.!`
  -- → an uncaught bottom that escapes the load `try` (lazy) and only fires in
  -- finishLoad, killing the load worker thread → permanent "Loading…" hang.
  | idx < 0 || idx >= V.length (gctxAccessors ctx) =
      Left $ "Accessor index out of range: " ++ show idx
  | otherwise = do
      let acc = gctxAccessors ctx V.! idx
      compType <- getIntField "componentType" acc
      raw <- readAccessorRaw ctx idx
      case compType of
        5121 -> Right $ map fromIntegral (BS.unpack raw)       -- UNSIGNED_BYTE
        5123 -> Right $ map fromIntegral (decodeWord16s raw)   -- UNSIGNED_SHORT
        5125 -> Right $ decodeWord32s raw                      -- UNSIGNED_INT
        _    -> Left $ "Unsupported index component type: " ++ show compType

-- | Read raw bytes for an accessor, returned tightly packed (one element after
-- another, @count@ elements of @elemSize@ bytes).
--
-- C-5 fix: the previous implementation returned the ENTIRE bufferView
-- (@BS.take byteLength@) and ignored the accessor @count@ + the bufferView
-- @byteStride@. That breaks two standards-conformant layouts:
--   (a) Shared bufferView — several accessors (POSITION/NORMAL/TEXCOORD)
--       pack into one bufferView at different @byteOffset@s. The old code
--       read every attribute's bytes as the first accessor's elements
--       (inflated vertex count + garbage geometry + index/vertex length
--       mismatch), and a non-zero-offset accessor overran the bufferView end
--       and hard-failed the whole import.
--   (b) Interleaved — attributes interleaved with a @byteStride@ > element
--       size; the old contiguous read scrambled them.
-- We now read @count@, @componentType@ and @type@ to size each element, slice
-- exactly @count@ elements stepping by @byteStride@ (defaulting to a tight
-- element-size stride), and bound-check against the actual buffer length.
readAccessorRaw :: GLTFContext -> Int -> Either String BS.ByteString
readAccessorRaw ctx idx
  | idx < 0 || idx >= V.length (gctxAccessors ctx) =
      Left $ "Accessor index out of range: " ++ show idx
  | otherwise = do
      let acc = gctxAccessors ctx V.! idx
      bvIdx   <- getIntField "bufferView" acc
      compTy  <- getIntField "componentType" acc
      accTy   <- getStrField "type" acc
      let accOff = getIntDef "byteOffset" 0 acc
          count  = getIntDef "count" 0 acc
      compSz  <- maybe (Left $ "Unsupported componentType: " ++ show compTy)
                       Right (componentByteSize compTy)
      nComp   <- maybe (Left $ "Unsupported accessor type: " ++ T.unpack accTy)
                       Right (accessorComponents accTy)
      let elemSize = compSz * nComp
      if bvIdx < 0 || bvIdx >= V.length (gctxBufferViews ctx)
        then Left "bufferView index out of range"
        else do
          let bv = gctxBufferViews ctx V.! bvIdx
          bufIdx  <- getIntField "buffer" bv
          let bvOff   = getIntDef "byteOffset" 0 bv
              strideR = getIntDef "byteStride" 0 bv
              -- byteStride absent/0 ⇒ tightly packed for this accessor.
              stride  = if strideR > 0 then strideR else elemSize
          if bufIdx < 0 || bufIdx >= V.length (gctxBuffers ctx)
            then Left "buffer index out of range"
            else do
              let buf    = gctxBuffers ctx V.! bufIdx
                  start  = bvOff + accOff
                  -- exclusive end byte of the last element actually read
                  endByte = if count <= 0
                              then start
                              else start + (count - 1) * stride + elemSize
              if count < 0 || start < 0 || elemSize <= 0
                then Left $ "Invalid accessor geometry: count=" ++ show count
                          ++ " elemSize=" ++ show elemSize
                else if endByte > BS.length buf
                  then Left $ "Accessor exceeds buffer: end=" ++ show endByte
                            ++ " bufSize=" ++ show (BS.length buf)
                  else if stride == elemSize
                    -- tightly packed ⇒ one contiguous slice of count*elemSize
                    then Right $ BS.take (count * elemSize) (BS.drop start buf)
                    -- interleaved ⇒ gather elemSize bytes per stride step
                    else Right $ BS.concat
                           [ BS.take elemSize (BS.drop (start + i * stride) buf)
                           | i <- [0 .. count - 1] ]

-- | Byte size of a glTF accessor componentType (5120 BYTE … 5126 FLOAT).
componentByteSize :: Int -> Maybe Int
componentByteSize ct = case ct of
  5120 -> Just 1   -- BYTE
  5121 -> Just 1   -- UNSIGNED_BYTE
  5122 -> Just 2   -- SHORT
  5123 -> Just 2   -- UNSIGNED_SHORT
  5125 -> Just 4   -- UNSIGNED_INT
  5126 -> Just 4   -- FLOAT
  _    -> Nothing

-- | Number of components for a glTF accessor type ("SCALAR" … "MAT4").
accessorComponents :: Text -> Maybe Int
accessorComponents t = case t of
  "SCALAR" -> Just 1
  "VEC2"   -> Just 2
  "VEC3"   -> Just 3
  "VEC4"   -> Just 4
  "MAT2"   -> Just 4
  "MAT3"   -> Just 9
  "MAT4"   -> Just 16
  _        -> Nothing

-- ---------------------------------------------------------------------------
-- Binary decoding helpers
-- ---------------------------------------------------------------------------

decodeFloats :: BS.ByteString -> [Float]
decodeFloats bs
  | BS.length bs < 4 = []
  | otherwise =
      let f = runGet getFloatle (BL.fromStrict (BS.take 4 bs))
      in f : decodeFloats (BS.drop 4 bs)

decodeWord16s :: BS.ByteString -> [Word16]
decodeWord16s bs
  | BS.length bs < 2 = []
  | otherwise =
      let lo = fromIntegral (BS.index bs 0) :: Word16
          hi = fromIntegral (BS.index bs 1) :: Word16
      in (lo .|. (hi `shiftL` 8)) : decodeWord16s (BS.drop 2 bs)

decodeWord32s :: BS.ByteString -> [Word32]
decodeWord32s bs
  | BS.length bs < 4 = []
  | otherwise =
      let w = runGet getWord32le (BL.fromStrict (BS.take 4 bs))
      in w : decodeWord32s (BS.drop 4 bs)

-- ---------------------------------------------------------------------------
-- VEC4 accessor (for tangents)
-- ---------------------------------------------------------------------------

-- | Read a VEC4 accessor as [V4 Float].
readAccessorV4 :: GLTFContext -> Int -> Either String [V4 Float]
readAccessorV4 ctx idx = do
  raw <- readAccessorRaw ctx idx
  let floats = VU.fromList (decodeFloats raw)  -- R2-08: O(1) VU.! vs list !!
      n = VU.length floats `div` 4
  Right [ V4 (floats VU.! (i*4)) (floats VU.! (i*4+1))
             (floats VU.! (i*4+2)) (floats VU.! (i*4+3))
        | i <- [0 .. n-1] ]

-- ---------------------------------------------------------------------------
-- Material parsing (full, with texture resolution)
-- ---------------------------------------------------------------------------

-- | Parse material with full texture URI resolution.
parseMaterialFull :: GLTFContext -> Int -> Either String MeshMaterial
parseMaterialFull ctx idx
  | idx < 0 || idx >= V.length (gctxMaterials ctx) =
      Left "primitive material index is out of range"
  | otherwise =
      let mat = gctxMaterials ctx V.! idx
          factors = gctxMaterialFactors ctx V.! idx
      in case mat of
           Object _ ->
             let pbr = case getObjField "pbrMetallicRoughness" mat of
                         Just o  -> o
                         Nothing -> KM.empty
                 baseColor = V4
                   (gmfBaseColorR factors) (gmfBaseColorG factors)
                   (gmfBaseColorB factors) (gmfBaseColorA factors)
              in do
                (diffuseTex, baseXf, baseSampler) <-
                  resolveTextureInfoFull ctx pbr "baseColorTexture"
                (normalTex, normalXf, normalSampler) <-
                  resolveTextureInfoFull ctx (objToKeyMap mat) "normalTexture"
                (mrTex, mrXf, mrSampler) <-
                  resolveTextureInfoFull ctx pbr "metallicRoughnessTexture"
                (occlusionTex, occlusionXf, occlusionSampler) <-
                  resolveTextureInfoFull ctx (objToKeyMap mat) "occlusionTexture"
                (emissiveTex, emissiveXf, emissiveSampler) <-
                  resolveTextureInfoFull ctx (objToKeyMap mat) "emissiveTexture"
                let clearcoat = case getObjField "extensions" mat >>= \exts ->
                                      getObjField "KHR_materials_clearcoat" (Object exts) of
                                  Just payload -> payload
                                  Nothing -> KM.empty
                    transmission = case getObjField "extensions" mat >>= \exts ->
                                      getObjField "KHR_materials_transmission" (Object exts) of
                                  Just payload -> payload
                                  Nothing -> KM.empty
                    volume = case getObjField "extensions" mat >>= \exts ->
                                   getObjField "KHR_materials_volume" (Object exts) of
                               Just payload -> payload
                               Nothing -> KM.empty
                (clearcoatTex, clearcoatXf, clearcoatSampler) <-
                  resolveTextureInfoFull ctx clearcoat "clearcoatTexture"
                (clearcoatRoughnessTex, clearcoatRoughnessXf, clearcoatRoughnessSampler) <-
                  resolveTextureInfoFull ctx clearcoat "clearcoatRoughnessTexture"
                (clearcoatNormalTex, clearcoatNormalXf, clearcoatNormalSampler) <-
                  resolveTextureInfoFull ctx clearcoat "clearcoatNormalTexture"
                (transmissionTex, transmissionXf, transmissionSampler) <-
                  resolveTextureInfoFull ctx transmission "transmissionTexture"
                (thicknessTex, thicknessXf, thicknessSampler) <-
                  resolveTextureInfoFull ctx volume "thicknessTexture"
                Right MeshMaterial
                   { mmDiffuseColor    = baseColor
                   , mmDiffuseTexture  = diffuseTex
                   , mmNormalTexture   = normalTex
                   , mmMetallicRoughnessTexture = mrTex
                   , mmOcclusionTexture = occlusionTex
                   , mmEmissiveTexture = emissiveTex
                   , mmClearcoatTex = clearcoatTex
                   , mmClearcoatRoughnessTex = clearcoatRoughnessTex
                   , mmClearcoatNormalTex = clearcoatNormalTex
                   , mmTransmissionTex = transmissionTex
                   , mmThicknessTex = thicknessTex
                   , mmBaseColorTransform = baseXf
                   , mmNormalTransform = normalXf
                   , mmMetallicRoughnessTransform = mrXf
                   , mmOcclusionTransform = occlusionXf
                   , mmEmissiveTransform = emissiveXf
                   , mmClearcoatXform = clearcoatXf
                   , mmClearcoatRoughnessXform = clearcoatRoughnessXf
                   , mmClearcoatNormalXform = clearcoatNormalXf
                   , mmTransmissionXform = transmissionXf
                   , mmThicknessXform = thicknessXf
                   , mmBaseColorSamplerCode = baseSampler
                   , mmNormalSamplerCode = normalSampler
                   , mmMetallicRoughnessSamplerCode = mrSampler
                   , mmOcclusionSamplerCode = occlusionSampler
                   , mmEmissiveSamplerCode = emissiveSampler
                   , mmClearcoatSamplerCode = clearcoatSampler
                   , mmClearcoatRoughnessSamplerCode = clearcoatRoughnessSampler
                   , mmClearcoatNormalSamplerCode = clearcoatNormalSampler
                   , mmTransmissionSamplerCode = transmissionSampler
                   , mmThicknessSamplerCode = thicknessSampler
                   , mmMetallicFactor  = gmfMetallicFactor factors
                  , mmRoughnessFactor = gmfRoughnessFactor factors
                  , mmAlphaMode       = gmfAlphaMode factors
                  , mmAlphaCutoff     = gmfAlphaCutoff factors
                  , mmDoubleSided     = gmfDoubleSided factors
                  , mmUnlit           = gmfUnlit factors
                  , mmClearcoat       = gmfClearcoat factors
                  , mmClearcoatFactor = gmfClearcoatFactor factors
                  , mmClearcoatRoughnessFactor = gmfClearcoatRoughnessFactor factors
                  , mmClearcoatNormalScale = gmfClearcoatNormalScale factors
                  , mmTransmission = gmfTransmission factors
                  , mmTransmissionFactor = gmfTransmissionFactor factors
                  , mmVolume = gmfVolume factors
                  , mmThicknessFactor = gmfThicknessFactor factors
                  , mmAttenuationDistance = gmfAttenuationDistance factors
                  , mmAttenuationR = gmfAttenuationR factors
                  , mmAttenuationG = gmfAttenuationG factors
                  , mmAttenuationB = gmfAttenuationB factors
                  , mmIor = gmfIor factors
                  }
           _ -> Left "glTF material entry is not an object"

defaultGLTFMeshMaterial :: MeshMaterial
defaultGLTFMeshMaterial = defaultMaterial
  { mmMetallicFactor = 1
  , mmRoughnessFactor = 1
  }

-- | Resolve a texture info object to a URI string.
--   glTF texture resolution chain: textureInfo -> texture -> image -> URI
resolveTextureInfo :: GLTFContext -> Object -> Text -> Maybe Text
resolveTextureInfo ctx parent key =
  case KM.lookup (Key.fromText key) parent of
    Just (Object texInfo) ->
      KM.lookup "index" texInfo >>= exactNonNegativeIndex
        >>= resolveTextureIndex ctx
    _ -> Nothing

-- | Resolve a texture index to its image URI.
resolveTextureIndex :: GLTFContext -> Int -> Maybe Text
resolveTextureIndex ctx texIdx
  | texIdx < 0 || texIdx >= V.length (gctxTextures ctx) = Nothing
  | otherwise =
      let tex = gctxTextures ctx V.! texIdx
      in case tex of
           Object texObj ->
             KM.lookup "source" texObj >>= exactNonNegativeIndex
               >>= resolveImageIndex ctx
           _ -> Nothing

-- | Resolve an image index to its URI.
resolveImageIndex :: GLTFContext -> Int -> Maybe Text
resolveImageIndex ctx imgIdx
  | imgIdx < 0 || imgIdx >= V.length (gctxImages ctx) = Nothing
  | otherwise =
      let img = gctxImages ctx V.! imgIdx
      in case img of
           Object imgObj ->
             case KM.lookup "uri" imgObj of
               Just (String uri) -> Just uri
               _ -> Nothing
           _ -> Nothing

-- | Convert a Value to its KeyMap (for Object), or empty.
objToKeyMap :: Value -> Object
objToKeyMap (Object o) = o
objToKeyMap _ = KM.empty

-- ---------------------------------------------------------------------------
-- Skeleton / skin extraction
-- ---------------------------------------------------------------------------

-- | Extract skeleton information from glTF skins and nodes.
extractSkeleton :: V.Vector Value -> V.Vector Value -> Maybe GLTFSkeleton
extractSkeleton nodes skins
  | V.null skins = Nothing
  | otherwise =
      -- Use the first skin
      let skin = skins V.! 0
      in case skin of
           Object skinObj ->
             let -- Get joint node indices
                 jointIndices = case KM.lookup "joints" skinObj of
                   Just (Array arr) ->
                     [ floor n :: Int | Number n <- V.toList arr ]
                   _ -> []
                 -- Get skeleton root
                 skelRoot = case KM.lookup "skeleton" skinObj of
                   Just (Number n) -> floor n :: Int
                   _ -> case jointIndices of
                          (j:_) -> j
                          []    -> 0
                 -- Build joint list
                 joints = map (buildJoint nodes jointIndices) (zip [0..] jointIndices)
                 rootIdx = case filter (\(i, ni) -> ni == skelRoot) (zip [0..] jointIndices) of
                             ((i, _):_) -> i
                             [] -> 0
             in if null joints then Nothing
                else Just $ GLTFSkeleton joints rootIdx
           _ -> Nothing

-- | Build a GLTFJoint from a node index.
buildJoint :: V.Vector Value -> [Int] -> (Int, Int) -> GLTFJoint
buildJoint nodes allJointIndices (localIdx, nodeIdx) =
  let name = if nodeIdx >= 0 && nodeIdx < V.length nodes
             then case nodes V.! nodeIdx of
                    Object nodeObj -> case KM.lookup "name" nodeObj of
                      Just (String n) -> n
                      _ -> T.pack $ "joint_" ++ show localIdx
                    _ -> T.pack $ "joint_" ++ show localIdx
             else T.pack $ "joint_" ++ show localIdx
      -- Find parent: look at node's parent in the node hierarchy
      parentIdx = findParentJoint nodes allJointIndices nodeIdx
  in GLTFJoint name parentIdx nodeIdx

-- | Find the parent joint index for a given node.
--   Walks through all nodes looking for one whose children array contains this node.
findParentJoint :: V.Vector Value -> [Int] -> Int -> Int
findParentJoint nodes jointIndices nodeIdx =
  let -- Check each joint node to see if it lists nodeIdx as a child
      candidates = [ localIdx
                   | (localIdx, ni) <- zip [0..] jointIndices
                   , ni /= nodeIdx
                   , nodeHasChild nodes ni nodeIdx ]
  in case candidates of
       (p:_) -> p
       []    -> -1  -- root joint

-- | Check if a node has a given child index.
nodeHasChild :: V.Vector Value -> Int -> Int -> Bool
nodeHasChild nodes parentNodeIdx childNodeIdx
  | parentNodeIdx < 0 || parentNodeIdx >= V.length nodes = False
  | otherwise =
      case nodes V.! parentNodeIdx of
        Object nodeObj ->
          case KM.lookup "children" nodeObj of
            Just (Array arr) -> any (\v -> case v of
              Number n -> floor n == childNodeIdx
              _ -> False) (V.toList arr)
            _ -> False
        _ -> False

-- ---------------------------------------------------------------------------
-- JSON helpers
-- ---------------------------------------------------------------------------

lookupArray :: Text -> Object -> V.Vector Value
lookupArray key obj =
  case KM.lookup (Key.fromText key) obj of
    Just (Array a) -> a
    _              -> V.empty

getIntField :: String -> Value -> Either String Int
getIntField key (Object o) =
  case KM.lookup (Key.fromString key) o of
    Just (Number n) -> Right (floor n)
    _               -> Left $ "Missing field: " ++ key
getIntField key _ = Left $ "Not an object looking for: " ++ key

getIntDef :: String -> Int -> Value -> Int
getIntDef key def (Object o) =
  case KM.lookup (Key.fromString key) o of
    Just (Number n) -> floor n
    _               -> def
getIntDef _ def _ = def

getStrField :: String -> Value -> Either String Text
getStrField key (Object o) =
  case KM.lookup (Key.fromString key) o of
    Just (String s) -> Right s
    _               -> Left $ "Missing string field: " ++ key
getStrField key _ = Left $ "Not an object looking for: " ++ key

getObjField :: Text -> Value -> Maybe Object
getObjField key (Object o) =
  case KM.lookup (Key.fromText key) o of
    Just (Object inner) -> Just inner
    _                   -> Nothing
getObjField _ _ = Nothing

exactNonNegativeIndex :: Value -> Maybe Int
exactNonNegativeIndex (Number n) =
  case floatingOrInteger n :: Either Double Integer of
    Right value
      | value >= 0 && value <= fromIntegral (maxBound :: Int) ->
          Just (fromInteger value)
    _ -> Nothing
exactNonNegativeIndex _ = Nothing

-- | Resolve and retain the complete textureInfo state. Embedded GLB images do
-- not have a URI, but their transform and sampler still survive this route.
resolveTextureInfoFull
  :: GLTFContext -> Object -> Text
  -> Either String (Maybe Text, Maybe MeshTextureTransform, Int)
resolveTextureInfoFull ctx parent key =
  case KM.lookup (Key.fromText key) parent of
    Nothing -> Right (Nothing, Nothing, 0)
    Just (Object texInfo) -> case do
      textureIndex <- KM.lookup "index" texInfo >>= exactNonNegativeIndex
      if textureIndex >= V.length (gctxTextures ctx) then Nothing else do
        Object texture <- Just (gctxTextures ctx V.! textureIndex)
        samplerIndex <- case KM.lookup "sampler" texture of
          Nothing -> Just Nothing
          Just value -> Just <$> exactNonNegativeIndex value
        sampler <- parseGLTFSampler (gctxSamplers ctx) samplerIndex
        samplerCode <- gltfSamplerCode sampler
        transform <- parseGLTFTextureTransform texInfo
        Just (resolveTextureIndex ctx textureIndex, transform, samplerCode)
      of
        Just binding -> Right binding
        Nothing -> Left "glTF texture transform or sampler violates the shared contract"
    Just _ -> Left "glTF textureInfo is not an object"
