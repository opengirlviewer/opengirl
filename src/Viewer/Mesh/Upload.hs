{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}
-- | Mesh upload request construction.
--   Builds the LLSD payload that gets POSTed to the mesh upload capability.
module Viewer.Mesh.Upload
  ( buildUploadPayload
  , buildMeshAssetData
  , uploadMesh
  , uploadMeshIf
  , loadMeshFileIf
  , meshUploadEnabled
  , meshUploadOffText
  , UploadRequest(..)
  , UploadLOD(..)
  ) where

import Data.List (isSuffixOf)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word16)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import Linear (V3(..))
import Codec.Compression.Zlib (compress)
import Control.Exception (try, SomeException)
import qualified Viewer.ReplayHttpClient as HC
import Viewer.HttpErrorText (showHttpError)
import qualified Network.HTTP.Client.TLS as TLS
import qualified Network.HTTP.Types as HT

import LLCommon.LLSD
import LLCommon.LLSDSerialize (serializeBinary, serializeXML, deserialize)
import Viewer.Mesh.ColladaLoader (loadCollada)
import Viewer.Mesh.GLTFLoader (loadGLB, loadGLTF)
import Viewer.Mesh.OBJLoader (loadOBJ)
import Viewer.Mesh.Types
import Viewer.Mesh.HullSerialize (hullsToLLSD, quantizePosition)

-- | Upload request for a single mesh asset.
data UploadRequest = UploadRequest
  { urName        :: !Text
  , urDescription :: !Text
  , urLODs        :: !MeshLODSet
  , urPhysics     :: !(Maybe PhysicsShape)
  } deriving (Show)

-- | Per-LOD upload data.
data UploadLOD = UploadLOD
  { ulSubmeshes :: ![TriMesh]
  } deriving (Show)

-- | Build the complete LLSD mesh upload payload.
--   The payload is a binary LLSD map containing:
--     - mesh_header: offsets/sizes for each LOD block
--     - LOD blocks: zlib-compressed LLSD arrays of submesh data
--     - physics block: hull serialization
buildUploadPayload :: UploadRequest -> LLSD
buildUploadPayload req =
  let lods = urLODs req
      -- Encode each LOD level
      highBlock   = encodeLODSubmeshes (mmSubmeshes (mlsHigh lods))
      medBlock    = fmap (encodeLODSubmeshes . mmSubmeshes) (mlsMedium lods)
      lowBlock    = fmap (encodeLODSubmeshes . mmSubmeshes) (mlsLow lods)
      lowestBlock = fmap (encodeLODSubmeshes . mmSubmeshes) (mlsLowest lods)
      physBlock   = fmap hullsToLLSD (urPhysics req)

      -- Build header map
      header = LLSDMap $ Map.fromList $ concat
        [ [("high_lod",    LLSDMap $ lodHeaderMap highBlock)]
        , maybe [] (\b -> [("medium_lod", LLSDMap $ lodHeaderMap b)]) medBlock
        , maybe [] (\b -> [("low_lod",    LLSDMap $ lodHeaderMap b)]) lowBlock
        , maybe [] (\b -> [("lowest_lod", LLSDMap $ lodHeaderMap b)]) lowestBlock
        , maybe [] (\p -> [("physics_convex", p)]) physBlock
        , [("name",        LLSDString (T.unpack (urName req)))]
        , [("description", LLSDString (T.unpack (urDescription req)))]
        ]
  in header

-- | Create LOD header entry with offset and size.
lodHeaderMap :: BS.ByteString -> Map.Map String LLSD
lodHeaderMap block = Map.fromList
  [ ("offset", LLSDInteger 0)   -- Offsets computed at final assembly
  , ("size",   LLSDInteger (fromIntegral $ BS.length block))
  ]

-- | Encode LOD submeshes as a zlib-compressed LLSD binary blob.
encodeLODSubmeshes :: [MeshSubmesh] -> BS.ByteString
encodeLODSubmeshes submeshes =
  let -- Each submesh becomes an LLSD map with quantized vertex data
      submeshMaps = map encodeSubmesh submeshes
      llsd = LLSDArray (V.fromList submeshMaps)
      serialized = serializeBinary llsd
      compressed = BL.toStrict (compress (BL.fromStrict serialized))
  in compressed

-- | Encode a single submesh as an LLSD map with quantized vertex data.
encodeSubmesh :: MeshSubmesh -> LLSD
encodeSubmesh sub =
  let tm = mssMesh sub
      pos = tmPositions tm
      nrm = tmNormals tm
      tex = tmTexCoords tm
      idx = tmIndices tm
      nVerts = meshVertexCount tm

      -- Compute position domain (bounding box)
      positions = [ V3 (pos VU.! (i*3)) (pos VU.! (i*3+1)) (pos VU.! (i*3+2))
                  | i <- [0 .. nVerts - 1] ]
      bbox = case bboxFromPoints positions of
               Just bb -> bb
               Nothing -> BBox (V3 0 0 0) (V3 1 1 1)
      bMin = bbMin bbox
      bMax = bbMax bbox

      -- Quantize positions to U16[3]
      posBytes = BL.toStrict $ BB.toLazyByteString $ mconcat
        [ let (qx, qy, qz) = quantizePosition bMin bMax p
          in BB.word16LE qx <> BB.word16LE qy <> BB.word16LE qz
        | p <- positions ]

      -- Quantize normals to U16[3] (domain [-1, 1])
      nrmBytes = if VU.null nrm then BS.empty
                 else BL.toStrict $ BB.toLazyByteString $ mconcat
                   [ let nx = nrm VU.! (i*3)
                         ny = nrm VU.! (i*3+1)
                         nz = nrm VU.! (i*3+2)
                         -- R2-28: clamp each component to [-1,1] before scaling
                         -- (mirrors the texcoord clamp below). An un-normalized
                         -- (e.g. 2.0) or NaN/Inf normal from an imported mesh
                         -- otherwise silently wraps the Word16 quantization,
                         -- corrupting the uploaded asset. (NaN -> -1 -> 0; the
                         -- clamp keeps (clamped+1)*32767.5 in [0,65535].)
                         qx = round $ (max (-1) (min 1 nx) + 1) * 32767.5 :: Word16
                         qy = round $ (max (-1) (min 1 ny) + 1) * 32767.5 :: Word16
                         qz = round $ (max (-1) (min 1 nz) + 1) * 32767.5 :: Word16
                     in BB.word16LE qx <> BB.word16LE qy <> BB.word16LE qz
                   | i <- [0 .. nVerts - 1] ]

      -- Quantize texcoords to U16[2]
      texBytes = if VU.null tex then BS.empty
                 else BL.toStrict $ BB.toLazyByteString $ mconcat
                   [ let u = tex VU.! (i*2)
                         v = tex VU.! (i*2+1)
                         qu = round $ max 0 (min 1 u) * 65535 :: Word16
                         qv = round $ max 0 (min 1 v) * 65535 :: Word16
                     in BB.word16LE qu <> BB.word16LE qv
                   | i <- [0 .. nVerts - 1] ]

      -- Triangle indices as U16
      idxBytes = BL.toStrict $ BB.toLazyByteString $ mconcat
        [ BB.word16LE (fromIntegral (idx VU.! i) :: Word16)
        | i <- [0 .. VU.length idx - 1] ]

      -- Position domain
      V3 mnx mny mnz = bMin
      V3 mxx mxy mxz = bMax

  in LLSDMap $ Map.fromList $ concat
       [ [("Position",       LLSDBinary posBytes)]
       , [("TriangleList",   LLSDBinary idxBytes)]
       , [("PositionDomain", LLSDMap $ Map.fromList
             [ ("Min", LLSDArray $ V.fromList [LLSDReal (realToFrac mnx), LLSDReal (realToFrac mny), LLSDReal (realToFrac mnz)])
             , ("Max", LLSDArray $ V.fromList [LLSDReal (realToFrac mxx), LLSDReal (realToFrac mxy), LLSDReal (realToFrac mxz)])
             ])]
       , if BS.null nrmBytes then []
         else [("Normal", LLSDBinary nrmBytes)]
       , if BS.null texBytes then []
         else [ ("TexCoord0", LLSDBinary texBytes)
              , ("TexCoord0Domain", LLSDMap $ Map.fromList
                  [ ("Min", LLSDArray $ V.fromList [LLSDReal 0, LLSDReal 0])
                  , ("Max", LLSDArray $ V.fromList [LLSDReal 1, LLSDReal 1])
                  ])
              ]
       ]

-- | Build the complete mesh asset binary data.
-- SL mesh asset format:
--   1. LLSD binary header map (LOD offsets + sizes, physics)
--   2. Concatenated zlib-compressed LOD blocks
buildMeshAssetData :: UploadRequest -> BS.ByteString
buildMeshAssetData req =
  let lods = urLODs req
      -- Encode each LOD level as compressed LLSD binary
      highBlock   = encodeLODSubmeshes (mmSubmeshes (mlsHigh lods))
      medBlock    = maybe BS.empty (encodeLODSubmeshes . mmSubmeshes) (mlsMedium lods)
      lowBlock    = maybe BS.empty (encodeLODSubmeshes . mmSubmeshes) (mlsLow lods)
      lowestBlock = maybe BS.empty (encodeLODSubmeshes . mmSubmeshes) (mlsLowest lods)

      -- Physics convex hull data (serialized as LLSD binary, compressed)
      physBlock = case urPhysics req of
        Nothing -> BS.empty
        Just ps -> let physLLSD = hullsToLLSD ps
                       physSerialized = serializeBinary physLLSD
                   in BL.toStrict (compress (BL.fromStrict physSerialized))

      -- Compute offsets: header is at start, then blocks follow sequentially
      -- We need to serialize header first to know its size, so we use a two-pass approach
      allBlocks = [(highBlock, "high_lod"), (medBlock, "medium_lod"),
                   (lowBlock, "low_lod"), (lowestBlock, "lowest_lod"),
                   (physBlock, "physics_convex")]
      nonEmpty = filter (\(b, _) -> not (BS.null b)) allBlocks

      -- Placeholder header to measure size (offsets all 0)
      placeholderHeader = LLSDMap $ Map.fromList
        [ (name, LLSDMap $ Map.fromList
            [ ("offset", LLSDInteger 0)
            , ("size", LLSDInteger (fromIntegral (BS.length block)))
            ])
        | (block, name) <- nonEmpty ]
      headerBytes = serializeBinary placeholderHeader
      headerSize = BS.length headerBytes

      -- Now compute real offsets (relative to end of header)
      computeOffsets [] _ = []
      computeOffsets ((block, name):rest) off =
        (name, off, BS.length block) : computeOffsets rest (off + BS.length block)
      offsets = computeOffsets nonEmpty 0

      -- Build final header with correct offsets
      finalHeader = LLSDMap $ Map.fromList
        [ (name, LLSDMap $ Map.fromList
            [ ("offset", LLSDInteger (fromIntegral off))
            , ("size", LLSDInteger (fromIntegral sz))
            ])
        | (name, off, sz) <- offsets ]
      finalHeaderBytes = serializeBinary finalHeader

      -- If header size changed (unlikely but possible), adjust offsets
      -- For safety, we pad or recalculate — but typically binary LLSD maps
      -- of same key structure serialize to same length
      bodyBlocks = BS.concat (map fst nonEmpty)

  in BS.append finalHeaderBytes bodyBlocks

-- | The mesh upload window is switched off (2026-12-21): it shows no price and no rights notice before it sends, and
-- what it sends is not the request the server expects. The new uploader (lane-UPLOAD) replaces the window and this
-- switch. While it is off the window only says so, its button ids do nothing, no model file is read for it and no
-- upload is sent, whatever brought the click here (menu, saved layout, an old window). app/MeshUploadOffSelftest.hs.
meshUploadEnabled :: Bool
meshUploadEnabled = False

-- | What the user (or the log) is told while it is off.
meshUploadOffText :: String
meshUploadOffText = "Mesh upload is coming soon"

-- | Upload a mesh to Second Life via the NewFileAgentInventory capability.
-- Two-step process:
--   1. POST metadata to cap URL → get uploader URL
--   2. POST mesh binary data to uploader URL → get asset info
-- Returns either an error message or (assetUUID, inventoryItemUUID) strings.
uploadMesh :: String -> UploadRequest -> IO (Either String (String, String))
uploadMesh = uploadMeshIf meshUploadEnabled

-- | The old loaders behind the same switch, by the ending of the file. The window that called them is gone (2026-12-22); the new
-- one reads with "Viewer.Upload.Glb". Here for app/MeshUploadOffSelftest.hs, as long as these loaders exist.
loadMeshFileIf :: Bool -> FilePath -> IO (Either String MeshModel)
loadMeshFileIf False _ = return (Left meshUploadOffText)
loadMeshFileIf True path
  | ".glb"  `isSuffixOf` path = loadGLB path
  | ".gltf" `isSuffixOf` path = loadGLTF path
  | ".dae"  `isSuffixOf` path = loadCollada path
  | ".obj"  `isSuffixOf` path = loadOBJ path
  | otherwise = return $ Left ("Unsupported format: " ++ path)

-- | 'uploadMesh' with the switch passed in, so the selftest can also prove its checks fail with the switch on.
uploadMeshIf :: Bool -> String -> UploadRequest -> IO (Either String (String, String))
uploadMeshIf False _ _ = return (Left meshUploadOffText)
uploadMeshIf True capUrl req = do
  -- Step 1: Request upload URL from NewFileAgentInventory
  let metadata = LLSDMap $ Map.fromList
        [ ("asset_type", LLSDString "mesh")
        , ("description", LLSDString (T.unpack (urDescription req)))
        , ("everyone_mask", LLSDInteger 0)
        , ("folder_id", LLSDString "")  -- Server picks default
        , ("group_mask", LLSDInteger 0)
        , ("inventory_type", LLSDString "object")
        , ("name", LLSDString (T.unpack (urName req)))
        , ("next_owner_mask", LLSDInteger 532480)  -- Copy+Modify+Transfer
        ]
      metaXml = serializeXML metadata
  result1 <- try $ do
    mgr <- TLS.newTlsManager
    req0 <- HC.parseRequest capUrl
    let httpReq = req0
          { HC.method = "POST"
          , HC.requestBody = HC.RequestBodyBS metaXml
          , HC.requestHeaders =
              [ ("Content-Type", "application/llsd+xml")
              , ("Accept", "application/llsd+xml")
              ]
          , HC.responseTimeout = HC.responseTimeoutMicro (30 * 1000000)
          }
    HC.httpLbs httpReq mgr
  case result1 :: Either SomeException (HC.Response BL.ByteString) of
    Left e -> return $ Left $ "HTTP error requesting upload URL: " ++ showHttpError e
    Right resp1 -> do
      let status1 = HT.statusCode (HC.responseStatus resp1)
          body1 = BL.toStrict (HC.responseBody resp1)
      if status1 < 200 || status1 >= 300
        then return $ Left $ "Server error " ++ show status1 ++ " requesting upload URL"
        else case deserialize body1 of
          Left err -> return $ Left $ "LLSD parse error: " ++ err
          Right llsd1 -> case llsd1 of
            LLSDMap m1 -> case Map.lookup "uploader" m1 of
              Just (LLSDString uploaderUrl) -> do
                -- Step 2: POST mesh binary to uploader URL
                let meshData = buildMeshAssetData req
                result2 <- try $ do
                  mgr2 <- TLS.newTlsManager
                  req2_0 <- HC.parseRequest uploaderUrl
                  let httpReq2 = req2_0
                        { HC.method = "POST"
                        , HC.requestBody = HC.RequestBodyBS meshData
                        , HC.requestHeaders =
                            [ ("Content-Type", "application/octet-stream") ]
                        , HC.responseTimeout = HC.responseTimeoutMicro (120 * 1000000)
                        }
                  HC.httpLbs httpReq2 mgr2
                case result2 :: Either SomeException (HC.Response BL.ByteString) of
                  Left e2 -> return $ Left $ "Upload HTTP error: " ++ showHttpError e2
                  Right resp2 -> do
                    let status2 = HT.statusCode (HC.responseStatus resp2)
                        body2 = BL.toStrict (HC.responseBody resp2)
                    if status2 < 200 || status2 >= 300
                      then return $ Left $ "Upload server error " ++ show status2
                      else case deserialize body2 of
                        Left err2 -> return $ Left $ "Upload response parse error: " ++ err2
                        Right llsd2 -> case llsd2 of
                          LLSDMap m2 ->
                            let assetId = case Map.lookup "new_asset" m2 of
                                  Just (LLSDString s) -> s
                                  Just (LLSDUUID u) -> show u
                                  _ -> "unknown"
                                invId = case Map.lookup "new_inventory_item" m2 of
                                  Just (LLSDString s) -> s
                                  Just (LLSDUUID u) -> show u
                                  _ -> "unknown"
                            in return $ Right (assetId, invId)
                          _ -> return $ Left "Upload response is not an LLSD map"
              _ -> return $ Left $ "No uploader URL in response"
            _ -> return $ Left "Response is not an LLSD map"
