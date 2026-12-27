{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}
-- | Pure Haskell OBJ mesh loader.
--
--   Enhanced features:
--     - Multi-material support via usemtl + MTL file parsing
--     - Smoothing groups (s N / s off)
--     - Proper per-material submesh splitting
--     - MTL file loading for diffuse color, texture paths, PBR properties
--     - Negative index support (relative to current vertex list end)
module Viewer.Mesh.OBJLoader
  ( -- * Loading
    loadOBJ
  , parseOBJ
    -- * MTL support
  , loadMTL
  , parseMTL
  , OBJMaterialLib(..)
  , OBJMat(..)
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.ByteString as BS
import qualified Data.Text.Encoding as TE
import Data.Word (Word32)
import Data.List (foldl')
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import qualified Data.Map.Strict as Map
import Linear (V2(..), V3(..), V4(..))
import System.FilePath (takeDirectory, (</>))
import Control.Exception (try, SomeException)

import Viewer.Mesh.SiblingFile (siblingName)
import Viewer.Mesh.Types

-- ---------------------------------------------------------------------------
-- MTL material types
-- ---------------------------------------------------------------------------

-- | A parsed MTL material library.
data OBJMaterialLib = OBJMaterialLib
  { mtlMaterials :: !(Map.Map Text OBJMat)
  } deriving (Show)

-- | A single OBJ/MTL material.
data OBJMat = OBJMat
  { omName          :: !Text
  , omDiffuseColor  :: !(V4 Float)        -- ^ Kd + d (alpha)
  , omDiffuseTexture :: !(Maybe Text)     -- ^ map_Kd path
  , omNormalTexture  :: !(Maybe Text)     -- ^ bump / map_bump / norm path
  , omSpecularExp   :: !Float             -- ^ Ns
  , omMetallic      :: !Float             -- ^ Pm (PBR extension)
  , omRoughness     :: !Float             -- ^ Pr (PBR extension)
  } deriving (Show)

-- | Default OBJ material.
defaultOBJMat :: Text -> OBJMat
defaultOBJMat name = OBJMat
  { omName          = name
  , omDiffuseColor  = V4 0.8 0.8 0.8 1.0
  , omDiffuseTexture = Nothing
  , omNormalTexture  = Nothing
  , omSpecularExp   = 10.0
  , omMetallic      = 0.0
  , omRoughness     = 1.0
  }

-- ---------------------------------------------------------------------------
-- Public API
-- ---------------------------------------------------------------------------

-- | Load an OBJ file from disk, including MTL if referenced.
{-# INLINE loadOBJ #-}
loadOBJ :: FilePath -> IO (Either String MeshModel)
loadOBJ path = do
  bs <- BS.readFile path
  let txt = TE.decodeUtf8 bs
      dir = takeDirectory path
  -- Parse the OBJ to find mtllib references
  let lns = T.lines txt
      mtlFiles = [ T.unwords rest | ("mtllib":rest) <- map T.words lns ]
  -- Load MTL files; a model may only name files that lie beside it
  case mapM siblingName mtlFiles of
    Left why    -> return (Left why)
    Right names -> do
      mtlLib <- loadMTLFiles dir names
      return $ parseOBJWithMaterials (T.pack path) txt mtlLib

-- | Parse OBJ text into a MeshModel (without MTL materials).
{-# INLINE parseOBJ #-}
parseOBJ :: Text -> Text -> Either String MeshModel
parseOBJ name txt = parseOBJWithMaterials name txt emptyMtlLib

-- | Parse OBJ text with materials from an MTL library.
parseOBJWithMaterials :: Text -> Text -> OBJMaterialLib -> Either String MeshModel
parseOBJWithMaterials name txt mtlLib =
  let lns = T.lines txt
      st  = foldl' parseLine (emptyState mtlLib) lns
  in Right (buildModel name st)

-- ---------------------------------------------------------------------------
-- MTL loading
-- ---------------------------------------------------------------------------

-- | Load an MTL file from disk.
{-# INLINE loadMTL #-}
loadMTL :: FilePath -> IO OBJMaterialLib
loadMTL path = do
  result <- try (BS.readFile path) :: IO (Either SomeException BS.ByteString)
  case result of
    Left _ -> return emptyMtlLib
    Right bs -> return $ parseMTL (TE.decodeUtf8 bs)

-- | Parse MTL text into a material library.
{-# INLINE parseMTL #-}
parseMTL :: Text -> OBJMaterialLib
parseMTL txt =
  let lns = T.lines txt
      (mats, curMat) = foldl' parseMTLLine (Map.empty, Nothing) lns
      finalMats = case curMat of
        Nothing -> mats
        Just m  -> Map.insert (omName m) m mats
  in OBJMaterialLib finalMats

-- | Load multiple MTL files and merge them.
loadMTLFiles :: FilePath -> [FilePath] -> IO OBJMaterialLib
loadMTLFiles _ [] = return emptyMtlLib
loadMTLFiles dir paths = do
  libs <- mapM (\p -> loadMTL (dir </> p)) paths
  return $ foldl' mergeMtlLibs emptyMtlLib libs

-- | Empty material library.
emptyMtlLib :: OBJMaterialLib
emptyMtlLib = OBJMaterialLib Map.empty

-- | Merge two material libraries.
mergeMtlLibs :: OBJMaterialLib -> OBJMaterialLib -> OBJMaterialLib
mergeMtlLibs a b = OBJMaterialLib (Map.union (mtlMaterials a) (mtlMaterials b))

-- | Parse one line of MTL.
parseMTLLine :: (Map.Map Text OBJMat, Maybe OBJMat) -> Text -> (Map.Map Text OBJMat, Maybe OBJMat)
parseMTLLine (mats, curMat) line =
  let stripped = T.strip line
  in if T.null stripped || T.head stripped == '#'
     then (mats, curMat)
     else case T.words stripped of
       ("newmtl":rest) ->
         let name = T.unwords rest
             mats' = case curMat of
                       Nothing -> mats
                       Just m  -> Map.insert (omName m) m mats
         in (mats', Just (defaultOBJMat name))
       ("Kd":rest) -> case curMat of
         Just m  -> let V3 r g b = parseV3 rest
                        V4 _ _ _ a = omDiffuseColor m
                    in (mats, Just m { omDiffuseColor = V4 r g b a })
         Nothing -> (mats, curMat)
       ("d":rest) -> case curMat of
         Just m  -> let a = readF (head rest)
                        V4 r g b _ = omDiffuseColor m
                    in (mats, Just m { omDiffuseColor = V4 r g b a })
         Nothing -> (mats, curMat)
       ("Tr":rest) -> case curMat of
         Just m  -> let tr = readF (head rest)
                        V4 r g b _ = omDiffuseColor m
                    in (mats, Just m { omDiffuseColor = V4 r g b (1.0 - tr) })
         Nothing -> (mats, curMat)
       ("Ns":rest) -> case curMat of
         Just m  -> (mats, Just m { omSpecularExp = readF (head rest) })
         Nothing -> (mats, curMat)
       ("Pm":rest) -> case curMat of
         Just m  -> (mats, Just m { omMetallic = readF (head rest) })
         Nothing -> (mats, curMat)
       ("Pr":rest) -> case curMat of
         Just m  -> (mats, Just m { omRoughness = readF (head rest) })
         Nothing -> (mats, curMat)
       ("map_Kd":rest) -> case curMat of
         Just m  -> (mats, Just m { omDiffuseTexture = Just (T.unwords rest) })
         Nothing -> (mats, curMat)
       ("bump":rest) -> case curMat of
         Just m  -> (mats, Just m { omNormalTexture = Just (T.unwords rest) })
         Nothing -> (mats, curMat)
       ("map_bump":rest) -> case curMat of
         Just m  -> (mats, Just m { omNormalTexture = Just (T.unwords rest) })
         Nothing -> (mats, curMat)
       ("norm":rest) -> case curMat of
         Just m  -> (mats, Just m { omNormalTexture = Just (T.unwords rest) })
         Nothing -> (mats, curMat)
       _ -> (mats, curMat)

-- ---------------------------------------------------------------------------
-- OBJ parsing state
-- ---------------------------------------------------------------------------

-- | OBJ vertex index triple: position/texcoord/normal (1-based, 0 = absent).
data OBJVert = OBJVert !Int !Int !Int
  deriving (Eq, Ord, Show)

data OBJGroup = OBJGroup
  { ogName     :: !Text
  , ogMaterial :: !Text
  , ogFaces    :: ![[OBJVert]]         -- ^ Faces (reverse order)
  , ogSmooth   :: !Int                 -- ^ Smoothing group (0 = flat)
  }

data OBJState = OBJState
  { objPositions  :: ![V3 Float]       -- ^ Reverse order
  , objNormals    :: ![V3 Float]       -- ^ Reverse order
  , objTexCoords  :: ![V2 Float]       -- ^ Reverse order
  , objGroups     :: ![OBJGroup]       -- ^ Completed groups (reverse order)
  , objCurGroup   :: !OBJGroup         -- ^ Current group
  , objCurSmooth  :: !Int              -- ^ Current smoothing group
  , objMtlLib     :: !OBJMaterialLib   -- ^ Loaded materials
  }

emptyState :: OBJMaterialLib -> OBJState
emptyState mtlLib = OBJState [] [] [] [] (OBJGroup "default" "" [] 0) 0 mtlLib

-- | Parse one line of OBJ.
parseLine :: OBJState -> Text -> OBJState
parseLine st line =
  let stripped = T.strip line
  in if T.null stripped || T.head stripped == '#'
     then st
     else case T.words stripped of
       ("v":rest)      -> st { objPositions = parseV3 rest : objPositions st }
       ("vn":rest)     -> st { objNormals = parseV3 rest : objNormals st }
       ("vt":rest)     -> st { objTexCoords = parseV2 rest : objTexCoords st }
       ("f":rest)      ->
         let verts = map parseVert rest
             g = objCurGroup st
         in st { objCurGroup = g { ogFaces = verts : ogFaces g } }
       ("g":rest)      -> flushGroup st (T.unwords rest)
       ("o":rest)      -> flushGroup st (T.unwords rest)
       ("usemtl":rest) ->
         -- When material changes, flush current group to start a new submesh
         let matName = T.unwords rest
             cur = objCurGroup st
         in if null (ogFaces cur)
            then st { objCurGroup = cur { ogMaterial = matName } }
            else st { objGroups = cur : objGroups st
                    , objCurGroup = OBJGroup (ogName cur) matName []
                                             (objCurSmooth st) }
       ("s":rest)      ->
         let smooth = case rest of
                        ("off":_) -> 0
                        ("0":_)   -> 0
                        (n:_)     -> readI n
                        _         -> 0
         in st { objCurSmooth = smooth
               , objCurGroup = (objCurGroup st) { ogSmooth = smooth } }
       ("mtllib":_)    -> st  -- Already handled during load phase
       _ -> st

flushGroup :: OBJState -> Text -> OBJState
flushGroup st newName =
  let cur = objCurGroup st
  in if null (ogFaces cur)
     then st { objCurGroup = OBJGroup newName "" [] (objCurSmooth st) }
     else st { objGroups = cur : objGroups st
             , objCurGroup = OBJGroup newName "" [] (objCurSmooth st) }

-- | Parse "v/vt/vn" vertex reference.
parseVert :: Text -> OBJVert
parseVert t =
  case T.splitOn "/" t of
    [v]         -> OBJVert (readI v) 0 0
    [v, vt]     -> OBJVert (readI v) (readI0 vt) 0
    [v, vt, vn] -> OBJVert (readI v) (readI0 vt) (readI0 vn)
    _           -> OBJVert 0 0 0

readI :: Text -> Int
readI t = case reads (T.unpack t) of { [(n, _)] -> n; _ -> 0 }

readI0 :: Text -> Int
readI0 t | T.null t = 0 | otherwise = readI t

readF :: Text -> Float
readF t = case reads (T.unpack t) of { [(f, _)] -> f; _ -> 0 }

parseV3 :: [Text] -> V3 Float
parseV3 (x:y:z:_) = V3 (readF x) (readF y) (readF z)
parseV3 _         = V3 0 0 0

parseV2 :: [Text] -> V2 Float
parseV2 (u:v:_) = V2 (readF u) (readF v)
parseV2 (u:_)   = V2 (readF u) 0
parseV2 _       = V2 0 0

-- ---------------------------------------------------------------------------
-- Model building
-- ---------------------------------------------------------------------------

-- | Build final MeshModel from parsed state.
buildModel :: Text -> OBJState -> MeshModel
buildModel name st =
  let -- Flush final group
      allGroups = case ogFaces (objCurGroup st) of
                    [] -> reverse (objGroups st)
                    _  -> reverse (objCurGroup st : objGroups st)
      -- Convert lists to vectors for O(1) indexing
      posV = V.fromList (reverse (objPositions st))
      nrmV = V.fromList (reverse (objNormals st))
      texV = V.fromList (reverse (objTexCoords st))
      mtlLib = objMtlLib st
      submeshes = map (buildSubmesh posV nrmV texV mtlLib) allGroups
  in MeshModel name submeshes

-- | Build a MeshSubmesh from an OBJ group with fan triangulation.
--   Now includes material lookup from MTL library.
buildSubmesh :: V.Vector (V3 Float) -> V.Vector (V3 Float) -> V.Vector (V2 Float)
             -> OBJMaterialLib -> OBJGroup -> MeshSubmesh
buildSubmesh posV nrmV texV mtlLib group =
  let faces = reverse (ogFaces group)
      -- Process all faces, building vertex dedup map + index list
      (_, vertListRev, idxListRev) =
        foldl' (processFace posV nrmV texV) (Map.empty, [], []) faces
      verts = reverse vertListRev
      -- Build flat arrays from (pos, nrm, tex) triples
      posArr = VU.fromList $ concatMap (\(V3 x y z, _, _) -> [x, y, z]) verts
      nrmArr = if V.null nrmV
               then VU.empty
               else VU.fromList $ concatMap (\(_, V3 x y z, _) -> [x, y, z]) verts
      texArr = if V.null texV
               then VU.empty
               else VU.fromList $ concatMap (\(_, _, V2 u v) -> [u, v]) verts
      idxArr = VU.fromList $ reverse idxListRev
      -- Resolve material from MTL library
      mat = resolveMaterial mtlLib (ogMaterial group)
  in MeshSubmesh (TriMesh posArr nrmArr texArr idxArr) mat

-- | Resolve a material name to a MeshMaterial using the MTL library.
resolveMaterial :: OBJMaterialLib -> Text -> MeshMaterial
resolveMaterial mtlLib matName
  | T.null matName = defaultMaterial
  | otherwise =
      case Map.lookup matName (mtlMaterials mtlLib) of
        Nothing -> defaultMaterial
        Just om -> objMatToMeshMat om

-- | Convert OBJMat to MeshMaterial.
objMatToMeshMat :: OBJMat -> MeshMaterial
objMatToMeshMat om = MeshMaterial
  { mmDiffuseColor    = omDiffuseColor om
  , mmDiffuseTexture  = omDiffuseTexture om
  , mmNormalTexture   = omNormalTexture om
  , mmMetallicRoughnessTexture = Nothing
  , mmOcclusionTexture = Nothing
  , mmEmissiveTexture = Nothing
  , mmClearcoatTex = Nothing
  , mmClearcoatRoughnessTex = Nothing
  , mmClearcoatNormalTex = Nothing
  , mmTransmissionTex = Nothing
  , mmThicknessTex = Nothing
  , mmBaseColorTransform = Nothing
  , mmNormalTransform = Nothing
  , mmMetallicRoughnessTransform = Nothing
  , mmOcclusionTransform = Nothing
  , mmEmissiveTransform = Nothing
  , mmClearcoatXform = Nothing
  , mmClearcoatRoughnessXform = Nothing
  , mmClearcoatNormalXform = Nothing
  , mmTransmissionXform = Nothing
  , mmThicknessXform = Nothing
  , mmBaseColorSamplerCode = 0
  , mmNormalSamplerCode = 0
  , mmMetallicRoughnessSamplerCode = 0
  , mmOcclusionSamplerCode = 0
  , mmEmissiveSamplerCode = 0
  , mmClearcoatSamplerCode = 0
  , mmClearcoatRoughnessSamplerCode = 0
  , mmClearcoatNormalSamplerCode = 0
  , mmTransmissionSamplerCode = 0
  , mmThicknessSamplerCode = 0
  , mmMetallicFactor  = omMetallic om
  , mmRoughnessFactor = omRoughness om
  , mmAlphaMode       = 0
  , mmAlphaCutoff     = 0.5
  , mmDoubleSided     = False
  , mmUnlit           = False
  , mmClearcoat       = False
  , mmClearcoatFactor = 0
  , mmClearcoatRoughnessFactor = 0
  , mmClearcoatNormalScale = 1
  , mmTransmission = False
  , mmTransmissionFactor = 0
  , mmVolume = False
  , mmThicknessFactor = 0
  , mmAttenuationDistance = 1/0
  , mmAttenuationR = 1
  , mmAttenuationG = 1
  , mmAttenuationB = 1
  , mmIor = 1.5
  }

type VertKey = (Int, Int, Int)
type BuildSt = (Map.Map VertKey Word32, [(V3 Float, V3 Float, V2 Float)], [Word32])

processFace :: V.Vector (V3 Float) -> V.Vector (V3 Float) -> V.Vector (V2 Float)
            -> BuildSt -> [OBJVert] -> BuildSt
processFace posV nrmV texV st0 face =
  let -- Resolve each OBJ vertex to an index
      (st1, faceIdxs) = mapAccum (resolveVert posV nrmV texV) st0 face
  in -- Fan triangulation: (v0, v1, v2), (v0, v2, v3), ...
     foldl' (\(m, vs, is) i ->
       (m, vs, (faceIdxs !! (i+1)) : (faceIdxs !! i) : (faceIdxs !! 0) : is))
            st1
            [1 .. length faceIdxs - 2]

-- | Map with accumulator.
mapAccum :: (a -> b -> (a, c)) -> a -> [b] -> (a, [c])
mapAccum _ acc [] = (acc, [])
mapAccum f acc (x:xs) =
  let (acc', y)   = f acc x
      (acc'', ys) = mapAccum f acc' xs
  in (acc'', y : ys)

-- | Resolve an OBJ vertex triple to a deduplicated index.
resolveVert :: V.Vector (V3 Float) -> V.Vector (V3 Float) -> V.Vector (V2 Float)
            -> BuildSt -> OBJVert -> (BuildSt, Word32)
resolveVert posV nrmV texV (vMap, vList, iList) (OBJVert pi ti ni) =
  let key = (pi, ti, ni)
  in case Map.lookup key vMap of
       Just idx -> ((vMap, vList, iList), idx)
       Nothing  ->
         let idx = fromIntegral (Map.size vMap) :: Word32
             pos = lookupV3 posV pi
             nrm = lookupV3 nrmV ni
             tex = lookupV2 texV ti
         in ((Map.insert key idx vMap, (pos, nrm, tex) : vList, iList), idx)

-- | Look up 1-based OBJ index in a vector. Handles negative (relative) indices.
lookupV3 :: V.Vector (V3 Float) -> Int -> V3 Float
lookupV3 _   0 = V3 0 0 0
lookupV3 arr i
  | i > 0 && i <= V.length arr     = arr V.! (i - 1)
  | i < 0 && abs i <= V.length arr = arr V.! (V.length arr + i)
  | otherwise                      = V3 0 0 0

lookupV2 :: V.Vector (V2 Float) -> Int -> V2 Float
lookupV2 _   0 = V2 0 0
lookupV2 arr i
  | i > 0 && i <= V.length arr     = arr V.! (i - 1)
  | i < 0 && abs i <= V.length arr = arr V.! (V.length arr + i)
  | otherwise                      = V2 0 0
