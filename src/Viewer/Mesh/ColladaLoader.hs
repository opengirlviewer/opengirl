{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}
-- | Pure Haskell COLLADA (.dae) mesh loader.
--   Uses LLXml.XmlTree for XML parsing.
--   Handles the subset of COLLADA needed for SL mesh upload:
--   geometry (positions, normals, UVs, triangles/polylist), basic materials.
module Viewer.Mesh.ColladaLoader
  ( loadCollada
  , parseCollada
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)
import Data.List (foldl')
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Char (isSpace)
import qualified Data.Map.Strict as Map
import qualified Data.Vector.Unboxed as VU
import Linear (V2(..), V3(..))

import LLXml.XmlTree
import Viewer.Mesh.Types

-- | Load a COLLADA file from disk.
loadCollada :: FilePath -> IO (Either String MeshModel)
loadCollada path = do
  result <- parseXmlFile path
  case result of
    Left err   -> return $ Left $ "XML parse error: " ++ err
    Right root -> return $ parseCollada (T.pack path) root

-- | Parse a COLLADA XML tree into a MeshModel.
parseCollada :: Text -> XmlNode -> Either String MeshModel
parseCollada name root = do
  -- Find <library_geometries>
  let collada = if xnName root == "COLLADA" then root
                else XmlNode "COLLADA" Map.empty "" [root]
  geomLib <- maybeToEither "No <library_geometries> found" $
               xmlChildByName collada "library_geometries"
  let geomNodes = xmlChildrenByName geomLib "geometry"
  if null geomNodes
    then Left "No <geometry> elements found"
    else do
      submeshes <- concat <$> mapM parseGeometry geomNodes
      Right $ MeshModel name submeshes

-- | Parse a <geometry> element containing a <mesh>.
parseGeometry :: XmlNode -> Either String [MeshSubmesh]
parseGeometry geomNode = do
  meshNode <- maybeToEither "No <mesh> in <geometry>" $
                xmlChildByName geomNode "mesh"
  -- Collect all <source> elements (positions, normals, texcoords)
  let sources = buildSourceMap meshNode
  -- Find <vertices> element (indirection layer in COLLADA)
  let verticesMap = buildVerticesMap meshNode
  -- Parse each <triangles> or <polylist> element
  let triNodes = xmlChildrenByName meshNode "triangles"
                 ++ xmlChildrenByName meshNode "polylist"
                 ++ xmlChildrenByName meshNode "polygons"
  mapM (parsePrimGroup sources verticesMap) triNodes

-- ---------------------------------------------------------------------------
-- Source parsing
-- ---------------------------------------------------------------------------

-- | A COLLADA <source>: array of floats with a stride.
data ColladaSource = ColladaSource
  { csData   :: ![Float]
  , csStride :: !Int
  } deriving (Show)

-- | Build a map from source ID → ColladaSource.
buildSourceMap :: XmlNode -> Map.Map String ColladaSource
buildSourceMap meshNode =
  let sources = xmlChildrenByName meshNode "source"
  in foldl' addSource Map.empty sources
  where
    addSource acc srcNode =
      let srcId = fromMaybe "" $ xmlAttr srcNode "id"
          -- Look for <float_array>
          floatArr = xmlChildByName srcNode "float_array"
          floats = case floatArr of
                     Just fa -> parseFloatList (xnText fa)
                     Nothing -> []
          -- Look for <technique_common>/<accessor> for stride
          stride :: Int
          stride = case xmlChildByName srcNode "technique_common" of
                     Just tc -> case xmlChildByName tc "accessor" of
                                  Just a -> maybe 3 fromIntegral (xmlAttrS32 a "stride")
                                  Nothing  -> 3
                     Nothing -> 3
      in Map.insert srcId (ColladaSource floats stride) acc

-- | Build a map from <vertices> id to the source it references.
--   COLLADA's <vertices> element is an indirection:
--   <vertices id="X"><input semantic="POSITION" source="#Y"/></vertices>
buildVerticesMap :: XmlNode -> Map.Map String String
buildVerticesMap meshNode =
  case xmlChildByName meshNode "vertices" of
    Nothing -> Map.empty
    Just vNode ->
      let vertId = fromMaybe "" $ xmlAttr vNode "id"
          inputs = xmlChildrenByName vNode "input"
          -- Find the POSITION input's source
          posSrc = case filter (\i -> xmlAttr i "semantic" == Just "POSITION") inputs of
                     (i:_) -> stripHash $ fromMaybe "" $ xmlAttr i "source"
                     []    -> ""
      in Map.singleton vertId posSrc

-- | Parse a <triangles> or <polylist> primitive group.
parsePrimGroup :: Map.Map String ColladaSource -> Map.Map String String
               -> XmlNode -> Either String MeshSubmesh
parsePrimGroup sources vertMap primNode = do
  let inputs = xmlChildrenByName primNode "input"
      -- Resolve input semantics to sources
      inputMap = map (resolveInput sources vertMap) inputs
      -- Determine max offset (tells us stride in the <p> index array)
      maxOffset = maximum $ 0 : map (\(off, _, _, _) -> off) inputMap
      indexStride = maxOffset + 1

  -- Parse <p> element (index data)
  let pText = case xmlChildByName primNode "p" of
                Just p  -> xnText p
                Nothing -> ""
      rawIndices = parseIntList pText

  -- Handle <vcount> for polylist (tells us how many vertices per face)
  let isPolylist = xnName primNode == "polylist" || xnName primNode == "polygons"
      vcountText = case xmlChildByName primNode "vcount" of
                     Just vc -> xnText vc
                     Nothing -> ""
      vcounts = if isPolylist && not (null vcountText)
                then parseIntList vcountText
                else let nTris = length rawIndices `div` (indexStride * 3)
                     in replicate nTris 3

  -- Extract per-semantic data
  let posInfo  = lookupSemantic "POSITION" inputMap
      nrmInfo  = lookupSemantic "NORMAL" inputMap
      texInfo  = lookupSemantic "TEXCOORD" inputMap

  -- Build triangulated mesh from indices + sources
  let (positions, normals, texcoords, triIndices) =
        buildMeshFromIndices rawIndices vcounts indexStride posInfo nrmInfo texInfo

      posArr = VU.fromList $ concatMap (\(V3 x y z) -> [x, y, z]) positions
      nrmArr = if null normals then VU.empty
               else VU.fromList $ concatMap (\(V3 x y z) -> [x, y, z]) normals
      texArr = if null texcoords then VU.empty
               else VU.fromList $ concatMap (\(V2 u v) -> [u, v]) texcoords
      idxArr = VU.fromList triIndices

  Right $ MeshSubmesh (TriMesh posArr nrmArr texArr idxArr) defaultMaterial

-- | Resolved input: (offset, semantic, source data, stride).
-- R2-08: srcData is an unboxed vector (converted once in resolveInput) so the
-- per-vertex reads in readV3/V2FromSource are O(1) — list `!!` + `length`
-- made each source O(n^2) over the vertex walk.
type ResolvedInput = (Int, String, VU.Vector Float, Int)

resolveInput :: Map.Map String ColladaSource -> Map.Map String String
             -> XmlNode -> ResolvedInput
resolveInput sources vertMap inputNode =
  let semantic = fromMaybe "" $ xmlAttr inputNode "semantic"
      offset :: Int
      offset   = maybe 0 fromIntegral (xmlAttrS32 inputNode "offset")
      srcRef   = stripHash $ fromMaybe "" $ xmlAttr inputNode "source"
      -- If semantic is VERTEX, resolve through vertices map
      actualSrcId = if semantic == "VERTEX"
                    then Map.findWithDefault srcRef srcRef vertMap
                    else srcRef
      src = Map.findWithDefault (ColladaSource [] 3) actualSrcId sources
  in (offset, semantic, VU.fromList (csData src), csStride src)

-- | Lookup a semantic in the resolved inputs.
lookupSemantic :: String -> [ResolvedInput] -> Maybe ResolvedInput
lookupSemantic sem inputs =
  case filter (\(_, s, _, _) -> s == sem || s == "VERTEX" && sem == "POSITION") inputs of
    (x:_) -> Just x
    []    -> Nothing

-- | Build triangulated mesh data from raw COLLADA indices.
buildMeshFromIndices :: [Int] -> [Int] -> Int
                     -> Maybe ResolvedInput -> Maybe ResolvedInput -> Maybe ResolvedInput
                     -> ([V3 Float], [V3 Float], [V2 Float], [Word32])
buildMeshFromIndices rawIndices vcounts indexStride posInfo nrmInfo texInfo =
  let -- Walk through faces, triangulate, build vertex list with deduplication
      (_, vertsRev, trisRev) = foldl' processFace (Map.empty, [], []) faceGroups
      verts = reverse vertsRev
      positions = map (\(p, _, _) -> p) verts
      normals   = map (\(_, n, _) -> n) verts
      texcoords = map (\(_, _, t) -> t) verts
      hasNormals = any (\(_, n, _) -> n /= V3 0 0 0) verts || isJust nrmInfo
  in ( positions
     , if hasNormals then normals else []
     , if isJust texInfo then texcoords else []
     , reverse trisRev
     )
  where
    isJust (Just _) = True
    isJust Nothing  = False

    -- Split raw indices into per-face groups based on vcounts
    faceGroups = splitFaces rawIndices vcounts indexStride

    processFace (vMap, vs, is) faceVerts =
      -- Get indices for each vertex of this face
      let (vMap', vs', faceIdxs) = foldl' addVert (vMap, vs, []) faceVerts
      in -- Fan triangulation
         foldl' (\(m, v, acc) i ->
           (m, v, (faceIdxs !! (i+1)) : (faceIdxs !! i) : (head faceIdxs) : acc))
                (vMap', vs', is)
                [1 .. length faceIdxs - 2]

    addVert (vMap, vs, idxs) vertIndices =
      let key = vertIndices  -- use raw index tuple as key
      in case Map.lookup key vMap of
           Just idx -> (vMap, vs, idxs ++ [idx])
           Nothing  ->
             let idx = fromIntegral (Map.size vMap) :: Word32
                 pos = maybe (V3 0 0 0) (\p -> readV3FromSource p vertIndices) posInfo
                 nrm = maybe (V3 0 0 0) (\ni -> readV3FromSource ni vertIndices) nrmInfo
                 tex = maybe (V2 0 0) (\ti -> readV2FromSource ti vertIndices) texInfo
             in (Map.insert key idx vMap, (pos, nrm, tex) : vs, idxs ++ [idx])

    -- R2-36/R2-14: guard against negative `off` (a `<input offset="-1">`),
    -- a negative `<p>` index, and a negative `base` (a negative `<accessor
    -- stride>`). The old `off < length` / `base+N < length` tests pass for
    -- negatives, and `VU.!` on a negative index is unchecked (was `!!` →
    -- Prelude.!!: negative index in finishLoad, killing the load worker).
    readV3FromSource :: ResolvedInput -> [Int] -> V3 Float
    readV3FromSource (off, _, srcData, stride) idxTuple =
      let srcIdx = if off >= 0 && off < length idxTuple then idxTuple !! off else 0
          base = srcIdx * stride
      in if srcIdx >= 0 && base >= 0 && base + 2 < VU.length srcData
         then V3 (srcData VU.! base) (srcData VU.! (base+1)) (srcData VU.! (base+2))
         else V3 0 0 0

    readV2FromSource :: ResolvedInput -> [Int] -> V2 Float
    readV2FromSource (off, _, srcData, stride) idxTuple =
      let srcIdx = if off >= 0 && off < length idxTuple then idxTuple !! off else 0
          base = srcIdx * stride
      in if srcIdx >= 0 && base >= 0 && base + 1 < VU.length srcData
         then V2 (srcData VU.! base) (srcData VU.! (base+1))
         else V2 0 0

-- | Split raw index list into per-face groups.
splitFaces :: [Int] -> [Int] -> Int -> [[[Int]]]
splitFaces _ [] _ = []
splitFaces indices (vc:vcs) stride =
  let nIndices = vc * stride
      (faceIndices, rest) = splitAt nIndices indices
      -- Each vertex in this face is 'stride' consecutive indices
      verts = chunksOf stride faceIndices
  in verts : splitFaces rest vcs stride

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = let (chunk, rest) = splitAt n xs in chunk : chunksOf n rest

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

-- | Strip leading '#' from a source reference.
stripHash :: String -> String
stripHash ('#':s) = s
stripHash s       = s

-- | Parse a whitespace-separated list of floats.
parseFloatList :: String -> [Float]
parseFloatList = mapMaybe readFloat . words
  where
    readFloat s = case reads s of
      [(f, "")] -> Just f
      [(f, r)] | all isSpace r -> Just f
      _         -> Nothing

-- | Parse a whitespace-separated list of ints.
parseIntList :: String -> [Int]
parseIntList = mapMaybe readInt' . words
  where
    readInt' s = case reads s of
      [(i, "")] -> Just i
      [(i, r)] | all isSpace r -> Just i
      _         -> Nothing

maybeToEither :: e -> Maybe a -> Either e a
maybeToEither e Nothing  = Left e
maybeToEither _ (Just a) = Right a
