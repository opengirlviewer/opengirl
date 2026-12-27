{-# LANGUAGE OverloadedStrings #-}
-- | Writes small models as .glb files, for the tests of the mesh uploader. It was made from the rules of the format and
-- knows nothing of the reader that it tests.
module UploadGlbWriter
  ( -- * What a file holds
    Raw(..), Prim(..), Node(..), Place(..), M34, Sample(..)
  , matrixOf, mul, det3, inverse3, materialText
    -- * The file
  , glbOf, glbParts, glbFile, glbRaw, bytesOf, cellBytes, set
  ) where

import Data.Aeson (Value(..), object, (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Bits (shiftR)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.List (mapAccumL, transpose)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import GHC.Float (double2Float)

-- ------------------------------------------------------------------------------------------------ what a file holds

-- | A table as it is stored: component type, "normalized", numbers in one row, the rows as raw numbers, unused bytes
-- between rows and before the first, and rows that come from a sparse table.
data Raw = Raw { rawCell :: Int, rawUnit :: Bool, rawRows :: [[Double]], rawGap, rawShift :: Int, rawSparse :: [Int] }
  deriving (Show, Eq)

data Prim = Prim
  { primMode     :: Int
  , primPoints   :: Raw
  , primNormals  :: Maybe Raw
  , primUvs      :: Maybe Raw
  , primOrder    :: Maybe Raw
  , primMaterial :: Maybe Int
  , primTies     :: [(Raw, Raw)]     -- ^ JOINTS and WEIGHTS
  } deriving Show

-- | A place as the file says it, and children below it.
data Node = Node { nodeName :: Text, nodePlace :: Place, nodeMesh :: Maybe Int, nodeSkinned :: Bool, nodeKids :: [Node] }
  deriving Show

data Place = Parts [Double] [Double] [Double] | Matrix M34
  deriving Show

-- | Three rows of four, in the axes of the file.
type M34 = [[Double]]

data Sample = Sample
  { sampleMeshes :: [[Prim]]
  , sampleRoots  :: [Node]
  , sampleBones  :: [Node]       -- ^ a chain of bones, all in one skin; empty = no skin
  , sampleSceneNamed :: Bool     -- ^ whether the file names its default scene
  , sampleJunk   :: Bool         -- ^ an unknown chunk, and bytes behind the end
  } deriving Show

rotated :: [Double] -> [Double] -> [Double]
rotated [x, y, z, w] v = zipWith3 (\a b c -> a + 2 * w * b + 2 * c) v uv (crossL u uv)
  where u = [x, y, z]
        uv = crossL u v
rotated _ v = v

crossL :: [Double] -> [Double] -> [Double]
crossL [a, b, c] [x, y, z] = [b * z - c * y, c * x - a * z, a * y - b * x]
crossL _ _ = [0, 0, 0]

matrixOf :: Place -> M34
matrixOf p = case p of
  Matrix m -> m
  Parts t q s -> transpose ([ map (k *) (rotated q e) | (k, e) <- zip s [[1, 0, 0], [0, 1, 0], [0, 0, 1]] ] ++ [t])

mul :: M34 -> M34 -> M34
mul a b = [ [ sum (zipWith (*) row col) | col <- transpose (b ++ [[0, 0, 0, 1]]) ] | row <- a ]

det3 :: M34 -> Double
det3 m = case map (take 3) m of
  [r0, r1, r2] -> sum (zipWith (*) r0 (crossL r1 r2))
  _            -> 0

-- | The rows of the inverse of the 3x3 part.
inverse3 :: M34 -> [[Double]]
inverse3 m = case map (take 3) m of
  [r0, r1, r2] -> map (map (/ det3 m)) (transpose [crossL r1 r2, crossL r2 r0, crossL r0 r1])
  _            -> []

materialText :: Maybe Int -> Text
materialText = maybe "None" (\m -> "Material-" <> T.pack (show m))

-- ------------------------------------------------------------------------------------------------ the file

-- | The data so far, and which table was written as which number: equal tables are written once and shared.
data Bin = Bin { binBytes :: [BS.ByteString], binLength :: !Int, binViews :: [Value], binTables :: [Value], binKnown :: [((Text, Raw), Int)] }

emptyBin :: Bin
emptyBin = Bin [] 0 [] [] []

bytesOf :: BB.Builder -> BS.ByteString
bytesOf = BL.toStrict . BB.toLazyByteString

cellBytes :: Int -> Double -> BS.ByteString
cellBytes cell x = bytesOf $ case cell of
  5120 -> BB.int8 (round x)
  5121 -> BB.word8 (round x)
  5122 -> BB.int16LE (round x)
  5123 -> BB.word16LE (round x)
  5125 -> BB.word32LE (round x)
  _    -> BB.floatLE (double2Float x)

addView :: Bin -> BS.ByteString -> [(K.Key, Value)] -> (Bin, Int)
addView b bytes more = (b { binBytes = bytes : binBytes b, binLength = binLength b + BS.length bytes
                          , binViews = object (["buffer" .= (0 :: Int), "byteOffset" .= binLength b, "byteLength" .= BS.length bytes] ++ more) : binViews b }
                       , length (binViews b))

addTable :: Text -> Bin -> Raw -> (Bin, Int)
addTable shape b0 r = case lookup (shape, r) (binKnown b0) of
  Just i  -> (b0, i)
  Nothing -> let i = length (binTables b2) in (b2 { binTables = object (fields ++ sparse) : binTables b2, binKnown = ((shape, r), i) : binKnown b2 }, i)
  where
    size   = sum (map BS.length (rowBytes (firstRow (rawRows r))))
    firstRow rs = case rs of { x : _ -> x; [] -> [] }
    rowBytes = map (cellBytes (rawCell r))
    stride = size + rawGap r
    row i xs = BS.concat (if i `elem` rawSparse r then [BS.replicate size 0xAB] else rowBytes xs)
    base   = BS.replicate (rawShift r) 0xCD <> BS.intercalate (BS.replicate (rawGap r) 0xEF) (zipWith row [0 ..] (rawRows r))
    (b1, view) = addView b0 base [ "byteStride" .= stride | rawGap r > 0 ]
    fields = [ "bufferView" .= view, "byteOffset" .= rawShift r, "componentType" .= rawCell r, "count" .= length (rawRows r), "type" .= shape ] ++ [ "normalized" .= True | rawUnit r ]
    (b2, sparse)
      | null (rawSparse r) = (b1, [])
      | otherwise =
          let (c1, places) = addView b1 (BS.concat [ cellBytes 5123 (fromIntegral i) | i <- rawSparse r ]) []
              (c2, news)   = addView c1 (BS.concat [ BS.concat (rowBytes (rawRows r !! i)) | i <- rawSparse r ]) []
          in (c2, [ "sparse" .= object [ "count" .= length (rawSparse r), "indices" .= object ["bufferView" .= places, "componentType" .= (5123 :: Int)], "values" .= object ["bufferView" .= news] ] ])

addPrim :: Bin -> Prim -> (Bin, Value)
addPrim b0 p = (b5, object ([ "attributes" .= object (("POSITION" .= pointsAt) : catFields [normalAt, uvAt'] ++ ties), "mode" .= primMode p ]
                            ++ [ "indices" .= i | Just i <- [orderAt] ] ++ [ "material" .= m | Just m <- [primMaterial p] ]))
  where
    (b1, pointsAt) = addTable "VEC3" b0 (primPoints p)
    (b2, normalAt) = optional "NORMAL" "VEC3" b1 (primNormals p)
    (b3, uvAt')    = optional "TEXCOORD_0" "VEC2" b2 (primUvs p)
    (b4, ties)     = let (c, xs) = mapAccumL tie b3 (zip [0 :: Int ..] (primTies p)) in (c, concat xs)
    (b5, orderAt)  = maybe (b4, Nothing) (\r -> Just <$> addTable "SCALAR" b4 r) (primOrder p)
    optional key shape b = maybe (b, Nothing) (\r -> let (c, i) = addTable shape b r in (c, Just (key .= i)))
    tie b (k, (js, ws)) = let (c, j) = addTable "VEC4" b js; (d, w) = addTable "VEC4" c ws
                          in (d, [ K.fromText ("JOINTS_" <> T.pack (show k)) .= j, K.fromText ("WEIGHTS_" <> T.pack (show k)) .= w ])
    catFields = mapMaybe id

-- | A sample as the bytes of a .glb.
glbOf :: Sample -> BS.ByteString
glbOf s = let (json, bin) = glbParts s in glbFile (sampleJunk s) json bin

glbParts :: Sample -> (Value, BS.ByteString)
glbParts s = (object fields, BS.concat (reverse (binBytes b2)))
  where
    (b1, meshes) = mapAccumL (\b prims -> let (c, ps) = mapAccumL addPrim b prims in (c, object ["primitives" .= ps])) emptyBin (sampleMeshes s)
    (b2, binds)  = addTable "MAT4" b1 (Raw 5126 False [ bindOf w | w <- boneWorlds ] 0 0 [])
    everything   = sampleRoots s ++ sampleBones s
    (nodes, rootIds) = numbered everything
    boneIds      = [ i | (i, n) <- zip [0 :: Int ..] nodes, nodeName n `elem` map nodeName (flatten (sampleBones s)) ]
    boneWorlds   = scanl1 mul [ matrixOf (nodePlace n) | n <- flatten (sampleBones s) ]
    -- Mesh space to the space of the bone: the inverse of where the bone stands, column by column.
    bindOf w = let inv = inverse3 w; t = [ row !! 3 | row <- w ]; back = [ negate (sum (zipWith (*) row t)) | row <- inv ]
               in concat [ col ++ [0] | col <- transpose inv ] ++ back ++ [1]
    fields = [ "asset" .= object ["version" .= ("2.0" :: Text)], "meshes" .= meshes, "nodes" .= [ nodeJson n kids | (n, kids) <- zip nodes (kidIds nodes) ]
             , "scenes" .= [object ["nodes" .= rootIds]], "materials" .= [ object ["name" .= materialText (Just m)] | m <- [0, 1] ]
             , "accessors" .= reverse (binTables b2), "bufferViews" .= reverse (binViews b2), "buffers" .= [object ["byteLength" .= binLength b2]] ]
          ++ [ "scene" .= (0 :: Int) | sampleSceneNamed s ] ++ [ "skins" .= [object ["joints" .= boneIds, "inverseBindMatrices" .= binds]] | not (null (sampleBones s)) ]
    flatten = concatMap (\n -> n : flatten (nodeKids n))
    numbered roots = (flatten roots, scanl (+) 0 (map (length . flatten . (: [])) roots) `without` 1)
    without xs k = take (length xs - k) xs
    -- Children follow their parent directly in the flat list.
    kidIds ns = [ take (length (nodeKids n)) (scanl (+) (i + 1) (map (length . flatten . (: [])) (nodeKids n))) | (i, n) <- zip [0 ..] ns ]
    nodeJson n kids = object (
      [ "name" .= nodeName n ] ++ [ "children" .= (kids :: [Int]) | not (null kids) ] ++ [ "mesh" .= m | Just m <- [nodeMesh n] ] ++ [ "skin" .= (0 :: Int) | nodeSkinned n ]
      ++ case nodePlace n of
           Parts t q k -> [ "translation" .= t, "rotation" .= q, "scale" .= k ]
           Matrix m    -> [ "matrix" .= concat (transpose (m ++ [[0, 0, 0, 1]])) ])

glbFile :: Bool -> Value -> BS.ByteString -> BS.ByteString
glbFile junk json = glbRaw junk (BL.toStrict (A.encode json))

glbRaw :: Bool -> BS.ByteString -> BS.ByteString -> BS.ByteString
glbRaw junk json bin = header <> body <> (if junk then "bytes behind the end" else "")
  where
    header = "glTF" <> word 2 <> word (12 + BS.length body)
    body   = chunk "JSON" (padded 0x20 json) <> (if junk then chunk "ZZZZ" "junkjunk" else "") <> chunk "BIN\0" (padded 0 bin)
    chunk kind bytes = word (BS.length bytes) <> kind <> bytes
    padded c bytes = bytes <> BS.replicate (negate (BS.length bytes) `mod` 4) c
    word :: Int -> BS.ByteString
    word n = BS.pack [ fromIntegral (n `shiftR` k) | k <- [0, 8, 16, 24] ]

-- | One place in the JSON changed: names and, for arrays, positions. The position behind the last one appends.
set :: [Text] -> Value -> Value -> Value
set path new v = case (path, v) of
  ([], _)            -> new
  (k : ks, Array a)
    | i < V.length a -> Array (a V.// [(i, set ks new (a V.! i))])
    | otherwise      -> Array (V.snoc a (set ks new Null))
    where i = fromMaybe (V.length a) (M.lookup k (M.fromList [ (T.pack (show n), n) | n <- [0 .. V.length a] ]))
  (k : ks, Object o) -> Object (KM.insert (K.fromText k) (set ks new (fromMaybe Null (KM.lookup (K.fromText k) o))) o)
  (k : ks, _)        -> Object (KM.singleton (K.fromText k) (set ks new Null))
