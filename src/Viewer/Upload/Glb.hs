{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Reads the files Blender writes (.glb, .gltf) into a 'Scene'.
--
-- The files come from anybody. So: every size is checked before the memory for it is taken, every index before it is
-- used, and what cannot be read becomes a 'Finding', never an exception. In the order it happens:
--
--   1. the size of the file, the chunks of a .glb, a look over the JSON text ("Viewer.Upload.SafeJson");
--   2. things we cannot read at all (compression, extensions the file insists on, data files that are not there);
--   3. the tree of nodes: which objects there are and where they stand;
--   4. the total of points and triangles, from the counts the file states;
--   5. only then the numbers themselves ("Viewer.Upload.Accessor").
module Viewer.Upload.Glb
  ( Limits(..), defaultLimits
  , readGlb, readGltf, gltfFiles, readModelFile, readModelFileWith
  ) where

import Control.DeepSeq (force)
import Control.Exception (evaluate)
import Control.Monad (guard, join, unless, when)
import Data.Aeson (Value)
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as B64
import Data.Either (partitionEithers)
import Data.List (mapAccumL, nub, sortOn)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import GHC.Float (float2Double)
import System.FilePath (takeDirectory, takeFileName, (</>))

import Viewer.Mesh.SiblingFile (siblingPath)
import Viewer.SafeFile (Capped(..), readAtMost)
import Viewer.Upload.Accessor
import Viewer.Upload.Corners
import Viewer.Upload.Model
import Viewer.Upload.Picture
import Viewer.Upload.SafeJson
import Viewer.Upload.Words

data Limits = Limits
  { maxFileBytes  :: !Int   -- ^ the model with all the files it names
  , maxGlbText    :: !Int   -- ^ bytes of JSON in a .glb
  , maxGltfText   :: !Int   -- ^ and in a .gltf, which may hold its data as text
  , maxTextDepth  :: !Int   -- ^ brackets inside brackets
  , maxTextItems  :: !Int   -- ^ brackets and commas; there are never more values than those
  , maxObjects    :: !Int
  , maxParts      :: !Int   -- ^ of all objects together, also of those that show the same mesh: each of them is drawn by itself
  , maxTreeDepth  :: !Int   -- ^ parents above parents
  , maxPoints     :: !Int   -- ^ in the whole scene, each copy we have to make counted again
  , maxTriangles  :: !Int
  , maxPictures   :: !Int
  , maxMaterials  :: !Int
  , maxBones      :: !Int   -- ^ in all skins together
  } deriving (Show, Eq)

-- | A model may take its own size in memory and about 300 MB more, whatever it says. Small files can ask for a lot: a table
-- without data stands for zeros, and many parts can name one table.
defaultLimits :: Limits
defaultLimits = Limits
  { maxFileBytes = 512 * 1048576
  , maxGlbText   = 32 * 1048576
  , maxGltfText  = 64 * 1048576
  , maxTextDepth = 64
  , maxTextItems = 1000000
  , maxObjects   = 10000
  , maxParts     = 100000         -- 10,000 objects with 8 materials each, the most that Second Life takes for one, are 80,000. The heaviest of 1,000 public models has 10,000 (a stress test), the next one 2,909.
  , maxTreeDepth = 256
  , maxPoints    = 3000000
  , maxTriangles = 4000000
  , maxPictures  = 1000
  , maxMaterials = 10000
  , maxBones     = 100000
  }

type Result = Either Finding (Scene, [Finding])

-- | A .glb: one file that holds everything.
readGlb :: Limits -> BS.ByteString -> Result
readGlb lim file = do
  when (BS.length file > maxFileBytes lim) (Left (tooBig [] (BS.length file) (maxFileBytes lim)))
  unless ("glTF" `BS.isPrefixOf` file) (Left (readerSays NotAModel []))
  (root, bin) <- openModel lim file
  readScene lim (const Nothing) bin root
{-# INLINABLE readGlb #-}

-- | A .gltf: JSON text that names its data files and pictures. The function gives the bytes of a name.
readGltf :: Limits -> (Text -> Maybe BS.ByteString) -> BS.ByteString -> Result
readGltf lim beside file = do
  root <- openText lim InGltf file
  readScene lim beside Nothing root
{-# INLINABLE readGltf #-}

-- | The names a .gltf asks for, as written in it.
gltfFiles :: BS.ByteString -> Either Finding [Text]
gltfFiles file = namedFiles <$> openText defaultLimits InGltf file
{-# INLINABLE gltfFiles #-}

-- | Reads a model and the files it names, which have to lie beside it or in a folder beside it. The result is fully
-- worked out when this returns, so it can be made on one thread and drawn on another.
readModelFile :: FilePath -> IO Result
readModelFile = readModelFileWith defaultLimits
{-# INLINE readModelFile #-}

readModelFileWith :: Limits -> FilePath -> IO Result
readModelFileWith lim path = do
  got <- readCapped (maxFileBytes lim) path
  case got of
    TooLong n -> pure (Left (tooBig here n (maxFileBytes lim)))
    NotRead   -> pure (Left (readerSays FileNotOpened here))
    Bytes b   -> case openModel lim b of
      Left f            -> evaluate (force (Left f))
      Right (root, bin) -> do
        files <- readBeside (maxFileBytes lim - BS.length b) M.empty (namedFiles root)
        case files of
          Nothing -> pure (Left (tooBig here (maxFileBytes lim + 1) (maxFileBytes lim)))
          Just m  -> evaluate (force (readScene lim (`M.lookup` m) bin root))
  where
    here = [T.pack (takeFileName path)]
    -- Nothing = all of them together are too much. A file that is not there is simply not in the map.
    readBeside _ done []              = pure (Just done)
    readBeside left done (name : more) = case siblingPath name of
      Left _     -> readBeside left done more
      Right file -> do
        got <- readCapped left (takeDirectory path </> file)
        case got of
          TooLong _ -> pure Nothing
          NotRead   -> readBeside left done more
          Bytes b   -> readBeside (left - BS.length b) (M.insert name b done) more
{-# INLINABLE readModelFileWith #-}

data Got = Bytes BS.ByteString | TooLong Int | NotRead

-- | A whole file, unless it is longer than allowed. Not with a Handle of GHC: opening and closing one stops the whole viewer
-- for as long as a sleeping drive needs to wake up (the head of "Viewer.SafeFile").
readCapped :: Int -> FilePath -> IO Got
readCapped most path = got <$> readAtMost most path
  where
    got (Right (CappedWhole b))   = Bytes b
    got (Right (CappedTooLong n)) = TooLong (fromInteger (min n 0xFFFFFFFFFFFF))
    got (Left _)                  = NotRead

-- ------------------------------------------------------------------------------------------------ the file as a whole

-- | The JSON of a model, and the data that lies in the same file. The first bytes decide what it is, not its name.
openModel :: Limits -> BS.ByteString -> Either Finding (JsonObject, Maybe BS.ByteString)
openModel lim file
  | "glTF" `BS.isPrefixOf` file = do
      (text, bin) <- openGlb file
      root <- openText lim InGlb text
      Right (root, bin)
  | otherwise = do
      root <- openText lim InGltf file
      Right (root, Nothing)

-- | The JSON and the data of a .glb. A tail after the length it states does not belong to it.
openGlb :: BS.ByteString -> Either Finding (BS.ByteString, Maybe BS.ByteString)
openGlb file
  | BS.length file < 12 || end > BS.length file = Left (readerSays FileCutOff [])
  | version == 1                                = Left (readerSays OldFormat [])
  | version /= 2                                = Left (readerSays NotAModel [])
  | otherwise                                   = chunks 100 12 Nothing Nothing
  where
    version = wordAt file 4
    end     = wordAt file 8
    -- The first chunk of each of the two kinds; there is no reason for more than a few of other kinds.
    chunks :: Int -> Int -> Maybe BS.ByteString -> Maybe BS.ByteString -> Either Finding (BS.ByteString, Maybe BS.ByteString)
    chunks left at text bin
      | Just t <- text, isJust bin || done      = Right (t, bin)
      | done                                    = Left (readerSays DamagedText [])
      | len > end - at - 8                      = Left (readerSays FileCutOff [])
      | kind == 0x4E4F534A && not (isJust text) = chunks (left - 1) next (Just body) bin
      | kind == 0x004E4942 && not (isJust bin)  = chunks (left - 1) next text (Just body)
      | otherwise                               = chunks (left - 1) next text bin
      where
        done = at + 8 > end || left == 0
        len  = wordAt file at
        kind = wordAt file (at + 4)
        body = BS.take len (BS.drop (at + 8) file)
        next = at + 8 + (len + 3) `quot` 4 * 4

-- | Little-endian, 0 beyond the end.
wordAt :: BS.ByteString -> Int -> Int
wordAt b at = sum [ maybe 0 fromIntegral (b BS.!? (at + k)) * 256 ^ k | k <- [0 .. 3 :: Int] ]

-- | Where the JSON stands: in one part of a .glb, or it is the whole .gltf.
data Form = InGlb | InGltf
  deriving (Eq)

-- | The JSON, if we can read what it asks for.
openText :: Limits -> Form -> BS.ByteString -> Either Finding JsonObject
openText lim form file
  | not ("{" `BS.isPrefixOf` text) = Left (readerSays NotAModel [])
  | BS.length text > most          = Left (textTooLong (form == InGltf) (BS.length text) most)
  | otherwise = case parseObject (maxTextDepth lim) (maxTextItems lim) text of
      Left Strange -> Left (readerSays StrangeText [])
      Left Crowded -> Left (tooDetailed (maxTextItems lim))
      Left Damaged -> Left (readerSays DamagedText [])
      Right root   -> do
        when (isOld root) (Left (readerSays OldFormat []))
        when (isCompressed root) (Left (readerSays CompressedModel []))
        let strangers = filter (not . harmless) (demanded root)
        unless (null strangers) (Left (needsExtension (nub strangers)))     -- it shows twenty, so this stops there
        let pictures  = V.length (list "images" root) + V.length (list "buffers" root)
            materials = V.length (list "materials" root)
            bones     = sum [ V.length (list "joints" o) | Just o <- map asObject (V.toList (list "skins" root)) ]
        when (pictures > maxPictures lim) (Left (tooMany TooManyPictures pictures (maxPictures lim) "pictures"))
        when (materials > maxMaterials lim) (Left (tooMany FileTooBig materials (maxMaterials lim) "materials"))
        when (bones > maxBones lim) (Left (tooMany FileTooBig bones (maxBones lim) "bones in all its skeletons"))
        Right root
  where
    most   = if form == InGltf then maxGltfText lim else maxGlbText lim
    -- A byte order mark in front, zeros or spaces that fill the chunk behind.
    text   = BS.dropWhileEnd (`BS.elem` "\0 \t\r\n") (BS.dropWhile (`BS.elem` " \t\r\n") (fromMaybe file (BS.stripPrefix "\xEF\xBB\xBF" file)))
    isOld r = case field asObject "asset" r of
      Found a | Found v <- field asText "version" a -> "1" `T.isPrefixOf` v || "0" `T.isPrefixOf` v
      _                                             -> False

-- | The extensions without which the file says it cannot be read.
demanded :: JsonObject -> [Text]
demanded root = mapMaybe asText (V.toList (list "extensionsRequired" root))

-- | Extensions that change the look, the light or the movement, and leave the shapes where they are. Whole-number
-- positions (quantization) come out right from the tables themselves.
harmless :: Text -> Bool
harmless e = any (`T.isPrefixOf` e) ["KHR_materials_", "KHR_texture_", "EXT_texture_", "MSFT_texture_", "KHR_animation_", "KHR_xmp"]
          || e `elem` ["KHR_mesh_quantization", "KHR_lights_punctual", "EXT_lights_image_based", "KHR_node_visibility"]

packers :: [Text]
packers = ["KHR_draco_mesh_compression", "EXT_meshopt_compression", "KHR_meshopt_compression"]

isCompressed :: JsonObject -> Bool
isCompressed root = any (`elem` packers) (demanded root)
                 || any packed (list "bufferViews" root)
                 || any (any packed . maybe V.empty (list "primitives") . asObject) (list "meshes" root)
  where
    packed v = isJust (do { o <- asObject v; found (field asObject "extensions" o) >>= \e -> guard (any (`KM.member` e) (map K.fromText packers)) })

-- | Data files and pictures by name; data written into the JSON itself is not a name.
namedFiles :: JsonObject -> [Text]
namedFiles root = S.toList (S.fromList
  [ uri | key <- ["buffers", "images"], v <- V.toList (list key root), Just o <- [asObject v]
        , Found uri <- [field asText "uri" o], not (isData uri) ])

isData :: Text -> Bool
isData uri = T.toLower (T.take 5 uri) == "data:"

-- | The bytes of a "data:...;base64,..." entry. Four letters stand for three bytes; some programs leave out the "=" that
-- should fill up the last four.
dataBytes :: Text -> Maybe BS.ByteString
dataBytes uri = do
  let (header, rest) = T.breakOn "," uri
      letters = TE.encodeUtf8 (T.drop 1 rest)
      filled  = case BS.length letters `rem` 4 of
        0 -> letters
        k -> letters <> BS.replicate (4 - k) 0x3D
  guard (";base64" `T.isSuffixOf` T.toLower (T.take 200 header) && T.length header < 200)
  either (const Nothing) Just (B64.decode filled)

-- | One data file. Nothing = there is one, but it is damaged; the things that need it will say so.
openBuffer :: (Text -> Maybe BS.ByteString) -> Maybe BS.ByteString -> Int -> Value -> Either Finding (Maybe BS.ByteString)
openBuffer beside bin i v = case asObject v of
  Nothing -> Right Nothing
  Just o  -> fmap (cut o) <$> case field asText "uri" o of
    Absent | i == 0 -> Right bin
    Found uri
      | isData uri -> Right (dataBytes uri)
      | otherwise  -> case siblingPath uri of
          Left why   -> Left (refusedData (tidy 80 uri) (T.pack why))
          Right name -> maybe (Left (missingData (T.pack name))) (Right . Just) (beside uri)
    _ -> Right Nothing
  where cut o b = maybe b (`BS.take` b) (found (field asIndex "byteLength" o))

-- ------------------------------------------------------------------------------------------------ the scene

readScene :: Limits -> (Text -> Maybe BS.ByteString) -> Maybe BS.ByteString -> JsonObject -> Result
readScene lim beside bin root = do
  buffers <- V.imapM (openBuffer beside bin) (list "buffers" root)
  let tables = Tables { allAccessors = list "accessors" root, allViews = list "bufferViews" root, allBuffers = buffers }
      meshes = list "meshes" root
      skins  = list "skins" root
      names  = namesOf (list "nodes" root)
      nameOf = shownNames root names
      walk   = walkNodes lim nameOf (bonesOf skins) root
      worldOf i = IM.lookup i (walkWorlds walk)
      -- A skin that no object uses stays empty: a small file can hold half a million of them.
      inUse     = IS.fromList [ s | p <- walkPlaced walk, Found s <- [placedSkin p] ]
      ourSkins  = V.imap (\s v -> if IS.member s inUse then readSkin tables names worldOf v else (Skin V.empty V.empty V.empty, False)) skins
      jointsOf s = maybe 0 (V.length . skinJoints . fst) (ourSkins V.!? s)
      grips     = V.map (gripOf . fst) ourSkins
      (oddShapes, placed) = partitionEithers (map (checkPlaced (V.length meshes) jointsOf) (walkPlaced walk))
      (objects, shapes)   = shareShapes [ p | (p, _) <- placed ]
      totals  = V.map (statedSize tables) meshes
      add (a, b) s = let (p, t) = fromMaybe (0, 0) (totals V.!? shapeMesh s) in (a + p, b + t)
      -- Objects that show one mesh share its points. On bones each of them gets its own: the bones move them ('standing' in "Viewer.Upload.Preview").
      eachObject = mapMaybe ((shapes V.!?) . objectMeshId) objects
      onBones    = isJust . (skins V.!?) . shapeSkin
      (points, triangles) = foldl' add (0, 0) (filter (not . onBones) (V.toList shapes) ++ filter onBones eachObject)
      -- A small file can name thousands of parts in one mesh and show it by thousands of objects. So they are counted before anything is made of them.
      parts      = sum [ maybe 0 (V.length . primitivesOf) (meshes V.!? shapeMesh s) | s <- eachObject ]
  when (walkTooDeep walk) (Left (readerSays TreeTooDeep []))
  when (walkCount walk > maxObjects lim) (Left (tooMany TooManyObjects (walkCount walk) (maxObjects lim) "objects"))
  when (points > maxPoints lim) (Left (tooMany TooManyPoints points (maxPoints lim) "points"))
  when (triangles > maxTriangles lim) (Left (tooMany TooManyTriangles triangles (maxTriangles lim) "triangles"))
  when (parts > maxParts lim) (Left (tooMany TooManyObjects parts (maxParts lim) "parts (one for each material of every object)"))
  let pictures  = V.imap (readPicture tables beside) (list "images" root)
      paints    = V.imap (readMaterial (texturePictures root)) (list "materials" root)
      uvSets    = V.map paintUvMap paints
      readShape s = maybe (Mesh "" [], []) (readMesh tables uvSets (grips V.!? shapeSkin s) (shapeBaked s))
                          (meshes V.!? shapeMesh s)
      results   = V.map readShape shapes
      -- What was wrong with a mesh is told with the names of its own objects, also when they show another one that is the same.
      usedBy    = IM.fromListWith (++) [ (objectMeshId o, [objectName o]) | o <- reverse objects ]
      firstLike = sameMeshes (V.zip (V.map shapeSkin shapes) (V.map fst results))
      sharing   = [ o { objectMeshId = fromMaybe (objectMeshId o) (firstLike V.!? objectMeshId o) } | o <- objects ]
      used      = [ m | i <- IS.toList (IS.fromList (map shapeMesh (V.toList shapes))), Just m <- [meshes V.!? i] ]
      -- The materials that some triangle shows and that have this trouble.
      painted   = IS.toList (IS.fromList [ partMaterial p | (m, _) <- V.toList results, p <- meshParts m, triangleCount p > 0 ])
      troubled kind test = [ (kind, materialName (paintMaterial p)) | i <- painted, Just p <- [paints V.!? i], test p ]
      scene = Scene { sceneObjects = V.fromList sharing, sceneMeshes = V.map fst results, sceneMaterials = V.map paintMaterial paints
                    , sceneImages = V.map fst pictures, sceneSkins = V.map fst ourSkins, sceneUnused = unusedThings root used }
      -- Hundreds of thousands of nodes can be damaged. Only the names of the first ones are made.
      aboutNodes kind nodes = [ withFewerNames (readerSaysOf (IS.size nodes) kind (map nameOf (IS.toList nodes))) | not (IS.null nodes) ]
      notes = oddShapes ++ concatMap snd placed ++ [ (CopiesMissing, placedName p) | (p, _) <- placed, placedCopies p ]
           ++ [ (ShapeKeysOn, placedName p) | (p, _) <- placed, placedShaped p ]
           ++ [ (DamagedBones, objectName o) | o <- objects, maybe False snd (ourSkins V.!? objectSkin o) ]
           ++ [ (kind, n) | (i, (_, kinds)) <- V.toList (V.indexed results), kind <- nub kinds, n <- fromMaybe [] (IM.lookup i usedBy) ]
           ++ [ (PictureMissing, n) | Just n <- V.toList (V.map snd pictures) ]
           ++ troubled MovedPicture paintMoved ++ troubled SeveralUvMaps paintMixed
  Right (scene, sortOn findingKind (aboutNodes DamagedTree (walkOdd walk) ++ aboutNodes BadPlacement (walkLost walk) ++ summary notes))

-- | One finding for each kind, with the names in the order of the file. The lists grow from their end, because a list that
-- gets each name put behind it takes the square of the time, and a file can ask for a million remarks.
summary :: [(Kind, Text)] -> [Finding]
summary notes = [ withFewerNames (readerSays kind (unique names)) | (kind, names) <- M.toList (M.fromListWith (++) [ (k, [n]) | (k, n) <- reverse notes ]) ]
  where unique ns = [ n | (n, first) <- zip ns (firsts S.empty ns), first ]
        firsts _ []           = []
        firsts seen (n : ns)  = S.notMember n seen : firsts (S.insert n seen) ns

-- ------------------------------------------------------------------------------------------------ objects and places

-- | What the walk over the nodes has found so far. A small file can hold half a million nodes, so each step is worked out
-- at once, and nodes are kept as numbers: names or work put off for each of them would take more memory than a file may.
data Walk = Walk
  { walkSeen     :: !IS.IntSet            -- ^ the nodes that were reached
  , walkWorlds   :: !(IM.IntMap Affine)   -- ^ where the bones among them stand
  , walkCount    :: !Int                  -- ^ how many of them show a mesh
  , walkFound    :: ![Placed]             -- ^ those, newest first; above the limit they are only counted
  , walkOdd      :: !IS.IntSet            -- ^ nodes with a child that is not there or was reached before
  , walkLost     :: !IS.IntSet            -- ^ nodes whose place cannot be right
  , walkTooDeep  :: !Bool
  }

walkPlaced :: Walk -> [Placed]
walkPlaced = reverse . walkFound

-- | A node that shows a mesh.
data Placed = Placed
  { placedName   :: !Text
  , placedMesh   :: !(Field Int)
  , placedSkin   :: !(Field Int)
  , placedWorld  :: !Affine
  , placedCopies :: !Bool   -- ^ the file holds more of it, in a list of places that we do not read
  , placedShaped :: !Bool   -- ^ the file wants it shown with a shape key turned on
  }

-- | From the roots down, each node once: the first way that leads to it counts. The names are those to show, the bones the
-- nodes whose places somebody will ask for.
walkNodes :: Limits -> (Int -> Text) -> IS.IntSet -> JsonObject -> Walk
walkNodes lim nameOf bones root = foldl' (visit 1 identity (-1)) start roots
  where
    nodes   = list "nodes" root
    start   = Walk IS.empty IM.empty 0 [] (IS.fromList [ -1 | null orphans, not (isJust stated || V.null nodes) ]) IS.empty False
    roots   = fromMaybe orphans stated
    -- The scene the file wants to be shown, or else everything that has no parent.
    stated  = do
      i <- found (field asIndex "scene" root)
      s <- asObject =<< list "scenes" root V.!? i
      Just (map index (V.toList (list "nodes" s)))
    orphans = [ Just i | i <- [0 .. V.length nodes - 1], IS.notMember i children ]
    children = IS.fromList (mapMaybe index (concatMap (maybe [] (V.toList . list "children") . asObject) (V.toList nodes)))
    index = asIndex

    -- The parent of a root is -1, the scene itself.
    visit :: Int -> Affine -> Int -> Walk -> Maybe Int -> Walk
    visit !depth above !parent !w child = case child >>= \i -> (,) i <$> (nodes V.!? i >>= asObject) of
      Nothing -> w { walkOdd = IS.insert parent (walkOdd w) }
      Just (i, o)
        | IS.member i (walkSeen w) -> w { walkOdd = IS.insert i (walkOdd w) }
        | depth > maxTreeDepth lim -> w { walkTooDeep = True }
        | otherwise ->
            let local = placeOf o
                there = compose above (fromMaybe identity local)
                good  = isPlace there
                world = if good then there else identity
                mesh  = field asIndex "mesh" o
                count = if mesh == Absent then walkCount w else walkCount w + 1
                w1    = w { walkSeen   = IS.insert i (walkSeen w)
                          , walkWorlds = if IS.member i bones then IM.insert i world (walkWorlds w) else walkWorlds w
                          , walkCount  = count
                          , walkLost   = if isJust local && good then walkLost w else IS.insert i (walkLost w)
                          , walkFound  = if mesh == Absent || count > maxObjects lim then walkFound w
                                         else Placed (nameOf i) mesh (field asIndex "skin" o) world (hasCopies o) (isShaped o) : walkFound w }
            in foldl' (visit (depth + 1) world i) w1 (map index (V.toList (list "children" o)))

    hasCopies o = isJust (found . field asObject "EXT_mesh_gpu_instancing" =<< found (field asObject "extensions" o))
    -- How far each shape key is turned on stands in the mesh, unless the node says something else.
    isShaped o = if V.null (list "weights" o) then fromMaybe False ((shapedMeshes V.!?) =<< found (field asIndex "mesh" o)) else turnedOn o
    turnedOn = V.any (maybe False ((> 1e-3) . abs) . asNumber) . list "weights"
    shapedMeshes = V.map (maybe False turnedOn . asObject) (list "meshes" root)

-- | The names the creator gave these things. Each is made once and then shared: in a small file half a million nodes can
-- take theirs from one mesh, and a skin can list one bone as often. Made at once, so that a thing without a name costs
-- nothing more than its place in the list.
namesOf :: V.Vector Value -> V.Vector (Maybe Text)
namesOf things = V.fromListN (V.length things) [ name | v <- V.toList things, let !name = nameIn =<< asObject v ]

-- | What to call a node: by its own name, or else by that of its mesh, or by its number. -1 is the scene.
shownNames :: JsonObject -> V.Vector (Maybe Text) -> Int -> Text
shownNames root own = shown
  where
    nodes     = list "nodes" root
    meshNames = namesOf (list "meshes" root)
    shown i
      | i < 0     = "the scene"
      | otherwise = fromMaybe ("Object " <> T.pack (show (i + 1)))
          (firstJust [join (own V.!? i), join . (meshNames V.!?) =<< found . field asIndex "mesh" =<< asObject =<< nodes V.!? i])

-- | The nodes that some skin uses as a bone.
bonesOf :: V.Vector Value -> IS.IntSet
bonesOf skins = IS.fromList [ i | v <- V.toList skins, Just o <- [asObject v], Just i <- map asIndex (V.toList (list "joints" o)) ]

firstJust :: [Maybe a] -> Maybe a
firstJust = listToMaybe . catMaybes

-- | A name as it was typed, but not without end. Nothing = there is none, or only spaces.
nameIn :: JsonObject -> Maybe Text
nameIn o = do
  name <- tidy 1000 <$> found (field asText "name" o)
  guard (not (T.null (T.strip name)))
  Just name

-- | Where a node puts its children, in our axes. Nothing = not made of numbers. A matrix wins over the three parts.
placeOf :: JsonObject -> Maybe Affine
placeOf o = do
  m <- case field (asNumbers 16) "matrix" o of
    Found [a, d, g, _, b, e, h, _, c, f, i, _, x, y, z, _] -> Just (Affine a b c x d e f y g h i z)
    Absent -> do
      move  <- orElse [0, 0, 0] (field (asNumbers 3) "translation" o)
      turn  <- orElse [0, 0, 0, 1] (field (asNumbers 4) "rotation" o)
      scale <- orElse [1, 1, 1] (field (asNumbers 3) "scale" o)
      case (move, turn, scale) of
        ([x, y, z], [qx, qy, qz, qw], [sx, sy, sz]) -> Just (fromTRS (Vec3 x y z) (unitTurn qx qy qz qw) (Vec3 sx sy sz))
        _ -> Nothing
    _ -> Nothing
  if isFinite m then Just (ourAxes m) else Nothing

-- | Can something stand there? Everything worked out later from smaller numbers than these is a real number too. The box
-- around a flat mesh in a skeleton of scale 1e200 was 0 times infinity, which is neither too large nor too small.
isPlace :: Affine -> Bool
isPlace (Affine a b c x d e f y g h i z) = all (\v -> abs v < 1e15) [a, b, c, x, d, e, f, y, g, h, i, z]

unitTurn :: Double -> Double -> Double -> Double -> Quat
unitTurn x y z w
  | n < 1e-12 = Quat 0 0 0 1
  | otherwise = Quat (x / n) (y / n) (z / n) (w / n)
  where n = sqrt (x * x + y * y + z * z + w * w)

-- | glTF has Y up: its (x, y, z) is our (x, -z, y). For a matrix that is the turn, the matrix, and the turn undone.
ourAxes :: Affine -> Affine
ourAxes (Affine a b c x d e f y g h i z) = Affine a (-c) b x  (-g) i (-h) (-z)  d (-f) e y

-- | A node that shows something we can place, with remarks about it; or the reason why it shows nothing.
checkPlaced :: Int -> (Int -> Int) -> Placed -> Either (Kind, Text) (Placed, [(Kind, Text)])
checkPlaced meshes jointsOf p = case placedMesh p of
  Found m | m < meshes -> case placedSkin p of
    Found s | jointsOf s > 0 -> Right (p { placedWorld = identity }, [])     -- its bones place it, not the node
    Absent -> flatOr []
    _      -> flatOr [(DamagedBones, placedName p)]
  _ -> Left (DamagedPart, placedName p)
  where flatOr notes | isFlat (placedWorld p) = Left (FlatScale, placedName p)
                     | otherwise              = Right (p { placedSkin = Absent }, notes)

-- | One mesh as it has to be read: with the bones of one skin, and with a mirror or a skewing worked into its points
-- ('splitPlace').
data Shape = Shape { shapeMesh :: !Int, shapeSkin :: !Int, shapeBaked :: !(Maybe Affine) }
  deriving (Eq, Ord)

-- | Objects that need the same shape share it.
shareShapes :: [Placed] -> ([Object], V.Vector Shape)
shareShapes placed = (reverse objects, V.fromList (reverse shapes))
  where
    (objects, shapes, _, _) = foldl' add ([], [], M.empty, 0 :: Int) placed
    add (os, ss, known, n) p = case M.lookup shape known of
      Just k  -> (object k : os, ss, known, n)
      Nothing -> (object n : os, shape : ss, M.insert shape n known, n + 1)
      where
        (baked, rest) = splitPlace (placedWorld p)
        shape         = Shape (fromField (placedMesh p)) (fromField (placedSkin p)) baked
        object k      = Object { objectName = placedName p, objectMeshId = k, objectSkin = shapeSkin shape, objectWorld = rest }

-- | For each mesh, with the skin that it hangs on, the number of the first one that is exactly the same. Shift D in Blender
-- makes a copy with a mesh of its own. Without this a row of five chairs would be five assets, and each asset costs money.
--
-- Where the counts and the sums are the same, two meshes are compared number by number, but each one with four others at
-- most: ten thousand meshes that are made to look alike would take fifty million comparisons.
sameMeshes :: V.Vector (Int, Mesh) -> V.Vector Int
sameMeshes meshes = V.fromListN (V.length meshes) (snd (mapAccumL look M.empty (V.toList (V.indexed meshes))))
  where
    look seen (i, (skin, mesh)) = case filter (same mesh) alike of
      k : _                 -> (seen, k)
      [] | length alike < 4 -> (M.insert key (alike ++ [i]) seen, i)
         | otherwise        -> (seen, i)
      where
        alike = M.findWithDefault [] key seen
        -- UVs count too: many things have the same points and differ only in their place on the picture.
        key   = (skin, [ (partMaterial p, vertexCount p, triangleCount p, total (partPositions p), total (partUvs p)) | p <- meshParts mesh ])
    same mesh k  = fmap (meshParts . snd) (meshes V.!? k) == Just (meshParts mesh)
    total numbers = VS.foldl' (\s x -> s + float2Double x) 0 numbers

fromField :: Field Int -> Int
fromField f = fromMaybe (-1) (found f)

-- ------------------------------------------------------------------------------------------------ meshes

-- | Points and triangles of a mesh, from the counts it states. Every part counts for at least 64 points: a million empty
-- parts are work too. A part that picks its own points out of a shared table has no more of them than its triangles have
-- corners, but the search takes some memory for each row. Above 2^40 it makes no difference how many.
statedSize :: Tables -> Value -> (Int, Int)
statedSize tables mesh = V.foldl' add (0, 0) parts
  where
    parts  = primitivesOf mesh
    shared = sharedPoints parts
    add (!a, !b) v = let (p, t) = size (asObject v) in (min huge (a + max 64 p), min huge (b + t))
    huge = 2 ^ (40 :: Int)
    size (Just o) | Just mode <- modeOf o, mode >= 4 =
      let points  = maybe 0 (statedCount tables) (pointTable o)
          corners = maybe points (statedCount tables) (found (field asIndex "indices" o))
          own     = if picksPoints tables shared o then min points corners + points `quot` 4 else points
      in (own, if mode == 4 then corners `quot` 3 else max 0 (corners - 2))
    size _ = (0, 0)

primitivesOf :: Value -> V.Vector Value
primitivesOf = maybe V.empty (list "primitives") . asObject

-- | 0 to 3 are points and lines, 4 triangles, 5 a strip of them, 6 a fan.
modeOf :: JsonObject -> Maybe Int
modeOf o = do
  m <- orElse 4 (field asIndex "mode" o)
  guard (m <= 6)
  Just m

-- | Which table holds the points of a part.
pointTable :: JsonObject -> Maybe Int
pointTable part = found . field asIndex "POSITION" =<< found (field asObject "attributes" part)

-- | The tables of points that more than one part of a mesh uses.
sharedPoints :: V.Vector Value -> IS.IntSet
sharedPoints parts = IM.keysSet (IM.filter (> 1) (IM.fromListWith (+)
  [ (i, 1 :: Int) | v <- V.toList parts, Just o <- [asObject v], maybe False (>= 4) (modeOf o), Just i <- [pointTable o] ]))

-- | Some programs write all points of an object into one table, and each material uses some of them. Such a part gets only
-- its own points. Otherwise each material would seem to have the points of the whole object, most of them used by nothing.
-- A sparse table is read as a whole; nobody shares those.
picksPoints :: Tables -> IS.IntSet -> JsonObject -> Bool
picksPoints tables shared part = maybe False (`IS.member` shared) (pointTable part) && not (any (isSparse tables) named)
  where named = mapMaybe asIndex (maybe [] KM.elems (found (field asObject "attributes" part)))

-- | The parts of a mesh that could be read, and what was wrong with the others.
readMesh :: Tables -> V.Vector Int -> Maybe Grip -> Maybe Affine -> Value -> (Mesh, [Kind])
readMesh tables uvSets grip baked v = case asObject v of
  Nothing -> (Mesh "" [], [DamagedPart])
  Just o  ->
    let shared = sharedPoints (list "primitives" o)
        (bad, good) = partitionEithers (map (readPart tables uvSets grip baked shared) (V.toList (list "primitives" o)))
        (parts, remarks) = unzip (catMaybes good)
    in (Mesh (fromMaybe "" (nameIn o)) parts, bad ++ concat remarks)

-- | One part and remarks about it, or the reason why it is left out. Nothing = lines or loose points, not a surface.
readPart :: Tables -> V.Vector Int -> Maybe Grip -> Maybe Affine -> IS.IntSet -> Value -> Either Kind (Maybe (Part, [Kind]))
readPart tables uvSets grip baked shared v = do
  o    <- orLeaveOut DamagedPart (asObject v)
  mode <- orLeaveOut DamagedPart (modeOf o)
  if mode < 4 then Right Nothing else do
    attributes <- orLeaveOut DamagedPart (found (field asObject "attributes" o))
    points     <- orLeaveOut DamagedPart (openTable tables [("VEC3", 3)] AnySize =<< found (field asIndex "POSITION" attributes))
    let n = tableCount points
    order <- case field asIndex "indices" o of
      Absent  -> Right (VS.generate n fromIntegral)
      Broken  -> Left DamagedPart
      Found i -> orLeaveOut DamagedPart (readWholes =<< openTable tables [("SCALAR", 1)] AnySize i)
    let stated = cornersOf mode order
    unless (allBelow n stated) (Left BadTriangles)
    let (rows, corners) | picksPoints tables shared o = let (own, turned) = ownPoints n stated in (Just own, turned)
                        | otherwise                   = (Nothing, stated)
    positions <- orLeaveOut BadPositions (realPoints corners (placePoints baked (readFloats rows points)))
    let -- A table with one entry for each point.
        perPoint name shapes = field asIndex (K.fromText name) attributes `andThen` openTable tables shapes (Exactly n)
        material = case field asIndex "material" o of
          Found m | m < V.length uvSets -> m
          _                             -> -1
        faces    = if maybe False ((< 0) . determinant) baked then turnedOver corners else corners
        normals  = perPoint "NORMAL" [("VEC3", 3)] `andThen` (Just . placeNormals baked positions faces . readFloats rows)
        uvs      = case perPoint ("TEXCOORD_" <> T.pack (show (fromMaybe 0 (uvSets V.!? material)))) [("VEC2", 2)] of
          Absent -> perPoint "TEXCOORD_0" [("VEC2", 2)]
          other  -> other
        -- Four bones in each set. The strongest need not come first, so no set may be left out unread.
        pairs    = [ (perPoint ("JOINTS_" <> k) [("VEC4", 4)] `andThen` wholeCells rows, perPoint ("WEIGHTS_" <> k) [("VEC4", 4)]) | k <- ["0", "1", "2", "3"] ]
        ties     = tieToBones (VS.length positions `quot` 3) [ (j, floatCells rows w) | (Found j, Found w) <- pairs ] <$> grip
        badTies  = or [ isJust (found j) /= isJust (found w) || isBroken j || isBroken w | (j, w) <- pairs ]
        part = Part
          { partMaterial   = material
          , partPositions  = positions
          , partNormals    = maybe VS.empty fst (found normals)
          , partUvs        = maybe VS.empty (placeUvs . readFloats rows) (found uvs)
          , partJoints     = maybe VS.empty tiesJoints ties
          , partWeights    = maybe VS.empty tiesWeights ties
          , partIndices    = faces
          , partUnweighted = maybe 0 tiesNone ties
          , partOverweight = maybe 0 tiesMany ties }
    Right (Just (part, [ DamagedDetail | isBroken normals || isBroken uvs ] ++ [ NormalsMended | maybe False snd (found normals) ]
                    ++ [ DamagedBones | isJust grip && badTies || maybe False ((> 0) . tiesLost) ties ]))

orLeaveOut :: Kind -> Maybe a -> Either Kind a
orLeaveOut why = maybe (Left why) Right

isBroken :: Field a -> Bool
isBroken f = case f of
  Broken -> True
  _      -> False

-- ------------------------------------------------------------------------------------------------ the rest

-- | A skin, and whether something in it was broken. The names are those of all nodes; the places are known only for nodes
-- that the scene holds.
readSkin :: Tables -> V.Vector (Maybe Text) -> (Int -> Maybe Affine) -> Value -> (Skin, Bool)
readSkin tables nodeNames worldOf v = (Skin names binds (V.map (fromMaybe identity) places), broken)
  where
    o       = fromMaybe KM.empty (asObject v)
    listed  = list "joints" o
    -- The points keep the number of a bone in 16 bits. No skeleton comes near that, so a longer list counts as none.
    joints  = if V.length listed > 65535 then V.empty else V.map asIndex listed
    places  = V.map (worldOf =<<) joints
    names   = V.imap (\k j -> fromMaybe ("Bone " <> T.pack (show (k + 1))) (join . (nodeNames V.!?) =<< j)) joints
    table   = case field asIndex "inverseBindMatrices" o of
      Absent  -> Right VS.empty
      Broken  -> Left ()
      Found i -> maybe (Left ()) (Right . readFloats Nothing) (openTable tables [("MAT4", 16)] (First (V.length joints)) i)
    binds   = V.generate (V.length joints) (\k -> fromMaybe identity (bindAt k))
    bindAt k = case table of
      Right t | not (VS.null t) -> bindOf (map float2Double (VS.toList (VS.slice (16 * k) 16 t)))
      _                         -> Just identity
    bindOf ms = case ms of
      [a, d, g, _, b, e, h, _, c, f, i, _, x, y, z, _] | m <- Affine a b c x d e f y g h i z, isFinite m -> Just (ourAxes m)
      _ -> Nothing
    broken  = table == Left () || V.any isNothing places || any (isNothing . bindAt) [0 .. V.length joints - 1]

-- | The picture of each texture, -1 = none. An extension can name it instead of the texture itself. Worked out once: any
-- number of materials can use a texture, and it can carry any number of extensions.
texturePictures :: JsonObject -> V.Vector Int
texturePictures root = V.map (\v -> fromMaybe (-1) (pictureOf =<< asObject v)) (list "textures" root)
  where
    pictureOf t = do
      let others = maybe [] KM.elems (found (field asObject "extensions" t))
      src <- firstJust (map (found . field asIndex "source") (t : mapMaybe asObject others))
      guard (src < V.length (list "images" root))
      Just src

-- | A material, and how its pictures lie on a surface. Second Life has one UV map for each surface and no Mapping node.
data Paint = Paint
  { paintMaterial :: !Material
  , paintUvMap    :: !Int     -- ^ the UV map of its first picture
  , paintMoved    :: !Bool    -- ^ a Mapping node moves, turns or scales one of its pictures
  , paintMixed    :: !Bool    -- ^ another picture uses another UV map
  }

-- | The pictures are those of the textures.
readMaterial :: V.Vector Int -> Int -> Value -> Paint
readMaterial pictures i v = Paint material uvMap (any isMoved shown) (any ((/= uvMap) . uvMapOf) shown)
  where
    o         = fromMaybe KM.empty (asObject v)
    pbr       = fromMaybe KM.empty (field' "pbrMetallicRoughness" o)
    colourMap = field' "baseColorTexture" pbr
    field' key from = found (field asObject key from)
    slots     = [colourMap, field' "normalTexture" o, field' "metallicRoughnessTexture" pbr, field' "emissiveTexture" o]
    shown     = [ m | Just m <- slots, picture (Just m) >= 0 ]
    uvMap     = maybe 0 uvMapOf (listToMaybe (shown ++ catMaybes slots))
    unit d key from = maybe d (min 1 . max 0) (found (field asNumber key from))
    colour    = case found (field (asNumbers 4) "baseColorFactor" pbr) of
      Just [r, g, b, a] -> (clamp r, clamp g, clamp b, clamp a)
      _                 -> (1, 1, 1, 1)
    glow      = case found (field (asNumbers 3) "emissiveFactor" o) of
      Just [r, g, b] -> Vec3 (clamp r) (clamp g) (clamp b)
      _              -> Vec3 0 0 0
    clamp     = min 1 . max 0
    picture m = fromMaybe (-1) ((pictures V.!?) =<< found . field asIndex "index" =<< m)
    material  = Material
      { materialName      = fromMaybe ("Material " <> T.pack (show (i + 1))) (nameIn o)
      , materialColour    = colour
      , materialMetallic  = unit 1 "metallicFactor" pbr
      , materialRoughness = unit 1 "roughnessFactor" pbr
      , materialEmissive  = glow
      , materialAlpha     = case found (field asText "alphaMode" o) of
          Just "MASK"  -> Mask (unit 0.5 "alphaCutoff" o)
          Just "BLEND" -> Blend
          _            -> Opaque
      , materialTwoSided  = found (field asBool "doubleSided" o) == Just True
      , materialColourMap = picture colourMap
      , materialNormalMap = picture (field' "normalTexture" o)
      , materialRoughMap  = picture (field' "metallicRoughnessTexture" pbr)
      , materialGlowMap   = picture (field' "emissiveTexture" o) }

-- | What a Mapping node in front of a picture became.
mappingOf :: JsonObject -> Maybe JsonObject
mappingOf m = found . field asObject "KHR_texture_transform" =<< found (field asObject "extensions" m)

uvMapOf :: JsonObject -> Int
uvMapOf m = fromMaybe 0 (firstJust [found . field asIndex "texCoord" =<< mappingOf m, found (field asIndex "texCoord" m)])

-- | Does the picture look different without its Mapping node? Pictures repeat, so a move by whole pictures changes nothing.
isMoved :: JsonObject -> Bool
isMoved m = case mappingOf m of
  Nothing -> False
  Just t  -> fromMaybe True $ do
    offset <- orElse [0, 0] (field (asNumbers 2) "offset" t)
    turn   <- orElse 0 (field asNumber "rotation" t)
    scale  <- orElse [1, 1] (field (asNumbers 2) "scale" t)
    Just (not (all (\x -> near x (fromInteger (round x))) offset && near turn 0 && all (near 1) scale))
  where near a b = abs (a - b) < 1e-4

-- | A picture as it lies in the file, and its name if its bytes could not be had.
readPicture :: Tables -> (Text -> Maybe BS.ByteString) -> Int -> Value -> (Image, Maybe Text)
readPicture tables beside i v = (Image name mime (fromMaybe BS.empty bytes) w h, if isJust bytes then Nothing else Just name)
  where
    o     = fromMaybe KM.empty (asObject v)
    uri   = found (field asText "uri" o)
    file  = [ either (const (tidy 200 u)) T.pack (siblingPath u) | Just u <- [uri], not (isData u) ]     -- as it is called on disk
    name  = fromMaybe ("Picture " <> T.pack (show (i + 1))) (firstJust (nameIn o : map Just file))
    bytes = case uri of
      Just u | isData u  -> dataBytes u
             | otherwise -> either (const Nothing) (const (beside u)) (siblingPath u)
      Nothing            -> viewBytes tables =<< found (field asIndex "bufferView" o)
    (seen, w, h) = pictureHeader (fromMaybe BS.empty bytes)
    mime  = if T.null seen then maybe "" (tidy 100) (found (field asText "mimeType" o)) else seen

-- | What the file holds besides surfaces. Counted over the meshes that are placed.
unusedThings :: JsonObject -> [Value] -> Unused
unusedThings root meshes = Unused
  { unusedAnimations = V.length (list "animations" root)
  , unusedShapeKeys  = total (V.length . list "targets")
  , unusedCameras    = V.length (list "cameras" root)
  , unusedLights     = maybe 0 (V.length . list "lights") (found . field asObject "KHR_lights_punctual" =<< found (field asObject "extensions" root))
  , unusedColours    = length [ () | ps <- parts, any ((> 0) . named "COLOR_") ps ]
  , unusedUvMaps     = total (\p -> max 0 (named "TEXCOORD_" p - 1))
  , unusedLines      = length [ () | ps <- parts, p <- ps, Just m <- [modeOf p], m < 4 ] }
  where
    parts      = [ mapMaybe asObject (V.toList (primitivesOf m)) | m <- meshes ]
    total f    = sum [ maximum (0 : map f ps) | ps <- parts ]
    named start p = length [ () | Just a <- [found (field asObject "attributes" p)], k <- KM.keys a, start `T.isPrefixOf` K.toText k ]
