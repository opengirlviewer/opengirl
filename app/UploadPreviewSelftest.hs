{-# LANGUAGE OverloadedStrings #-}
-- | The pictures of the upload window (Viewer.Upload.Preview over engine/upload_preview.cpp).
--
-- 1. The structs: what Haskell writes and what the C++ compiler reads are the same numbers.
-- 2. Small pictures with a known answer: a box has its outline where our own arithmetic puts it, the red corner of a
--    texture lands top left (also when it comes from a file), near hides far, and a fitted view shows the whole model in
--    the middle.
-- 3. The model as it was read and the same model read back from the bytes that will be sent give the same picture. Every
--    level shows the right faces. A physics shape of several pieces has several colours, a wrap is blue.
-- 4. The outside of random points has no hole and leaves no point outside.
-- 5. Damaged models, wrong numbers and sizes that are far too large become a sentence and never a crash. A drawing stops
--    when another thread asks for it.
-- 6. Pictures in a model: PNGs of every kind with every pixel known, a JPEG in scans, and files that want all the memory or
--    all the time there is, that are cut off, or that are no picture. Another reader of pictures has to see the same.
-- 7. --neg-...: something is bent the way a bug would bend it, and the test must FAIL. A good run tries all of them.
-- 8. --set <folder>: models made by Blender, one line for each. --out <folder>: their pictures as .ppm.
--
-- Exit 0 = good, 1 = something is wrong, 3 = this program crashed or the set is not there.
module Main (main) where

import qualified Codec.Picture as P
import Control.Concurrent (forkIO, killThread, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.DeepSeq (force)
import Control.Exception (SomeException, catch, evaluate, fromException, throwIO, try)
import Control.Monad (forM, forM_, forever, unless, when)
import Data.Bits (shiftR, xor, (.&.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import Data.Graph (buildG, components)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Int (Int32)
import Data.List (foldl1', isPrefixOf, nub, sort, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (isNothing)
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import Data.Word (Word8)
import Foreign (Ptr, allocaArray, allocaBytes, nullPtr, peekArray, plusPtr)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Conc (ThreadId, ThreadStatus(..), listThreads, threadStatus)
import GHC.Float (double2Float, float2Double)
import Numeric (showFFloat)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, listDirectory)
import System.Environment (getArgs)
import System.Exit (ExitCode(..), exitWith)
import System.FilePath (takeBaseName, takeExtension, (</>))
import System.IO (BufferMode(LineBuffering), hSetBuffering, hSetEncoding, stdout, utf8)
import System.Timeout (timeout)

import Viewer.Upload.Encode
import Viewer.Upload.Glb (defaultLimits, readGlb, readModelFile)
import Viewer.Upload.Model hiding (Kind)
import Viewer.Upload.Picture (pictureHeader)
import Viewer.Upload.Plan
import Viewer.Upload.Preview
import Viewer.Upload.Rig (usualRig)
import Viewer.Upload.Wrap (wrapOf)

-- | What is bent, and the rule that has to notice it.
data Bend = NoBend | FlipV | Shift | Mirror | Rows
  deriving (Show, Eq, Enum, Bounded)

bends :: [(String, Bend, [String])]
bends = [("--neg-flipv", FlipV, ["texture", "the same"]), ("--neg-shift", Shift, ["layout"]), ("--neg-mirror", Mirror, ["texture", "the same"]), ("--neg-rows", Rows, ["pictures"])]

-- ------------------------------------------------------------------------------------------------ 1. the structs

foreign import ccall unsafe "upload_preview_echo"
  c_echo :: Int32 -> Ptr () -> Ptr Double -> IO Int32

-- | Every field holds a number of its own, and the C++ compiler has to find each of them in its place. The bend is what
-- a forgotten field would do.
layout :: Bend -> IO [String]
layout how = do
  part     <- fields 0 partSize 20 $ \p go -> pokePart p (PreviewPart (own 0 6) (own 6 6) (own 12 4) (VS.fromList [1, 2, 3]) (Affine 1 2 3 4 5 6 7 8 9 10 11 12) (OverlayIn 0 0 0) False) 13 go
  material <- fields 1 materialSize 15 $ \p go -> pokeMaterial p (PreviewMaterial (0.5, 0.25, 0.125, 0.75) (2, 3, 4) 0.375 0.625 (Mask 0.875) (Just (Texture 1 2 (VS.replicate 8 9)))) go
  view     <- fields 2 viewSize 13 $ \p go -> pokeView p (PreviewView 1 2 3 (Vec3 4 5 6) (FieldOfView 7) 8 9 10 11 [WithGround, WithDensity]) >> go
  focal    <- fields 2 viewSize 13 $ \p go -> pokeView p (PreviewView 1 2 3 (Vec3 4 5 6) (FocalPixels 7) 8 9 10 11 []) >> go
  (size, stats) <- allocaBytes 256 (\p -> (,) <$> c_echo 3 p nullPtr <*> peekStats (p `plusPtr` shift))
  let begin = take 1 (snd part)
  pure (concat
    [ [ "layout: a part has " ++ show (fst part) ++ " bytes" | fst part /= partSize ]
    , [ "layout: a material has " ++ show (fst material) ++ " bytes" | fst material /= materialSize ]
    , [ "layout: a view has " ++ show (fst view) ++ " bytes" | fst view /= viewSize ]
    , [ "layout: the numbers at the end have " ++ show size ++ " bytes" | fromIntegral size /= statsSize ]
    , [ "layout: part " ++ show (snd part) | take 3 (snd part) /= concat [ [a, a + 24, a + 48] | a <- begin ] || any (< 65536) (take 4 (snd part)) || drop 4 (snd part) /= [2, 1] ++ [1 .. 12] ++ [13, 1] ]
    , [ "layout: material " ++ show (snd material) | drop 1 (snd material) /= [1, 2, 0.5, 0.25, 0.125, 0.75, 2, 3, 4, 0.375, 0.625, 0.875, 1, 0] || any (< 65536) (take 1 (snd material)) ]
    , [ "layout: view " ++ show (snd view) | snd view /= [1, 2, 3, 4, 5, 6, 7, 0, 8, 9, 10, 11, 10] ]
    , [ "layout: view with a focal length " ++ show (snd focal) | snd focal /= [1, 2, 3, 4, 5, 6, 0, 7, 8, 9, 10, 11, 0] ]
    , [ "layout: stats " ++ show stats | stats /= PreviewStats 1 2 3 4 5 6 7 (Vec3 8 9 10) (Vec3 11 12 13) ] ])
  where
    shift = if how == Shift then 8 else 0
    many = VS.fromList [1 .. 16] :: VS.Vector Float
    own from count = VS.slice from count many
    fields :: Int32 -> Int -> Int -> (Ptr () -> IO (Int, [Double]) -> IO (Int, [Double])) -> IO (Int, [Double])
    fields what size count fill = allocaBytes (size + 64) $ \p -> allocaArray count $ \out ->
      fill p ((,) . fromIntegral <$> c_echo what (p `plusPtr` shift) out <*> peekArray count out)

-- ------------------------------------------------------------------------------------------------ 2. small pictures

-- | A box by its middle and half its sides.
box :: Look -> Vec3 -> Vec3 -> PreviewPart
box look (Vec3 x y z) (Vec3 a b c) = PreviewPart
  { previewPositions = VS.fromList (concat [ map double2Float [x + i * a, y + j * b, z + k * c] | k <- [-1, 1], j <- [-1, 1], i <- [-1, 1] ])
  , previewNormals = VS.empty, previewUvs = VS.empty
  , previewIndices = VS.fromList [0,1,5, 0,5,4, 3,2,6, 3,6,7, 1,3,7, 1,7,5, 2,0,4, 2,4,6, 4,5,7, 4,7,6, 2,3,1, 2,1,0]
  , previewWorld = identity, previewLook = look, previewWorn = False }

-- | A square of 2 m that looks towards the front, for a texture.
board :: Look -> PreviewPart
board look = PreviewPart
  { previewPositions = VS.fromList (concat [ [x, 0, z] | (x, z) <- corners ]), previewNormals = VS.empty
  , previewUvs = VS.fromList (concat [ [(x + 1) / 2, (z + 1) / 2] | (x, z) <- corners ])
  , previewIndices = VS.fromList [0, 1, 2, 0, 2, 3], previewWorld = identity, previewLook = look, previewWorn = False }
  where corners = [(-1, -1), (1, -1), (1, 1), (-1, 1)]

bent :: Bend -> PreviewPart -> PreviewPart
bent how part = case how of
  FlipV  -> part { previewUvs = VS.imap (\i x -> if odd i then 1 - x else x) (previewUvs part) }
  Mirror -> part { previewWorld = compose (Affine (-1) 0 0 0  0 1 0 0  0 0 1 0) (previewWorld part) }
  _      -> part

coloured :: Float -> Float -> Float -> PreviewMaterial
coloured r g b = PreviewMaterial (r, g, b, 1) (0, 0, 0) 0 1 Opaque Nothing

-- | From the front, 4 m away, 480 pixels for 1 m at 1 m, on nothing.
front :: PreviewView
front = PreviewView 0 0 4 (Vec3 0 0 0) (FocalPixels 480) 320 240 4 4 [WithoutBackground]

drawn :: PreviewView -> [PreviewPart] -> [PreviewMaterial] -> IO (Either T.Text PreviewResult)
drawn view parts materials = newCancel >>= \cancel -> drawPreview cancel view parts materials

-- | Red, green, blue and alpha of one pixel.
pixel :: PreviewResult -> Int -> Int -> [Int]
pixel r x y = [ maybe 0 fromIntegral (resultPixels r VS.!? (4 * (y * resultWidth r + x) + c)) | c <- [0 .. 3] ]

-- | Where our own arithmetic puts a point: pixels from the left and from the top.
seenAt :: PreviewView -> Vec3 -> (Double, Double)
seenAt view (Vec3 x y z) = (fromIntegral (viewWidth view) / 2 + focal * along right / deep, fromIntegral (viewHeight view) / 2 - focal * along up / deep)
  where
    Vec3 tx ty tz = viewTarget view
    (sy, cy, sp, cp) = (sin (viewYaw view), cos (viewYaw view), sin (viewPitch view), cos (viewPitch view))
    right = (cy, sy, 0)
    up    = (-(sy * sp), cy * sp, cp)
    deep  = viewDistance view + along (-(sy * cp), cy * cp, -sp)
    along (a, b, c) = a * (x - tx) + b * (y - ty) + c * (z - tz)
    focal = case viewLens view of { FocalPixels f -> f; FieldOfView a -> fromIntegral (viewHeight view) / 2 / tan (a / 2) }

-- | The area inside a ring around some points.
areaAround :: [(Double, Double)] -> Double
areaAround points = abs (sum (zipWith cross ring (drop 1 ring ++ take 1 ring))) / 2
  where
    ring = let start = foldl1' min points in start : takeWhile (/= start) (drop 1 (iterate next start))
    next p = foldl1' (\q r -> if turn p q r < 0 then r else q) (filter (/= p) points)
    turn (px, py) (qx, qy) (rx, ry) = (qx - px) * (ry - py) - (qy - py) * (rx - px)
    cross (a, b) (c, d) = a * d - b * c

-- | A box has its outline where it must be, from the front and from anywhere else.
outlines :: IO [String]
outlines = concat <$> mapM one [ (yaw, pitch, lens) | (yaw, pitch) <- outlineAngles, lens <- [FocalPixels 480, FieldOfView 0.45] ]
  where
    one (yaw, pitch, lens) = do
      let view = front { viewYaw = yaw, viewPitch = pitch, viewTarget = Vec3 0.1 0.05 (-0.08), viewLens = lens }
          ends = [ seenAt view (Vec3 (0.5 * i) (0.3 * j) (0.7 * k)) | i <- [-1, 1], j <- [-1, 1], k <- [-1, 1] ]
          name = "outline: from " ++ show (yaw, pitch, lens) ++ " "
      got <- drawn view [box (Surface (-1)) (Vec3 0 0 0) (Vec3 0.5 0.3 0.7)] []
      pure (case got of
        Left why -> [name ++ T.unpack why]
        Right r  ->
          let solid   = [ (x, y) | y <- [0 .. resultHeight r - 1], x <- [0 .. resultWidth r - 1], pixel r x y !! 3 >= 128 ]
              ink     = fromIntegral (sum [ pixel r x y !! 3 | y <- [0 .. resultHeight r - 1], x <- [0 .. resultWidth r - 1] ]) / 255 :: Double
              edge f g = f (map (fromIntegral . g) solid) :: Double
              edges   = [ edge minimum fst - minimum (map fst ends), edge maximum fst + 1 - maximum (map fst ends), edge minimum snd - minimum (map snd ends), edge maximum snd + 1 - maximum (map snd ends) ]
              wanted  = areaAround ends
          in if null solid then [name ++ "there is nothing"] else
             [ name ++ "its edges are off by " ++ show edges ++ " pixels" | any ((> 1.01) . abs) edges ]
             ++ [ name ++ "it covers " ++ show ink ++ " pixels instead of " ++ show wanted | abs (ink - wanted) > 0.01 * wanted ])

outlineAngles :: [(Double, Double)]
outlineAngles = [(0, 0), (0.6, 0.32), (pi / 2, 0), (2.4, -0.7), (-1.1, 1.2)]

-- | A fitted view shows the whole model in the middle, and large, wherever it stands and whatever shape the picture has.
fits :: IO [String]
fits = concat <$> mapM one [ (w, h, yaw, pitch) | (w, h) <- [(320, 240), (150, 300), (400, 100)], (yaw, pitch) <- outlineAngles ]
  where
    one (w, h, yaw, pitch) = do
      let parts = [box (Surface (-1)) (Vec3 5 (-3) 2) (Vec3 0.4 0.2 0.9)]
          name  = "fit: " ++ show w ++ " x " ++ show h ++ " from " ++ show (yaw, pitch) ++ " "
      got <- fitPreview (usualView w h) { viewYaw = yaw, viewPitch = pitch, viewFlags = [WithoutBackground] } parts >>= either (pure . Left) (\v -> drawn v parts [])
      pure (case got of
        Left why -> [name ++ T.unpack why]
        Right r  -> case [ (x, y) | y <- [0 .. h - 1], x <- [0 .. w - 1], pixel r x y !! 3 >= 128 ] of
          []    -> [name ++ "shows nothing"]
          solid -> let part f size = fromIntegral (maximum (map f solid) - minimum (map f solid) + 1) / fromIntegral size :: Double
                       off f size  = abs (fromIntegral (maximum (map f solid) + minimum (map f solid) + 1) / 2 - fromIntegral size / 2) / fromIntegral size :: Double
                       fill        = max (part fst w) (part snd h)
                   in [ name ++ "fills " ++ percent fill ++ " and lies " ++ percent (max (off fst w) (off snd h)) ++ " beside the middle" | fill < 0.6 || fill > 0.9 || max (off fst w) (off snd h) > 0.08 ])

-- | A texture of four colours: red top left, green top right, blue bottom left, yellow bottom right.
quarters :: Int -> Texture
quarters side = Texture side side (VS.fromList (concat [ quarter (2 * x < side) (2 * y < side) | y <- [0 .. side - 1], x <- [0 .. side - 1] ]))

quarter :: Bool -> Bool -> [Word8]
quarter left top = case (left, top) of
  (True, True)   -> [230, 20, 20, 255]
  (False, True)  -> [20, 190, 20, 255]
  (True, False)  -> [30, 30, 230, 255]
  (False, False) -> [230, 210, 20, 255]

corners4 :: Bend -> IO [String]
corners4 how = do
  got <- drawn front [bent how (board (Surface 0))] [(coloured 1 1 1) { previewTexture = Just (quarters 8) }]
  pure (case got of
    Left why -> ["texture: " ++ T.unpack why]
    Right r  -> let seen = [ colourOf (pixel r x y) | (x, y) <- [(100, 60), (220, 60), (100, 180), (220, 180)] ]
                in [ "texture: top left, top right, bottom left, bottom right are " ++ unwords seen | seen /= ["red", "green", "blue", "yellow"] ])

-- | A sign in a .glb, seen from its front. In such a file the first pixel of a picture is its top left corner and lies at
-- the UV 0 0, so this shows whether the way from the file to the screen turns a picture over: right after reading, and
-- after it went through the asset.
sign :: IO [String]
sign = case readGlb defaultLimits (B8.pack "glTF" <> whole) of
  Left finding     -> pure ["sign: it is not read: " ++ show (findingKind finding)]
  Right (scene, _) -> do
    materials <- readMaterials scene
    concat <$> forM [("as it was read", Right (fst (sceneParts scene))), ("as it is sent", planParts (makePlan usualRig scene) HighBlock)] (\(name, made) -> do
      got <- either (pure . Left) (\parts -> drawn front parts materials) made
      pure (case got of
        Left why -> ["sign: " ++ name ++ ": " ++ T.unpack why]
        Right r  -> let seen = [ colourOf (pixel r x y) | (x, y) <- [(100, 60), (220, 60), (100, 180), (220, 180)] ]
                    in [ "sign: " ++ name ++ " top left, top right, bottom left, bottom right are " ++ unwords seen | seen /= ["red", "green", "blue", "yellow"] ]))
  where
    whole  = built (B.word32LE 2 <> B.word32LE (fromIntegral (28 + BS.length json + BS.length bin)) <> chunk "JSON" json <> chunk "BIN\0" bin)
    chunk kind bytes = B.word32LE (fromIntegral (BS.length bytes)) <> B.byteString (B8.pack kind) <> B.byteString bytes
    built  = BL.toStrict . B.toLazyByteString
    fill c bytes = bytes <> B8.replicate (negate (BS.length bytes) `mod` 4) c
    png    = BL.toStrict (P.encodePng (P.generateImage (\x y -> case quarter (x < 16) (y < 16) of { [r, g, b, _] -> P.PixelRGB8 r g b; _ -> P.PixelRGB8 0 0 0 }) 32 32))
    -- Y is up here, and the front looks along Z.
    bin    = fill '\0' (built (foldMap B.floatLE [-1, -1, 0, 1, -1, 0, 1, 1, 0, -1, 1, 0, 0, 1, 1, 1, 1, 0, 0, 0] <> foldMap B.word16LE [0, 1, 2, 0, 2, 3] <> B.byteString png))
    json   = fill ' ' (B8.pack (concat
      [ "{\"asset\":{\"version\":\"2.0\"},\"scene\":0,\"scenes\":[{\"nodes\":[0]}],\"nodes\":[{\"name\":\"Sign\",\"mesh\":0}]"
      , ",\"meshes\":[{\"primitives\":[{\"attributes\":{\"POSITION\":0,\"TEXCOORD_0\":1},\"indices\":2,\"material\":0}]}]"
      , ",\"materials\":[{\"name\":\"Sign\",\"pbrMetallicRoughness\":{\"baseColorTexture\":{\"index\":0},\"metallicFactor\":0}}],\"textures\":[{\"source\":0}]"
      , ",\"images\":[{\"bufferView\":3,\"mimeType\":\"image/png\"}],\"buffers\":[{\"byteLength\":", show (BS.length bin), "}]"
      , ",\"bufferViews\":[{\"buffer\":0,\"byteLength\":48},{\"buffer\":0,\"byteOffset\":48,\"byteLength\":32},{\"buffer\":0,\"byteOffset\":80,\"byteLength\":12}"
      , ",{\"buffer\":0,\"byteOffset\":92,\"byteLength\":", show (BS.length png), "}]"
      , ",\"accessors\":[{\"bufferView\":0,\"componentType\":5126,\"count\":4,\"type\":\"VEC3\",\"min\":[-1,-1,0],\"max\":[1,1,0]}"
      , ",{\"bufferView\":1,\"componentType\":5126,\"count\":4,\"type\":\"VEC2\"},{\"bufferView\":2,\"componentType\":5123,\"count\":6,\"type\":\"SCALAR\"}]}" ]))

colourOf :: [Int] -> String
colourOf p = case p of
  [r, g, b, 255] | r > 2 * g && r > 2 * b -> "red"
                 | g > 2 * r && g > 2 * b -> "green"
                 | b > 2 * r && b > 2 * g -> "blue"
                 | r > 2 * b && g > 2 * b -> "yellow"
  _                                       -> show p

-- | Any thread may draw, also at the same time as others. The figure is made once and kept, so this has to come before
-- every other picture that shows it: here four threads want it at once.
together' :: IO [String]
together' = do
  waiting <- forM [1 .. 4 :: Int] $ \_ -> do
    done <- newEmptyMVar
    _    <- forkIO (try (drawn (usualView 300 200) { viewDistance = 5 } [box (Surface (-1)) (Vec3 0 0 0) (Vec3 0.5 0.5 0.5)] []) >>= putMVar done)
    pure done
  got <- mapM takeMVar waiting
  let pictures = [ resultPixels r | Right (Right r) <- got ]
  pure ([ "threads: one of them crashed: " ++ take 200 (show (e :: SomeException)) | Left e <- got ] ++ [ "threads: only " ++ show (length pictures) ++ " pictures of 4" | length pictures /= 4 ]
        ++ [ "threads: the pictures differ" | length (nub pictures) > 1 ])

-- | Near hides far, whichever comes first. With the switch for tests the last one wins, so the picture depends on it.
depth :: IO [String]
depth = do
  usual <- mapM (one []) [False, True]
  blind <- mapM (one [LastTriangleWins]) [False, True]
  pure ([ "depth: the middle and the side are " ++ show usual | usual /= [["red", "green"], ["red", "green"]] ]
        ++ [ "depth: without depth nothing changes: " ++ show blind | nub blind == [["red", "green"]] ])
  where
    one flags turned = do
      let two = [box (Surface 0) (Vec3 0 0 0) (Vec3 0.4 0.1 0.4), box (Surface 1) (Vec3 0 1 0) (Vec3 0.8 0.1 0.8)]
      got <- drawn front { viewFlags = WithoutBackground : flags } (if turned then reverse two else two) [coloured 0.8 0.02 0.02, coloured 0.02 0.8 0.02]
      pure (either (\why -> [T.unpack why]) (\r -> [colourOf (pixel r 160 120), colourOf (pixel r 90 120)]) got)

-- | The dark lines of the triangles can be seen on every material, on black leather and on glass too, but only when somebody asked for them. And a physics shape can be seen that lies
-- exactly on the model, as that of a crate does, but one inside the model only weakly.
marks :: IO [String]
marks = do
  dark    <- forM materials' $ \(name, material) -> do
    got <- drawn front { viewFlags = [WithoutBackground, WithWire] } [crate (Surface 0) 0.4] [material]
    pure [ "lines: on " ++ name ++ " a line is " ++ show by ++ " of 255 darker" | let by = either (const 0) (\r -> beside' grey r - grey (onLine r)) got, by < 15 ]
  glass   <- drawn front { viewFlags = [WithoutBackground, WithWire] } [crate (Surface 0) 0.4] [(coloured 0.5 0.6 0.7) { previewColour = (0.5, 0.6, 0.7, 0.1), previewAlpha = Blend }]
  pane    <- drawn front [board (Surface 0)] [(coloured 0.5 0.6 0.7) { previewColour = (0.5, 0.6, 0.7, 0.8), previewAlpha = Blend }]
  without <- blueness []
  onIt    <- blueness [crate Overlay 0.4]
  inside  <- blueness [crate Overlay 0.3]
  near'   <- leafy 1
  far'    <- leafy 400
  let solid = either (const (0, 0)) (\r -> (beside' cover r, cover (onLine r))) glass
      everywhere = either (const [0, 255]) (\r -> [ cover (pixel r x y) | x <- [50 .. 269], y <- [30 .. 209] ]) pane
      (shown, hidden) = (onIt - without, inside - without)
  pure (concat dark ++ [ "lines: on glass the ground and a line cover " ++ show solid | snd solid < fst solid + 40 ]
        ++ [ "lines: a pane of glass covers between " ++ show (minimum everywhere) ++ " and " ++ show (maximum everywhere) ++ " of 255" | maximum everywhere > minimum everywhere + 2 || minimum everywhere < 100 ]
        ++ [ "shape: on the sides of a crate it adds " ++ show shown ++ " of 255 blue" | shown < 32 ] ++ [ "shape: inside a crate it adds " ++ show hidden ++ " of 255 blue" | hidden < 5 || hidden >= 32 ]
        ++ [ "leaves: 37 of 100 are filled, but " ++ show near' ++ " from near and " ++ show far' ++ " from far away" | any (\share -> share < 34 || share > 41) [near', far'] ])
  where
    materials' = [ ("black", coloured 0.004 0.004 0.004), ("leather", coloured 0.03 0.015 0.01), ("cloth", coloured 0.05 0.25 0.2), ("white", coloured 0.9 0.9 0.9)
                 , ("dark metal", (coloured 0.02 0.02 0.02) { previewMetallic = 1, previewRoughness = 0.1 }) ]
    crate look half = box look (Vec3 0 0 0) (Vec3 half half half)
    -- The front of the crate is a square around the middle of the picture. The edge between its two triangles goes from the bottom left to the top right.
    onLine r     = pixel r 160 119
    -- Away from that edge, and from the same one on the back of a shape inside the crate.
    beside' f r  = (f (pixel r 140 110) + f (pixel r 180 130)) `quot` 2
    grey p       = sum (take 3 p) `quot` 3
    cover p      = p !! 3
    -- A board with a leaf on it that fills 6 of the 16 columns of its picture, once or so often that a picture is smaller than a pixel. How much of the board is filled, in percent.
    leafy often  = either (const 0) filled <$> drawn front [(board (Surface 0)) { previewUvs = VS.map (* often) (previewUvs (board (Surface 0))) }] [(coloured 1 1 1) { previewAlpha = Mask 0.5, previewTexture = Just leaf }]
    filled r     = sum [ cover (pixel r x y) | x <- [40 .. 279], y <- [20 .. 219] ] `quot` (480 * 255)
    leaf         = Texture 16 16 (VS.fromList (concat [ [40, 120, 30, if x < 6 then 255 else 0] | _ <- [1 .. 16 :: Int], x <- [0 .. 15 :: Int] ]))
    blueness more = either (const 0) (\r -> beside' (\p -> p !! 2 - p !! 0) r) <$> drawn front (crate (Surface 0) 0.4 : more) [coloured 0.35 0.2 0.1]

-- ------------------------------------------------------------------------------------------------ 3. read and sent

-- | A brick by its middle and half its sides, with a texture on each side.
brick :: Int -> Vec3 -> Vec3 -> Part
brick material (Vec3 x y z) (Vec3 a b c) = Part
  { partMaterial = material
  , partPositions = VS.fromList (concat [ map double2Float [x + i * a, y + j * b, z + k * c] | (quad, _) <- sides, n <- quad, let (i, j, k) = ends n ])
  , partNormals = VS.fromList (concat [ normal | (quad, normal) <- sides, _ <- quad ])
  , partUvs = VS.fromList (concat [ [0, 0, 1, 0, 1, 1, 0, 1] | _ <- sides ])
  , partJoints = VS.empty, partWeights = VS.empty
  , partIndices = VS.fromList (concat [ map (4 * s +) [0, 1, 2, 0, 2, 3] | s <- [0 .. 5] ]), partUnweighted = 0, partOverweight = 0 }
  where
    sides = [ ([0, 1, 5, 4], [0, -1, 0]), ([3, 2, 6, 7], [0, 1, 0]), ([1, 3, 7, 5], [1, 0, 0]), ([2, 0, 4, 6], [-1, 0, 0]), ([4, 5, 7, 6], [0, 0, 1]), ([2, 3, 1, 0], [0, 0, -1]) ] :: [([Int], [Float])]
    ends n = (if odd n then 1 else -1, if odd (n `quot` 2) then 1 else -1, if n >= 4 then 1 else -1)

-- | A desk that is turned and stretched, its mirror image, and a lamp with a lower level that shows only its foot. The
-- desk has an exact physics shape of its own.
room :: Scene
room = Scene
  { sceneObjects = V.fromList
      [ Object "Desk" 0 (fromTRS (Vec3 0 0 0) (Quat 0 0 (sin 0.2) (cos 0.2)) (Vec3 1 1.2 0.9)) (-1)
      , Object "Desk_PHYS" 3 (fromTRS (Vec3 0 0 0) (Quat 0 0 (sin 0.2) (cos 0.2)) (Vec3 1 1.2 0.9)) (-1)
      , Object "Other desk" 0 (fromTRS (Vec3 2.4 0.5 0) (Quat 0 0 0 1) (Vec3 (-1) 1 1)) (-1)
      , Object "Lamp" 1 (translation (Vec3 0.4 0 0.66)) (-1)
      , Object "Lamp_LOD1" 2 (translation (Vec3 0.4 0 0.66)) (-1) ]
  , sceneMeshes = V.fromList
      [ Mesh "desk" [brick 0 (Vec3 0 0 0.7) (Vec3 0.8 0.4 0.03), brick 1 (Vec3 (-0.7) 0 0.34) (Vec3 0.04 0.35 0.34), brick 1 (Vec3 0.3 0 0.34) (Vec3 0.3 0.35 0.3)]
      , Mesh "lamp" [brick 2 (Vec3 0 0 0.4) (Vec3 0.15 0.15 0.12), brick 3 (Vec3 0 0 0.14) (Vec3 0.03 0.03 0.14)]
      , Mesh "lamp far away" [brick 3 (Vec3 0 0 0.14) (Vec3 0.03 0.03 0.14)]
      , Mesh "desk as two blocks" [brick 0 (Vec3 0 0 0.7) (Vec3 0.8 0.4 0.03), brick 0 (Vec3 0.3 0 0.34) (Vec3 0.3 0.35 0.3)] ]
  , sceneMaterials = V.fromList [ kind "Wood" (0.9, 0.9, 0.9, 1) 0, kind "Paint" (0.1, 0.35, 0.5, 1) (-1), kind "Cloth" (0.8, 0.6, 0.2, 1) (-1), kind "Foot" (0.05, 0.05, 0.05, 1) (-1) ]
  , sceneImages = V.fromList [picture (BL.toStrict (P.encodePng (P.generateImage (\x y -> case quarter (x < 16) (y < 16) of { [r, g, b, _] -> P.PixelRGB8 r g b; _ -> P.PixelRGB8 0 0 0 }) 32 32)))]
  , sceneSkins = V.empty, sceneUnused = Unused 0 0 0 0 0 0 0 }
  where kind name colour map' = Material name colour 0 0.8 (Vec3 0 0 0) Opaque False map' (-1) (-1) (-1)

picture :: BS.ByteString -> Image
picture bytes = Image "quarters" "image/png" bytes 32 32

-- | The part of all pixels that differ by more than a twentieth of the scale in some colour.
different :: PreviewResult -> PreviewResult -> Double
different a b = fromIntegral (VS.length (VS.filter id (VS.generate count (\k -> or [ far (byte a k c) (byte b k c) | c <- [0 .. 3] ])))) / fromIntegral (max 1 count)
  where
    count = VS.length (resultPixels a) `quot` 4
    byte r k c = maybe 0 fromIntegral (resultPixels r VS.!? (4 * k + c)) :: Int
    far x y = abs (x - y) > 12

-- | Two pictures of the same thing, and the difference. The view fits the first one.
beside :: Int -> Int -> [PreviewPart] -> [PreviewPart] -> [PreviewMaterial] -> IO (Either String (PreviewResult, Double))
beside w h first second materials = do
  view <- fitPreview (usualView w h) first
  case view of
    Left why -> pure (Left (T.unpack why))
    Right v  -> do
      a <- drawn v first materials
      b <- drawn v second materials
      pure (either (Left . T.unpack) Right ((\p q -> (p, different p q)) <$> a <*> b))

-- | At most every two hundredth pixel may differ.
limit :: Double
limit = 0.005

readAndSent :: Bend -> IO [String]
readAndSent how = do
  let plan = makePlan usualRig room
      parts = fst (sceneParts room)
  materials <- readMaterials room
  case planParts plan HighBlock of
    Left why   -> pure ["the same: " ++ T.unpack why]
    Right sent -> do
      got <- beside 400 300 parts (map (bent how) sent) materials
      pure ([ "the same: " ++ show (map fst (planRefused plan)) ++ " is refused" | not (null (planRefused plan)) ]
            ++ [ "the same: " ++ show (length parts, length sent) ++ " parts instead of 8" | (length parts, length sent) /= (8, 8) ]
            ++ either (\why -> ["the same: " ++ why]) (\(_, off) -> [ "the same: " ++ percent off ++ " of the pixels differ" | off > limit ]) got)

percent :: Double -> String
percent x = showFFloat (Just 3) (100 * x) " %"

-- | Which materials and how many triangles each level of an asset shows, and what stands in for a level that is missing.
levels :: [String]
levels =
  [ "levels: " ++ show block ++ " shows " ++ show got ++ " instead of " ++ show wanted
  | (block, wanted) <- [(HighBlock, [(2, 12), (3, 12)]), (MediumBlock, [(3, 12)]), (LowBlock, [(3, 12)]), (LowestBlock, [(3, 12)])], let got = shownBy' block, got /= Right wanted ]
  ++ [ "levels: the exact shape of the desk is " ++ show solid | let solid = fmap (take 1 . map looks) (planParts plan PhysicsBlock), solid /= Right [(Overlay, 24)] ]
  ++ [ "levels: a skin is drawn" | planParts plan SkinBlock /= Right [] ]
  where
    plan = makePlan usualRig room
    looks part = (previewLook part, VS.length (previewIndices part) `quot` 3)
    -- The lamp is the only thing that is no wider than half a metre.
    shownBy' block = sort . concatMap (\part -> [ (k, snd (looks part)) | Surface k <- [previewLook part], k >= 2 ]) <$> planParts plan block

-- | Of a material only the colour and its picture go up, so nothing else is shown. A large picture is made smaller, and one
-- that is far too large is not read.
surfaces :: IO [String]
surfaces = do
  let quick m = first' (snd (sceneParts (with m)))
      ready m = first' <$> readMaterials (with m)
  full    <- ready none { materialColourMap = 0, materialNormalMap = 0, materialRoughMap = 0, materialGlowMap = 0 }
  broken  <- previewTexture <$> ready none { materialColourMap = 1 }
  large   <- previewTexture <$> ready none { materialColourMap = 2 }
  huge    <- previewTexture <$> ready none { materialColourMap = 3 }
  missing <- previewTexture <$> ready none { materialColourMap = 9 }
  pure [ "material: " ++ name | (name, False) <-
    [ ("nothing but the colour and its picture", (previewColour full, previewGlow full, previewMetallic full, previewRoughness full) == ((0.5, 1, 1, 1), (0, 0, 0), 0, 1)
                                                 && fmap textureWidth (previewTexture full) == Just 8)
    , ("a picture that cannot be read", isNothing broken)
    , ("a picture that is not read yet", isNothing (previewTexture (quick none { materialColourMap = 2 })))
    , ("a large texture", (textureWidth <$> large, textureHeight <$> large, take 4 . VS.toList . textureBytes <$> large, VS.length . textureBytes <$> large) == (Just 1024, Just 256, Just [200, 102, 51, 255], Just (4 * 1024 * 256)))
    , ("a texture that is far too large", isNothing huge), ("no texture at all", isNothing missing) ] ]
  where
    with m   = room { sceneMaterials = V.singleton m, sceneImages = V.fromList [flat 8 8, (flat 8 8) { imageBytes = "no picture" }, flat 2048 512, (flat 8 8) { imageWidth = 4097, imageHeight = 4096 }] }
    first' found = case found of { m : _ -> m; [] -> coloured 0 0 0 }
    none     = Material "" (0.5, 1, 1, 1) 0.75 0.5 (Vec3 3 2 1) Opaque False (-1) (-1) (-1) (-1)
    flat w h = Image "flat" "image/png" (BL.toStrict (P.encodePng (P.generateImage (\_ _ -> P.PixelRGB8 200 102 51) w h))) w h

-- | Something worn is drawn where the body stands, so it has neither a figure beside it nor a floor right under it; and a
-- body in another pose than the one the mesh was made for takes every point along.
worn :: IO [String]
worn = do
  let place z = translation (Vec3 0 0 z)
      skin raised = Skin (V.fromList ["mPelvis", "mTorso"]) (V.fromList [place (-1), place (-1.5)]) (V.fromList [place 1, place (1.5 + raised)])
      shirt = (brick 0 (Vec3 0 0 1.2) (Vec3 0.2 0.1 0.2)) { partJoints = VS.fromList (concat [ [0, 1, 0, 0] | _ <- [1 .. 24 :: Int] ]), partWeights = VS.fromList (concat [ [0.5, 0.5, 0, 0] | _ <- [1 .. 24 :: Int] ]) }
      scene raised = room { sceneObjects = V.singleton (Object "Shirt" 0 identity 0), sceneMeshes = V.singleton (Mesh "shirt" [shirt]), sceneSkins = V.singleton (skin raised) }
      highest part = maximum (0 : [ z | i <- [0 .. VS.length (previewPositions part) `quot` 3 - 1], let Vec3 _ _ z = applyPoint (previewWorld part) (rowOf (previewPositions part) i) ])
      tops raised = [ highest part | part <- fst (sceneParts (scene raised)) ]
      flat = [ (part { previewWorn = False }) | part <- fst (sceneParts (scene 0)) ]
  with    <- drawn (usualView 200 200) { viewDistance = 4, viewTarget = Vec3 0 0 1 } (fst (sceneParts (scene 0))) [coloured 1 1 1]
  without <- drawn (usualView 200 200) { viewDistance = 4, viewTarget = Vec3 0 0 1, viewFlags = [] } flat [coloured 1 1 1]
  ground  <- drawn (usualView 200 200) { viewDistance = 4, viewTarget = Vec3 0 0 1, viewFlags = [WithGround] } flat [coloured 1 1 1]
  figure  <- drawn (usualView 200 200) { viewDistance = 4, viewTarget = Vec3 0 0 1 } flat [coloured 1 1 1]
  pure ([ "worn: the shirt ends at " ++ show (tops 0, tops 0.4) | not (nearly (tops 0) [1.4] && nearly (tops 0.4) [1.6]) ]
        -- The plan sends a mesh on such bones as an ordinary object.
        ++ [ "worn: bones that nobody knows count as a body" | let hangs s = map previewWorn (fst (sceneParts s)), (hangs (scene 0), hangs (scene 0) { sceneSkins = V.singleton (skin 0) { skinJoints = V.fromList ["Bone", "Bone.001"] } }) /= ([True], [False]) ]
        ++ [ "worn: a figure stands beside it, or it has a floor" | fmap resultPixels with /= fmap resultPixels without ]
        ++ [ "worn: no floor lies under a chair" | fmap resultPixels ground == fmap resultPixels without ]
        ++ [ "worn: no figure stands beside a chair" | fmap resultPixels figure == fmap resultPixels ground ])
  where nearly a b = length a == length b && and (zipWith (\p q -> abs (p - q) < 0.0001) a b)

rowOf :: VS.Vector Float -> Int -> Vec3
rowOf table k = Vec3 (at 0) (at 1) (at 2)
  where at c = maybe 0 float2Double (table VS.!? (3 * k + c))

-- | Six bricks in a row, as six pieces.
sixPieces :: Either Refused Plan
sixPieces = planWith (Pieces [ VS.fromList (map double2Float (concat [ [x + 0.4 * i, 0.4 * j, 0.4 * k] | i <- [0, 1], j <- [0, 1], k <- [0, 1 + 0.2 * x] ])) | x <- [0 .. 5] ])
              (Mesh "row" [ brick 1 (Vec3 (x + 0.2) 0.2 0.2) (Vec3 0.2 0.2 0.2) | x <- [0 .. 5] ])

planWith :: Physics -> Mesh -> Either Refused Plan
planWith physics mesh = do
  let source = Source (Levels mesh Nothing Nothing Nothing) physics Nothing (V.map materialName (sceneMaterials room))
  asset <- encode source
  pure (Plan [Planned source asset [] []] [Placement "one" 0 (assetCentre asset) (Quat 0 0 0 1) (assetSize asset)] [])

-- | A model of 204,800 triangles in four faces comes back whole. The time is printed, because the window waits for it
-- each time the plan changes.
large' :: IO [String]
large' = case planWith (OneHull 11) (Mesh "four hills" [ hill k | k <- [0 .. 3] ]) of
  Left why   -> pure ["large: it is refused: " ++ show why]
  Right plan -> do
    _     <- evaluate (sum [ BS.length (assetBytes (plannedAsset p)) | p <- planAssets plan ])
    t0    <- getMonotonicTimeNSec
    parts <- evaluate (force (planParts plan HighBlock))
    t1    <- getMonotonicTimeNSec
    putStrLn ("  204,800 triangles read back from the bytes of the asset: " ++ showFFloat (Just 0) (fromIntegral (t1 - t0) / 1.0e6 :: Double) " ms")
    pure (case parts of
      Left why    -> ["large: " ++ T.unpack why]
      Right found -> [ "large: it comes back with " ++ show counts ++ " triangles" | let counts = map ((`quot` 3) . VS.length . previewIndices) found, counts /= replicate 4 51200 ])
  where
    hill k = let part = hillside 160 in Part
      { partMaterial = k, partPositions = VS.imap (\i x -> if i `rem` 3 == 0 then x + 5 * fromIntegral k else x) (previewPositions part)
      , partNormals = VS.empty, partUvs = VS.empty, partJoints = VS.empty, partWeights = VS.empty, partIndices = previewIndices part, partUnweighted = 0, partOverweight = 0 }

-- | The colours of a picture without a background: for each direction on the colour wheel, in steps of 30 degrees, the
-- part of all coloured pixels. Below a fiftieth it does not count.
hues :: PreviewResult -> [(Int, Double)]
hues r = [ (hue, part) | (hue, count) <- M.toList found, let part = fromIntegral count / fromIntegral (max 1 (sum (M.elems found))), part >= 0.02 ]
  where
    found = M.fromListWith (+) [ (hue, 1 :: Int) | k <- [0 .. VS.length (resultPixels r) `quot` 4 - 1], Just hue <- [hueOf [ maybe 0 fromIntegral (resultPixels r VS.!? (4 * k + c)) | c <- [0 .. 3] ]] ]
    hueOf p = case p of
      [red, green, blue, alpha] | alpha >= 20, most - least >= 60 -> Just (30 * (round (turned / 30 :: Double) `mod` 12))
        where
          (most, least) = (maximum [red, green, blue], minimum [red, green, blue]) :: (Int, Int)
          span' = fromIntegral (most - least)
          turned | most == red   = 60 * fromIntegral (green - blue) / span'
                 | most == green = 120 + 60 * fromIntegral (blue - red) / span'
                 | otherwise     = 240 + 60 * fromIntegral (red - green) / span'
      _ -> Nothing

physics' :: IO [String]
physics' = do
  pieces <- shape sixPieces
  wrap   <- shape (planWith (OneHull 11) (Mesh "ball" [ brick 1 (Vec3 0 0 0) (Vec3 0.4 0.4 0.4), brick 1 (Vec3 0.6 0 0) (Vec3 0.2 0.3 0.1) ]))
  single <- shape (planWith (Pieces [VS.fromList [0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 1]]) (Mesh "one piece" [brick 1 (Vec3 0.3 0.3 0.3) (Vec3 0.3 0.3 0.3)]))
  -- The exact shape of the desk lies where its object stands in the file. The writer gives it other normals.
  let bare parts = [ part { previewLook = Overlay, previewNormals = VS.empty } | part <- parts ]
  exact  <- case planParts (makePlan usualRig room) PhysicsBlock of
    Left why    -> pure (Left (T.unpack why))
    Right solid -> fmap snd <$> beside 400 300 (bare (concat [ objectParts room o | o <- V.toList (sceneObjects room), objectName o == "Desk_PHYS" ])) (bare (take 1 solid)) []
  pure ([ "physics: six pieces have the colours " ++ show pieces | either (const True) ((<= 4) . length . fst) pieces ]
        ++ [ "physics: the exact shape: " ++ either id ((++ " of the pixels differ") . percent) exact | either (const True) (> limit) exact ]
        ++ [ "physics: a wrap has the colours " ++ show wrap | not (blue wrap) ]
        ++ [ "physics: a single piece has the colours " ++ show single | not (blue single) ]
        ++ [ "physics: the pieces are " ++ show (fmap snd pieces) | fmap snd pieces /= Right (replicate 6 12) ])
  where
    blue got = case got of { Right (found, _) -> not (null found) && all ((`elem` [180, 210, 240]) . fst) found; Left _ -> False }
    shape made = case either (Left . show) (either (Left . T.unpack) Right . (`planParts` PhysicsBlock)) made of
      Left why    -> pure (Left why)
      Right parts -> do
        view <- fitPreview (usualView 400 200) { viewFlags = [WithoutBackground] } parts
        got  <- either (pure . Left) (\v -> drawn v parts []) view
        pure (either (Left . T.unpack) (\r -> Right (hues r, [ VS.length (previewIndices part) `quot` 3 | part <- parts ])) got)

-- ------------------------------------------------------------------------------------------------ 4. the outside of points

-- | Numbers that look random and are the same in every run.
numbers :: Int -> [Int]
numbers seed = map (\x -> (x `shiftR` 12) .&. 0xFFFFF) (drop 3 (iterate (\x -> (x * 6364136223846793005 + 1442695040888963407) `xor` (x `shiftR` 31)) (seed + 1)))

hulls :: [String]
hulls = take 3 (concatMap one [1 .. 400]) ++ [ "hull: " ++ name | (name, False) <- facts ]
  where
    one seed = case numbers seed of
      count : size : more ->
        let reach = case size `mod` 4 of { 0 -> 2; 1 -> 5; 2 -> 100; _ -> 65536 }      -- few places: many points in one plane or line
            spots = V.fromList (S.toList (S.fromList (threes (take (3 * (1 + count `mod` 60)) (map (`mod` reach) more)))))
        in map (("hull: " ++ show seed ++ " ") ++) (closed spots (hullOf spots))
      _ -> []
    threes (a : b : c : more) = Spot a b c : threes more
    threes _                  = []
    facts =
      [ ("no point at all", null (hullOf V.empty)), ("one point", null (hullOf (V.singleton (Spot 1 2 3))))
      , ("points in a line", null (hullOf (V.fromList [ Spot (3 * k) (5 * k) k | k <- [0 .. 9] ])))
      , ("a square in a plane has two triangles", length (hullOf (V.fromList [Spot 0 0 7, Spot 9 0 7, Spot 9 9 7, Spot 0 9 7, Spot 4 4 7])) == 2)
      , ("a cube with a point on every edge and side", length (closedCube 2) >= 12 && null (closed (cube 2) (closedCube 2)))
      , ("the largest cube", length (closedCube 65535) == 12 && null (closed (cube 65535) (closedCube 65535))) ]
    cube n = if n == 2 then V.fromList [ Spot x y z | x <- [0 .. 2], y <- [0 .. 2], z <- [0 .. 2] ] else V.fromList [ Spot x y z | x <- [0, n], y <- [0, n], z <- [0, n] ]
    closedCube n = hullOf (cube n)

-- | What is wrong with an outside: a point in front of a triangle, a side of a triangle without a neighbour, or no
-- triangle around points that span a body.
closed :: V.Vector Spot -> [(Int, Int, Int)] -> [String]
closed spots faces
  | not body && null faces = []
  | not body               = [ "a flat shape has a corner outside of its plane" | not (all ((== 0) . volume) [ (f, p) | f <- faces, p <- V.toList spots ]) ]
  | otherwise = [ "there is nothing around " ++ show spots | null faces ]
      ++ [ "a point lies outside" | any ((> 0) . volume) [ (f, p) | f <- faces, p <- V.toList spots ] ]
      ++ [ "there is a hole" | S.size sides /= 3 * length faces || any (\(a, b) -> S.notMember (b, a) sides) (S.toList sides) ]
  where
    sides = S.fromList [ e | (a, b, c) <- faces, e <- [(a, b), (b, c), (c, a)] ]
    -- They are all different, so the first two are two sides of nothing yet, and any other two may complete them.
    body  = case V.toList spots of
      a : b : later -> or [ det (minus b a) (minus c a) (minus d a) /= 0 | c <- later, d <- later ]
      _             -> False
    volume ((a, b, c), p) = let o = spot a in det (minus (spot b) o) (minus (spot c) o) (minus p o)
    spot i = maybe (Spot 0 0 0) id (spots V.!? i)
    minus (Spot a b c) (Spot x y z) = (a - x, b - y, c - z)
    det (a, b, c) (d, e, f) (g, h, i) = toInteger a * (toInteger e * toInteger i - toInteger f * toInteger h) - toInteger b * (toInteger d * toInteger i - toInteger f * toInteger g) + toInteger c * (toInteger d * toInteger h - toInteger e * toInteger g)

-- ------------------------------------------------------------------------------------------------ 5. hostile input

data Want = Refuses | Draws
  deriving (Show, Eq)

hostile :: [(String, Want, PreviewView, [PreviewPart], [PreviewMaterial])]
hostile =
  [ ("nothing at all", Draws, front, [], [])
  , ("a part without triangles", Draws, front, [one { previewIndices = VS.empty }], [])
  , ("a part without anything", Draws, front, [one { previewPositions = VS.empty, previewIndices = VS.empty }], [])
  , ("triangles without points", Refuses, front, [one { previewPositions = VS.empty }], [])
  , ("material 5 of 1", Refuses, front, [one { previewLook = Surface 5 }], [coloured 1 1 1])
  , ("material 1 of 1 beside a coloured overlay", Refuses, front, [one { previewLook = Surface 1 }, one { previewLook = OverlayIn 1 0 0 }], [coloured 1 1 1])
  , ("material -2", Refuses, front, [one { previewLook = Surface (-2) }], [coloured 1 1 1])
  , ("an index that is too large", Refuses, front, [one { previewIndices = VS.fromList [0, 1, 8] }], [])
  , ("the largest index there is", Refuses, front, [one { previewIndices = VS.fromList [0, 1, maxBound] }], [])
  , ("half a triangle", Refuses, front, [one { previewIndices = VS.fromList [0, 1] }], [])
  , ("half a point", Refuses, front, [one { previewPositions = VS.fromList [0, 0, 0, 1] , previewIndices = VS.fromList [0, 0, 0] }], [])
  , ("fewer normals than points", Refuses, front, [one { previewNormals = VS.replicate 21 1 }], [])
  , ("fewer UVs than points", Refuses, front, [one { previewUvs = VS.replicate 14 1 }], [])
  , ("more UVs than points", Refuses, front, [one { previewUvs = VS.replicate 24 1 }], [])
  , ("positions that are no numbers", Draws, front, [one { previewPositions = VS.map (const (0 / 0)) (previewPositions one) }], [])
  , ("one position without end", Draws, front, [one { previewPositions = previewPositions one VS.// [(4, 1 / 0)] }], [])
  , ("normals and UVs that are no numbers", Draws, front, [one { previewNormals = VS.replicate 24 (0 / 0), previewUvs = VS.replicate 16 (1 / 0), previewLook = Surface 0 }], [(coloured 1 1 1) { previewTexture = Just (quarters 4) }])
  , ("a place that is no number", Refuses, front, [one { previewWorld = translation (Vec3 (0 / 0) 0 0) }], [])
  , ("a place without end", Refuses, front, [one { previewWorld = translation (Vec3 0 (1 / 0) 0) }], [])
  , ("0 x 0 pixels", Refuses, front { viewWidth = 0, viewHeight = 0 }, [one], [])
  , ("9000 x 9000 pixels", Refuses, front { viewWidth = 9000, viewHeight = 9000 }, [one], [])
  , ("-5 x 10 pixels", Refuses, front { viewWidth = -5, viewHeight = 10 }, [one], [])
  , ("4294967297 x 1 pixels", Refuses, front { viewWidth = 4294967297, viewHeight = 1 }, [one], [])
  , ("1 x 1 pixel", Draws, front { viewWidth = 1, viewHeight = 1 }, [one], [])
  , ("3 samples", Refuses, front { viewSamples = 3 }, [one], [])
  , ("no threads", Draws, front { viewThreads = 0 }, [one], [])
  , ("a million threads", Draws, front { viewThreads = 1000000 }, [one], [])
  , ("a yaw that is no number", Refuses, front { viewYaw = 0 / 0 }, [one], [])
  , ("no field of view", Refuses, front { viewLens = FieldOfView 0 }, [one], [])
  , ("a lens turned round", Refuses, front { viewLens = FocalPixels (-480) }, [one], [])
    -- 20,000 triangles that each fill a large picture. An overlay throws no shadow, and shadows would take most of the time here.
  , ("a wall 10,000 times in one place", Refuses, front { viewWidth = 2048, viewHeight = 2048 }, [wall { previewIndices = VS.concat (replicate 10000 (previewIndices wall)) }], [])
  , ("that wall once", Draws, front { viewWidth = 2048, viewHeight = 2048 }, [wall], [])
  , ("an eye inside the box", Draws, front { viewDistance = 0 }, [one], [])
  , ("a texture with too few pixels", Refuses, front, [one { previewLook = Surface 0 }], [(coloured 1 1 1) { previewTexture = Just (Texture 8 8 (VS.replicate 255 9)) }])
  , ("a texture of 0 x 0", Refuses, front, [one { previewLook = Surface 0 }], [(coloured 1 1 1) { previewTexture = Just (Texture 0 0 VS.empty) }])
  , ("a texture of -1 x -1", Refuses, front, [one { previewLook = Surface 0 }], [(coloured 1 1 1) { previewTexture = Just (Texture (-1) (-1) (VS.replicate 4 9)) }])
  , ("a material of strange numbers", Draws, front, [one { previewLook = Surface 0 }], [PreviewMaterial (0 / 0, -5, 1 / 0, 7) (1 / 0, 0 / 0, -1) (0 / 0) (-3) (Mask (0 / 0)) Nothing]) ]
  where
    one  = box (Surface (-1)) (Vec3 0 0 0) (Vec3 0.5 0.5 0.5)
    wall = box (OverlayIn 1 0 0) (Vec3 0 0 0) (Vec3 100 0.01 100)

-- | Every hostile case ends as it should, and what does not depend on a drawing neither throws.
hostileRuns :: IO [String]
hostileRuns = do
  cases <- forM hostile $ \(name, want, view, parts, materials) -> do
    got  <- try (drawn view parts materials >>= either (evaluate . Left . T.length) (\r -> Right <$> evaluate (VS.foldl' (\so b -> so + fromIntegral b) (0 :: Int) (resultPixels r))))
    fitted <- try (fitPreview view parts >>= evaluate . either T.length (const 0))
    pure (case (got, fitted) of
      (Left e, _)            -> ["hostile: " ++ name ++ ": crashed: " ++ take 200 (show (e :: SomeException))]
      (_, Left e)            -> ["hostile: " ++ name ++ ": fitting crashed: " ++ take 200 (show (e :: SomeException))]
      (Right (Left _), _)    -> [ "hostile: " ++ name ++ ": is refused" | want == Draws ]
      (Right (Right _), _)   -> [ "hostile: " ++ name ++ ": is drawn" | want == Refuses ])
  skipped <- drawn front [(box (Surface (-1)) (Vec3 0 0 0) (Vec3 0.5 0.5 0.5)) { previewPositions = VS.replicate 24 (0 / 0) }] []
  -- A mesh of 204,800 triangles that is placed 41 times: 39 of them are just under the limit of 8,000,000.
  crowd   <- drawn front { viewSamples = 1 } (replicate 41 (hillside 320)) []
  -- Ten thousand objects with ten materials each, and one more: a wall of tiny squares.
  crumbs  <- drawn front { viewSamples = 1 } [ (hillside 1) { previewNormals = VS.replicate 12 1, previewUvs = VS.replicate 8 0, previewWorld = fromTRS (Vec3 (fromIntegral (k `rem` 316) * 0.01) 0 (fromIntegral (k `quot` 316) * 0.01)) (Quat 0 0 0 1) (Vec3 0.002 0.002 0.002) }
                                             | k <- [0 .. 100000 :: Int] ] []
  pure (concat cases
        ++ [ "hostile: of 100,001 parts " ++ show left ++ " are left out" | let left = fmap resultLeftOut crumbs, left /= Right 1 ]
        ++ [ "hostile: broken positions are not counted: " ++ show skipped' | let skipped' = fmap (statsSkipped . resultStats) skipped, skipped' /= Right 12 ]
        ++ [ "hostile: of 41 parts with 204,800 triangles each " ++ show left ++ " are left out" | let left = fmap resultLeftOut crowd, left /= Right 2 ])

-- | Assets, PNGs and JPEGs with a few wrong bytes, or cut off. They may be refused or not, but never throw. The result: how
-- many were tried, how many of them could still be read, and what is wrong.
damaged :: IO (Int, Int, [String])
damaged = do
  runs <- forM [1 .. 900] $ \seed -> do
    let bytesOf = hurt seed
        texture bytes = do
          let { bad = bytesOf bytes; (mime, w, h) = pictureHeader bad }
          found <- readMaterials room { sceneImages = V.singleton (Image "bad" mime bad w h) }
          evaluate (length [ () | Just t <- map previewTexture found, force t `seq` True ])
        plan' = plan { planAssets = [ p { plannedAsset = (plannedAsset p) { assetBytes = bytesOf (assetBytes (plannedAsset p)) } } | p <- planAssets plan ] }
    -- Whatever the bytes are, an answer has to come.
    got <- try (timeout 10000000 (case seed `mod` 3 of
      0 -> evaluate (length [ () | Right parts <- map (planParts plan') [HighBlock, LowBlock, PhysicsBlock], force parts `seq` True ])
      1 -> texture png
      _ -> texture jpeg))
    pure (case got of
      Left e          -> Left ("damaged: " ++ kindOf seed ++ " number " ++ show seed ++ " throws: " ++ take 200 (show (e :: SomeException)))
      Right Nothing   -> Left ("damaged: " ++ kindOf seed ++ " number " ++ show seed ++ " takes for ever")
      Right (Just n)  -> Right n)
  pure (length runs, length [ () | Right n <- runs, n > 0 ], take 3 [ why | Left why <- runs ])
  where
    kindOf seed = case seed `mod` 3 of { 0 -> "asset"; 1 -> "PNG"; _ -> "JPEG" } :: String
    plan = makePlan usualRig room
    png  = maybe BS.empty imageBytes (sceneImages room V.!? 0)
    jpeg = BL.toStrict (P.encodeJpeg (P.generateImage (\x y -> P.PixelYCbCr8 (fromIntegral (8 * x)) (fromIntegral (8 * y)) 90) 32 32))
    hurt :: Int -> BS.ByteString -> BS.ByteString
    hurt seed bytes = case numbers seed of
      how : at : value : more
        | how `mod` 5 == 0 -> BS.take (at `mod` max 1 (BS.length bytes)) bytes
        | otherwise        -> foldl' (\so (i, x) -> let (a, b) = BS.splitAt (i `mod` max 1 (BS.length bytes)) so in a <> BS.cons (fromIntegral x) (BS.drop 1 b)) bytes (take (1 + how `mod` 4) (zip (at : more) (value : drop 7 more)))
      _ -> bytes

-- ------------------------------------------------------------------------------------------------ 6. pictures from strangers

foreign import ccall unsafe "upload_preview_peak"
  c_peak :: IO Double

-- | Colour type, bits for each number, interlaced, width, height.
type Kind = (Int, Int, Bool, Int, Int)

-- | Every kind of PNG there is.
kinds :: [Kind]
kinds = [ (colour, deep, interlaced, w, h) | (colour, depths) <- [(0, [1, 2, 4, 8, 16]), (2, [8, 16]), (3, [1, 2, 4, 8]), (4, [8, 16]), (6, [8, 16])], deep <- depths
                                            , interlaced <- [False, True], (w, h) <- [(1, 1), (5, 3), (13, 11), (33, 17)] ]

channels :: Int -> Int
channels colour = case colour of { 2 -> 3; 4 -> 2; 6 -> 4; _ -> 1 }

-- | The numbers that stand in the file for one pixel, and what has to be seen there.
written :: Kind -> Int -> Int -> [Int]
written (colour, deep, _, _, _) x y = [ (3701 * x + 9103 * y + 5309 * k + 77 * x * y + 40503) .&. (2 ^ deep - 1) | k <- [1 .. channels colour] ]

mustShow :: Kind -> Int -> Int -> [Word8]
mustShow kind@(colour, deep, _, _, _) x y = case (colour, map level (written kind x y)) of
  (0, [g])       -> [g, g, g, 255]
  (2, [r, g, b]) -> [r, g, b, 255]
  (3, _)         -> case drop (sum (written kind x y)) (zip (colours deep) ([128, 0] ++ repeat 255)) of
                      ([r, g, b], a) : _ -> [r, g, b, a]
                      _                  -> [0, 0, 0, 0]
  (4, [g, a])    -> [g, g, g, a]
  (_, other)     -> other
  where level v = fromIntegral (if deep == 16 then v `shiftR` 8 else v * 255 `quot` (2 ^ deep - 1))

-- | A palette with one colour too few (but for 1 bit), so that a pixel can name one that is not there.
colours :: Int -> [[Word8]]
colours deep = [ map fromIntegral [10 + 3 * i, 255 - i, 7 * i] | i <- [0 .. max 2 (2 ^ deep - 1) - 1 :: Int] ]

-- | The encoder at hand writes neither palettes of 1 bit nor interlaced rows, so this is our own. The rows take turns with
-- the five ways to say what differs from their neighbours.
kindPng :: Kind -> BS.ByteString
kindPng kind@(colour, deep, interlaced, w, h) = pngOf w h deep colour interlaced (palette ++ [pngPiece "IDAT" (stored (BS.concat (concatMap pass passes)))])
  where
    palette = if colour == 3 then [pngPiece "PLTE" (BS.pack (concat (colours deep))), pngPiece "tRNS" (BS.pack [128, 0])] else []
    passes  = if interlaced then [(0, 0, 8, 8), (4, 0, 8, 8), (0, 4, 4, 8), (2, 0, 4, 4), (0, 2, 2, 4), (1, 0, 2, 2), (0, 1, 1, 2)] else [(0, 0, 1, 1)]
    pass (x0, y0, dx, dy)
      | x0 >= w   = []
      | otherwise = zipWith3 (filtered (max 1 (deep * channels colour `quot` 8))) (cycle [0 .. 4]) (BS.replicate (maximum (0 : map BS.length rows)) 0 : rows) rows
      where rows = [ packed [ (deep, v) | x <- [x0, x0 + dx .. w - 1], v <- written kind x y ] | y <- [y0, y0 + dy .. h - 1] ]

filtered :: Int -> Int -> BS.ByteString -> BS.ByteString -> BS.ByteString
filtered step how above row = BS.pack (fromIntegral how : [ fromIntegral (at row i - guess i) | i <- [0 .. BS.length row - 1] ])
  where
    at :: BS.ByteString -> Int -> Int
    at bytes i = maybe 0 fromIntegral (if i < 0 then Nothing else bytes BS.!? i)
    guess i = case how of
      0 -> 0
      1 -> a
      2 -> b
      3 -> (a + b) `quot` 2
      _ | abs (b - c) <= abs (a - c) && abs (b - c) <= abs (a + b - 2 * c) -> a
        | abs (a - c) <= abs (a + b - 2 * c)                               -> b
        | otherwise                                                        -> c
      where (a, b, c) = (at row (i - step), at above i, at above (i - step))

-- | Numbers of so many bits each, the highest bit first.
packed :: [(Int, Int)] -> BS.ByteString
packed values = BS.pack (eights (concat [ [ (v `shiftR` k) .&. 1 | k <- [n - 1, n - 2 .. 0] ] | (n, v) <- values ]))
  where
    eights []   = []
    eights bits = let (now, later) = splitAt 8 bits in fromIntegral (foldl' (\so b -> 2 * so + b) 0 (take 8 (now ++ repeat 0))) : eights later

-- | A PNG of these pieces. Nobody who reads them here looks at the check sums.
pngOf :: Int -> Int -> Int -> Int -> Bool -> [BS.ByteString] -> BS.ByteString
pngOf w h deep colour interlaced pieces = BS.concat ([BS.pack [137, 80, 78, 71, 13, 10, 26, 10], pngPiece "IHDR" (fromBuilder (B.word32BE (fromIntegral w) <> B.word32BE (fromIntegral h) <> foldMap (B.word8 . fromIntegral) [deep, colour, 0, 0, fromEnum interlaced]))]
                                                     ++ pieces ++ [pngPiece "IEND" BS.empty])

pngPiece :: BS.ByteString -> BS.ByteString -> BS.ByteString
pngPiece name bytes = BS.concat [fromBuilder (B.word32BE (fromIntegral (BS.length bytes))), name, bytes, BS.replicate 4 0]

fromBuilder :: B.Builder -> BS.ByteString
fromBuilder = BL.toStrict . B.toLazyByteString

-- | As zlib writes bytes that it does not pack.
stored :: BS.ByteString -> BS.ByteString
stored bytes = BS.concat ([BS.pack [0x78, 1]] ++ blocks bytes ++ [BS.replicate 4 0])
  where
    blocks b = let { (now, later) = BS.splitAt 65535 b; size = BS.length now } in
      fromBuilder (B.word8 (if BS.null later then 1 else 0) <> B.word16LE (fromIntegral size) <> B.word16LE (fromIntegral (65535 - size))) : now : (if BS.null later then [] else blocks later)

-- | Zeros, packed as well as zlib can: 13 bits say "258 bytes more like the last one", so 13 bytes are 2064 zeros.
bomb :: Int -> BS.ByteString
bomb count = BS.concat (BS.pack [0x78, 1] : lowFirst ([1, 1, 0] ++ [0, 0, 1, 1, 0, 0, 0, 0] ++ more) : replicate count (lowFirst (concat (replicate 8 more))))
  where
    more = [1, 1, 0, 0, 0, 1, 0, 1, 0, 0, 0, 0, 0] :: [Int]
    lowFirst []   = BS.empty
    lowFirst bits = let (now, later) = splitAt 8 bits in BS.cons (fromIntegral (sum (zipWith (*) now (iterate (* 2) 1)))) (lowFirst later)

-- | A grey JPEG that comes in several scans.
scans :: Int -> Int -> [BS.ByteString] -> BS.ByteString
scans w h parts = BS.concat ([ BS.pack [0xFF, 0xD8, 0xFF, 0xDB, 0, 0x43, 0], BS.replicate 64 8, BS.pack [0xFF, 0xC2, 0, 11, 8], fromBuilder (B.word16BE (fromIntegral h) <> B.word16BE (fromIntegral w)), BS.pack [1, 1, 0x11, 0]
                             , BS.pack ([0xFF, 0xC4, 0, 21, 0, 1, 1] ++ replicate 14 0 ++ [0, 6]) ] ++ concatMap (\bytes -> [begin, bytes]) parts ++ [BS.pack [0xFF, 0xD9]])
  where begin = BS.pack [0xFF, 0xDA, 0, 8, 1, 1, 0, 0, 0, 0]

-- | As a file has it: the kind and the size come from the first bytes.
asFile :: String -> BS.ByteString -> Image
asFile name bytes = let (mime, w, h) = pictureHeader bytes in Image (T.pack name) mime bytes w h

-- | Pictures whose every pixel we know.
known :: Bend -> IO [String]
known how = do
  pngs   <- forM kinds $ \kind@(_, _, _, w, h) -> do
    got <- readPicture (asFile "png" (kindPng kind))
    let rows = [ concat [ mustShow kind x y | x <- [0 .. w - 1] ] | y <- [0 .. h - 1] ]
        want = VS.fromList (concat (if how == Rows then reverse rows else rows))
    pure [ "PNG " ++ show kind ++ maybe " is refused" (const " looks different") got | fmap textureBytes got /= Just want ]
  clear  <- readPicture (asFile "clear" (pngOf 2 1 8 2 False [pngPiece "tRNS" (BS.pack [0, 10, 0, 20, 0, 30]), pngPiece "IDAT" (stored (BS.pack [0, 10, 20, 30, 40, 50, 60]))]))
  steps  <- readPicture (asFile "steps" (scans 8 8 [BS.pack [0xA8]]))
  -- What a picture leaves out must not show what was in our memory before, so another one of the same size goes first.
  _      <- readPicture (asFile "before" (BL.toStrict (P.encodeJpeg (P.generateImage (\x y -> P.PixelYCbCr8 (fromIntegral (x * y)) (fromIntegral (3 * x)) (fromIntegral (5 * y))) 64 64))))
  empty  <- readPicture (asFile "empty" (scans 64 64 []))
  pure (map ("pictures: " ++) (take 3 (concat pngs)
    ++ [ "one colour of a PNG is see-through: " ++ show (textureBytes <$> clear) | fmap (VS.toList . textureBytes) clear /= Just [10, 20, 30, 0, 40, 50, 60, 255] ]
    ++ [ "a JPEG in scans: " ++ show (VS.take 4 . textureBytes <$> steps) | fmap (VS.toList . textureBytes) steps /= Just (concat (replicate 64 [168, 168, 168, 255])) ]
    ++ [ "a JPEG without a scan is not of one colour" | maybe True (\t -> VS.fromList (concat (replicate (64 * 64) (VS.toList (VS.take 4 (textureBytes t))))) /= textureBytes t) empty ]))

-- | The same file as another reader of pictures sees it. A PNG has to be the same (with 16 bits within one level); a JPEG
-- nearly, because everybody rounds and smooths it in their own way.
asOthersSee :: Image -> IO [String]
asOthersSee image = do
  ours <- readPicture image
  pure (case (ours, P.convertRGBA8 <$> P.decodeImage (imageBytes image)) of
    (Nothing, Left _)  -> []
    (Nothing, Right _) -> wrong "is refused"
    (Just _, Left why) -> wrong ("is read, but others say " ++ take 80 why)
    (Just t, Right p)
      | (textureWidth t, textureHeight t) /= (P.imageWidth p, P.imageHeight p) -> wrong "has another size"
      | imageMime image == "image/png", most (apart t p) > 1                   -> wrong ("is off by " ++ show (most (apart t p)))
      | mean (apart t p) > 3                                                   -> wrong ("is off by " ++ showFFloat (Just 1) (mean (apart t p)) " on average")
      | otherwise                                                              -> [])
  where
    wrong what = ["pictures: " ++ T.unpack (imageName image) ++ " " ++ what]
    apart :: Texture -> P.Image P.PixelRGBA8 -> VS.Vector Int
    apart t p  = VS.zipWith (\a b -> abs (fromIntegral a - fromIntegral b)) (textureBytes t) (P.imageData p)
    most :: VS.Vector Int -> Int
    most       = VS.foldl' max 0
    mean :: VS.Vector Int -> Double
    mean all'  = fromIntegral (VS.foldl' (+) 0 all') / fromIntegral (max 1 (VS.length all'))

-- | Files that were made to do harm, or that went wrong on their way.
strangers :: [(String, Want, Image)]
strangers =
  [ ("a PNG that says 4096 x 4096 and has ten bytes", Refuses, asFile "" (pngOf 4096 4096 8 6 False [pngPiece "IDAT" (stored "0123456789")]))
  , ("a small PNG that unpacks to 1 GB", Refuses, asFile "" (pngOf 64 64 8 2 False [pngPiece "IDAT" (bomb 520223)]))
  , ("a large PNG that unpacks to 1 GB", Refuses, asFile "" (pngOf 4096 4096 8 2 False [pngPiece "IDAT" (bomb 520223)]))
  , ("a PNG with a piece that says it has 1 GB", Refuses, asFile "" (pngOf 8 8 8 0 False [BS.pack [64, 0, 0, 0], "IDAT", BS.replicate 99 0]))
  , ("a PNG that is cut off", Refuses, asFile "" (BS.take 300 png))
  , ("a PNG that is wider than we were told", Refuses, (asFile "" png) { imageWidth = 12 })
  , ("a JPEG with a million scans", Refuses, asFile "" (scans 512 512 (replicate 1000000 BS.empty)))
  , ("a PNG of eight million empty blocks", Refuses, asFile "" emptyBlocks)
  , ("a JPEG that is cut off", Refuses, asFile "" (BS.take (BS.length smoothJpeg * 3 `quot` 5) smoothJpeg))
  , ("a JPEG that ends after its header", Refuses, asFile "" (BS.dropEnd 2 (scans 64 64 [])))
  , ("a JPEG with something behind its end", Draws, asFile "" (smoothJpeg <> "something"))
  , ("a picture of another kind that says it is a PNG", Refuses, Image "" "image/png" "P6 2 1 255\n123456" 2 1)
  , ("no bytes", Refuses, Image "" "image/png" BS.empty 8 8) ]
  where png = kindPng (6, 8, False, 13, 11)

-- | Nothing comes out of an empty block, but before each one the reader builds its two tables again. Four of them are 5 bytes.
emptyBlocks :: BS.ByteString
emptyBlocks = pngOf 800 800 8 6 False [pngPiece "IDAT" (BS.pack [0x78, 1] <> BS.concat (replicate 2000000 (BS.pack [0x02, 0x08, 0x20, 0x80, 0])))]

-- | A smooth picture.
smoothJpeg :: BS.ByteString
smoothJpeg = BL.toStrict (P.encodeJpegAtQuality 90 (P.generateImage (\x y -> P.PixelYCbCr8 (fromIntegral (60 + 2 * x + y)) (fromIntegral (100 + x)) 120) 48 40))

-- | What is wrong with the answer to one of them. Refused means that nothing at all comes back, also no picture with too few bytes.
amiss :: Want -> Maybe Texture -> Maybe String
amiss want got = case (want, got) of
  (Refuses, Nothing) -> Nothing
  (Refuses, Just _)  -> Just "is read"
  (Draws, Nothing)   -> Just "is refused"
  (Draws, Just t)    -> if VS.length (textureBytes t) == 4 * textureWidth t * textureHeight t then Nothing else Just "is read, but with another number of bytes than its size needs"

-- | It goes first in a run, because it asks how much memory the program has ever had.
strangeRuns :: IO [String]
strangeRuns = do
  before <- c_peak
  runs   <- forM strangers $ \(name, want, image) -> do
    _   <- evaluate (BS.length (imageBytes image))
    t0  <- getMonotonicTimeNSec
    got <- try (readPicture image >>= evaluate . amiss want)
    t1  <- getMonotonicTimeNSec
    let ms = fromIntegral (t1 - t0) / 1.0e6 :: Double
    when (ms > 50) (putStrLn ("  " ++ name ++ ": " ++ showFFloat (Just 0) ms " ms"))
    pure ([ "pictures: " ++ name ++ " " ++ why | Just why <- [either (\e -> Just ("crashed: " ++ take 200 (show (e :: SomeException)))) id got] ]
          -- The limit of the engine, and three seconds for a busy computer.
          ++ [ "pictures: " ++ name ++ " takes too long: " ++ showFFloat (Just 1) (ms / 1000) " s" | ms > 5000 + 0.002 * fromIntegral (imageWidth image * imageHeight image) ])
  after  <- c_peak
  putStrLn ("  the most memory: " ++ showFFloat (Just 0) (before / 1048576) " MB before, " ++ showFFloat (Just 0) (after / 1048576) " MB after")
  others <- asOthersSee (asFile "a smooth JPEG" smoothJpeg)
  ended  <- concat <$> mapM endedInTheMiddle [("PNG", emptyBlocks), ("JPEG", scans 512 512 (replicate 1000000 BS.empty))]
  pure (concat runs ++ [ "pictures: too much memory" | after - before > 900 * 1048576 ] ++ others ++ ended
        ++ [ "pictures: 2 x 2 pixels in 4 bytes would not be noticed by " ++ show want | want <- [Refuses, Draws], isNothing (amiss want (Just (Texture 2 2 (VS.replicate 4 9)))) ])

-- | A file of a few thousand bytes can hold 800 triangles that each fill the picture, and ten thousand objects that show them. Of glass they cast no
-- shadow, so nothing slow comes before the lists of the tiles, and those would take gigabytes. The engine has to say so, soon and with little memory.
-- As many small triangles are no trouble ('hostileRuns' draws them). It asks for the most memory ever, so it stands behind 'strangeRuns'.
largeOnes :: IO [String]
largeOnes = do
  let sheet = (box (Surface 0) (Vec3 0 0 0) (Vec3 1 1 1)) { previewPositions = VS.fromList [-9, 0, -9, 9, 0, -9, 0, 0, 9], previewIndices = VS.concat (replicate 400 (VS.fromList [0, 1, 2, 0, 2, 1])) }
      glass = (coloured 1 1 1) { previewColour = (1, 1, 1, 0.5), previewAlpha = Blend }
  _      <- evaluate (force sheet)
  before <- c_peak
  stop   <- newCancel
  clock  <- forkIO (threadDelay 20000000 >> cancelDrawing stop)
  t0     <- getMonotonicTimeNSec
  got    <- drawPreview stop front { viewWidth = 1100, viewHeight = 650, viewSamples = 1 } (replicate 10000 sheet) [glass]
  t1     <- getMonotonicTimeNSec
  killThread clock
  after  <- c_peak
  let ms = fromIntegral (t1 - t0) / 1.0e6 :: Double
      mb = (after - before) / 1048576
  putStrLn ("  8 million large triangles: " ++ showFFloat (Just 0) ms " ms, " ++ showFFloat (Just 0) mb " MB more than ever before")
  pure ([ "large triangles: the engine says " ++ either T.unpack (const "nothing, and draws them") got | either (not . ("Seen from here, too many" `T.isPrefixOf`)) (const True) got ]
     ++ [ "large triangles: " ++ showFFloat (Just 0) mb " MB of memory" | mb > 700 ]
     ++ [ "large triangles: they take " ++ showFFloat (Just 0) ms " ms" | ms > 10000 ])

-- | Somebody opens another file while a picture is being read. Then the thread that waits for it ends at once, and the
-- one in the engine soon.
endedInTheMiddle :: (String, BS.ByteString) -> IO [String]
endedInTheMiddle (kind, bytes) = do
  let image = asFile "" bytes
  _      <- evaluate (BS.length (imageBytes image))
  before <- threadsAlive
  answer <- newEmptyMVar
  reader <- forkIO (try (readPicture image >>= evaluate . isNothing) >>= putMVar answer)
  threadDelay 300000
  t0     <- getMonotonicTimeNSec
  killThread reader
  got    <- takeMVar answer
  t1     <- getMonotonicTimeNSec
  left   <- waitFor (200 :: Int) before
  t2     <- getMonotonicTimeNSec
  let ms a b = fromIntegral (b - a) / 1.0e6 :: Double
  putStrLn ("  a " ++ kind ++ " that is stopped after 300 ms: the reader ends after " ++ showFFloat (Just 1) (ms t0 t1) " ms, the engine after " ++ showFFloat (Just 1) (ms t0 t2) " ms")
  pure ([ "pictures: a " ++ kind ++ " was ready too early to be stopped" | Right _ <- [first' got] ]
     ++ [ "pictures: the end of a " ++ kind ++ " is waited for: " ++ showFFloat (Just 0) (ms t0 t1) " ms" | ms t0 t1 > 500 ]
     ++ [ "pictures: the engine goes on with a " ++ kind ++ " that nobody wants" | left > 0 ])
  where
    first' :: Either SomeException Bool -> Either () Bool
    first' = either (const (Left ())) Right
    waitFor n before = do
      left <- (`S.difference` before) <$> threadsAlive
      if S.null left || n <= 0 then pure (S.size left) else threadDelay 5000 >> waitFor (n - 1) before

threadsAlive :: IO (S.Set ThreadId)
threadsAlive = do
  threads <- listThreads
  states  <- mapM threadStatus threads
  pure (S.fromList [ t | (t, state) <- zip threads states, state `notElem` [ThreadFinished, ThreadDied] ])

-- ------------------------------------------------------------------------------------------------ stopping

-- | A flag that is set before the call ends it at once. One that another thread sets ends it soon, and that thread can
-- only run because the call lets the others go on.
cancels :: IO (Int, [String])
cancels = do
  let grid  = hillside 400
      view  = (usualView 1600 1200) { viewDistance = 6 }
      ms t0 t1 = fromIntegral (t1 - t0) / 1.0e6 :: Double
  _      <- evaluate (force grid)
  first  <- newCancel
  cancelDrawing first
  t0     <- getMonotonicTimeNSec
  before <- drawPreview first view [grid] []
  t1     <- getMonotonicTimeNSec
  ticks  <- newIORef (0 :: Int)
  clock  <- forkIO (forever (threadDelay 1000 >> atomicModifyIORef' ticks (\n -> (n + 1, ()))))
  start  <- readIORef ticks
  whole  <- drawn view [grid] []
  end    <- readIORef ticks
  t2     <- getMonotonicTimeNSec
  later  <- newCancel
  _      <- forkIO (threadDelay 5000 >> cancelDrawing later)
  let again n = drawPreview later view [grid] [] >>= \got -> if n > (0 :: Int) && either (const False) (const True) got then again (n - 1) else pure got
  ended  <- again 400
  t3     <- getMonotonicTimeNSec
  killThread clock
  flag   <- isCancelled later
  -- Two million triangles on one spot, each as large as the whole model: alone the shadows of these would take minutes.
  -- And two million tiny ones in a picture of a single tile, which must not come back half drawn. The tile takes nearly all
  -- of its time; it is stopped at four different moments, because the other steps end well by themselves.
  let glass = (coloured 1 1 1) { previewColour = (1, 1, 1, 0.5), previewAlpha = Blend }
      tile  = front { viewWidth = 32, viewHeight = 32, viewLens = FocalPixels 30 }
  stack  <- forM ([(front, heap, coloured 1 1 1, 50), (front, heap, glass, 50)] ++ [ (tile, dust, coloured 1 1 1, wait) | wait <- [30, 50, 70, 90] ]) $ \(small, part, kind, wait) -> do
    _    <- evaluate (force part)
    -- The flag can come when a picture is just ready. Then it is whole, and only then may there be one.
    good <- if viewWidth small > 32 then pure Nothing else either (const Nothing) (Just . resultPixels) <$> drawn small [part { previewLook = Surface 0 }] [kind]
    t4   <- getMonotonicTimeNSec
    stop <- newCancel
    _    <- forkIO (threadDelay (1000 * wait) >> cancelDrawing stop)
    -- Until it is stopped: a fast computer may draw the small one to the end several times.
    let until' n = drawPreview stop small [part { previewLook = Surface 0 }] [kind] >>= \got -> do
          asked <- isCancelled stop
          if asked || n <= (0 :: Int) then pure got else until' (n - 1)
    got  <- until' 1000
    t5   <- getMonotonicTimeNSec
    pure (ms t4 t5, either (const False) ((/= good) . Just . resultPixels) got)
  -- Every layer of a see-through stack is kept until it is mixed. All of these would need 25 GB.
  t6     <- getMonotonicTimeNSec
  layers <- drawn front [heap { previewIndices = VS.take 300000 (previewIndices heap) }] [glass]
  t7     <- getMonotonicTimeNSec
  putStrLn ("  a picture of 1600 x 1200 with 320,000 triangles: " ++ showFFloat (Just 1) (ms t1 t2) " ms; stopped before it began: " ++ showFFloat (Just 1) (ms t0 t1) " ms; stopped by another thread after 5 ms: "
            ++ showFFloat (Just 1) (ms t2 t3) (" ms; meanwhile the other thread ran " ++ show (end - start) ++ " times"))
  putStrLn ("  2,000,000 triangles on one spot, large and see-through stopped after 50 ms, tiny after 30, 50, 70 and 90: " ++ unwords [ showFFloat (Just 1) t " ms" | (t, _) <- stack ]
            ++ "; 100,000 see-through ones to the end: " ++ showFFloat (Just 1) (ms t6 t7) " ms")
  pure (9, [ "cancel: a drawing that was stopped before gives a picture" | either (const False) (const True) before ]
        ++ [ "cancel: a see-through stack: " ++ T.unpack why | Left why <- [layers] ]
        ++ [ "cancel: the whole picture: " ++ T.unpack why | Left why <- [whole] ]
        ++ [ "cancel: no other thread ran during a drawing" | end - start < 1 ]
        ++ [ "cancel: a drawing does not stop" | either (const False) (const True) ended || not flag ]
        ++ [ "cancel: a stopped drawing gives a picture that is not whole" | any snd stack ])
  where
    heap = (box (Surface 0) (Vec3 0 0 0) (Vec3 0.4 0.4 0.4)) { previewIndices = VS.generate 6000000 (\i -> [0, 1, 5, 0, 5, 4] !! (i `rem` 6)) }
    -- One tiny triangle again and again, and one far away, so that the first is tiny beside the whole.
    dust = heap { previewPositions = VS.fromList [0, 0, 0, 0.1, 0, 0, 0, 0, 0.1, 40, 0, 40, 40.1, 0, 40, 40, 0, 40.1], previewIndices = VS.generate 6000000 (\i -> if i < 3 then 3 + fromIntegral i else fromIntegral (i `rem` 3)) }

-- | A hill of 2 * side * side triangles.
hillside :: Int -> PreviewPart
hillside side = PreviewPart
  { previewPositions = VS.generate (3 * (side + 1) * (side + 1)) (\i -> let { (k, c) = i `quotRem` 3; (y, x) = k `quotRem` (side + 1); (u, v) = (unitOf x, unitOf y) } in case c of { 0 -> 4 * u - 2; 1 -> 4 * v - 2; _ -> 0.4 * sin (7 * u) * cos (5 * v) })
  , previewNormals = VS.empty, previewUvs = VS.empty
  , previewIndices = VS.generate (6 * side * side) (\i -> let { (q, c) = i `quotRem` 6; (y, x) = q `quotRem` side; at dx dy = fromIntegral ((y + dy) * (side + 1) + x + dx) } in case c of { 0 -> at 0 0; 1 -> at 1 0; 2 -> at 1 1; 3 -> at 0 0; 4 -> at 1 1; _ -> at 0 (1 :: Int) })
  , previewWorld = identity, previewLook = Surface (-1), previewWorn = False }
  where unitOf n = fromIntegral n / fromIntegral side :: Float

-- ------------------------------------------------------------------------------------------------ 7. files from Blender

-- | Files that nobody can read, on purpose.
unreadable :: [String]
unreadable = ["draco", "meshopt"]

-- | One line for each file. The result: how many files, and what is wrong.
setRun :: Maybe FilePath -> FilePath -> IO (Int, [String])
setRun out dir = do
  there <- doesDirectoryExist dir
  unless there (putStrLn ("UPLOAD_PREVIEW_SELFTEST no such folder: " ++ dir) >> exitWith (ExitFailure 3))
  files <- sort . filter ((`elem` [".glb", ".gltf"]) . takeExtension) <$> listDirectory dir
  when (null files) (putStrLn ("UPLOAD_PREVIEW_SELFTEST no models in " ++ dir) >> exitWith (ExitFailure 3))
  forM_ out (createDirectoryIfMissing True)
  results <- mapM (oneFile out dir) files
  pure (length files, concat results)

oneFile :: Maybe FilePath -> FilePath -> FilePath -> IO [String]
oneFile out dir file = do
  got <- readModelFile (dir </> file)
  case got of
    Left finding -> do
      putStrLn ("  " ++ name ++ ": not read, " ++ show (findingKind finding))
      pure [ name ++ ": not read" | name `notElem` unreadable ]
    Right (scene, _) -> do
      let plan       = makePlan usualRig scene
          refused    = map fst (planRefused plan)
          placed     = map placementName (planPlacements plan)
          sentAs     = [ o | o <- V.toList (sceneObjects scene), objectName o `elem` placed ]
          alone      = concat [ objectParts scene o | o <- V.toList (sceneObjects scene), objectName o `elem` refused ]
      t0 <- getMonotonicTimeNSec
      materials <- readMaterials scene
      t1 <- getMonotonicTimeNSec
      unlike <- concat <$> mapM asOthersSee (V.toList (sceneImages scene))
      case (,) <$> planParts plan HighBlock <*> planParts plan PhysicsBlock of
        Left why            -> pure [name ++ ": " ++ T.unpack why]
        Right (sent, solid) -> do
          same <- if null sent then pure (Right Nothing) else fmap (fmap (Just . snd)) (beside 808 466 (concatMap (objectParts scene) sentAs) sent materials)
          let shown = sent ++ alone
              write tag parts extra = case out of
                Nothing     -> pure []
                Just folder -> do
                  view <- fitPreview (usualView 808 466) parts
                  pic  <- either (pure . Left) (\v -> drawn v (parts ++ extra) materials) view
                  either (\why -> pure [name ++ tag ++ ": " ++ T.unpack why]) (\r -> [] <$ writePpm (folder </> (name ++ tag ++ ".ppm")) r) pic
          plain'  <- write "" shown []
          wrapped <- write "_physics" shown solid
          cut     <- if name /= "good_chair" then pure [] else case looseWith plan of
            Left why     -> pure [name ++ ": " ++ why]
            Right pieces -> write "_pieces" shown pieces
          forM_ [ block | name == "chair_lods", block <- [MediumBlock, LowBlock, LowestBlock] ] $ \block -> either (const (pure [])) (\parts -> write ("_" ++ show block) parts []) (planParts plan block)
          fast <- if name `elem` ["big_200k", "good_chair"] then times shown materials else pure ""
          let reading = fromIntegral (t1 - t0) / 1.0e6 :: Double
              wrong = unlike ++ [ "the same: " ++ why | Left why <- [same] ] ++ [ "the same: " ++ percent off ++ " of the pixels differ" | Right (Just off) <- [same], off > limit ] ++ plain' ++ wrapped ++ cut
              triangles = sum [ VS.length (previewIndices part) `quot` 3 | part <- shown ]
          putStrLn ((if null wrong then "  ok    " else "  WRONG ") ++ name ++ "  " ++ show (length shown) ++ " parts, " ++ show triangles ++ " triangles, " ++ show (length solid) ++ " physics parts, "
                    ++ either id (maybe "nothing to compare" ((++ " differ") . percent)) same ++ (if null refused then "" else ", refused " ++ show refused)
                    ++ (if reading < 20 then "" else ", textures read in " ++ showFFloat (Just 0) reading " ms") ++ fast)
          pure (map ((name ++ ": ") ++) wrong)
  where name = takeBaseName file

-- | The same model with a physics shape of one piece for each loose piece of it, as an overlay.
looseWith :: Plan -> Either String [PreviewPart]
looseWith plan = do
  source <- maybe (Left "no asset") (Right . plannedSource) (V.fromList (planAssets plan) V.!? 0)
  let physics = Pieces (map (wrapOf 12) (loosePieces (levelHigh (sourceLevels source))))
  asset  <- either (Left . show) Right (encode source { sourcePhysics = physics })
  either (Left . T.unpack) Right (planParts plan { planAssets = [Planned source { sourcePhysics = physics } asset [] []], planPlacements = [ p | p <- planPlacements plan, placementAsset p == 0 ] } PhysicsBlock)

-- | The points of every group of triangles that touch, the largest group first.
loosePieces :: Mesh -> [VS.Vector Float]
loosePieces mesh = map (\k -> VS.fromList (concat [ map double2Float [x, y, z] | i <- M.findWithDefault [] k groups, let Vec3 x y z = snd (points V.! i) ])) (sortOn (\k -> negate (length (M.findWithDefault [] k groups))) (M.keys groups))
  where
    points   = V.fromList (concat [ [ (place (rowOf (partPositions p) i), rowOf (partPositions p) i) | i <- [0 .. vertexCount p - 1] ] | p <- meshParts mesh ])
    place (Vec3 x y z) = (round (20000 * x), round (20000 * y), round (20000 * z)) :: (Int, Int, Int)
    spots    = M.fromList (zip (S.toList (S.fromList (map fst (V.toList points)))) [0 ..])
    spotOf i = M.findWithDefault 0 (fst (points V.! i)) spots
    starts   = scanl (+) 0 (map vertexCount (meshParts mesh))
    edges    = concat [ [(a, b), (b, c)] | (start, p) <- zip starts (meshParts mesh), t <- [0 .. triangleCount p - 1]
                      , let corner k = spotOf (start + maybe 0 fromIntegral (partIndices p VS.!? (3 * t + k))), let (a, b, c) = (corner 0, corner 1, corner 2) ]
    labels   = M.fromList (concat (zipWith (\k tree -> [ (spot, k) | spot <- foldr (:) [] tree ]) [0 :: Int ..] (components (buildG (0, max 0 (M.size spots - 1)) (edges ++ map (\(a, b) -> (b, a)) edges)))))
    groups   = M.fromListWith (++) [ (M.findWithDefault 0 (spotOf i) labels, [i]) | i <- [0 .. V.length points - 1] ]

-- | The best of five: at rest, with one sample, and with one sample at half the size, for a model that is being turned.
times :: [PreviewPart] -> [PreviewMaterial] -> IO String
times parts materials = do
  view <- fitPreview (usualView 808 466) parts
  concat <$> forM [("4 samples", 4, 1), ("1 sample", 1, 1), ("half the size", 1, 2)] (\(name, samples, part) -> do
    runs <- forM [1 .. 5 :: Int] $ \_ -> do
      t0  <- getMonotonicTimeNSec
      got <- either (pure . Left) (\v -> drawn v { viewSamples = samples, viewWidth = viewWidth v `quot` part, viewHeight = viewHeight v `quot` part } parts materials) view
      t1  <- getMonotonicTimeNSec
      pure (fromIntegral (t1 - t0) / 1.0e6 :: Double, either (const 0) (statsTotalMs . resultStats) got)
    let (whole, inside) = minimum runs
    pure (", " ++ name ++ " " ++ showFFloat (Just 1) whole " ms (" ++ showFFloat (Just 1) inside " of them in C++)"))

writePpm :: FilePath -> PreviewResult -> IO ()
writePpm path r = BS.writeFile path (B8.pack ("P6\n" ++ show (resultWidth r) ++ " " ++ show (resultHeight r) ++ "\n255\n") <> BS.pack [ b | (i, b) <- zip [0 :: Int ..] (VS.toList (resultPixels r)), i .&. 3 /= 3 ])

-- ------------------------------------------------------------------------------------------------ the run

main :: IO ()
main = run `catch` \e -> case fromException e of
  Just code -> throwIO (code :: ExitCode)
  Nothing   -> putStrLn ("UPLOAD_PREVIEW_SELFTEST CRASH " ++ take 400 (show (e :: SomeException))) >> exitWith (ExitFailure 3)

run :: IO ()
run = do
  hSetEncoding stdout utf8
  hSetBuffering stdout LineBuffering
  args <- getArgs
  let how      = case [ b | (a, b, _) <- bends, a `elem` args ] of { b : _ -> b; [] -> NoBend }
      after a  = [ d | (x, d) <- zip args (drop 1 args), x == a ]
      strange  = [ a | a <- args, "--" `isPrefixOf` a, a `notElem` (["--set", "--out"] ++ [ a' | (a', _, _) <- bends ]) ]
      bendable b = concat <$> sequence [layout b, corners4 b, readAndSent b, known b]
  unless (null strange) (putStrLn ("UPLOAD_PREVIEW_SELFTEST unknown switch " ++ unwords strange) >> exitWith (ExitFailure 3))
  if how /= NoBend then bendable how >>= (`finish` "") else do
    odd'     <- stage "pictures from strangers" strangeRuns
    large    <- stage "large triangles" largeOnes
    pictures <- concat <$> sequence [stage "four threads" together', stage "small pictures" (bendable NoBend), stage "a sign from a file" sign, stage "outlines" outlines, stage "fitted views" fits, stage "depth" depth, stage "lines and shapes" marks, stage "worn" worn, stage "physics" physics', stage "materials" surfaces, stage "a large model" large']
    -- Each bend has to be noticed by the rules that are there for it, and by no other.
    missed   <- fmap concat (forM bends (\(switch, b, rules) -> do
      noticed <- bendable b
      let names = nub (map (takeWhile (/= ':')) noticed)
      pure [ "bent: " ++ switch ++ " is noticed by " ++ show names ++ " instead of " ++ show rules | names /= rules ]))
    pure' <- stage "levels and hulls" (let wrong = levels ++ hulls in wrong <$ evaluate (length wrong))
    refusals <- stage "hostile" hostileRuns
    (stops, still) <- stage "cancel" cancels
    (broken, alive, thrown) <- stage "damaged" damaged
    putStrLn ("  " ++ show alive ++ " of " ++ show broken ++ " damaged files can still be read")
    sets     <- mapM (setRun (case after "--out" of { d : _ -> Just d; [] -> Nothing })) (after "--set")
    finish (odd' ++ large ++ pictures ++ pure' ++ missed ++ refusals ++ thrown ++ still ++ concatMap snd sets)
           ("structs=4 threads=4 signs=2 outlines=" ++ show (2 * length outlineAngles) ++ " fits=" ++ show (3 * length outlineAngles) ++ " hulls=400 bent=" ++ show (length bends) ++ " pictures=" ++ show (length kinds + length strangers + 6) ++ " hostile=" ++ show (length hostile) ++ " damaged=" ++ show broken ++ " stops=" ++ show stops ++ " files=" ++ show (sum (map fst sets)))

-- | Says how long a part of the run took, so that a slow one is found. There is no limit: other programs run here too.
stage :: String -> IO a -> IO a
stage name act = do
  t0 <- getMonotonicTimeNSec
  x  <- act
  t1 <- getMonotonicTimeNSec
  putStrLn ("  " ++ name ++ ": " ++ showFFloat (Just 0) (fromIntegral (t1 - t0) / 1.0e6 :: Double) " ms")
  pure x

-- | One line at the end. A bad run lists what is wrong first, and the last line names the first of it.
finish :: [String] -> String -> IO ()
finish wrong told = case wrong of
  []        -> putStrLn ("UPLOAD_PREVIEW_SELFTEST PASS " ++ told)
  first : _ -> do
    forM_ (take 20 wrong) (putStrLn . ("  WRONG " ++) . take 300)
    putStrLn ("UPLOAD_PREVIEW_SELFTEST FAIL " ++ take 300 first)
    exitWith (ExitFailure 1)
