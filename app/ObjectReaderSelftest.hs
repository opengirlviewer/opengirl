-- | object-reader-selftest: how object updates and prim shapes are read, one group of rows per rule.
-- A row of kind 'Fix' runs twice: as it is it must PASS, and with --mock it gets the rule the viewer had before and
-- must FAIL. A row of kind 'Same' says what must not have changed; it runs as it is in both runs.
module Main (main) where

import qualified OpenGirl.Env
import Control.Monad (forM)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Internal as BSI
import Data.Word (Word8, Word16)
import Foreign (allocaBytes, castPtr, peekElemOff, pokeElemOff, sizeOf, withForeignPtr)
import System.Environment (getArgs)
import System.Exit (ExitCode (ExitFailure), exitFailure, exitSuccess, exitWith)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

import Renderer.Types (PBRVertex (..))
import Viewer.SculptCache (DecodedSculpt (..), generateSculptBlobs, generateSculptMesh)
import LLCommon.UUID (LLUUID, uuidFromBytes)
import qualified Data.Map.Strict as Map
import Viewer.UdpCircuit (parseExtraParams, parseExtraParamsSpec)
import Viewer.UdpCircuit (animSizeAtLeastOne)
import Viewer.UdpCircuit (omegaGate)
import Viewer.UdpCircuit (parseCompressedBlob)
import Viewer.SceneTypes (SceneObject (..))
import Data.List (maximumBy, nub, sort)
import Data.Ord (comparing)
import Viewer.SceneTypes (VolumeParams (..), defaultVolumeParams)
import Viewer.Volume (VolumeMesh (..), generatePrim, generateVolume)
-- [imports]

data Kind = Same | Fix deriving (Eq, Show)

-- | The Bool is "run the old rule instead" (--mock).
data Row = Row Kind String (Bool -> IO Bool)

rows :: [Row]
rows = concat
  [ plainSculptRows
  , sculptMarkRows
  , sculptKind0Rows
  , animSizeRows
  , animEndRows
  , spinRows
  , roundPrimRows
  -- [rows]
  ]

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv
  hSetBuffering stdout LineBuffering
  args <- getArgs
  let mock = "--mock" `elem` args
  res <- forM rows $ \(Row k name run) -> do
    ok <- run (mock && k == Fix)
    putStrLn ("  " ++ (if ok then "PASS" else "FAIL") ++ " " ++ show k ++ " " ++ name)
    pure (k, ok)
  let sameOk = and [ok | (Same, ok) <- res]
      fixes  = [ok | (Fix, ok) <- res]
      n      = show (length res)
  if mock
    then do
      -- exit 1 = the old rule was caught, 2 = it was missed (as in beta-gate-selftest)
      if sameOk && not (null fixes) && not (or fixes)
        then putStrLn ("[OBJECT-READER-SELFTEST] RESULT FAIL (old rules: every one caught)") >> exitWith (ExitFailure 1)
        else putStrLn "[OBJECT-READER-SELFTEST] RESULT MOCK-MISSED" >> exitWith (ExitFailure 2)
    else do
      let ok = sameOk && and fixes
      putStrLn ("[OBJECT-READER-SELFTEST] RESULT " ++ (if ok then "PASS" else "BROKEN") ++ " rows=" ++ n)
      if ok then exitSuccess else exitFailure

-- ---------------------------------------------------------------------------
-- Sculpts: a 33 x 33 picture, so that one grid point reads exactly one pixel
-- ---------------------------------------------------------------------------

grid :: Int
grid = 33

picture :: BS.ByteString
picture = BS.pack (concat
  [ map fromIntegral [x * 7 + 3, y * 7 + 5, (x * 31 + y * 17) `mod` 251, 255 :: Int]
  | y <- [0 .. grid - 1], x <- [0 .. grid - 1] ])

listSculpt :: Word8 -> IO ([PBRVertex], [Word16])
listSculpt kind = generateSculptMesh grid grid fp kind
  where (fp, _, _) = BSI.toForeignPtr (BS.copy picture)

-- | Vertices and indices of the sculpt the viewer really uploads.
drawnSculpt :: Word8 -> IO ([PBRVertex], [Word16])
drawnSculpt kind = do
  let (fp, _, _) = BSI.toForeignPtr (BS.copy picture)
  made <- generateSculptBlobs grid grid fp kind
  case made of
    Just (DSBlob vfp vBytes ifp iBytes _) -> do
      vs <- withForeignPtr vfp $ \p ->
              mapM (peekElemOff (castPtr p)) [0 .. vBytes `div` sizeOf (undefined :: PBRVertex) - 1]
      is <- withForeignPtr ifp $ \p ->
              mapM (peekElemOff (castPtr p)) [0 .. iBytes `div` sizeOf (undefined :: Word16) - 1]
      pure (vs, is)
    _ -> pure ([], [])

vertexBytes :: [PBRVertex] -> IO BS.ByteString
vertexBytes vs = allocaBytes n $ \p -> do
  mapM_ (\(i, v) -> pokeElemOff (castPtr p) i v) (zip [0 ..] vs)
  BS.packCStringLen (p, n)
  where n = length vs * sizeOf (undefined :: PBRVertex)

-- | Both generators give the same bytes, and there are as many points as the grid has.
sameBytes :: Word8 -> IO Bool
sameBytes kind = do
  (v1, i1) <- listSculpt kind
  (v2, i2) <- drawnSculpt kind
  b1 <- vertexBytes v1
  b2 <- vertexBytes v2
  pure (length v2 == grid * grid && b1 == b2 && i1 == i2)

plainSculptRows :: [Row]
plainSculptRows =
  [ Row Same ("sculpt kind " ++ show k ++ ": both generators agree") (const (sameBytes k)) | k <- [0 .. 4] ]

-- ---------------------------------------------------------------------------
-- Sculpt marks: 0x40 inside-out, 0x80 mirrored
-- ---------------------------------------------------------------------------

-- | One sculpt entry (type 0x30, 17 bytes) as the whole ExtraParams field.
sculptField :: BS.ByteString -> Word8 -> BS.ByteString
sculptField pic kind = BS.concat [BS.pack [1, 0x30, 0, 17, 0, 0, 0], pic, BS.pack [kind]]

somePic :: BS.ByteString
somePic = BS.pack [1 .. 16]

-- | (mesh, is a sculpt, picture, type), read by the parser and by its reference copy; Nothing if the two differ or a
-- sculpt entry left anything else behind.
readSculpt :: BS.ByteString -> Maybe (Maybe LLUUID, Bool, Maybe LLUUID, Word8)
readSculpt field =
  case (parseExtraParams 0 field, parseExtraParamsSpec 0 field) of
    ((m, s, i, k, rm, _, _), (m', s', i', k', rm', _, _))
      | (m, s, i, k) == (m', s', i', k') && Map.null rm && Map.null rm' -> Just (m, s, i, k)
    _ -> Nothing

sculptMarkRows :: [Row]
sculptMarkRows =
  [ Row Fix ("sculpt type " ++ show t ++ ": the reader keeps the marks") $ \old -> pure $
      let dropMarks = fmap (\(m, s, i, k) -> (m, s, i, if old then k `mod` 8 else k))
      in dropMarks (readSculpt (sculptField somePic t)) == Just (Nothing, True, uuidFromBytes somePic, t)
  | t <- marked ] ++
  [ Row Fix ("sculpt type " ++ show t ++ ": the shape is turned") $ \old -> do
      (plain, plainIdx) <- drawnSculpt (t `mod` 8)
      (got, gotIdx)     <- drawnSculpt (if old then t `mod` 8 else t)
      let at r c = pvPos (plain !! (r * grid + c))
          mirrored = t >= 0x80
          turned   = mirrored /= odd (t `div` 0x40)
          want = [ (if mirrored then negate x else x, y, z)
                 | r <- [0 .. grid - 1], c <- [0 .. grid - 1]
                 , let (x, y, z) = at r (if turned then grid - 1 - c else c) ]
      pure (map pvPos got == want && gotIdx == plainIdx)
  | t <- marked ] ++
  [ Row Fix ("sculpt type " ++ show t ++ ": the texture stays on the surface") $ \old -> do
      -- Each point of the turned shape is a point of the plain one: same u, v, and (X mirrored) the same direction of
      -- growing u; the bitangent, normal x tangent * w, is the plain one too.
      (plain, _) <- drawnSculpt (t `mod` 8)
      (new, _)   <- drawnSculpt t
      let got = if old then zipWith (\g p -> g { pvTexCoord = pvTexCoord p, pvTangent = columnTangent g }) new plain
                       else new
          columnTangent g = let (x, y, z, _) = pvTangent g in (negate x, negate y, negate z, 1)
          mirror (x, y, z) = (if t >= 0x80 then negate x else x, y, z)
          same (r, c) = let g = got !! (r * grid + c); p = plain !! (r * grid + (grid - 1 - c))
                            (px, py, pz, _) = pvTangent p; (gx, gy, gz, _) = pvTangent g
                        in pvTexCoord g == pvTexCoord p
                           && near (gx, gy, gz) (mirror (px, py, pz)) && near (bitangent g) (mirror (bitangent p))
      pure (length got == grid * grid && and [same (r, c) | r <- [1, 5, 16, 31], c <- [0, 1, 9, 31, 32]])
  | t <- marked, t < 0xC0 ] ++
  [ Row Same ("sculpt type " ++ show t ++ " (both marks): u and v as without marks") $ \_ -> do
      (plain, _) <- drawnSculpt (t `mod` 8)
      (got, _)   <- drawnSculpt t
      pure (map pvTexCoord got == map pvTexCoord plain)
  | t <- marked, t >= 0xC0 ] ++
  [ Row Same ("sculpt type " ++ show t ++ ": both generators agree") (const (sameBytes t)) | t <- marked ] ++
  [ Row Same ("sculpt type " ++ show t ++ " without marks: read as before") $ \_ -> pure $
      readSculpt (sculptField somePic t) == Just (Nothing, True, uuidFromBytes somePic, t)
  | t <- [1 .. 4] ] ++
  [ Row Same ("mesh with mark " ++ show t ++ ": no sculpt, type 0") $ \_ -> pure $
      readSculpt (sculptField somePic t) == Just (uuidFromBytes somePic, False, Nothing, 0)
  | t <- [0x05, 0x45, 0x85, 0xC5] ]
  where
    marked = [m + k | m <- [0x40, 0x80, 0xC0], k <- [1 .. 4]]
    near (a, b, c) (x, y, z) = maximum (map abs [a - x, b - y, c - z]) < 1.0e-4
    bitangent p =
      let (nx, ny, nz) = pvNormal p
          (tx, ty, tz, w) = pvTangent p
      in (w * (ny * tz - nz * ty), w * (nz * tx - nx * tz), w * (nx * ty - ny * tx))

-- ---------------------------------------------------------------------------
-- Sculpt kind 0: a sculpt without stitching when it has a picture
-- ---------------------------------------------------------------------------

sculptKind0Rows :: [Row]
sculptKind0Rows =
  [ Row Fix ("sculpt type " ++ show t ++ " with a picture: a sculpt") $ \old -> pure $
      (if old then Just notASculpt else readSculpt (sculptField somePic t))
        == Just (Nothing, True, uuidFromBytes somePic, t)
  | t <- [0, 0x40, 0x80, 0xC0] ] ++
  [ Row Same "sculpt type 0 without a picture: no sculpt" $ \_ -> pure $
      readSculpt (sculptField (BS.replicate 16 0) 0) == Just notASculpt
  , Row Same "sculpt types 6 and 7: no sculpt" $ \_ -> pure $
      all (\t -> readSculpt (sculptField somePic t) == Just notASculpt) [6, 7]
  , Row Same "sculpt type 0 has the points of a plane (type 3)" $ \_ -> do
      a <- drawnSculpt 0
      b <- drawnSculpt 3
      pure (a == b)
  ]
  where notASculpt = (Nothing, False, Nothing, 0)

-- ---------------------------------------------------------------------------
-- Round prims: 24 sides, whatever the path; the faces keep their numbers
-- ---------------------------------------------------------------------------

roundPrimRows :: [Row]
roundPrimRows =
  [ Row Fix (name ++ ": 24 corners on the full circle") $ \old -> pure $
      corners (build old vp) == want
  | (name, vp, want) <-
      [ ("cylinder", cyl, 24)
      , ("light cone (thin end 20 %)", cyl { vpPathScaleX = 180, vpPathScaleY = 180 }, 24)
      , ("hollow cylinder, outside and inside", cyl { vpProfileHollow = 25000 }, 48) ] ] ++
  [ Row Same (name ++ ": as many faces as before, the same ones empty") $ \_ -> pure $
      let f d = map ((> 0) . snd) (vmFaceRanges (generateVolume vp d)) in f 1 == f 4 && not (null (f 4))
  | (name, vp) <-
      [ ("box", defaultVolumeParams), ("cylinder", cyl), ("cut cylinder", cyl { vpProfileBegin = 5000 })
      , ("cut hollow cylinder", cyl { vpProfileBegin = 5000, vpProfileHollow = 25000 })
      , ("half cylinder", cyl { vpProfileCurve = 5 }), ("ball", cyl { vpProfileCurve = 5, vpPathCurve = 0x20 })
      , ("ring", cyl { vpPathCurve = 0x20, vpPathScaleY = 175 }) ] ] ++
  [ Row Fix (name ++ ": the round side reaches both cut faces") $ \old -> pure $
      sideEnds old vp == want
  | (name, vp, want) <-
      [ ("cylinder cut 0.25 to 1", cyl { vpProfileBegin = 12500 }, [(0, 5000), (5000, 0)])
      , ("cylinder cut 0.25 to 0.75", cyl { vpProfileBegin = 12500, vpProfileEnd = 12500 }, [(0, -5000), (0, 5000)]) ] ] ++
  [ Row Fix "half ball (path cut 0 to 0.5): it is the upper half" $ \old -> pure $
      let zs = [ if old then negate z else z | (_, _, z) <- points4 (generatePrim ball { vpPathEnd = 25000 }) ]
      in minimum zs > -0.0001 && maximum zs > 0.49
  , Row Fix "ball: a quarter of the way along the texture is the top" $ \old -> pure $
      let zs = [ if old then negate z else z | v <- vmVertices (generatePrim ball), abs (snd (pvTexCoord v) - 0.75) < 0.001
                                             , let (_, _, z) = pvPos v ]
      in not (null zs) && minimum zs > -0.0001 && maximum zs > 0.49
  , Row Fix "ring: the tube is equally thick all the way round" $ \old -> pure $
      let tube (x, y, z) = let d = sqrt (y * y + z * z)
                               z' = if old then (0.75 - d) * z / d else z      -- the old order, for a ring without twist
                               d' = sqrt (y * y + z' * z') - 0.375
                           in 4 * x * x + 64 * d' * d'                         -- 1 on a tube 1 wide and 0.25 thick
      in all (\p -> abs (tube p - 1) < 0.001) (points4 (generatePrim ring)) ] ++
  [ Row kind (name ++ ": " ++ what) $ \old -> pure $ let ts = triangles vp (old && kind == Fix) in length ts > 40 && all good ts
  | (kind, name, vp) <- [(Fix, "ball", ball), (Fix, "half ball", ball { vpPathEnd = 25000 }), (Same, "cylinder", cyl), (Same, "ring", ring)]
  , (what, good) <- [ ("the round side is wound as on a cylinder", \(out, wind, _) -> dot out wind > 0)
                    , ("the round side's normals point into the solid, as on a cylinder", \(out, _, ns) -> sum (map (dot out) ns) < 0) ] ] ++
  [ Row Same "box: the detail level changes nothing" $ \_ -> pure $
      points4 (generateVolume defaultVolumeParams 1) == points4 (generatePrim defaultVolumeParams) ]
  where
    cyl = defaultVolumeParams { vpProfileCurve = 0 }
    ball = cyl { vpProfileCurve = 5, vpPathCurve = 0x20 }
    ring = cyl { vpPathCurve = 0x20, vpPathScaleY = 175 }
    dot (a, b, c) (x, y, z) = a * x + b * y + c * z :: Float
    -- the round side's triangles: the way out of the solid at the middle, the winding's direction, the three normals.
    -- mirrored = what the old order made of a ball: turned upside down, same corner order
    triangles vp mirrored =
      let m = generatePrim vp
          (start, count) = maximumBy (comparing snd) (vmFaceRanges m)
          corner i = let v = vmVertices m !! fromIntegral i
                         (x, y, z) = pvPos v
                         (nx, ny, nz) = pvNormal v
                     in if mirrored then ((x, y, negate z), (negate nx, negate ny, nz)) else ((x, y, z), (nx, ny, nz))
          minus (a, b, c) (x, y, z) = (a - x, b - y, c - z)
          cross (a, b, c) (x, y, z) = (b * z - c * y, c * x - a * z, a * y - b * x)
          go (i : j : k : rest) =
            let ((p, n1), (q, n2), (r', n3)) = (corner i, corner j, corner k)
                wind = cross (minus q p) (minus r' p)
                mid@(x, y, z) = let ((a, b, c), (d, e, f), (g, h, l)) = (p, q, r') in ((a + d + g) / 3, (b + e + h) / 3, (c + f + l) / 3)
                d0 = max 1e-6 (sqrt (y * y + z * z))
                centre | vpPathCurve vp /= 0x20 = (0, 0, z)
                       | vpProfileCurve vp == 5 = (0, 0, 0)
                       | otherwise              = (0, 0.375 * y / d0, 0.375 * z / d0)   -- the middle of the ring's tube
            in [ (minus mid centre, wind, [n1, n2, n3]) | dot wind wind > 1e-12 ] ++ go rest   -- a pole's flat triangles have no direction
          go _ = []
      in go (take count (drop start (vmIndices m)))
    build old vp = if old then generateVolume vp 1 else generatePrim vp
    points4 = map pvPos . vmVertices
    -- the first and the last corner of the side face (face 1) at the bottom, in a fixed order; the old rule left out the last strip
    sideEnds old vp =
      let m = generatePrim vp
          (start, count) = vmFaceRanges m !! 1
          used = take (if old then count - 6 else count) (drop start (vmIndices m))
          ps = [ (r x, r y) | i <- used, let (x, y, z) = points4 m !! fromIntegral i, z < -0.49 ]
          alone = [ p | p <- nub ps, length (filter (== p) ps) < 3 ]   -- an inner corner belongs to three triangles
      in sort alone
    -- different directions and rings at the bottom, the middle point left out
    corners m = length (nub [ (r x, r y) | (x, y, z) <- points4 m, z < -0.49, x * x + y * y > 0.001 ])
    r v = round (v * 10000) :: Int

-- ---------------------------------------------------------------------------
-- Texture animation of a full update: a frame grid is at least 1 x 1
-- ---------------------------------------------------------------------------

animSizeRows :: [Row]
animSizeRows =
  [ Row Fix ("animation of size " ++ show s ++ ": 0 is read as 1") $ \old -> pure $
      (if old then id else animSizeAtLeastOne) (block 0x03 s) == block 0x03 (max 1 (fst s), max 1 (snd s))
  | s <- [(0, 0), (0, 4), (4, 0)] ] ++
  [ Row Same "animation of size (4,2): unchanged" $ \_ -> pure $
      animSizeAtLeastOne (block 0x03 (4, 2)) == block 0x03 (4, 2)
  , Row Same "smooth animation of size (0,0): unchanged" $ \_ -> pure $
      animSizeAtLeastOne (block 0x13 (0, 0)) == block 0x13 (0, 0)
  , Row Same "no animation: unchanged" $ \_ -> pure $
      BS.null (animSizeAtLeastOne BS.empty)
  ]
  where
    block :: Word8 -> (Word8, Word8) -> BS.ByteString
    block mode (sx, sy) = BS.pack ([mode, 0xFF, sx, sy] ++ [20 .. 31])

-- ---------------------------------------------------------------------------
-- Texture animation of a compressed update: none in the update = none on the object
-- ---------------------------------------------------------------------------

animEndRows :: [Row]
animEndRows =
  [ Row Fix "compressed update without an animation: ends the running one" $ \old -> pure $
      let got = readAnim Nothing
      in (if old then fmap (const Nothing) got else got) == Just (Just BS.empty)
  , Row Same "compressed update with an animation: its 16 bytes" $ \_ -> pure $
      readAnim (Just anim) == Just (Just anim)
  , Row Same "compressed update with an empty animation: ends the running one" $ \_ -> pure $
      readAnim (Just BS.empty) == Just (Just BS.empty)
  ]
  where
    anim = BS.pack ([0x03, 0xFF, 4, 2] ++ [20 .. 31])
    readAnim a = (\(o, _, _) -> soTextureAnimBlock o) <$> parseCompressedBlob 0 (blob a)
    -- A plain box: ids, kind 9, zeros for all numbers; the only field that may be left out is the animation (0x40).
    blob a = BS.concat
      [ BS.pack [1 .. 16], BS.pack [7, 0, 0, 0, 9], BS.replicate 43 0
      , BS.pack [maybe 0 (const 0x40) a, 0, 0, 0], BS.replicate 16 0      -- which fields follow, owner
      , BS.replicate (1 + 23 + 4) 0                                       -- extra parameters, shape, textures: none
      , maybe BS.empty (\x -> BS.append (BS.pack [fromIntegral (BS.length x), 0, 0, 0]) x) a ]

-- ---------------------------------------------------------------------------
-- Slow spins
-- ---------------------------------------------------------------------------

spinRows :: [Row]
spinRows =
  [ Row Fix ("spin of 0.005 rad/s, " ++ name ++ ": kept") $ \old -> pure $
      gate old step (0, 0, 0.005) == (0, 0, 0.005)
  | (name, step) <- [("full precision", 0), ("+-64 packing", step64)] ] ++
  [ Row Same ("the middle codes of the +-" ++ show (round r :: Int) ++ " packing: no spin") $ \_ -> pure $
      and [ omegaGate "test" (2 * r / 65535) (code r a, code r b, code r c) == (0, 0, 0)
          | a <- mids, b <- mids, c <- mids ]
  | r <- [64, 256] ] ++
  [ Row Same "spin of 0.003 rad/s: none" $ \_ -> pure (omegaGate "test" 0 (0.003, 0, 0) == (0, 0, 0))
  , Row Same "spin of 0.5 rad/s: kept" $ \_ -> pure (omegaGate "test" step64 (0, 0.5, 0) == (0, 0.5, 0))
  , Row Same "spin that is no number: passed on" $ \_ -> pure $
      let (x, _, _) = omegaGate "test" step64 (0 / 0, 0, 0) in isNaN x
  ]
  where
    step64 = 128 / 65535 :: Float
    mids = [32767, 32768] :: [Float]
    code :: Float -> Float -> Float
    code r u = (-r) + (u / 65535) * (2 * r)
    gate old step v@(x, y, z)
      | old       = if x*x + y*y + z*z < 1.0e-4 then (0, 0, 0) else v
      | otherwise = omegaGate "test" step v
