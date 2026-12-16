{-# LANGUAGE OverloadedStrings #-}
-- | Oracle comparison tool: compares our Volume.hs tessellator output
-- against ground truth vertex data captured from Firestorm.
--
-- Usage: cabal run oracle-compare
--
-- Reads oracle/oracle_firestorm.jsonl, tests ALL parametric prims,
-- compares face counts + vertex bounding boxes, reports patterns.
module Main where

import qualified OpenGirl.Env
import Data.Aeson (FromJSON(..), (.:), (.:?), (.!=), withObject, eitherDecodeStrict)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Bits ((.&.))
import Data.Word (Word8, Word16)
import Data.List (sortBy, groupBy)
import Data.IORef
import Control.Exception (try, evaluate, SomeException)
import Numeric (showHex)
import Renderer.Types (PBRVertex(..))
import Viewer.Volume (generateVolume, VolumeMesh(..), dequantizeParams, DequantizedParams(..))
import Viewer.SceneTypes (VolumeParams(..))

-- ================================================================
-- Oracle JSON types
-- ================================================================

data OracleObject = OracleObject
  { ooLocalID       :: !Int
  , ooPCode         :: !Int
  , ooIsMesh        :: !Bool
  , ooIsSculpt      :: !Bool
  , ooWorldPos      :: !(Float, Float, Float)
  , ooWorldRot      :: !(Float, Float, Float, Float)
  , ooScale         :: !(Float, Float, Float)
  , ooPathCurve     :: !Int
  , ooProfileCurve  :: !Int
  , ooPathBegin     :: !Float
  , ooPathEnd       :: !Float
  , ooPathScaleX    :: !Float
  , ooPathScaleY    :: !Float
  , ooPathShearX    :: !Float
  , ooPathShearY    :: !Float
  , ooPathTwist     :: !Float
  , ooPathTwistBegin :: !Float
  , ooPathRadiusOffset :: !Float
  , ooPathTaperX    :: !Float
  , ooPathTaperY    :: !Float
  , ooPathRevolutions :: !Float
  , ooPathSkew      :: !Float
  , ooProfileBegin  :: !Float
  , ooProfileEnd    :: !Float
  , ooProfileHollow :: !Float
  , ooNumFaces      :: !Int
  , ooFaces         :: ![OracleFace]
  } deriving (Show)

data OracleFace = OracleFace
  { ofVerts   :: ![[Float]]   -- each vert is [x,y,z]
  , ofIndices :: ![Int]
  , ofUVs     :: ![[Float]]   -- each UV is [u,v]
  } deriving (Show)

instance FromJSON OracleObject where
  parseJSON = withObject "OracleObject" $ \v -> do
    typ <- v .: "type"
    if typ /= ("object" :: String) then fail "not an object"
    else do
      lid <- v .: "localID"
      pc <- v .:? "pCode" .!= 0
      im <- v .:? "isMesh" .!= False
      is <- v .:? "isSculpt" .!= False
      wp <- v .: "worldPos"
      wr <- v .: "worldRot"
      sc <- v .: "scale"
      pathC <- v .:? "pathCurve" .!= 0
      profC <- v .:? "profileCurve" .!= 0
      pb <- v .:? "pathBegin" .!= 0
      pe <- v .:? "pathEnd" .!= 1
      psx <- v .:? "pathScaleX" .!= 1
      psy <- v .:? "pathScaleY" .!= 1
      pshx <- v .:? "pathShearX" .!= 0
      pshy <- v .:? "pathShearY" .!= 0
      ptw <- v .:? "pathTwist" .!= 0
      ptwb <- v .:? "pathTwistBegin" .!= 0
      pro <- v .:? "pathRadiusOffset" .!= 0
      ptx <- v .:? "pathTaperX" .!= 0
      pty <- v .:? "pathTaperY" .!= 0
      prev <- v .:? "pathRevolutions" .!= 1
      psk <- v .:? "pathSkew" .!= 0
      prb <- v .:? "profileBegin" .!= 0
      pre <- v .:? "profileEnd" .!= 1
      prh <- v .:? "profileHollow" .!= 0
      nf <- v .:? "numFaces" .!= 0
      faces <- v .:? "faces" .!= []
      let toTup3 [x,y,z] = (x,y,z)
          toTup3 _ = (0,0,0)
          toTup4 [x,y,z,w] = (x,y,z,w)
          toTup4 _ = (0,0,0,1)
      return OracleObject
        { ooLocalID = lid, ooPCode = pc
        , ooIsMesh = im, ooIsSculpt = is
        , ooWorldPos = toTup3 wp, ooWorldRot = toTup4 wr, ooScale = toTup3 sc
        , ooPathCurve = pathC, ooProfileCurve = profC
        , ooPathBegin = pb, ooPathEnd = pe
        , ooPathScaleX = psx, ooPathScaleY = psy
        , ooPathShearX = pshx, ooPathShearY = pshy
        , ooPathTwist = ptw, ooPathTwistBegin = ptwb
        , ooPathRadiusOffset = pro
        , ooPathTaperX = ptx, ooPathTaperY = pty
        , ooPathRevolutions = prev, ooPathSkew = psk
        , ooProfileBegin = prb, ooProfileEnd = pre
        , ooProfileHollow = prh
        , ooNumFaces = nf, ooFaces = faces
        }

instance FromJSON OracleFace where
  parseJSON = withObject "OracleFace" $ \v ->
    OracleFace <$> v .: "verts" <*> v .: "indices" <*> v .:? "uvs" .!= []

-- ================================================================
-- Build VolumeParams from oracle dequantized floats
-- ================================================================

oracleToVolumeParams :: OracleObject -> VolumeParams
oracleToVolumeParams oo = VolumeParams
  { vpPathCurve     = fromIntegral (ooPathCurve oo)
  , vpProfileCurve  = fromIntegral (ooProfileCurve oo)
  , vpPathBegin     = round (ooPathBegin oo / 0.00002)
  , vpPathEnd       = round ((1.0 - ooPathEnd oo) / 0.00002)
  , vpPathScaleX    = round (200 - ooPathScaleX oo / 0.01)
  , vpPathScaleY    = round (200 - ooPathScaleY oo / 0.01)
  , vpPathShearX    = fromS8 (ooPathShearX oo / 0.01)
  , vpPathShearY    = fromS8 (ooPathShearY oo / 0.01)
  , vpPathTwist     = fromS8 (ooPathTwist oo / 0.01)
  , vpPathTwistBegin = fromS8 (ooPathTwistBegin oo / 0.01)
  , vpPathRadiusOffset = fromS8 (ooPathRadiusOffset oo / 0.01)
  , vpPathTaperX    = fromS8 (ooPathTaperX oo / 0.01)
  , vpPathTaperY    = fromS8 (ooPathTaperY oo / 0.01)
  , vpPathRevolutions = round ((ooPathRevolutions oo - 1.0) / 0.015)
  , vpPathSkew      = fromS8 (ooPathSkew oo / 0.01)
  , vpProfileBegin  = round (ooProfileBegin oo / 0.00002)
  , vpProfileEnd    = round ((1.0 - ooProfileEnd oo) / 0.00002)
  , vpProfileHollow = round (ooProfileHollow oo / 0.00002)
  }
  where
    fromS8 :: Float -> Int
    fromS8 x = let i = round x :: Int
               in if i < 0 then i + 256 else i

-- ================================================================
-- Result types
-- ================================================================

data CompareResult = CompareResult
  { crLocalID     :: !Int
  , crPathCurve   :: !Word8
  , crProfileCurve :: !Word8
  , crFaceMatch   :: !Bool
  , crOracleFaces :: !Int
  , crOurFaces    :: !Int
  , crMaxBboxErr  :: !Float  -- max bbox error across faces (if face count matches)
  , crCrashed     :: !Bool
  , crFeatures    :: !String -- "cut,hollow,taper,twist" etc
  } deriving (Show)

-- ================================================================
-- Mass comparison
-- ================================================================

compareObject :: OracleObject -> IO CompareResult
compareObject oo = do
  let vp = oracleToVolumeParams oo
      pathT = vpPathCurve vp .&. 0x7F
      profT = vpProfileCurve vp .&. 0x0F
      detail = if pathT == 0x20 || pathT == 0x30 then 3 else 1
      features = concat
        [ if ooProfileBegin oo > 0.001 || ooProfileEnd oo < 0.999 then ["cut"] else []
        , if ooProfileHollow oo > 0.001 then ["hollow"] else []
        , if abs (ooPathScaleX oo - 1.0) > 0.01 || abs (ooPathScaleY oo - 1.0) > 0.01 then ["taper"] else []
        , if abs (ooPathTwist oo) > 0.01 || abs (ooPathTwistBegin oo) > 0.01 then ["twist"] else []
        , if abs (ooPathShearX oo) > 0.01 || abs (ooPathShearY oo) > 0.01 then ["shear"] else []
        , if abs (ooPathRadiusOffset oo) > 0.01 then ["radiusOff"] else []
        , if abs (ooPathSkew oo) > 0.01 then ["skew"] else []
        , if ooPathRevolutions oo > 1.01 then ["multirev"] else []
        ]
      featStr = if null features then "plain" else unwords features

  result <- try $ do
    let mesh = generateVolume vp detail
        vs = vmVertices mesh
        is = vmIndices mesh
        fr = vmFaceRanges mesh
    _ <- evaluate (length vs)
    _ <- evaluate (length is)
    return (vs, is, fr)

  case (result :: Either SomeException ([PBRVertex],[Word16],[(Int,Int)])) of
    Left _ -> return CompareResult
      { crLocalID = ooLocalID oo, crPathCurve = pathT, crProfileCurve = profT
      , crFaceMatch = False, crOracleFaces = ooNumFaces oo, crOurFaces = 0
      , crMaxBboxErr = 999, crCrashed = True, crFeatures = featStr }
    Right (vs, _is, fr) -> do
      let oFaces = ooNumFaces oo
          hFaces = length fr
          faceMatch = oFaces == hFaces

      -- Compute bbox error if face counts match
      maxErr <- if faceMatch && not (null vs) && not (null (ooFaces oo))
        then do
          let (sx, sy, sz) = ooScale oo
              (wx, wy, wz) = ooWorldPos oo
              (qx, qy, qz, qw) = ooWorldRot oo
              toWorld (lx, ly, lz) =
                let slx = lx * sx; sly = ly * sy; slz = lz * sz
                    rx = (1 - 2*(qy*qy + qz*qz))*slx + 2*(qx*qy - qz*qw)*sly + 2*(qx*qz + qy*qw)*slz
                    ry = 2*(qx*qy + qz*qw)*slx + (1 - 2*(qx*qx + qz*qz))*sly + 2*(qy*qz - qx*qw)*slz
                    rz = 2*(qx*qz - qy*qw)*slx + 2*(qy*qz + qx*qw)*sly + (1 - 2*(qx*qx + qy*qy))*slz
                in (rx + wx, ry + wy, rz + wz)
              getPos v = let (px,py,pz) = pvPos v in toWorld (px,py,pz)

              bboxErr ((fi, (startI, countI)), oFace) =
                let allIdxs = vmIndices (generateVolume vp detail)
                    ourIdxSlice = take countI $ drop startI (map fromIntegral allIdxs :: [Int])
                    ourWorldVerts = map (\i -> getPos (vs !! i)) ourIdxSlice
                    oracleWorldVerts = [ (x,y,z) | [x,y,z] <- ofVerts oFace ]
                in if null ourWorldVerts || null oracleWorldVerts then 0
                   else
                     let bbox vl = let xs = map (\(x,_,_)->x) vl
                                       ys = map (\(_,y,_)->y) vl
                                       zs = map (\(_,_,z)->z) vl
                                   in ((minimum xs, minimum ys, minimum zs),
                                       (maximum xs, maximum ys, maximum zs))
                         (oMin, oMax) = bbox oracleWorldVerts
                         (hMin, hMax) = bbox ourWorldVerts
                         dist (ax,ay,az) (bx,by,bz) = sqrt ((ax-bx)**2 + (ay-by)**2 + (az-bz)**2)
                     in max (dist oMin hMin) (dist oMax hMax)

              errs = map bboxErr (zip (zip [0::Int ..] fr) (ooFaces oo))
          _ <- evaluate errs
          return (if null errs then 0 else maximum errs)
        else return (-1)

      return CompareResult
        { crLocalID = ooLocalID oo, crPathCurve = pathT, crProfileCurve = profT
        , crFaceMatch = faceMatch, crOracleFaces = oFaces, crOurFaces = hFaces
        , crMaxBboxErr = maxErr, crCrashed = False, crFeatures = featStr }

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  putStrLn "=== Oracle Mass Comparison Tool ==="
  putStrLn "Reading oracle/oracle_firestorm.jsonl..."
  raw <- BS.readFile "oracle/oracle_firestorm.jsonl"
  let lns = BS8.lines raw
      objects = [ obj | l <- lns
                , Right obj <- [eitherDecodeStrict l :: Either String OracleObject]
                , ooPCode obj == 9
                , not (ooIsMesh obj)
                , not (ooIsSculpt obj)
                , ooNumFaces obj > 0
                ]
  putStrLn $ "Testing " ++ show (length objects) ++ " parametric prims..."
  putStrLn ""

  -- Compare all
  results <- mapM compareObject objects

  -- Summary stats
  let crashed = filter crCrashed results
      faceOk = filter (\r -> not (crCrashed r) && crFaceMatch r) results
      faceBad = filter (\r -> not (crCrashed r) && not (crFaceMatch r)) results
      bboxGood = filter (\r -> crMaxBboxErr r >= 0 && crMaxBboxErr r < 0.5) faceOk
      bboxBad = filter (\r -> crMaxBboxErr r >= 0.5) faceOk

  putStrLn "=== SUMMARY ==="
  putStrLn $ "  Total parametric prims: " ++ show (length results)
  putStrLn $ "  Crashed (generateVolume threw): " ++ show (length crashed)
  putStrLn $ "  Face count MATCH: " ++ show (length faceOk)
  putStrLn $ "  Face count MISMATCH: " ++ show (length faceBad)
  putStrLn $ "  Bbox GOOD (<0.5): " ++ show (length bboxGood)
  putStrLn $ "  Bbox BAD (>=0.5): " ++ show (length bboxBad)
  putStrLn ""

  -- Break down by prim type
  putStrLn "=== BY PRIM TYPE ==="
  let byType = groupBy (\a b -> (crPathCurve a, crProfileCurve a) == (crPathCurve b, crProfileCurve b))
             $ sortBy (\a b -> compare (crPathCurve a, crProfileCurve a) (crPathCurve b, crProfileCurve b))
               results
  mapM_ (\grp -> do
    let r = head grp
        n = length grp
        nCrash = length (filter crCrashed grp)
        nFaceOk = length (filter (\x -> not (crCrashed x) && crFaceMatch x) grp)
        nFaceBad = length (filter (\x -> not (crCrashed x) && not (crFaceMatch x)) grp)
        nBboxBad' = length (filter (\x -> crMaxBboxErr x >= 0.5) grp)
    putStrLn $ "  path=0x" ++ showHex (crPathCurve r) "" ++ " prof=" ++ show (crProfileCurve r)
             ++ " (" ++ profileName (crProfileCurve r) ++ "+" ++ pathName (crPathCurve r) ++ ")"
             ++ ": " ++ show n ++ " total"
             ++ " | face_ok=" ++ show nFaceOk
             ++ " face_bad=" ++ show nFaceBad
             ++ " crash=" ++ show nCrash
             ++ " bbox_bad=" ++ show nBboxBad'
    ) byType
  putStrLn ""

  -- Break down by feature
  putStrLn "=== FACE MISMATCHES ==="
  when (not (null faceBad)) $ do
    let first10 = take 20 faceBad
    mapM_ (\r -> putStrLn $ "  localID=" ++ show (crLocalID r)
             ++ " path=0x" ++ showHex (crPathCurve r) "" ++ " prof=" ++ show (crProfileCurve r)
             ++ " oracle=" ++ show (crOracleFaces r) ++ " ours=" ++ show (crOurFaces r)
             ++ " [" ++ crFeatures r ++ "]"
      ) first10
  putStrLn ""

  -- Bbox errors detail
  putStrLn "=== BBOX ERRORS (>= 0.5) ==="
  when (not (null bboxBad)) $ do
    let sorted = take 20 $ sortBy (\a b -> compare (crMaxBboxErr b) (crMaxBboxErr a)) bboxBad
    mapM_ (\r -> putStrLn $ "  localID=" ++ show (crLocalID r)
             ++ " path=0x" ++ showHex (crPathCurve r) "" ++ " prof=" ++ show (crProfileCurve r)
             ++ " maxErr=" ++ showF (crMaxBboxErr r)
             ++ " [" ++ crFeatures r ++ "]"
      ) sorted
  putStrLn ""

  -- Crashes detail
  putStrLn "=== CRASHES ==="
  when (not (null crashed)) $ do
    mapM_ (\r -> putStrLn $ "  localID=" ++ show (crLocalID r)
             ++ " path=0x" ++ showHex (crPathCurve r) "" ++ " prof=" ++ show (crProfileCurve r)
             ++ " [" ++ crFeatures r ++ "]"
      ) (take 20 crashed)

showF :: Float -> String
showF f = show f

when :: Bool -> IO () -> IO ()
when True  a = a
when False _ = return ()

profileName :: Word8 -> String
profileName 0 = "CIRCLE"
profileName 1 = "SQUARE"
profileName 3 = "EQUILATERAL"
profileName 5 = "HALF_CIRCLE"
profileName n = "UNKNOWN(" ++ show n ++ ")"

pathName :: Word8 -> String
pathName 0x10 = "LINE"
pathName 0x20 = "CIRCLE"
pathName n    = "UNKNOWN(0x" ++ showHex n "" ++ ")"
