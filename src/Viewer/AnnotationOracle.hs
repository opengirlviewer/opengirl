{-# LANGUAGE OverloadedStrings #-}
-- | Phase 3 replay-side consumer for the mesh-pick annotation tool.
--
-- Reads a JSON Lines annotation file produced by Viewer.AnnotationTool,
-- replays the source capture frame-by-frame, and at each annotated frame
-- captures scene state for the annotated mesh UUID + applies per-wrong-class
-- pass-criterion logic. Emits a verdict JSON Lines file: one verdict per
-- annotation with PASS / FAIL / INDETERMINATE / MANUAL_REVIEW result.
--
-- Per yeuph 2026-05-11 dispatch (relayed via C/):
-- - distorted_mesh class: v1 MANUAL_REVIEW dump (Option #4); v2 plans
--   mesh-world-bbox-stddev automation (Option #2)
-- - 4 straightforward classes implement automated PASS/FAIL:
--   missing_mesh / wrong_position / off_by_oom / partial_render
-- - 6 deferred classes (missing_texture / wrong_color / atlas_glitch /
--   blink_gap / lighting / other) emit INDETERMINATE with stub criterion
--   until first annotated example arrives
--
-- Lives on network-replay-arc-phase1 branch (replay-tool-class infra;
-- never master per yeuph "never master" architectural directive).
module Viewer.AnnotationOracle
  ( -- * Types
    Annotation(..)
  , Verdict(..)
  , VerdictResult(..)
    -- * Loading + grouping
  , loadAnnotations
  , groupByFrame
    -- * Per-frame oracle check
  , checkAnnotation
    -- * Verdict output
  , openVerdictFile
  , writeVerdict
  , closeVerdictFile
  , VerdictHandle
    -- * Tolerance defaults (exposed for tuning)
  , defaultPositionToleranceMeters
  , defaultOffByOomFactor
    -- * Misc
  , verdictResultLabel
  ) where

import Data.IORef
import Data.Word (Word32, Word64)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (formatTime, defaultTimeLocale)
import System.IO (IOMode(..), openFile, hClose, Handle)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory)
import qualified Data.Aeson as A
import qualified Data.Aeson.Types as AT
import qualified Data.Aeson.KeyMap as AKM
import qualified Data.Aeson.Encoding as AE
import qualified Data.ByteString.Lazy as BSL
import qualified Data.ByteString.Lazy.Char8 as BSL8

import Viewer.SceneTypes (SceneObject(..))
import LLCommon.UUID (uuidToString)

-- | One annotation record from the v1 JSON Lines schema.
data Annotation = Annotation
  { anFrame        :: !Word64
  , anMeshUUID     :: !String
  , anAvatarUUID   :: !(Maybe String)
  , anObjectType   :: !String
  , anObjectPos    :: !(Double, Double, Double)
  , anObjectScale  :: !(Maybe (Double, Double, Double))
  , anWrongClass   :: !Text
  , anSeverity     :: !Int
  , anDescription  :: !Text
  , anRegionName   :: !Text
  , anRegionHandle :: !Word64
  , anTimestamp    :: !String
  } deriving (Show)

-- | Verdict result enum.
data VerdictResult
  = Pass
  | Fail !Text                       -- reason
  | Indeterminate !Text              -- why we couldn't decide
  | ManualReview                     -- distorted_mesh + deferred classes
  deriving (Show, Eq)

-- | Full verdict record: annotation context + result + scene-state snapshot.
data Verdict = Verdict
  { vAnnotation   :: !Annotation
  , vResult       :: !VerdictResult
  , vSceneSnap    :: !A.Value         -- captured scene state at frame (for manual review)
  , vReportedAt   :: !String          -- ISO8601 wall-clock timestamp
  } deriving (Show)

#ifndef BG_DEV_TOOLS
-- [DEVTOOLS] user flavor: annotation files are written only by the dev-only
-- annotation tool, so the reader (and its schema decoder) is dev-only too.
-- Callers see an empty list, the same as an annotation file with no rows.
{-# INLINE loadAnnotations #-}
loadAnnotations :: FilePath -> IO [Annotation]
loadAnnotations _ = return []
#else
-- Aeson decoder for the annotation v1 schema.
instance A.FromJSON Annotation where
  parseJSON = A.withObject "Annotation" $ \o -> do
    sch <- o A..:? "schema" A..!= ("annotation_v1" :: Text)
    AT.modifyFailure (\msg -> "schema=" ++ T.unpack sch ++ ": " ++ msg) $ do
      frame      <- o A..: "frame"
      mesh       <- o A..: "mesh_uuid"
      avatar     <- o A..:? "avatar_uuid"
      objType    <- o A..: "object_type"
      objPosArr  <- o A..: "object_pos" :: AT.Parser [Double]
      objPos     <- case objPosArr of
                      [x, y, z] -> return (x, y, z)
                      _ -> fail "object_pos must be [x,y,z]"
      mScaleArr  <- o A..:? "object_scale" :: AT.Parser (Maybe [Double])
      let objScale = case mScaleArr of
            Just [a, b, c] -> Just (a, b, c)
            _              -> Nothing
      cls        <- o A..: "wrong_class"
      sev        <- o A..: "severity"
      desc       <- o A..:? "description" A..!= T.empty
      regName    <- o A..:? "region_name" A..!= T.empty
      regHandle  <- o A..:? "region_handle" A..!= 0
      ts         <- o A..:? "timestamp" A..!= ""
      return $ Annotation frame mesh avatar objType objPos objScale
                          cls sev desc regName regHandle ts

-- | Read a JSON Lines annotation file; skip blank lines + lines that
-- fail to parse. Returns annotations in file order.
loadAnnotations :: FilePath -> IO [Annotation]
loadAnnotations path = do
  ctn <- BSL.readFile path
  let rawLines = BSL8.lines ctn
      parseLine bs
        | BSL.null bs = Nothing
        | otherwise = case A.eitherDecode bs of
            Right a -> Just a
            Left _  -> Nothing
  return [a | mbs <- rawLines, Just a <- [parseLine mbs]]
#endif

-- | Group annotations by their frame number for per-frame lookup.
groupByFrame :: [Annotation] -> Map.Map Word64 [Annotation]
groupByFrame = foldr (\a m -> Map.insertWith (++) (anFrame a) [a] m) Map.empty

-- | Default tolerance for wrong_position check. 1 meter — generous
-- because attachment positions can drift with skinning + bone-updates.
defaultPositionToleranceMeters :: Double
defaultPositionToleranceMeters = 1.0

-- | Default factor for off_by_oom check. 5× scale-magnitude is the
-- Big-Shoe-class threshold.
defaultOffByOomFactor :: Double
defaultOffByOomFactor = 5.0

-- | The per-frame oracle check. Takes:
-- - one annotation to validate
-- - the current scene snapshot (objectsRaw — keyed by localID)
-- - mesh-cache callbacks (vertex/triangle counts via lookupVtxIdxCount)
-- - the current visible-set localIDs (post-frustum-cull)
--
-- Returns a Verdict with result + scene-state snapshot (for manual review).
checkAnnotation
  :: Annotation
  -> Map.Map Word32 SceneObject               -- objectsRaw
  -> Set.Set Word32                            -- visible localIDs this frame
  -> (Word32 -> IO (Maybe (Int, Int, Bool)))   -- localID -> (idxCount, vtxCount, isRigged)
  -> IO Verdict
checkAnnotation ann objects visible queryMesh = do
  now <- getCurrentTime
  let tsIso = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" now
      targetUuid = anMeshUUID ann
      -- Find the SceneObject matching the annotated mesh UUID.
      mFound = lookup targetUuid
                 [ (uuidToString (soFullID so), so) | so <- Map.elems objects ]
  -- Build per-class verdict
  (result, snap) <- evalCriterion ann mFound objects visible queryMesh
  return Verdict
    { vAnnotation = ann
    , vResult     = result
    , vSceneSnap  = snap
    , vReportedAt = tsIso
    }

-- | Per-class criterion dispatch.
evalCriterion
  :: Annotation
  -> Maybe SceneObject              -- the matching scene object (Nothing = not in scene)
  -> Map.Map Word32 SceneObject
  -> Set.Set Word32
  -> (Word32 -> IO (Maybe (Int, Int, Bool)))
  -> IO (VerdictResult, A.Value)
evalCriterion ann mFound _objects visible queryMesh = do
  let cls = anWrongClass ann
      snap0 = sceneSnapshotJson ann mFound
  case T.unpack cls of
    "missing_mesh" ->
      case mFound of
        Nothing -> return
          ( Pass
          , addSnapNote snap0 "Scene-side absent: missing_mesh bug REPRODUCED" )
        Just so -> do
          let lid = soLocalID so
              isVisible = Set.member lid visible
          mDraw <- queryMesh lid
          case (isVisible, mDraw) of
            (False, _) -> return
              ( Pass
              , addSnapNote snap0 "Present-but-not-visible: still missing visually" )
            (True, Just (idxCount, _, _)) | idxCount > 0 -> return
              ( Fail "mesh is present in scene + visible + has draw indices: bug not reproduced"
              , addSnapNote snap0 ("idxCount=" <> T.pack (show idxCount)) )
            (True, Just (0, _, _)) -> return
              ( Pass
              , addSnapNote snap0 "Visible flag set but zero index count: degenerate-mesh state" )
            (True, Nothing) -> return
              ( Pass
              , addSnapNote snap0 "Visible but no buffers in mesh-cache yet" )
            _ -> return (Indeterminate "mesh-cache query inconclusive", snap0)

    "wrong_position" ->
      case mFound of
        Nothing -> return
          ( Indeterminate "mesh not in current scene snapshot"
          , snap0 )
        Just so -> do
          let (ax, ay, az) = anObjectPos ann
              (sx, sy, sz) = ( realToFrac (soPosX so) :: Double
                             , realToFrac (soPosY so) :: Double
                             , realToFrac (soPosZ so) :: Double )
              dx = sx - ax
              dy = sy - ay
              dz = sz - az
              dist = sqrt (dx*dx + dy*dy + dz*dz)
              tol = defaultPositionToleranceMeters
          if dist > tol
            then return
              ( Pass
              , addSnapNote snap0 (T.pack ("position-delta=" <> show dist
                                          <> "m > tolerance=" <> show tol <> "m")) )
            else return
              ( Fail (T.pack ("position-delta=" <> show dist
                              <> "m within tolerance=" <> show tol <> "m: position not wrong"))
              , addSnapNote snap0 (T.pack ("position-delta=" <> show dist <> "m")) )

    "off_by_oom" ->
      case mFound of
        Nothing -> return
          ( Indeterminate "mesh not in current scene snapshot"
          , snap0 )
        Just so ->
          case anObjectScale ann of
            Nothing -> return
              ( Indeterminate "annotation has no recorded object_scale to compare against"
              , snap0 )
            Just (ax, ay, az) -> do
              let sx = realToFrac (soScaleX so) :: Double
                  sy = realToFrac (soScaleY so) :: Double
                  sz = realToFrac (soScaleZ so) :: Double
                  annMag = sqrt (ax*ax + ay*ay + az*az)
                  sMag = sqrt (sx*sx + sy*sy + sz*sz)
                  ratio = if annMag > 1e-6 then sMag / annMag else 1.0
                  factor = defaultOffByOomFactor
              if ratio > factor || ratio < (1.0 / factor)
                then return
                  ( Pass
                  , addSnapNote snap0 (T.pack ("scale-ratio=" <> show ratio
                                              <> " exceeds factor=" <> show factor)) )
                else return
                  ( Fail (T.pack ("scale-ratio=" <> show ratio
                                  <> " within factor=" <> show factor <> ": not off-by-oom"))
                  , addSnapNote snap0 (T.pack ("scale-ratio=" <> show ratio)) )

    "partial_render" ->
      case mFound of
        Nothing -> return
          ( Pass
          , addSnapNote snap0 "Scene-side absent: partial-render extreme case" )
        Just so -> do
          let lid = soLocalID so
              isVisible = Set.member lid visible
          mDraw <- queryMesh lid
          case mDraw of
            Just (idxCount, vtxCount, _) -> do
              let tris = idxCount `div` 3
              -- partial_render heuristic: very low triangle count for a "visible" mesh,
              -- OR mesh in cache but invisible. Threshold 10 tris.
              if isVisible && tris < 10 && idxCount > 0
                then return
                  ( Pass
                  , addSnapNote snap0
                      (T.pack ("very low triangle count: tris=" <> show tris
                               <> " idx=" <> show idxCount <> " vtx=" <> show vtxCount)) )
                else if not isVisible
                  then return
                    ( Indeterminate "mesh present but not in current visible-set"
                    , addSnapNote snap0
                        (T.pack ("tris=" <> show tris <> " idx=" <> show idxCount)) )
                  else return
                    ( Fail (T.pack ("mesh fully rendered: tris=" <> show tris
                                    <> " (>= 10 threshold)"))
                    , addSnapNote snap0
                        (T.pack ("tris=" <> show tris <> " idx=" <> show idxCount)) )
            Nothing -> return
              ( Pass
              , addSnapNote snap0 "mesh has no buffers in cache: extreme partial-render" )

    -- distorted_mesh: v1 manual-review dump
    "distorted_mesh" ->
      return (ManualReview, snap0)

    -- Deferred classes: stub-criterion until first annotated example
    _ -> return
      ( Indeterminate (T.pack ("wrong_class=" <> T.unpack (anWrongClass ann)
                               <> " pass-criterion deferred to v2; see backlog"))
      , snap0 )

-- | Build the per-annotation scene-state snapshot JSON.
sceneSnapshotJson :: Annotation -> Maybe SceneObject -> A.Value
sceneSnapshotJson ann mFound =
  let baseFields =
        [ "annotation_frame" A..= anFrame ann
        , "annotation_mesh_uuid" A..= anMeshUUID ann
        , "annotation_wrong_class" A..= anWrongClass ann
        , "annotation_severity" A..= anSeverity ann
        , "annotation_description" A..= anDescription ann
        ]
      sceneFields = case mFound of
        Nothing -> [ "scene_match" A..= A.String "NOT_FOUND" ]
        Just so ->
          [ "scene_match" A..= A.String "FOUND"
          , "scene_localid" A..= soLocalID so
          , "scene_parentid" A..= soParentID so
          , "scene_pcode" A..= soPCode so
          , "scene_pos" A..= [ realToFrac (soPosX so) :: Double
                             , realToFrac (soPosY so), realToFrac (soPosZ so) ]
          , "scene_scale" A..= [ realToFrac (soScaleX so) :: Double
                               , realToFrac (soScaleY so), realToFrac (soScaleZ so) ]
          , "scene_full_uuid" A..= uuidToString (soFullID so)
          , "scene_is_sculpt" A..= soIsSculpt so
          , "scene_has_meshid" A..= maybe False (const True) (soMeshID so)
          ]
  in A.object (baseFields ++ sceneFields)

-- | Append a "criterion_note" field to the snapshot (for human-readability).
addSnapNote :: A.Value -> Text -> A.Value
addSnapNote (A.Object o) note =
  A.Object (AKM.insert "criterion_note" (A.String note) o)
addSnapNote v _ = v

-- | Opaque output-file handle. Use openVerdictFile / writeVerdict / closeVerdictFile.
data VerdictHandle = VerdictHandle
  { vhPath :: !FilePath
  , vhHandle :: !Handle
  , vhCount :: !(IORef Int)
  }

openVerdictFile :: FilePath -> IO VerdictHandle
openVerdictFile path = do
  createDirectoryIfMissing True (takeDirectory path)
  h <- openFile path WriteMode
  c <- newIORef 0
  return VerdictHandle { vhPath = path, vhHandle = h, vhCount = c }

writeVerdict :: VerdictHandle -> Verdict -> IO ()
writeVerdict vh v = do
  let line = encodeVerdictLine v
  BSL.hPut (vhHandle vh) line
  BSL.hPut (vhHandle vh) (BSL8.pack "\n")
  modifyIORef' (vhCount vh) (+1)

closeVerdictFile :: VerdictHandle -> IO Int
closeVerdictFile vh = do
  hClose (vhHandle vh)
  c <- readIORef (vhCount vh)
  return c

-- | Encode one verdict as a JSON Lines record.
encodeVerdictLine :: Verdict -> BSL.ByteString
encodeVerdictLine v =
  AE.encodingToLazyByteString $ AE.pairs
    (  AE.pair "schema"        (AE.text "verdict_v1")
    <> AE.pair "reported_at"   (AE.string (vReportedAt v))
    <> AE.pair "annotation_frame" (AE.word64 (anFrame (vAnnotation v)))
    <> AE.pair "annotation_mesh_uuid" (AE.string (anMeshUUID (vAnnotation v)))
    <> AE.pair "annotation_wrong_class" (AE.text (anWrongClass (vAnnotation v)))
    <> AE.pair "annotation_severity" (AE.int (anSeverity (vAnnotation v)))
    <> AE.pair "annotation_description" (AE.text (anDescription (vAnnotation v)))
    <> AE.pair "annotation_timestamp" (AE.string (anTimestamp (vAnnotation v)))
    <> AE.pair "result" (resultEncoding (vResult v))
    <> AE.pair "scene_snapshot" (AE.value (vSceneSnap v))
    )

resultEncoding :: VerdictResult -> AE.Encoding
resultEncoding Pass = AE.pairs
  ( AE.pair "verdict" (AE.text "PASS")
 <> AE.pair "reason" AE.null_ )
resultEncoding (Fail r) = AE.pairs
  ( AE.pair "verdict" (AE.text "FAIL")
 <> AE.pair "reason" (AE.text r) )
resultEncoding (Indeterminate r) = AE.pairs
  ( AE.pair "verdict" (AE.text "INDETERMINATE")
 <> AE.pair "reason" (AE.text r) )
resultEncoding ManualReview = AE.pairs
  ( AE.pair "verdict" (AE.text "MANUAL_REVIEW")
 <> AE.pair "reason" (AE.text "see scene_snapshot for capture data") )

-- | Short string label for log-line use.
verdictResultLabel :: VerdictResult -> String
verdictResultLabel Pass               = "PASS"
verdictResultLabel (Fail _)           = "FAIL"
verdictResultLabel (Indeterminate _)  = "INDETERMINATE"
verdictResultLabel ManualReview       = "MANUAL_REVIEW"
