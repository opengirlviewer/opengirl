-- | Scene health check: automatic runtime diagnostics that compare
-- our rendering state against what SHOULD be rendered.
--
-- PURPOSE: Prevent silent rendering failures. When a category of objects
-- (sculpt, mesh, parametric) is rendering with wrong/fallback geometry,
-- this module flags it loudly and immediately with actionable information.
--
-- MOTIVATION: The "geometry distortion" bug (2026-03-06) went undetected
-- for 12+ hours because: (1) OracleCompare only tested parametric prims,
-- (2) no runtime metric flagged 601 sculpt objects using placeholder
-- geometry, (3) counters existed but weren't compared against expectations.
-- This module ensures that class of bug is caught in seconds, not hours.
module Viewer.SceneHealth
  ( SceneHealthReport(..)
  , CategoryReport(..)
  , runSceneHealthCheck
  , formatHealthReport
  ) where

import Data.Word (Word8, Word32)
import qualified Data.Map.Strict as Map

import LLCommon.UUID (LLUUID, isNull)
import Viewer.SceneTypes (SceneObject(..), VolumeParams(..))
import Viewer.MeshCache (MeshBuffersH)
import Viewer.SculptCache (SculptBuffers)
import Data.Bits ((.&.))

data CategoryReport = CategoryReport
  { crTotal      :: !Int   -- ^ Total objects in this category
  , crRenderedOK :: !Int   -- ^ Objects rendering with correct geometry source
  , crFallback   :: !Int   -- ^ Objects rendering with fallback (wrong) geometry
  , crMissing    :: !Int   -- ^ Objects not rendering at all (no data)
  , crDetails    :: !String -- ^ Human-readable explanation of issues
  } deriving (Show)

data SceneHealthReport = SceneHealthReport
  { shrTotalObjects  :: !Int
  , shrMesh          :: !CategoryReport
  , shrSculpt        :: !CategoryReport
  , shrParametric    :: !CategoryReport
  , shrFlex          :: !CategoryReport
  , shrOther         :: !Int  -- ^ non-volume objects (trees, avatars, etc.)
  } deriving (Show)

-- | Run the scene health check against current cache state.
-- Takes: all nearby pCode=9 objects, mesh cache snapshot, sculpt cache snapshot,
-- volume cache keys (set of VolumeParams that have been generated).
{-# INLINE runSceneHealthCheck #-}
runSceneHealthCheck
  :: [SceneObject]                          -- ^ All nearby pCode=9 objects
  -> Map.Map LLUUID MeshBuffersH            -- ^ Mesh cache snapshot (primitive handles)
  -> Map.Map (LLUUID, Word8) SculptBuffers  -- ^ Sculpt cache snapshot
  -> Map.Map VolumeParams a                 -- ^ Volume cache (parametric meshes)
  -> SceneHealthReport
runSceneHealthCheck objects meshSnap sculptSnap volCache =
  let -- Categorize each object
      volumes = filter (\so -> soPCode so == 9) objects

      -- Mesh objects: have a mesh UUID
      meshObjs = [so | so <- volumes, soMeshID so /= Nothing]
      meshOK   = [so | so <- meshObjs
                     , Just mid <- [soMeshID so]
                     , Map.member mid meshSnap]
      meshMiss = length meshObjs - length meshOK

      -- Sculpt objects: isSculpt=True, no mesh
      sculptObjs = [so | so <- volumes, soIsSculpt so, soMeshID so == Nothing]
      sculptOK   = [so | so <- sculptObjs
                       , Just sid <- [soSculptID so]
                       , Map.member (sid, soSculptType so) sculptSnap]
      sculptNoID = length [so | so <- sculptObjs, soSculptID so == Nothing]
      sculptFB   = length sculptObjs - length sculptOK

      -- Flex prims: pathCurve has 0x80 flag
      isFlex so = vpPathCurve (soVolume so) .&. 0x80 /= 0
      flexObjs = [so | so <- volumes
                     , not (soIsSculpt so)
                     , soMeshID so == Nothing
                     , isFlex so]

      -- Parametric objects: not mesh, not sculpt, not flex
      paramObjs = [so | so <- volumes
                      , not (soIsSculpt so)
                      , soMeshID so == Nothing
                      , not (isFlex so)]
      paramOK   = [so | so <- paramObjs, Map.member (soVolume so) volCache]
      paramFB   = length paramObjs - length paramOK

      -- Other pCode types (trees, avatars, etc.)
      otherCount = length objects - length volumes

      sculptDetail = if sculptNoID > 0
        then "  " ++ show sculptNoID ++ " sculpt objects have no texture UUID (parse issue)"
        else if sculptFB > 0
        then "  " ++ show sculptFB ++ " sculpt objects using fallback (downloading or decode failed)"
        else ""

      meshDetail = if meshMiss > 0
        then "  " ++ show meshMiss ++ " mesh objects not yet downloaded"
        else ""

      paramDetail = if paramFB > 0
        then "  " ++ show paramFB ++ " parametric prims using unit fallback (generateVolume may have failed)"
        else ""

  in SceneHealthReport
    { shrTotalObjects = length volumes
    , shrMesh = CategoryReport
        { crTotal = length meshObjs
        , crRenderedOK = length meshOK
        , crFallback = 0
        , crMissing = meshMiss
        , crDetails = meshDetail
        }
    , shrSculpt = CategoryReport
        { crTotal = length sculptObjs
        , crRenderedOK = length sculptOK
        , crFallback = sculptFB
        , crMissing = 0
        , crDetails = sculptDetail
        }
    , shrParametric = CategoryReport
        { crTotal = length paramObjs
        , crRenderedOK = length paramOK
        , crFallback = paramFB
        , crMissing = 0
        , crDetails = paramDetail
        }
    , shrFlex = CategoryReport
        { crTotal = length flexObjs
        , crRenderedOK = length flexObjs  -- flex always renders (just rigid)
        , crFallback = 0
        , crMissing = 0
        , crDetails = if not (null flexObjs)
                      then "  " ++ show (length flexObjs) ++ " flex prims render rigid (no physics sim, expected)"
                      else ""
        }
    , shrOther = otherCount
    }

-- | Format health report as human-readable lines for console output.
{-# INLINE formatHealthReport #-}
formatHealthReport :: SceneHealthReport -> [String]
formatHealthReport rpt =
  let total = shrTotalObjects rpt
      ok = crRenderedOK (shrMesh rpt) + crRenderedOK (shrSculpt rpt)
         + crRenderedOK (shrParametric rpt) + crRenderedOK (shrFlex rpt)
      pct = if total == 0 then 100.0
            else fromIntegral ok / fromIntegral total * 100.0 :: Double
      issues = crFallback (shrSculpt rpt) + crMissing (shrMesh rpt)
             + crFallback (shrParametric rpt)

      fmtCat name cr =
        let status = if crTotal cr == 0 then "  (none)"
              else if crRenderedOK cr == crTotal cr
              then "  OK"
              else "  ** " ++ show (crFallback cr + crMissing cr) ++ " ISSUES **"
        in "  " ++ padR 12 name ++ show (crRenderedOK cr) ++ "/" ++ show (crTotal cr)
           ++ status
           ++ (if null (crDetails cr) then "" else "\n" ++ crDetails cr)

      padR n s = s ++ replicate (max 0 (n - length s)) ' '

      header = "=== SCENE HEALTH CHECK ==="
      summary = "  Volume objects: " ++ show total
              ++ " | OK: " ++ show ok ++ "/" ++ show total
              ++ " (" ++ showF1 pct ++ "%)"
      verdict
        | issues == 0 = "  VERDICT: ALL CLEAR"
        | issues < 10 = "  VERDICT: " ++ show issues ++ " minor issues"
        | otherwise   = "  VERDICT: " ++ show issues ++ " OBJECTS NEED ATTENTION <<<"

  in [ header
     , summary
     , fmtCat "Mesh:" (shrMesh rpt)
     , fmtCat "Sculpt:" (shrSculpt rpt)
     , fmtCat "Parametric:" (shrParametric rpt)
     , fmtCat "Flex:" (shrFlex rpt)
     , verdict
     , "==========================="
     ]

-- | Format a Double to 1 decimal place.
showF1 :: Double -> String
showF1 x = let s = show (round (x * 10) :: Int)
               n = length s
           in if n <= 1 then "0." ++ s
              else take (n - 1) s ++ "." ++ drop (n - 1) s
