{-# LANGUAGE OverloadedStrings #-}
-- | Mesh-pick annotation tool: human-eye-ground-truth → machine-readable JSON.
--
-- Built per yeuph 2026-05-11 dispatch (relayed via C/). Lives ONLY on the
-- network-replay-arc-phase1 branch lineage; the master shim
-- Viewer.NetworkReplay does not reference this module so master remains
-- untouched.
--
-- Flow:
--   1. yeuph hits Ctrl+Shift+A (WndProc.hs) -> toggleAnnotationMode
--   2. left-click in 3D viewport (mesh-pick raycast in main loop)
--      -> if annotation mode active, captureAnnotationPick is called
--      -> records picked-object UUID + auto-populated context fields
--      -> renderAnnotationPanel displays a panel via UICmd
--   3. yeuph picks wrong-class / severity / types description
--   4. yeuph clicks Save -> saveAnnotation appends a JSON line
--   5. JSON Lines file at OPENGIRL_ANNOTATIONS_PATH or default
--      test_b_amd_out/annotations/<session_id>.jsonl
module Viewer.AnnotationTool
  ( -- * State types
    AnnotationState
  , AnnotationDraft(..)
  , WrongClass(..)
    -- * Initialization
  , newAnnotationState
    -- * Mode control
  , toggleAnnotationMode
  , isAnnotationModeActive
    -- * Pick capture
  , captureAnnotationPick
  , clearAnnotationDraft
  , hasAnnotationDraft
    -- * Field updates (UI -> state)
  , setWrongClassIdx
  , setSeverity
  , setDescription
    -- * State getters (state -> UI)
  , getAnnotationDraft
  , getWrongClassIdx
  , getSeverity
  , getDescription
  , getSavedCount
    -- * Hover (v2 — replaces sphere-raycast for skinned-mesh accuracy)
  , AnnotationHover(..)
  , setAnnotationHover
  , getAnnotationHover
    -- * Hover sticky-debounce (residual-flicker fix 2026-05-16)
  , captureHoverSticky
  , resolveHoverSticky
    -- * F4-v2 (2026-05-16 bug-mesh-highlight-time-degrade-fix-v2): cursor-hover
    -- auto-extends protect — exposes the sticky's mesh-asset UUID so the main
    -- loop's protect-set computation can keep the cursor-target mesh in atlas.
  , getHoverStickyMesh
    -- * F4-v3.1 Part A' (iter N+2 2026-05-16): peek the sticky's full record
    -- without mutation (no frame-budget decrement, no clear-on-move). Used by
    -- the spatial-sticky lock to prevent mesh-hash-cycling flicker at stationary
    -- cursor over overlapping/animated meshes.
  , peekHoverSticky
    -- * Save
  , saveAnnotation
    -- * Wrong-class enum
  , wrongClassLabels
  , wrongClassFromIdx
    -- * Output path
  , annotationsOutputPath
  ) where

import Data.IORef
import Data.Int (Int32)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (formatTime, defaultTimeLocale)
import Data.Word (Word32, Word64)
import LLCommon.UUID (LLUUID)
-- [DEVTOOLS] The annotation tool works only in the dev flavor (cabal -f +dev-tools ->
-- BG_DEV_TOOLS). In the user flavor toggleAnnotationMode is a no-op, so the mode can never
-- turn on: no pick is captured, no panel shows, nothing is written. The state type and its
-- getters stay (GUI state record shape unchanged); they answer "mode off", which is what a
-- dev-build user who never pressed Ctrl+Shift+A already sees.
#ifdef BG_DEV_TOOLS
import qualified Viewer.SmallFileWriter as SFW
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (hFlush, stdout)
import qualified Data.Aeson.Encoding as AE
import qualified Data.ByteString.Lazy as BSL
import qualified Data.ByteString.Lazy.Char8 as BSL8
#endif

-- | Wrong-class enum for annotation classification.
-- Union of design-memo spec (yeuph 2026-05-10) + observed-bug-class additions
-- from recent session arcs (atlas_glitch / blink_gap / lighting).
-- C/-ratified Option 2 (strict superset preserves both).
data WrongClass
  = DistortedMesh   -- B1-class: bones/weights wrong, mesh visibly torn
  | MissingMesh     -- Mesh missing (showing box or invisible)
  | MissingTexture  -- Texture failed to load / showing default
  | WrongColor      -- Color/tint visibly wrong
  | WrongPosition   -- Object placement / pose wrong
  | OffByOom        -- Off-by-order-of-magnitude (size or scale grossly wrong)
  | PartialRender   -- Mesh only partially rendered (some faces missing)
  | AtlasGlitch     -- Atlas corruption / wrong UV mapping
  | BlinkGap        -- Blink/gap during movement (visibility-set churn)
  | Lighting        -- Lighting/shadow visibly wrong
  | OtherClass      -- Other (see description)
  deriving (Show, Eq, Enum, Bounded)

wrongClassLabels :: [Text]
wrongClassLabels =
  [ "Distorted mesh (B1)"
  , "Missing mesh"
  , "Missing texture"
  , "Wrong color/tint"
  , "Wrong position/pose"
  , "Off by order-of-magnitude"
  , "Partial render"
  , "Atlas glitch"
  , "Blink / gap"
  , "Lighting"
  , "Other"
  ]

wrongClassFromIdx :: Int -> WrongClass
wrongClassFromIdx i = case i of
  0  -> DistortedMesh
  1  -> MissingMesh
  2  -> MissingTexture
  3  -> WrongColor
  4  -> WrongPosition
  5  -> OffByOom
  6  -> PartialRender
  7  -> AtlasGlitch
  8  -> BlinkGap
  9  -> Lighting
  _  -> OtherClass

#ifdef BG_DEV_TOOLS
wrongClassToWire :: WrongClass -> Text
wrongClassToWire DistortedMesh  = "distorted_mesh"
wrongClassToWire MissingMesh    = "missing_mesh"
wrongClassToWire MissingTexture = "missing_texture"
wrongClassToWire WrongColor     = "wrong_color"
wrongClassToWire WrongPosition  = "wrong_position"
wrongClassToWire OffByOom       = "off_by_oom"
wrongClassToWire PartialRender  = "partial_render"
wrongClassToWire AtlasGlitch    = "atlas_glitch"
wrongClassToWire BlinkGap       = "blink_gap"
wrongClassToWire Lighting       = "lighting"
wrongClassToWire OtherClass     = "other"
#endif

-- | Snapshot of context at click time. Auto-populated when annotation pick
-- fires; user fills wrong-class / severity / description before Save.
data AnnotationDraft = AnnotationDraft
  { adFrame        :: !Word64
  , adMeshUUID     :: !String   -- soFullID of picked object (mesh's host prim UUID)
  , adAvatarUUID   :: !(Maybe String)  -- soParentID-walked-up if attachment
  , adObjType      :: !String   -- "Avatar" / "Mesh" / "Sculpt" / "Prim"
  , adRegionHandle :: !Word64
  , adRegionName   :: !Text
  , adCamPos       :: !(Float, Float, Float)
  , adCamFocus     :: !(Float, Float, Float)
  , adObjectPos    :: !(Float, Float, Float)
  , adObjectLocalID :: !Word32
  , adObjectPCode  :: !Word32
  } deriving (Show)

-- | Hover snapshot for the mesh under the cursor in annotation mode.
-- Updated per-frame from rendererReadWorldPosition + nearest-mesh-center
-- match. Used to (a) drive the gold-outline visual feedback and (b) be
-- the primary pick result when the user left-clicks (replaces the
-- bind-pose sphere raycast that misses post-skinning displaced geometry).
data AnnotationHover = AnnotationHover
  { ahMeshUUID    :: !String              -- picked mesh's full UUID (string form)
  , ahLocalID     :: !Word32              -- scene-object local ID for bbox lookup
  , ahScreenMinX  :: !Float               -- screen-space bbox (for outline draw)
  , ahScreenMinY  :: !Float
  , ahScreenMaxX  :: !Float
  , ahScreenMaxY  :: !Float
  , ahWorldPos    :: !(Float, Float, Float) -- world position read from depth/world-pos buffer
  , ahMeshHash    :: !Word32              -- meshHash for rendererSetHoverHash re-emit (sticky path)
  -- F4-v2 (2026-05-16 bug-mesh-highlight-time-degrade-fix-v2): mesh-asset
  -- UUID (soMeshID), distinct from ahMeshUUID which is the scene-object's
  -- soFullID. The protect-set in OpenGirl.hs is keyed by mesh-asset UUID;
  -- carrying it on the hover record lets the protect-set computation add
  -- the cursor-target mesh to fullProtect so it can't be evicted while the
  -- user is hovering it. Maybe because not every hover succeeds in
  -- resolving its scene object (visibleMatches=0 path).
  , ahMeshAssetUUID :: !(Maybe LLUUID)
  } deriving (Show)

-- | Internal: mutable annotation tool state. Single IORef holding the
-- record keeps the GUIState surface minimal (one field).
data AnnotationStateData = AnnotationStateData
  { asdMode         :: !Bool             -- annotation mode active
  , asdDraft        :: !(Maybe AnnotationDraft)
  , asdWrongClass   :: !Int              -- combo index (0..7)
  , asdSeverity     :: !Int              -- 1..5
  , asdDescription  :: !Text
  , asdSavedCount   :: !Int
  , asdSessionStamp :: !String           -- "YYYYMMDD_HHMMSS" locked at first use
  , asdHover        :: !(Maybe AnnotationHover)  -- current hover under cursor (annot mode only)
    -- bug-mesh-highlight-residual-flicker (2026-05-16): sticky-hover debounce.
    -- The hover-pick (rendererReadWorldPosition or rendererSampleMeshHashAt)
    -- returns "no geometry" ~5% of stationary-cursor frames due to sub-pixel
    -- jitter on alpha-tested mesh edges + occasional atlas eviction churn.
    -- Without debounce, the gold outline flickers visibly. The sticky state
    -- preserves the last successful pick for up to N frames as long as the
    -- cursor hasn't moved beyond a small threshold — masks single-frame
    -- gaps while still clearing on true sky transitions.
  , asdHoverSticky        :: !(Maybe AnnotationHover) -- last successful hover for re-emit
  , asdHoverStickyMouseX  :: !Int32                   -- cursor X at last sticky capture
  , asdHoverStickyMouseY  :: !Int32                   -- cursor Y at last sticky capture
  , asdHoverStickyFrames  :: !Int                     -- frames remaining before sticky expires
  }

newtype AnnotationState = AnnotationState (IORef AnnotationStateData)

newAnnotationState :: IO AnnotationState
newAnnotationState = do
  now <- getCurrentTime
  let stamp = formatTime defaultTimeLocale "%Y%m%d_%H%M%S" now
  ref <- newIORef AnnotationStateData
    { asdMode         = False
    , asdDraft        = Nothing
    , asdWrongClass   = 0
    , asdSeverity     = 3
    , asdDescription  = T.empty
    , asdSavedCount   = 0
    , asdSessionStamp = stamp
    , asdHover        = Nothing
    , asdHoverSticky        = Nothing
    , asdHoverStickyMouseX  = 0
    , asdHoverStickyMouseY  = 0
    , asdHoverStickyFrames  = 0
    }
  return (AnnotationState ref)

-- | Set the current hover. Pass Nothing to clear (e.g. ray missed all geometry).
setAnnotationHover :: AnnotationState -> Maybe AnnotationHover -> IO ()
setAnnotationHover (AnnotationState ref) mh =
  modifyIORef' ref $ \s -> s { asdHover = mh }

getAnnotationHover :: AnnotationState -> IO (Maybe AnnotationHover)
getAnnotationHover (AnnotationState ref) = asdHover <$> readIORef ref

-- | Frame budget for the sticky-hover debounce. 6 frames at ~60fps is ~100ms
-- — long enough to mask single-frame alpha-edge gaps, short enough that
-- lingering on actual sky transitions still clears the gold outline.
hoverStickyFrameBudget :: Int
hoverStickyFrameBudget = 6

-- | Manhattan-distance threshold (pixels) past which the sticky hover is
-- considered stale (cursor moved to a true sky region). 4 px tolerates
-- sub-pixel jitter without bleeding into adjacent meshes.
hoverStickyMoveThreshold :: Int
hoverStickyMoveThreshold = 4

-- | Capture a successful hover-pick. Updates both the visible hover field
-- (asdHover, used by the outline + click-pick code) and the sticky-debounce
-- fields with a fresh frame budget. Always called on each frame where the
-- hover-pick succeeded.
captureHoverSticky :: AnnotationState -> AnnotationHover -> Int32 -> Int32 -> IO ()
captureHoverSticky (AnnotationState ref) h mx my =
  modifyIORef' ref $ \s -> s
    { asdHover              = Just h
    , asdHoverSticky        = Just h
    , asdHoverStickyMouseX  = mx
    , asdHoverStickyMouseY  = my
    , asdHoverStickyFrames  = hoverStickyFrameBudget
    }

-- | Called on each "would-clear" frame (hover-pick returned no geometry).
-- Returns @Just h@ if the sticky should be re-emitted, @Nothing@ if a true
-- clear is appropriate. Also writes the resolved visible hover into
-- asdHover so render code reads a consistent value; the caller is
-- responsible for calling @rendererSetHoverHash@ accordingly:
--   * Just h → @rendererSetHoverHash (ahMeshHash h) 1@
--   * Nothing → @rendererSetHoverHash 0 0@
resolveHoverSticky :: AnnotationState -> Int32 -> Int32 -> IO (Maybe AnnotationHover)
resolveHoverSticky (AnnotationState ref) mx my = do
  s <- readIORef ref
  case asdHoverSticky s of
    Nothing -> do
      writeIORef ref $ s { asdHover = Nothing }
      return Nothing
    Just h -> do
      let dx = abs (fromIntegral mx - fromIntegral (asdHoverStickyMouseX s)) :: Int
          dy = abs (fromIntegral my - fromIntegral (asdHoverStickyMouseY s)) :: Int
          manhattan = dx + dy
          framesLeft = asdHoverStickyFrames s
      if manhattan > hoverStickyMoveThreshold || framesLeft <= 0
        then do
          writeIORef ref $ s
            { asdHover              = Nothing
            , asdHoverSticky        = Nothing
            , asdHoverStickyFrames  = 0
            }
          return Nothing
        else do
          writeIORef ref $ s
            { asdHover              = Just h
            , asdHoverStickyFrames  = framesLeft - 1
            }
          return (Just h)

-- | F4-v2 (2026-05-16 bug-mesh-highlight-time-degrade-fix-v2): read the
-- mesh-asset UUID from the current sticky hover, if any. Used by the main
-- loop's protect-set computation to keep the cursor-target mesh resident in
-- the atlas across the K=30 visibility-history cycle. Returns Nothing when
-- annotation mode is off, no recent hover captured, or the most recent
-- successful pick lacked an asset UUID (visibleMatches=0 path).
getHoverStickyMesh :: AnnotationState -> IO (Maybe LLUUID)
getHoverStickyMesh (AnnotationState ref) = do
  s <- readIORef ref
  return $ case asdHoverSticky s of
    Just h  -> ahMeshAssetUUID h
    Nothing -> Nothing

-- | F4-v3.1 Part A' (iter N+2 2026-05-16): peek the sticky's full record
-- without mutation. Distinct from 'resolveHoverSticky', which decrements the
-- frame budget and clears the sticky on move/timeout — that's the SKY-debounce
-- consumer. This is the read-only variant used by the successful-pick path's
-- spatial-sticky lock to decide whether to commit a NEW pick's hash to the
-- outline (cursor moved or no prior sticky) or KEEP the existing sticky's
-- hash (cursor stationary, sticky valid, new hash differs — depth-test winner
-- cycling among overlapping/animated meshes at the same pixel).
peekHoverSticky :: AnnotationState -> IO (Maybe AnnotationHover)
peekHoverSticky (AnnotationState ref) = asdHoverSticky <$> readIORef ref

#ifndef BG_DEV_TOOLS
{-# INLINE toggleAnnotationMode #-}
toggleAnnotationMode :: AnnotationState -> IO ()
toggleAnnotationMode _ = pure ()
#else
toggleAnnotationMode :: AnnotationState -> IO ()
toggleAnnotationMode (AnnotationState ref) = do
  modifyIORef' ref $ \s -> s
    { asdMode               = not (asdMode s)
      -- Clear sticky on mode toggle so leaving + re-entering annotation
      -- mode doesn't re-emit a stale outline at the prior cursor position.
    , asdHover              = Nothing
    , asdHoverSticky        = Nothing
    , asdHoverStickyFrames  = 0
    }
  s <- readIORef ref
  putStrLn $ "[Annotate] mode=" ++ (if asdMode s then "ON" else "OFF")
  hFlush stdout
#endif

isAnnotationModeActive :: AnnotationState -> IO Bool
isAnnotationModeActive (AnnotationState ref) = asdMode <$> readIORef ref

#ifndef BG_DEV_TOOLS
{-# INLINE captureAnnotationPick #-}
captureAnnotationPick :: AnnotationState -> AnnotationDraft -> IO ()
captureAnnotationPick _ _ = pure ()
#else
captureAnnotationPick :: AnnotationState -> AnnotationDraft -> IO ()
captureAnnotationPick (AnnotationState ref) d = do
  modifyIORef' ref $ \s -> s
    { asdDraft       = Just d
    , asdDescription = T.empty
    }
  putStrLn $ "[Annotate] captured pick mesh=" ++ take 8 (adMeshUUID d)
                ++ " parent=" ++ maybe "none" (take 8) (adAvatarUUID d)
                ++ " frame=" ++ show (adFrame d)
  hFlush stdout
#endif

clearAnnotationDraft :: AnnotationState -> IO ()
clearAnnotationDraft (AnnotationState ref) =
  modifyIORef' ref $ \s -> s { asdDraft = Nothing, asdDescription = T.empty }

hasAnnotationDraft :: AnnotationState -> IO Bool
hasAnnotationDraft (AnnotationState ref) = do
  s <- readIORef ref
  return (case asdDraft s of Just _ -> True; Nothing -> False)

setWrongClassIdx :: AnnotationState -> Int -> IO ()
setWrongClassIdx (AnnotationState ref) i =
  modifyIORef' ref $ \s -> s { asdWrongClass = max 0 (min 10 i) }

setSeverity :: AnnotationState -> Int -> IO ()
setSeverity (AnnotationState ref) v =
  modifyIORef' ref $ \s -> s { asdSeverity = max 1 (min 5 v) }

setDescription :: AnnotationState -> Text -> IO ()
setDescription (AnnotationState ref) t =
  modifyIORef' ref $ \s -> s { asdDescription = t }

getAnnotationDraft :: AnnotationState -> IO (Maybe AnnotationDraft)
getAnnotationDraft (AnnotationState ref) = asdDraft <$> readIORef ref

getWrongClassIdx :: AnnotationState -> IO Int
getWrongClassIdx (AnnotationState ref) = asdWrongClass <$> readIORef ref

getSeverity :: AnnotationState -> IO Int
getSeverity (AnnotationState ref) = asdSeverity <$> readIORef ref

getDescription :: AnnotationState -> IO Text
getDescription (AnnotationState ref) = asdDescription <$> readIORef ref

getSavedCount :: AnnotationState -> IO Int
getSavedCount (AnnotationState ref) = asdSavedCount <$> readIORef ref

#ifndef BG_DEV_TOOLS
{-# INLINE annotationsOutputPath #-}
annotationsOutputPath :: AnnotationState -> IO FilePath
annotationsOutputPath _ = pure ""

{-# INLINE saveAnnotation #-}
saveAnnotation :: AnnotationState -> IO Bool
saveAnnotation _ = pure False
#else
-- | Resolve output path. Env override > default test_b_amd_out path with
-- session stamp embedded. Directory created on demand.
annotationsOutputPath :: AnnotationState -> IO FilePath
annotationsOutputPath (AnnotationState ref) = do
  mEnv <- lookupEnv "OPENGIRL_ANNOTATIONS_PATH"
  case mEnv of
    Just p | not (null p) -> return p
    _ -> do
      s <- readIORef ref
      return ("test_b_amd_out" </> "annotations" </> ("session_" ++ asdSessionStamp s ++ ".jsonl"))

-- | Append a JSON Lines record for the current draft, then clear it.
-- Returns True on success, False if no draft or write failed.
saveAnnotation :: AnnotationState -> IO Bool
saveAnnotation as@(AnnotationState ref) = do
  s <- readIORef ref
  case asdDraft s of
    Nothing -> do
      putStrLn "[Annotate] save called but no draft active"
      hFlush stdout
      return False
    Just d -> do
      now <- getCurrentTime
      let cls = wrongClassFromIdx (asdWrongClass s)
          tsIso = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" now
          line = encodeAnnotationLine tsIso d cls (asdSeverity s) (asdDescription s)
      path <- annotationsOutputPath as
      -- Append JSON Lines (each record on its own line). [SMALLFILE-WRITER] 2026-11-05: the mkdir + binary append
      -- are queued to the writer thread (this runs on hs-render); same bytes (LF).
      SFW.swAppendBytes path SFW.MkDir (line `BSL.append` BSL8.pack "\n")
      modifyIORef' ref $ \st -> st
        { asdDraft       = Nothing
        , asdDescription = T.empty
        , asdSavedCount  = asdSavedCount st + 1
        }
      putStrLn $ "[Annotate] saved -> " ++ path ++ "  (#" ++ show (asdSavedCount s + 1)
                  ++ " mesh=" ++ take 8 (adMeshUUID d)
                  ++ " class=" ++ T.unpack (wrongClassToWire cls)
                  ++ " sev=" ++ show (asdSeverity s) ++ ")"
      hFlush stdout
      return True

-- Hand-rolled Aeson encoding (no ToJSON instance needed; keeps deps tight)
encodeAnnotationLine :: String -> AnnotationDraft -> WrongClass -> Int -> Text -> BSL.ByteString
encodeAnnotationLine tsIso d cls sev desc =
  AE.encodingToLazyByteString $ AE.pairs
    (  AE.pair "schema"        (AE.text "annotation_v1")
    <> AE.pair "timestamp"     (AE.string tsIso)
    <> AE.pair "frame"         (AE.word64 (adFrame d))
    <> AE.pair "region_handle" (AE.word64 (adRegionHandle d))
    <> AE.pair "region_name"   (AE.text (adRegionName d))
    <> AE.pair "camera"        (AE.pairs
         (  AE.pair "pos"   (encV3 (adCamPos d))
         <> AE.pair "focus" (encV3 (adCamFocus d))))
    <> AE.pair "mesh_uuid"     (AE.string (adMeshUUID d))
    <> AE.pair "avatar_uuid"   (maybe AE.null_ AE.string (adAvatarUUID d))
    <> AE.pair "object_type"   (AE.string (adObjType d))
    <> AE.pair "object_pos"    (encV3 (adObjectPos d))
    <> AE.pair "object_localid" (AE.word32 (adObjectLocalID d))
    <> AE.pair "object_pcode"  (AE.word32 (adObjectPCode d))
    <> AE.pair "wrong_class"   (AE.text (wrongClassToWire cls))
    <> AE.pair "severity"      (AE.int sev)
    <> AE.pair "description"   (AE.text desc)
    )
  where
    encV3 (x, y, z) = AE.list AE.double
      [ realToFrac x, realToFrac y, realToFrac z ]
#endif
