{-# LANGUAGE BangPatterns #-}
-- | HUD interaction: drag handling and pick/hit testing.
-- Extracted from OpenGirl.hs Phase 0E continued.
module Viewer.HUDInteraction
  ( handleHUDDrag
  , handleHUDPick
  ) where

import Data.IORef
import Control.Monad (when, unless)
import Data.Int (Int32)
import Data.Word (Word8, Word32, Word64)
import Foreign.Ptr (Ptr)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Storable (peekElemOff, pokeElemOff)
import Numeric (showFFloat)
import System.IO (hFlush, stdout)
import qualified Data.Map.Strict as Map
import Linear (M44)

import Viewer.Camera (Vec3)
import Viewer.SceneTypes (SceneObject(..))
import Viewer.HudHit
  ( HudLayout(..), hudLayoutIO
  , HudCandidate(..), hudPickAt, hudFindRootAP, showHudRect, hudRootDeltas, hudWayOf, hudPrimRect )
import Viewer.HudPredict (hudPredictOnTap)
import Viewer.HudLock (hudIsLocked)
import Viewer.HudMove (applyHudOffsetDelta)
import Viewer.HudPlaces (hudPlacesNow, hudPlacesTake)
import Viewer.Win32 (HWND, getClientRect, c_GetKeyState, c_GetCursorPos, c_ScreenToClient)

-- | Handle active HUD drag: track mouse delta, apply to HUD offset.
-- 25px dead zone before drag "unsnaps" to prevent accidental moves.
-- M2 touch (2026-07-10, yeuph HUD dispatch): a press+release that never
-- unsnaps (moved ≤25px) is a TAP — send object touch (ObjectGrab+DeGrab)
-- to the prim that was hit, so HUD buttons finally work. A real drag
-- (unsnapped) keeps the reposition behavior and never touches.
{-# INLINE handleHUDDrag #-}
handleHUDDrag :: IORef (Maybe (Word8, Word32, Int32, Float, Float, Int32, Int32, Int32, Int32, Bool))  -- ^ hudDragRef
              -> HWND
              -> IORef (Map.Map Word8 (Float, Float))  -- ^ hudPosOffsetsRef
              -> IORef Word64                           -- ^ hudCacheGenRef (invalidate on move)
              -> (Map.Map Word8 (Float, Float) -> IO ())  -- ^ persist offsets (save on drag end)
              -> (Word32 -> Int32 -> Float -> Float -> IO ())  -- ^ touch a HUD prim at face+ST (tap)
              -> IO ()
handleHUDDrag hudDragRef hwnd hudPosOffsetsRef hudCacheGenRef saveOffsets touchObjectAt = do
  mHudDrag <- readIORef hudDragRef
  case mHudDrag of
    Just (dragAP, hitLid, hitFace, hitS, hitT, startMX, startMY, lastMX, lastMY, unsnapped) -> do
      lmbState <- c_GetKeyState 0x01  -- VK_LBUTTON
      if lmbState >= 0
        then do
          -- Released: persist the HUD offsets NOW. Previously they were only saved on
          -- graceful logout, so a crash or closing the window via the X lost the drag —
          -- yeuph's "HUD not saving between sessions". Save on drag-end instead.
          -- (yeuph 2026-06-21)
          writeIORef hudDragRef Nothing
          if unsnapped
            then readIORef hudPosOffsetsRef >>= saveOffsets
            else do
              -- Never unsnapped = a tap: touch the hit prim at the face + surface
              -- (s,t) the cursor landed on, so the script's llDetectedTouchFace/ST
              -- report the actual button (2026-07-10 verdict: constant-center made
              -- every button read identical). Each button is a face/UV region.
              -- [HUD-TOUCH] SYNTHETIC marker (2026-08-06, zombie2 forensics).
              -- Attachments restored from the cache after a teleport carry
              -- SYNTHETIC LocalIDs minted from 0xFFE00000 (acSyntheticBase /
              -- ssSyntheticCounter) until the sim's real ObjectUpdates arrive
              -- and dedup replaces them. A tap on one of those ghosts puts a
              -- LocalID the sim has never heard of on the wire, so ObjectGrab/
              -- DeGrab can NOT reach the script — the button silently does
              -- nothing. yeuph's 2026-08-06 17:37 HUD tap was lid=4292870177
              -- = 0xFFE00021 = base+33, i.e. exactly this case. Loud, because
              -- a tap that cannot work must not look like one that did.
              let isSynthLid = hitLid >= 0xFFE00000
              putStrLn $ "[HUD-TOUCH] tap lid=" ++ show hitLid
                      ++ (if isSynthLid
                            then " *** SYNTHETIC (cache-ghost lid, base 0xFFE00000):"
                                 ++ " this touch cannot reach the script ***"
                            else "")
                      ++ " face=" ++ show hitFace
                      ++ " st=(" ++ show hitS ++ "," ++ show hitT ++ ")"
              touchObjectAt hitLid hitFace hitS hitT
              -- Click-flip prediction (yeuph §7.4): flip the tapped face to its
              -- previous observed state LOCALLY, same frame — the server round
              -- trip (when the sim bothers to send it) reconciles afterwards.
              _ <- hudPredictOnTap hitLid (fromIntegral hitFace)
              pure ()
        else do
          (_, _, cw'', ch'') <- getClientRect hwnd
          allocaArray 2 $ \ptPtr -> do
            pokeElemOff ptPtr 0 (0 :: Int32)
            pokeElemOff ptPtr 1 (0 :: Int32)
            _ <- c_GetCursorPos ptPtr
            _ <- c_ScreenToClient hwnd ptPtr
            curMX <- peekElemOff ptPtr 0 :: IO Int32
            curMY <- peekElemOff ptPtr 1 :: IO Int32
            let totalDX = curMX - startMX
                totalDY = curMY - startMY
                totalDist = abs totalDX + abs totalDY
                nowUnsnapped = unsnapped || totalDist > 25
            if not nowUnsnapped
              then writeIORef hudDragRef (Just (dragAP, hitLid, hitFace, hitS, hitT, startMX, startMY, curMX, curMY, False))
              else do
                let dmx = curMX - lastMX
                    dmy = curMY - lastMY
                when (dmx /= 0 || dmy /= 0) $ do
                  let w = max 1.0 (fromIntegral cw'' :: Float)
                      h = max 1.0 (fromIntegral ch'' :: Float)
                      aspect' = w / h
                      dHudX = fromIntegral dmx * aspect' / w
                      dHudY = -(fromIntegral dmy) / h
                      dpy = -dHudX
                      dpz = dHudY
                  -- Apply delta then snap to edges
                  locked <- hudIsLocked dragAP
                  curOffsets <- readIORef hudPosOffsetsRef
                  -- Store raw offset — snapping is applied in rendering only.
                  -- Locked HUDs (yeuph 2026-07-11) ignore drag movement: no
                  -- reposition, no cache-gen bump. A small tap still touches
                  -- (release branch above), so buttons keep working when locked.
                  unless locked $ do
                    writeIORef hudPosOffsetsRef
                      (applyHudOffsetDelta dragAP (dpy, dpz) curOffsets)
                    writeIORef hudCacheGenRef (maxBound :: Word64)
                writeIORef hudDragRef (Just (dragAP, hitLid, hitFace, hitS, hitT, startMX, startMY, curMX, curMY, True))
    Nothing -> pure ()

-- | Check if a left-click hits a HUD object. If so, start drag and consume the pick.
{-# INLINE handleHUDPick #-}
handleHUDPick :: IORef (Maybe (Int32, Int32))  -- ^ pickRef
              -> IORef (Maybe (Word8, Word32, Int32, Float, Float, Int32, Int32, Int32, Int32, Bool))  -- ^ hudDragRef
              -> HWND
              -> IORef (Map.Map Word8 (Float, Float))  -- ^ hudPosOffsetsRef
              -> Map.Map Word32 SceneObject             -- ^ objectsRaw
              -> [(SceneObject, M44 Float, Vec3, Float)]  -- ^ hudResolved
              -> IORef (Maybe (Int32, Int32))  -- ^ rightPickRef (consume on HUD hit)
              -> IORef (Maybe (Int32, Int32))  -- ^ dblClickPickRef (consume on HUD hit)
              -> (SceneObject -> M44 Float -> (Float, Float) -> IO (Maybe (Int, Float, Float)))
                 -- ^ mesh raycaster (Viewer.HUDRaycast.raycastHudMeshCached, partially
                 -- applied to the mesh cache): exact face+ST for mesh HUDs; Nothing
                 -- falls back to the bbox estimate below.
              -> IO ()
handleHUDPick pickRef hudDragRef hwnd hudPosOffsetsRef objectsRaw hudResolved rightPickRef dblClickPickRef raycaster = do
  mPick' <- readIORef pickRef
  case mPick' of
    Just (rawMx', rawMy') | rawMx' >= 0 && not (null hudResolved) -> do
      (_, _, cw', ch') <- getClientRect hwnd
      -- ONE layout, ONE placement math, shared with Viewer.Frame.HudRender
      -- (Viewer.HudHit). Until 2026-09-13 this path re-derived the bar-snap
      -- boundaries with a hardcoded 1.5x GUI scale, so on a scaled 4K desktop
      -- the hit-test positions and the drawn positions disagreed — and the hit
      -- test itself was a CIRCLE of radius wr (the prim's full scale-box
      -- bounding sphere, depth axis included), which is why a wide thin AO HUD
      -- owned most of a screen corner. It is a rectangle now.
      hl <- hudLayoutIO (fromIntegral cw') (fromIntegral ch')
      hudOffsetsForPick <- hudPlacesNow hl objectsRaw hudResolved hudPosOffsetsRef
      let clickPx = (fromIntegral rawMx', fromIntegral rawMy') :: (Float, Float)
          (cands, nearest) = hudPickAt hl hudOffsetsForPick objectsRaw hudResolved clickPx
          w'      = hlWinW hl
          h'      = hlWinH hl
          aspect' = hlAspect hl
          hudX = (fromIntegral rawMx' / w' - 0.5) * aspect'
          hudY = -(fromIntegral rawMy' / h' - 0.5)
      case cands of
        (cand:_) -> do
          let hitSO = hcObject cand
              hitMM = hcMatrix cand
              (hddx, hddy) = hcDelta cand
              (pcx, pcy, _) = hcCenter cand
              hcx = pcx + hddx   -- drawn centre = pre-delta centre + linkset delta
              hcy = pcy + hddy
              rootAP = hudFindRootAP objectsRaw hitSO
              -- Bbox fallback surface (s,t): the cursor's normalized position
              -- within the prim's screen quad (screen X ← SL scaleY, screen Y ←
              -- SL scaleZ). Good for planar prim-quad buttons; for MESH HUDs the
              -- geometry doesn't fill the scale box, which is why the raycast
              -- below replaces this whenever it can (2026-07-10 live data: T
              -- saturated 0/1 on 29% of taps). t is NOT flipped: HUD +Y up == +t up.
              extY = max 1.0e-4 (soScaleY hitSO)
              extZ = max 1.0e-4 (soScaleZ hitSO)
              clamp01 v = max 0.0 (min 1.0 v)
              bboxS = clamp01 ((hudX - hcx) / extY + 0.5)
              bboxT = clamp01 ((hudY - hcy) / extZ + 0.5)
          -- The geometry that decided the hit, in the owner's log.
          putStrLn $ "[Pick] HUD touch lid=" ++ show (soLocalID hitSO)
                  ++ " rect=" ++ showHudRect (hcRect cand) ++ "px"
                  ++ " click=(" ++ show rawMx' ++ "," ++ show rawMy' ++ ")px"
                  ++ " candidates=" ++ show (length cands)
          hFlush stdout
          -- Exact mesh raycast (face + barycentric UV), in the prim's pre-offset
          -- space: the drawn position carries the linkset drag/snap delta, so
          -- remove it from the click point before the ray meets the resolve-time
          -- matrix. Nothing (non-mesh prim, rigged mesh, decode miss, ray miss)
          -- keeps the bbox estimate.
          mExact <- raycaster hitSO hitMM (hudX - hddx, hudY - hddy)
          let (hitFace, hitS, hitT) = case mExact of
                Just (f, s, t) -> (fromIntegral f, s, t)
                Nothing        -> (0, bboxS, bboxT)
          -- A drag from here on is added to the saved number, so that one must count from the corner by now.
          hudPlacesTake hl objectsRaw hudResolved rootAP hudPosOffsetsRef
          writeIORef hudDragRef (Just (rootAP, soLocalID hitSO, hitFace, hitS, hitT, rawMx', rawMy', rawMx', rawMy', False))
          writeIORef pickRef Nothing  -- consume pick
          -- A HUD hit swallows the SAME click's double-click + right-pick refs so a
          -- double-click on a HUD button never falls through to the 3D orbit-focus /
          -- context-menu picker on the world object behind it (2026-07-10 verdict:
          -- double-clicking the AO HUD orbited the occluded world object).
          writeIORef rightPickRef Nothing
          writeIORef dblClickPickRef Nothing
        [] -> do
          -- Outside every HUD rectangle: NOT a HUD click. Leave every pick ref
          -- alone so the 3D picker runs exactly as it did before, and record how
          -- far the nearest HUD actually was — this is the line that shows the
          -- old circle test's reach.
          case nearest of
            Just (nlid, ndist) -> do
              -- The nearest prim's rect in PICK space (this layout = the client rect, the
              -- same deltas + hudPrimRect as hudPickAt), so a leg can aim a second click
              -- (lane B 10-01: the render-space [HUD-DIAG] rect missed by 16 px).
              let deltas = hudRootDeltas hl hudOffsetsForPick objectsRaw hudResolved
                  nRect  = [ showHudRect (hudPrimRect hl dd mm wc)
                           | (so, mm, wc, _) <- hudResolved, soLocalID so == nlid
                           , let dd = hudWayOf deltas objectsRaw so ]
              putStrLn $ "[Pick] HUD miss click=(" ++ show rawMx' ++ "," ++ show rawMy' ++ ")px"
                      ++ " nearest=" ++ show nlid
                      ++ " dist=" ++ showFFloat (Just 1) ndist "" ++ "px"
                      ++ concat [ " nearestRect=" ++ r ++ "px" | r <- take 1 nRect ]
              hFlush stdout
            Nothing -> pure ()
    _ -> pure ()
