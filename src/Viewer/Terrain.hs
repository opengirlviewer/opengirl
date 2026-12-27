{-# LANGUAGE BangPatterns #-}
-- | Terrain pipeline: synthetic Stage-A heightmap as dev placeholder + Stage-B
-- region-fill heightmap assembled from real LayerData UDP patches decoded by
-- "LLMessage.PatchCode" + "LLMessage.PatchDCT". Drives the engine's P5c
-- TerrainSystem via the C API renderer_terrain_* entry points.
-- Stage C (real TerrainDetail UUIDs + coord-frame fix) is deferred.
module Viewer.Terrain
  ( TerrainState
  , newTerrainState
  , initSyntheticTerrain
  , submitTerrainFrame
  , setRendererReady
    -- * Stage B region-fill
  , applyPatchAt
  , maybeUploadReal
  , clearRegionTerrain
  , terrainPatchCount
  , terrainRealReady
    -- * Per-region heightfield cache (starved returns)
  , noteTerrainRegion
  , pollTerrainStarved
    -- * Stage C — RegionHandshake authoritative state
  , applyHandshakeSplatParams
  , resetTerrainForNewRegion
  , setPendingTerrainDetails
  , pollPendingTerrainDetails
  , getActiveTerrainDetails
    -- * Phase 4 — oracle heightmap emit
  , snapshotRegionHeightmap
    -- * Ground query
  , terrainHeightAtSL
  ) where

import Control.Monad (unless, when)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Data.IORef
import Data.Maybe (isNothing)
import qualified Data.IntSet as IntSet
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector.Storable as VS
import qualified Data.ByteString as BS
import Foreign
import Foreign.C.Types (CFloat(..))
import GHC.Clock (getMonotonicTime)
import GHC.ForeignPtr (mallocPlainForeignPtrBytes)

import LLCommon.UUID (LLUUID, uuidBytes, uuidToString, isNull)
import Renderer.FFI
  ( rendererCreateTexture
  , rendererTerrainLoadHeightmap
  , rendererTerrainSetTextures
  , rendererTerrainSetParams
  , rendererTerrainSetGroundMix
  , rendererTerrainSetOrigin
  , rendererTerrainAutoSubmit
  , rendererLookupTexture
  )
import Renderer.Types (TextureHandle, pattern INVALID_TEXTURE)
import Viewer.TextureCache (TextureCache, requestTexturesPrio)
import Viewer.TerrainCache
  ( TerrainCache, terrainCacheRegions, emptyTerrainCache, cacheStore, cacheRestore
  , cacheSize, cacheBytes, restoreCells, borderCells
  , GroundNews(..), GroundKnown, groundUnknown, groundBoth, groundStep )

-- | Grid dimension matches engine's TERRAIN_GRIDS_PER_EDGE (257 = 256 + 1 edge).
gridsPerEdge :: Int
gridsPerEdge = 257

-- | Patches per region edge: 256 / 16 = 16.
patchesPerEdge :: Int
patchesPerEdge = 16

-- | Total normal patches covering a region: 16*16 = 256.
totalPatches :: Int
totalPatches = patchesPerEdge * patchesPerEdge

-- | Retained state for the terrain pipeline.
data TerrainState = TerrainState
  { tsReady           :: !(IORef Bool)
    -- ^ initSyntheticTerrain has completed (layer textures + params set).
  , tsLayers          :: !(IORef [TextureHandle])
    -- ^ 4 solid layer handles (Stage A placeholder; Stage C replaces).
  , tsRegionHeightmap :: !(IORef (Maybe (ForeignPtr Float)))
    -- ^ 257×257 float buffer, lazily allocated on first patch arrival.
    -- Bare ForeignPtr (mallocPlainForeignPtrBytes) instead of
    -- Data.Vector.Storable.Mutable: VSM.replicate on the UDP thread was
    -- the localized cause of session-9's engine-terrain render regression.
  , tsPatchSet        :: !(IORef IntSet.IntSet)
    -- ^ Keys = patchY * 16 + patchX for each patch we've blitted.
  , tsRealReady       :: !(IORef Bool)
    -- ^ True after the first full-region heightmap has actually been shipped
    -- to the engine (not just queued).
  , tsRendererReady   :: !(IORef Bool)
    -- ^ Main thread flips this `True` after `rendererInit` returns. Without
    -- it, FFI calls from the UDP thread that arrive before the engine is
    -- constructed are silent no-ops.
  , tsHandshakeAnchors :: !(IORef Bool)
    -- ^ True after RegionHandshake's TerrainStartHeight/HeightRange have
    -- been applied via `applyHandshakeSplatParams`. When set, the
    -- `maybeUploadReal` auto-tune fallback is skipped — authoritative
    -- server values are preserved rather than re-derived from the
    -- observed heightmap.
  , tsPendingAnchors  :: !(IORef (Maybe (Float, Float)))
    -- ^ `Just (startHeight, heightRange)` when the UDP thread computed
    -- authoritative anchors before `rendererInit` completed on the main
    -- thread. Drained by `setRendererReady` — same init-sequence-race
    -- pattern as `tsRealReady`'s post-init flush. See
    -- `feedback_init_sequence_race.md`.
  , tsPendingDetails  :: !(IORef (Maybe [LLUUID]))
    -- ^ 4 TerrainDetail UUIDs (slot 0..3) parked by RegionHandshake until
    -- the texture pipeline has downloaded, decoded, and uploaded each and
    -- `rendererLookupTexture` returns valid handles for all four.
    -- Cleared by `pollPendingTerrainDetails` once all 4 handles bind.
  , tsActiveDetails   :: !(IORef [LLUUID])
    -- ^ The 4 bound TerrainDetail UUIDs (set once they bind to the engine
    -- splat pipeline). Retained so the per-frame frustum-aware texture
    -- eviction can protect them — terrain is a separate render system, not
    -- in the SceneObject visible set, so without this its textures wrongly
    -- age out + evict under VRAM pressure (the ground goes low-res).
  , tsDetailsRequested :: !(IORef Bool)
    -- ^ True after `requestTextures` has been issued for `tsPendingDetails`.
    -- Gates the main-thread poll so we don't re-issue HTTP download
    -- requests every frame while we're waiting for the async decode.
  , tsHeightmapLock :: !(MVar ())
    -- ^ M12: serializes in-place writes to the tsRegionHeightmap buffer
    -- (applyPatchAt, UDP thread) against the oracle-dump copy in
    -- snapshotRegionHeightmap. Held only during the buffer mutation / copy;
    -- patch arrival is network-paced so contention is negligible.
  , tsSplatBase       :: !(IORef Float)
    -- ^ Latest RegionHandshake TerrainStartHeight mean. Used as the fill
    -- value for not-yet-delivered patches so a PROGRESSIVE upload renders
    -- flat ground at a plausible height rather than 0m trenches.
  , tsLastPublished   :: !(IORef Int)
    -- ^ Patch count at the last progressive engine upload. 2026-08-02: the
    -- engine used to keep the PREVIOUS region's heightmap until a full
    -- 256-patch fill landed — one starved fill (FSI re-entry stalled at
    -- 245/256 in the wedged session) rendered another region's mountains
    -- through the venue PERMANENTLY. Now the current partial state ships
    -- every 32 new patches; the stale window shrinks from unbounded to
    -- roughly the loading screen.
  , tsRegion          :: !(IORef Word64)
    -- ^ [TERRAIN-CACHE] (lane-GLASS 2026-11-08): the region this buffer
    -- belongs to (AgentMovementComplete's RegionHandle). 0 = not bound yet;
    -- cleared at TP clear, bound once per region entry by `noteTerrainRegion`.
  , tsCache           :: !(IORef TerrainCache)
    -- ^ Each region's last 256/256 heightfield, LRU of 4 ("Viewer.TerrainCache").
    -- Survives TP clears: that is its whole point.
  , tsArrival         :: !(IORef (Maybe Double))
    -- ^ Monotonic time of the region bind, armed for the one
    -- [TERRAIN-STARVED] verdict per entry; Nothing = disarmed.
  , tsRestored        :: !(IORef Bool)
    -- ^ This entry's buffer started from the cached heightfield.
  , tsClearPlaceholder :: !(IORef Bool)
    -- ^ The TP-clear flat placeholder is what the GPU holds for this entry
    -- (R1: the handshake re-levels it at the new region's own start mean).
  , tsGround          :: !(IORef (GroundKnown GroundCorners))
    -- ^ [SL-GROUND] This region's start heights and height ranges at its four
    -- corners (RegionHandshake) and its place on the grid
    -- (AgentMovementComplete): together they decide where each ground picture
    -- lies ('groundNews'). Its own place, not 'tsRegion': that one binds the
    -- height BUFFER, once per clear.
  }

-- | [SL-GROUND] TerrainStartHeight 00, 01, 10, 11, then TerrainHeightRange in
-- the same order. First digit = west / east, second = south / north.
data GroundCorners = GroundCorners
  !Float !Float !Float !Float !Float !Float !Float !Float

{-# INLINE newTerrainState #-}
newTerrainState :: IO TerrainState
newTerrainState = do
  r <- newIORef False
  l <- newIORef []
  hm <- newIORef Nothing
  ps <- newIORef IntSet.empty
  rr <- newIORef False
  rdy <- newIORef False
  hsAnchors <- newIORef False
  pending <- newIORef Nothing
  pendingDetails <- newIORef Nothing
  activeDetails <- newIORef []
  detailsReq <- newIORef False
  hmLock <- newMVar ()
  splatBase <- newIORef 20.0   -- SL default water height; overwritten by handshake
  lastPub <- newIORef 0
  region <- newIORef 0
  cache <- newIORef (emptyTerrainCache terrainCacheRegions)
  arrival <- newIORef Nothing
  restored <- newIORef False
  clearPh <- newIORef False
  ground <- newIORef groundUnknown
  pure (TerrainState r l hm ps rr rdy hsAnchors pending
                     pendingDetails activeDetails detailsReq hmLock
                     splatBase lastPub region cache arrival restored clearPh
                     ground)

-- | Synthetic heightmap matching engine/main.cpp:478-495 (sine-wave octaves,
-- height range roughly -2..22m). Ported verbatim so the viewer reproduces the
-- engine standalone demo's visual output while the real LayerData pipeline
-- is being built.
{-# INLINE syntheticHeight #-}
syntheticHeight :: Int -> Int -> Float
syntheticHeight x z =
  let g  = fromIntegral (gridsPerEdge - 1) :: Float
      fx = fromIntegral x / g
      fz = fromIntegral z / g
      pi' = 3.14159 :: Float
      o1 = sin (fx * 3.0  * pi')        * cos (fz * 2.5  * pi')        * 8.0
      o2 = sin (fx * 7.0  * pi' + 1.2)  * cos (fz * 6.0  * pi' + 0.8)  * 3.0
      o3 = sin (fx * 15.0 * pi' + 2.5)  * cos (fz * 13.0 * pi' + 1.5)  * 1.0
  in o1 + o2 + o3 + 10.0

-- | Fill a 4-byte-per-pixel solid RGBA texture (64x64).
{-# INLINE solidRGBA #-}
solidRGBA :: Word8 -> Word8 -> Word8 -> IO TextureHandle
solidRGBA r g b = do
  let size = 64 :: Int
      n    = size * size
  allocaBytes (n * 4) $ \ptr -> do
    let fill !i
          | i >= n    = pure ()
          | otherwise = do
              let !o = i * 4
              pokeByteOff ptr  o      r
              pokeByteOff ptr (o + 1) g
              pokeByteOff ptr (o + 2) b
              pokeByteOff ptr (o + 3) (255 :: Word8)
              fill (i + 1)
    fill 0
    rendererCreateTexture (fromIntegral size) (fromIntegral size) (castPtr ptr)

-- | Initialize terrain placeholder state. Uploads:
-- - 257×257 sine-wave heightmap (Stage A placeholder) — only if UDP thread
--   hasn't already uploaded a real-region heightmap. This avoids the race
--   where LayerData arrives before the renderer is up and initSyntheticTerrain
--   would overwrite the real data.
-- - 4 solid-color layer textures (sand/grass/rock/snow) — always, so
--   splatting has inputs to sample.
-- - Splat params (startHeight=-2, heightRange=24, detailScale=1/16) — always.
initSyntheticTerrain :: TerrainState -> IO ()
initSyntheticTerrain st = do
  already <- readIORef (tsReady st)
  unless already $ do
    -- Stage C-min coord-frame: shift terrain from engine-origin-centered
    -- extent [-128..+128]² over to [-256..0]² so it aligns with the
    -- current SL region's corner-origin box in engine space. The SL→engine
    -- convention is (X,Y,Z) → (-Y, Z, -X); SL region origin (0,0,0) maps
    -- to engine (0,0,0), corner SL (256,256,0) maps to engine (-256,0,-256).
    -- Full Stage C will drive this from RegionHandshake per-TP.
    rendererTerrainSetOrigin (CFloat (-128.0)) (CFloat 0.0) (CFloat (-128.0))
    realUp <- readIORef (tsRealReady st)
    if realUp
      then putStrLn
        "[TERRAIN] Real LayerData heightmap already live — skipping Stage A synthetic upload."
      else do
        let n = gridsPerEdge * gridsPerEdge
        allocaArray n $ \hmPtr -> do
          let writeAt !z !x
                | z >= gridsPerEdge = pure ()
                | x >= gridsPerEdge = writeAt (z + 1) 0
                | otherwise = do
                    pokeElemOff hmPtr (z * gridsPerEdge + x) (syntheticHeight x z)
                    writeAt z (x + 1)
          writeAt 0 0
          rendererTerrainLoadHeightmap hmPtr (fromIntegral gridsPerEdge)
        putStrLn "[TERRAIN] Stage A synthetic heightmap uploaded (no real data yet)."

    -- Match engine/main.cpp standalone palette.
    tSand  <- solidRGBA 210 180 120   -- low
    tGrass <- solidRGBA  60 140  40
    tRock  <- solidRGBA 130 120 110
    tSnow  <- solidRGBA 240 240 250   -- high
    rendererTerrainSetTextures tSand tGrass tRock tSnow
    writeIORef (tsLayers st) [tSand, tGrass, tRock, tSnow]

    -- startHeight=-2, heightRange=24, detailScale=1/16 (matches main.cpp).
    rendererTerrainSetParams (CFloat (-2.0)) (CFloat 24.0) (CFloat (1.0 / 16.0))
    writeIORef (tsReady st) True

-- | Per-frame: run LOD selection for the camera and submit terrain draws.
-- No-op until initSyntheticTerrain has been called.
{-# INLINE submitTerrainFrame #-}
submitTerrainFrame :: TerrainState -> (Float, Float, Float) -> IO ()
submitTerrainFrame st (cx, cy, cz) = do
  ready <- readIORef (tsReady st)
  if not ready
    then pure ()
    else allocaArray 3 $ \p -> do
      pokeElemOff p 0 cx
      pokeElemOff p 1 cy
      pokeElemOff p 2 cz
      rendererTerrainAutoSubmit p

-- ============================================================
-- Stage B region-fill
-- ============================================================

-- | Get-or-allocate the 257×257 region heightmap buffer.
-- Starts filled at the handshake splat-base height (RegionHandshake precedes
-- LayerData) so a PROGRESSIVE partial upload renders not-yet-delivered
-- patches as flat ground at a plausible height instead of 0m trenches.
ensureRegionBuffer :: TerrainState -> IO (ForeignPtr Float)
ensureRegionBuffer st = do
  mv <- readIORef (tsRegionHeightmap st)
  case mv of
    Just fp -> pure fp
    Nothing -> do
      let n      = gridsPerEdge * gridsPerEdge
          nBytes = n * sizeOf (undefined :: Float)
      base <- readIORef (tsSplatBase st)
      fp <- mallocPlainForeignPtrBytes nBytes
      withForeignPtr fp $ \ptr ->
        let zfill !i
              | i >= n    = pure ()
              | otherwise = do
                  pokeElemOff ptr i base
                  zfill (i + 1)
        in zfill 0
      writeIORef (tsRegionHeightmap st) (Just fp)
      pure fp

-- | Blit an N×N decoded patch into the region heightmap at
-- (patchX*N, patchY*N). patchX/patchY ∈ [0, 256/N - 1]. N is 16 for
-- stock SL regions and 32 for AURORA_LAND_LAYER (0x4d) Aurora grids.
-- Heightmap indexing matches the engine: [row*257 + col] row-major, with
-- row=Y (north), col=X (east). The 257th row/col is the boundary-neighbor
-- edge shared with the adjacent region; no patch holds it, 'borderCells' fills it. For
-- size-32 regions whose patchIDs exceed the single-region box (Aurora
-- can run 512m+ multi-region grids), out-of-range patches are skipped
-- silently here — a future multi-region heightmap will enlarge the
-- buffer and accept them.
--
-- TODO (session-13 C.5 seed — axis/transpose diagnosis FAILED at visual
-- verify, 2026-04-19; do NOT re-apply the fix shape below without fresh
-- investigation):
--
-- yeuph flagged two symptoms at FSI on branch HEAD 8557bf02:
--   1. Trees (objects meant to sit on terrain) floating above ground in
--      some areas.
--   2. AvatarName occasionally walking below terrain when hills are nearby.
-- Classic vertical-alignment delta between server-reported terrain-Y
-- and viewer-rendered terrain-Y at the avatar's (X, Y) cell.
--
-- AMD's 85%-confident diagnosis: axis-transpose + double-flip mismatch.
-- The SL→engine transform `(X,Y,Z) → (-Y, Z, -X)` (see `initSynthetic-
-- Terrain` comment + `reference_engine_rebuild_sync.md`) means engine
-- reads heightmap at `[row = engine_Z + 256, col = engine_X + 256]` =
-- `[256 − SL_X, 256 − SL_Y]` for an object at SL(X, Y). Current blit
-- writes `heightmap[SL_Y, SL_X]` below — same convention FS's
-- `mSurfaceZ` uses (llsurfacepatch.cpp:238-245), but FS's renderer
-- consumes mSurfaceZ under the same SL axis frame and doesn't need the
-- transform compensation we do. Math derivation checked out:
--   avatar SL(115.7, 130.9, 33.2) → engine(-130.9, 33.2, -115.7)
--   engine samples heightmap[140, 125]; naive write puts SL(115.7, 130.9)
--   at heightmap[130, 115]. Off by transpose + ~15-cell row + col shift.
--
-- C.5 attempted fix (commit cca8185b, reverted): write
-- `heightmap[edge − (baseX + px), edge − (baseY + py)]`. FSI smoke test
-- showed pipeline stats identical (decoder untouched) but yeuph
-- visual-verify: "NOT FIXED". Revert is the state you see here; C.5
-- commit deleted from branch.
--
-- Candidate refinements for session-15+ (not investigated here):
--   (a) Partial correction: maybe only ONE axis needs flipping, not both
--       (e.g., the VB's Z direction may already include the SL-Y flip
--       from the engine's +Z = +Z convention vs SL's +Y = north).
--   (b) Engine Y-convention: engine's VB Y-axis might not match our
--       assumption that "up" is +engine_Y; check `buildVertexBuffer`
--       normal direction (`ny = 2.0f`) — might be ray-up not world-up.
--   (c) Hi-Z culling artifact: patch-center worldCenter[] may be
--       computing from VB-local before origin shift, culling patches
--       that should be visible, masking the real alignment.
--   (d) Patch-row orientation within-patch: FS `decompress_patch` writes
--       patch[j*stride + i] = block[j*size + i]; did we mirror this
--       correctly when reading from our `patchN` vector (py*psize + px
--       indexing) — specifically check whether FS stores px going
--       west→east vs east→west inside the patch, and py going
--       south→north vs north→south.
--   (e) Server patch-ID unpacking: low 5 bits = patchX, next 5 bits =
--       patchY per our PC.phPatchIDs; FS llvlcomposition.cpp may pack
--       these differently (maybe (i>>5)&0x1F for X).
--
-- Next-session investigation starts from "AMD's sound math derivation
-- failed at visual-verify — which of (a)-(e) is the real mechanism?"
-- Full arc in `project_terrain_implementation.md` session-13 ship section
-- + `feedback_init_sequence_race.md` (unrelated but adjacent session-13
-- finding). Reverted commit message has the C.5 derivation verbatim.
-- | Terrain Stage-C.5 fix (2026-05-20): V4 TRANSPOSE REVERTED to V0 naive write.
-- True bug located at protocol-decode layer (patch_id bit-ordering swap in
-- BG vs FS — see `UdpCircuit.hs:2014-2018` Fix A). V4 was a downstream
-- partial-compensation that captured the patch-level component of the
-- swap-induced double-transpose but left the within-patch component uncorrected.
--
-- Triple-verified at line level 2026-05-20 21:09 EDT:
--   FS `llsurface.cpp:864-866`: i = ph.patchids >> 5 (X=HIGH 5), j = ph.patchids & 0x1F (Y=LOW 5)
--   BG `UdpCircuit.hs:2017-2018` (pre-fix): X = pids & 0x1F (LOW), Y = pids >> 5 (HIGH) — INVERTED
--
-- With Fix A applied at decode site, this applyPatchAt write expression
-- correctly produces heightmap[row=SL_Y][col=SL_X] matching FS mSurfaceZ
-- layout. Empirical prediction: rmse(bg, fs) at same pcap_frame should
-- collapse from 10.79m to ~0m (modulo DCT decode precision noise).
--
-- Falsification gate: `<repo>/memory/project_residue_cohort_terrain_bug_class_
-- 2026-05-20.md` 4-step outcome protocol applies.

applyPatchAt :: TerrainState -> Int -> Int -> Int -> VU.Vector Float -> IO ()
applyPatchAt st psize patchX patchY patchN =
  let !perEdge = 256 `div` psize
      !needed  = psize * psize
  in when (psize > 0 && 256 `mod` psize == 0
        && patchX >= 0 && patchX < perEdge
        && patchY >= 0 && patchY < perEdge
        && VU.length patchN == needed) $ do
       fp <- ensureRegionBuffer st
       -- M12: hold the heightmap lock across the in-place poke loop so the
       -- oracle-dump copy in snapshotRegionHeightmap can't observe a torn
       -- mix of pre/post-patch values.
       withMVar (tsHeightmapLock st) $ \_ ->
         withForeignPtr fp $ \buf -> do
           let !baseX = patchX * psize
               !baseY = patchY * psize
               !gpe   = gridsPerEdge
               loop !py !px
                 | py >= psize  = pure ()
                 | px >= psize  = loop (py + 1) 0
                 | otherwise = do
                     let !dx = baseX + px
                         !dy = baseY + py
                         !v  = VU.unsafeIndex patchN (py * psize + px)
                     pokeElemOff buf (dy * gpe + dx) v
                     loop py (px + 1)
           loop 0 0
           borderCells buf psize baseX baseY
       -- Patch-set key is the (patchY, patchX) pair mapped into the
       -- size-16-equivalent coverage unit. size-32 covers 2×2 blocks of
       -- size-16 patches, so a single size-32 blit marks 4 size-16 cells
       -- as covered. This keeps `maybeUploadReal`'s 256/256 threshold
       -- consistent regardless of patch size.
       let !cov = psize `div` 16
           !baseCx = patchX * cov
           !baseCy = patchY * cov
           markOne cy cx =
             modifyIORef' (tsPatchSet st)
               (IntSet.insert (cy * patchesPerEdge + cx))
           mark !cy !cx
             | cy >= baseCy + cov = pure ()
             | cx >= baseCx + cov = mark (cy + 1) baseCx
             | otherwise          = markOne cy cx >> mark cy (cx + 1)
       mark baseCy baseCx

-- | If we have full-region coverage AND the engine is ready, ship the
-- heightmap to the engine. Safe to call after every applyPatchAt; no-op
-- until the 256-patch threshold is first crossed AND `rendererInit` has
-- completed on the main thread. If the UDP thread hits 256/256 before
-- the renderer is constructed, this short-circuits so the main thread's
-- post-init `setRendererReady` / `flushPendingUpload` can do the FFI
-- call for real. Without that guard the upload FFI checks `!gEngine`
-- and silently returns, latching `tsRealReady=True` for data the engine
-- never actually saw.
maybeUploadReal :: TerrainState -> IO ()
maybeUploadReal st = do
  already <- readIORef (tsRealReady st)
  unless already $ do
    rdy <- readIORef (tsRendererReady st)
    pset <- readIORef (tsPatchSet st)
    -- Progressive publish (2026-08-02): ship the partial fill every 32 new
    -- patches so the engine never holds another region's terrain while this
    -- one streams in. Missing patches sit at the splat-base height (see
    -- ensureRegionBuffer). The 256/256 path below still does the one-shot
    -- latch, stats scan and splat auto-tune exactly as before.
    when (rdy && IntSet.size pset < totalPatches) $ do
      let have = IntSet.size pset
      lastPub <- readIORef (tsLastPublished st)
      when (have >= lastPub + 32) $ do
        mv <- readIORef (tsRegionHeightmap st)
        case mv of
          Nothing -> pure ()
          Just fp -> do
            writeIORef (tsLastPublished st) have
            withForeignPtr fp $ \ptr ->
              rendererTerrainLoadHeightmap ptr (fromIntegral gridsPerEdge)
            putStrLn $ "[TERRAIN] Progressive heightmap upload " ++ show have
                     ++ "/" ++ show totalPatches ++ " patches"
    when (rdy && IntSet.size pset >= totalPatches) $ do
      mv <- readIORef (tsRegionHeightmap st)
      case mv of
        Nothing -> pure ()
        Just fp -> do
          -- M11: atomically claim the one-shot upload (False→True). Only the
          -- thread that wins the claim runs the scan + FFI upload, so a
          -- concurrent UDP-thread call and the main-thread flushPendingUpload
          -- can't both pass a plain read-check and upload the heightmap twice.
          -- Claimed HERE (inside Just fp), not at the top of the function, so
          -- a call that finds no heightmap leaves tsRealReady False to retry —
          -- preserving the "latch only on a real upload" invariant the
          -- tsRealReady doc-comment (and the line 369-376 init-race note)
          -- depend on.
          claimed <- atomicModifyIORef' (tsRealReady st) (\done -> (True, not done))
          when claimed $ do
            let n = gridsPerEdge * gridsPerEdge
            (hMin, hMax, hAvg) <- withForeignPtr fp $ \ptr -> do
              let scan !i !mn !mx !sm
                    | i >= n    = pure (mn, mx, sm / fromIntegral n)
                    | otherwise = do
                        v <- peekElemOff ptr i :: IO Float
                        scan (i + 1) (min mn v) (max mx v) (sm + v)
              scan 0 1.0e30 (-1.0e30) 0.0
            -- Auto-tune splat params to the actual heightmap range so the
            -- 4-layer (sand/grass/rock/snow) splat lines up with the data.
            -- Pick heightRange to span the observed min..max and offset
            -- startHeight so the average maps to t≈1.0 (grass-dominant):
            --   t = (h - startHeight) * 3 / heightRange
            --   want t(avg) = 1  ⇒  startHeight = avg - heightRange / 3
            -- For FSI (min≈-0.3, max≈40, avg≈22.6) → heightRange ≈ 40,
            -- startHeight ≈ 9.2: underwater patches → sand, average-altitude
            -- → grass, peaks → rock/snow.
            -- Auto-tune runs only when RegionHandshake authoritative anchors
            -- haven't arrived yet. Once `applyHandshakeSplatParams` has been
            -- called, those server-provided values win and are left alone.
            hsLive <- readIORef (tsHandshakeAnchors st)
            let !heightRange = max 15.0 (hMax - hMin)
                !startHeight = hAvg - heightRange / 3.0
            unless hsLive $
              rendererTerrainSetParams (CFloat startHeight) (CFloat heightRange) (CFloat (1.0 / 16.0))
            withForeignPtr fp $ \ptr ->
              rendererTerrainLoadHeightmap ptr (fromIntegral gridsPerEdge)
            putStrLn $ "[TERRAIN] Real LayerData heightmap uploaded (full region fill, 256/256 patches)."
                    ++ " stats min=" ++ show hMin ++ " max=" ++ show hMax ++ " avg=" ++ show hAvg
                    ++ (if hsLive
                        then " splat=handshake (auto-tune skipped)"
                        else " splat auto-tune startHeight=" ++ show startHeight
                          ++ " heightRange=" ++ show heightRange)
            -- [TERRAIN-CACHE] The one place a heightfield is cached: this
            -- full 256/256 fill, never a partial one. A fill that beats the
            -- region handle is cached by `noteTerrainRegion` instead.
            readIORef (tsRegion st) >>= cacheCurrentRegion st

-- | Main thread calls this once, right after `rendererInit` returns.
-- Flips the renderer-ready flag, drains any deferred RegionHandshake
-- splat params the UDP thread latched before the engine existed, and
-- runs an opportunistic heightmap-upload pass so a pre-built region
-- heightmap ships immediately rather than waiting for another LayerData
-- packet.
setRendererReady :: TerrainState -> IO ()
setRendererReady st = do
  writeIORef (tsRendererReady st) True
  pending <- readIORef (tsPendingAnchors st)
  case pending of
    Just (startHeight, heightRange) -> do
      rendererTerrainSetParams
        (CFloat startHeight) (CFloat heightRange) (CFloat (1.0 / 16.0))
      writeIORef (tsPendingAnchors st) Nothing
      putStrLn $ "[TERRAIN] Deferred RegionHandshake splat params pushed: "
              ++ "startHeight=" ++ show startHeight
              ++ " heightRange=" ++ show heightRange
    Nothing -> pure ()
  atomicModifyIORef' (tsGround st) (\k -> (k, groundBoth k)) >>= mapM_ shipGroundMix
  maybeUploadReal st

-- | Reset region-fill state on teleport. Releases the mutable buffer; the
-- next LayerData arrival will lazy-alloc a fresh one. Does not touch the
-- engine GPU state — the previous region's heightmap remains visible on the
-- GPU until the new region's FIRST PROGRESSIVE upload (32 patches, seconds,
-- behind the loading screen) replaces it. Before 2026-08-02 the replacement
-- waited for a FULL 256-patch fill: one starved fill (FSI re-entry stalled
-- at 245/256) rendered the previous region's mountains through the venue
-- permanently. The dev-placeholder Stage A synthetic upload only ran once at
-- startup and is not re-done here.
-- Also clears the handshake-anchors latch so the next region's
-- `maybeUploadReal` falls back to auto-tune until its RegionHandshake
-- delivers fresh `TerrainStartHeight`/`HeightRange` values.
clearRegionTerrain :: TerrainState -> IO ()
clearRegionTerrain st = do
  writeIORef (tsRegionHeightmap st) Nothing
  writeIORef (tsPatchSet st) IntSet.empty
  writeIORef (tsRealReady st) False
  writeIORef (tsHandshakeAnchors st) False
  writeIORef (tsPendingAnchors st) Nothing
  writeIORef (tsPendingDetails st) Nothing
  writeIORef (tsDetailsRequested st) False
  writeIORef (tsLastPublished st) 0
  -- [TERRAIN-CACHE] The next region binds afresh at its AgentMovementComplete
  -- (`noteTerrainRegion`), which also restores a cached heightfield. The
  -- cache itself survives the clear.
  writeIORef (tsRegion st) 0
  groundNews st GroundCleared   -- [SL-GROUND] the next region's messages bring both halves
  writeIORef (tsArrival st) Nothing
  writeIORef (tsRestored st) False
  -- Flat placeholder ON the GPU at clear time (2026-08-02). Progressive
  -- uploads bound the stale window only when patches ARRIVE — the wedged
  -- session's FSI re-entry got ZERO LAND patches for an entire visit (wind
  -- flowed, terrain never came), which would stale-hold the previous
  -- region's mountains no matter how incremental the fill is. A flat plane
  -- at the last splat-base height until real data lands is strictly better
  -- than another region's landscape. State stays untouched: the fresh
  -- buffer lazy-allocs at the NEW region's base on first patch arrival.
  rdy <- readIORef (tsRendererReady st)
  writeIORef (tsClearPlaceholder st) rdy
  when rdy $ do
    base <- readIORef (tsSplatBase st)
    uploadFlatHeightmap base
    putStrLn $ "[TERRAIN] Flat placeholder uploaded at TP-clear (h="
             ++ show base ++ ") — previous region's heightmap off the GPU."
  putStrLn "[TERRAIN] Region heightmap cleared for teleport."

-- | Ship a flat 257×257 heightmap at height @h@ to the engine (the TP-clear
-- placeholder, and its R1 re-level at the next RegionHandshake).
uploadFlatHeightmap :: Float -> IO ()
uploadFlatHeightmap h = do
  let n = gridsPerEdge * gridsPerEdge
  allocaBytes (n * sizeOf (undefined :: Float)) $ \ptr -> do
    let fill !i
          | i >= n    = pure ()
          | otherwise = pokeElemOff ptr i h >> fill (i + 1)
    fill 0
    rendererTerrainLoadHeightmap ptr (fromIntegral gridsPerEdge)

-- ============================================================
-- [TERRAIN-CACHE] per-region heightfield cache (lane-GLASS 2026-11-08)
-- ============================================================
-- A quick return can get NO LAND patch for the whole visit (a test account's JB
-- return; Yeuph's FSI return, ~7 min): the flat placeholder then sat under
-- the water. Each region's last 256/256 heightfield is kept in a 4-region LRU
-- ("Viewer.TerrainCache") and a return starts from it; fresh LAND patches
-- still overwrite it cell for cell and the 256 latch refreshes it. Protocol
-- facts only: no new request message.

-- | Bind the terrain buffer to its region (AgentMovementComplete's
-- RegionHandle, UDP thread). Binds once per TP clear: a handle that arrives
-- while one is bound changes nothing. The live TP path clears before the new
-- circuit's receive thread starts, so this AgentMovementComplete is the new
-- region's. On bind: arm the starved-arrival witness, then either cache a
-- 256/256 fill that landed before the handle did, or start the buffer from
-- this region's cached heightfield.
noteTerrainRegion :: TerrainState -> Word64 -> IO ()
noteTerrainRegion st h = when (h /= 0) $ do
  groundNews st (GroundPlace h)   -- [SL-GROUND] every new handle, bound or not; before the heights
  bound <- atomicModifyIORef' (tsRegion st)
             (\cur -> if cur == 0 then (h, True) else (cur, False))
  when bound $ do
    now <- getMonotonicTime
    writeIORef (tsArrival st) (Just now)
    full <- readIORef (tsRealReady st)
    if full then cacheCurrentRegion st h else restoreFromCache st h

-- | [SL-GROUND] The region's ground settings, its place on the grid, or a
-- teleport's clear ('groundStep'). The handshake and the region handle arrive in
-- either order: whichever comes second ships. A later handshake (the owner
-- changed the ground) ships again. Before the renderer is ready nothing goes
-- out: 'setRendererReady' ships what is known then.
groundNews :: TerrainState -> GroundNews GroundCorners -> IO ()
groundNews st news = do
  out <- atomicModifyIORef' (tsGround st) (groundStep news)
  rdy <- readIORef (tsRendererReady st)
  when rdy $ mapM_ shipGroundMix out

-- | [SL-GROUND] Hand the region's ground settings and its place on the grid to
-- the engine, which then lays the four ground pictures where Second Life shows
-- them. Runs on the caller's thread (UDP, or main once at start-up): the engine
-- only parks the result for the render thread.
shipGroundMix :: (GroundCorners, Word64) -> IO ()
shipGroundMix (GroundCorners s00 s01 s10 s11 r00 r01 r10 r11, h) =
  rendererTerrainSetGroundMix
    (CFloat s00) (CFloat s01) (CFloat s10) (CFloat s11)
    (CFloat r00) (CFloat r01) (CFloat r10) (CFloat r11)
    (fromIntegral (h `unsafeShiftR` 32)) (fromIntegral h)

-- | Cache the buffer as region @h@'s heightfield. Callers guarantee a 256/256
-- fill. A no-op while the handle is unknown (0).
cacheCurrentRegion :: TerrainState -> Word64 -> IO ()
cacheCurrentRegion st h = when (h /= 0) $ do
  mv <- snapshotRegionHeightmap st
  case mv of
    Nothing -> pure ()
    Just v -> do
      (held, bytes, evicted) <- atomicModifyIORef' (tsCache st) $ \c ->
        let (c', ev) = cacheStore h v c in (c', (cacheSize c', cacheBytes c', ev))
      putStrLn $ "[TERRAIN-CACHE] regions=" ++ show held ++ "/" ++ show terrainCacheRegions
              ++ " bytes=" ++ show bytes ++ " store region=" ++ show h
              ++ maybe "" (\e -> " evicted=" ++ show e) evicted

-- | Start this entry's buffer from region @h@'s cached heightfield and ship it
-- at once. The patch set is left as it is (normally empty), so every LAND
-- patch that arrives overwrites the cache cell for cell (fresh wins),
-- progressive uploads and the 256 latch behave as on a cold fill, and the
-- latch refreshes the cache. A miss leaves the placeholder.
restoreFromCache :: TerrainState -> Word64 -> IO ()
restoreFromCache st h = do
  mhit <- atomicModifyIORef' (tsCache st) $ \c ->
    let (r, c') = cacheRestore h c in (c', r)
  case mhit of
    Nothing -> pure ()
    Just cached -> do
      fp <- ensureRegionBuffer st
      (cells, fresh) <- withMVar (tsHeightmapLock st) $ \_ -> do
        pset <- readIORef (tsPatchSet st)
        k <- withForeignPtr fp (restoreCells pset cached)
        pure (k, IntSet.size pset)
      writeIORef (tsRestored st) True
      writeIORef (tsClearPlaceholder st) False
      rdy <- readIORef (tsRendererReady st)
      when rdy $ withForeignPtr fp $ \ptr ->
        rendererTerrainLoadHeightmap ptr (fromIntegral gridsPerEdge)
      putStrLn $ "[TERRAIN-CACHE] restore region=" ++ show h
              ++ " cells=" ++ show cells
              ++ " fresh=" ++ show fresh ++ "/" ++ show totalPatches
              ++ (if rdy then " shipped" else " (renderer not ready: not shipped)")

-- | Seconds after the region bind with no LAND patch before an entry counts
-- as starved (prereg bar 4).
starvedAfterSec :: Double
starvedAfterSec = 10

-- | Main-thread per-frame witness: once per region entry, 'starvedAfterSec'
-- after the bind, an entry that has had NO LAND patch prints
-- @[TERRAIN-STARVED] region=<h> LAND=0 after 10 s -> cache|placeholder@
-- (what the ground is). Disarmed between entries, so the steady-state cost is
-- one IORef read.
pollTerrainStarved :: TerrainState -> IO ()
pollTerrainStarved st = do
  armed <- readIORef (tsArrival st)
  case armed of
    Nothing -> pure ()
    Just t0 -> do
      now <- getMonotonicTime
      when (now - t0 >= starvedAfterSec) $ do
        -- Disarm only THIS entry: a clear + bind on the UDP thread in between
        -- has re-armed for the next one.
        mine <- atomicModifyIORef' (tsArrival st)
                  (\cur -> if cur == Just t0 then (Nothing, True) else (cur, False))
        pset <- readIORef (tsPatchSet st)
        when (mine && IntSet.null pset) $ do
          h <- readIORef (tsRegion st)
          fromCache <- readIORef (tsRestored st)
          putStrLn $ "[TERRAIN-STARVED] region=" ++ show h ++ " LAND=0 after "
                  ++ show (round starvedAfterSec :: Int) ++ " s -> "
                  ++ (if fromCache then "cache" else "placeholder")

-- | Apply authoritative splat anchors from a RegionHandshake. Takes the four
-- per-quadrant `TerrainStartHeight{00,01,10,11}` and
-- `TerrainHeightRange{00,01,10,11}` values straight off the wire and
-- aggregates them by mean for the old mix (OPENGIRL_SL_GROUND=0) and for the
-- placeholder's height; the ground itself gets all eight ('shipGroundMix'). Latches
-- `tsHandshakeAnchors` so the `maybeUploadReal` auto-tune fallback stays
-- off for this region's remaining lifetime.
applyHandshakeSplatParams
  :: TerrainState
  -> Float -> Float -> Float -> Float   -- TerrainStartHeight 00/01/10/11
  -> Float -> Float -> Float -> Float   -- TerrainHeightRange 00/01/10/11
  -> IO ()
applyHandshakeSplatParams st sh00 sh01 sh10 sh11 hr00 hr01 hr10 hr11 = do
  let !startHeight = (sh00 + sh01 + sh10 + sh11) * 0.25
      !heightRange = (hr00 + hr01 + hr10 + hr11) * 0.25
  -- Baseline fill height for not-yet-delivered patches (progressive upload).
  writeIORef (tsSplatBase st) startHeight
  rdy <- readIORef (tsRendererReady st)
  if rdy
    then rendererTerrainSetParams
           (CFloat startHeight) (CFloat heightRange) (CFloat (1.0 / 16.0))
    else writeIORef (tsPendingAnchors st) (Just (startHeight, heightRange))
  writeIORef (tsHandshakeAnchors st) True
  -- Built here, not lazily: the main thread may be the one that reads it.
  let !groundCorners = GroundCorners sh00 sh01 sh10 sh11 hr00 hr01 hr10 hr11
  groundNews st (GroundSettings groundCorners)
  putStrLn $ "[TERRAIN] RegionHandshake splat anchors applied: "
          ++ "startHeight=" ++ show startHeight
          ++ " (quads " ++ show sh00 ++ "/" ++ show sh01
                        ++ "/" ++ show sh10 ++ "/" ++ show sh11 ++ ")"
          ++ " heightRange=" ++ show heightRange
          ++ " (quads " ++ show hr00 ++ "/" ++ show hr01
                        ++ "/" ++ show hr10 ++ "/" ++ show hr11 ++ ")"
          ++ (if rdy then "" else " (renderer not yet ready — deferred to setRendererReady)")
  -- R1 (Envy [9583df] READ, TERRAIN STEP 2): the TP-clear placeholder went up
  -- at the PREVIOUS region's base (a test account's JB return: h=13.5 against
  -- water 20.0). While nothing of THIS region is on the GPU (no patch and no
  -- cached restore, so no buffer yet), re-level it at this region's own
  -- start-height mean. Never WaterHeight + 0.5: a plane above the water would
  -- invent ground over every sea. The cache is the fix; this is the floor.
  relevel <- readIORef (tsClearPlaceholder st)
  noBuf <- isNothing <$> readIORef (tsRegionHeightmap st)
  when (rdy && relevel && noBuf) $ do
    uploadFlatHeightmap startHeight
    putStrLn $ "[TERRAIN] Flat placeholder re-levelled at RegionHandshake (h="
            ++ show startHeight ++ ", this region's start mean)."

-- | Re-apply the world-origin offset for the new region's terrain VB.
-- For a viewer that only renders the current SL region, the offset is
-- region-agnostic: the engine-space transform @(X,Y,Z) -> (-Y, Z, -X)@
-- maps SL corner (0,0,0) to engine (0,0,0) and SL (256,256,0) to engine
-- (-256,0,-256). The terrain VB is built centered at (0,0,0) with extent
-- [-128..+128]^2, so origin (-128,0,-128) shifts it to engine [-256..0]^2,
-- aligning with the current region. Calling this on TP is a defensive
-- re-apply: engine C++ `_worldOrigin` persists across TPs (it's not
-- touched by `teleport_handler::clearEngineState`), so the previous
-- region's value would carry over unchanged. Making this call explicit
-- at each region-change prevents a future refactor from silently
-- leaving the wrong origin live, and prepares the hook point for
-- cross-region visibility where per-region offsets derived from
-- `ucRegionHandle` grid coords will matter.
resetTerrainForNewRegion :: TerrainState -> IO ()
resetTerrainForNewRegion st = do
  rdy <- readIORef (tsRendererReady st)
  when rdy $ do
    rendererTerrainSetOrigin (CFloat (-128.0)) (CFloat 0.0) (CFloat (-128.0))
    putStrLn "[TERRAIN] Region origin re-applied for new region: (-128, 0, -128)."

-- | Latch 4 TerrainDetail UUIDs parsed from RegionHandshake. The main
-- thread's per-frame `pollPendingTerrainDetails` picks these up, kicks
-- off an HTTP download/decode/upload via the texture pipeline, and
-- binds the resulting TextureHandles into the engine's terrain splat
-- slots once all four are available.
setPendingTerrainDetails :: TerrainState -> [LLUUID] -> IO ()
setPendingTerrainDetails st uuids = do
  writeIORef (tsPendingDetails st) (Just uuids)
  writeIORef (tsDetailsRequested st) False
  putStrLn $ "[TERRAIN] Pending TerrainDetail UUIDs latched ("
          ++ show (length uuids) ++ ")"

-- | Main-thread per-frame poll. On the first call with a valid getTexCap
-- and non-empty pending UUIDs, kicks off `requestTextures` to trigger
-- async download. On each subsequent call, calls `rendererLookupTexture`
-- for each UUID; when all four resolve to valid TextureHandles, swaps
-- them into the engine's terrain splat pipeline via
-- `rendererTerrainSetTextures` and clears the pending latch. Stage A's
-- solid-color placeholder handles remain allocated (16 KB total GPU
-- memory per session, negligible).
-- | The TerrainDetail texture UUIDs to protect from age-LRU eviction — the
-- bound (active) set PLUS the still-loading (pending) set.
-- Used by the per-frame frustum-aware texture eviction to protect terrain
-- textures from wrongly aging out under VRAM pressure (terrain is a separate
-- render system, not part of the SceneObject visible set).
--
-- FIX (gray-terrain-after-TP, 2026-06-23): previously returned only the BOUND
-- set (tsActiveDetails). After a teleport the 4 detail textures are PENDING
-- (re-requested, not yet uploaded); because terrain isn't a SceneObject they
-- were absent from the visible-texture stamp, so under the heavy post-TP reload
-- they aged out and evicted BEFORE pollPendingTerrainDetails could bind them —
-- the bind condition (all 4 handles valid) never became true → terrain stayed
-- gray forever (latent bug, predates eod/dj-panel — Terrain.hs unchanged). Now
-- we ALSO stamp the pending set, keeping the loading detail textures resident
-- long enough to bind. Active and pending are mutually exclusive (pending is
-- cleared to Nothing the instant the active set binds), so this never double-
-- counts. Returns nothing extra once bound (steady state unchanged).
{-# INLINE getActiveTerrainDetails #-}
getActiveTerrainDetails :: TerrainState -> IO [LLUUID]
getActiveTerrainDetails st = do
  active <- readIORef (tsActiveDetails st)
  mpend  <- readIORef (tsPendingDetails st)
  let pend = maybe [] (filter (not . isNull)) mpend
  pure (active ++ pend)

pollPendingTerrainDetails :: TerrainState -> TextureCache -> String -> Int -> IO ()
pollPendingTerrainDetails st texCache getTexCap frame = do
  pending <- readIORef (tsPendingDetails st)
  case pending of
    Nothing -> pure ()
    Just uuids -> do
      rdy <- readIORef (tsRendererReady st)
      when (rdy && length uuids == 4) $ do
        issued <- readIORef (tsDetailsRequested st)
        -- FIX part 2 (gray-terrain-after-TP, 2026-06-23): re-issue the fetch
        -- request periodically while still PENDING, not just once. `requestTextures`
        -- OVERWRITES the shared tcNeededQueue, and the scene's per-frame republish
        -- (thousands of object textures under a dense load / post-TP reload) clobbers
        -- terrain's one-shot publish before the 8 workers grab the 4 UUIDs -> they
        -- never download -> never resolve -> never bind -> terrain stays GRAY. (Part 1,
        -- protecting pending from age-eviction, was necessary but insufficient: nothing
        -- to protect because they were never fetched.) Re-publishing every 24 frames
        -- keeps the 4 terrain UUIDs in the queue until they bind, at negligible cost to
        -- the scene queue (1 frame in 24; the scene re-publishes the next frame). Once
        -- bound, tsPendingDetails=Nothing so this whole block no-ops (steady state
        -- unchanged). The first issue logs; periodic re-issues are quiet.
        let reRequest = frame `mod` 24 == 0
        unless ((issued && not reRequest) || null getTexCap) $ do
          let uniq = filter (not . isNull) uuids
          -- [TEXQ-MERGE] a PRIORITY publish now: it prepends and survives the scene republish, so the 24-frame
          -- re-issue above is a backstop, no longer the only way the 4 UUIDs stay queued.
          n <- requestTexturesPrio texCache getTexCap uniq 4
          writeIORef (tsDetailsRequested st) True
          unless issued $
            putStrLn $ "[TERRAIN] TerrainDetail texture request issued: "
                    ++ show n ++ " new downloads (4 slots, "
                    ++ show (length uniq) ++ " distinct)"
        handles <- mapM lookupHandle uuids
        -- M28: a region may leave some TerrainDetail slots null (fewer than 4
        -- distinct detail textures). lookupHandle returns INVALID_TEXTURE for
        -- a null UUID forever — no texture is ever requested for it — so the
        -- old `all (/= INVALID_TEXTURE)` guard never fired and tsPendingDetails
        -- was never cleared (textures never bound, poll runs every frame).
        -- Require valid handles only for the NON-null slots, and fill the null
        -- slots with a valid sibling handle so the engine still gets four
        -- usable textures.
        let paired       = zip uuids handles
            nonNullReady = and [ h /= INVALID_TEXTURE | (u, h) <- paired, not (isNull u) ]
            validHandles = [ h | (u, h) <- paired, not (isNull u), h /= INVALID_TEXTURE ]
        case validHandles of
          (fallback:_) | nonNullReady ->
            case [ if isNull u || h == INVALID_TEXTURE then fallback else h
                 | (u, h) <- paired ] of
              [h0, h1, h2, h3] -> do
                rendererTerrainSetTextures h0 h1 h2 h3
                writeIORef (tsPendingDetails st) Nothing
                -- Retain the bound detail UUIDs so the per-frame frustum-aware
                -- texture eviction protects them (terrain isn't a SceneObject).
                writeIORef (tsActiveDetails st) (filter (not . isNull) uuids)
                putStrLn $ "[TERRAIN] TerrainDetail handles bound to engine splat: "
                        ++ concatMap (\(ix, u, h) ->
                              "\n  slot" ++ show ix ++ " " ++ uuidToString u
                              ++ " handle=" ++ show h)
                           (zip3 [0::Int ..] uuids [h0, h1, h2, h3])
              _ -> pure ()  -- unreachable: length uuids == 4 guaranteed above
          _ -> pure ()  -- no detail texture ready yet; try again next frame
  where
    lookupHandle uuid =
      BS.useAsCString (uuidBytes uuid) $ \p ->
        rendererLookupTexture (castPtr p)

-- | Diagnostic: number of unique 16×16 patches blitted so far this region.
terrainPatchCount :: TerrainState -> IO Int
terrainPatchCount st = IntSet.size <$> readIORef (tsPatchSet st)

-- | Has the first full-region heightmap been shipped to the engine?
terrainRealReady :: TerrainState -> IO Bool
terrainRealReady st = readIORef (tsRealReady st)

-- | Terrain height at an SL region coordinate, bilinearly sampled from the
-- assembled LayerData heightmap. 'Nothing' when no patch has arrived yet or the
-- coordinate is outside this region — callers must carry their own fallback
-- rather than silently reading 0 m (the silent-diagnostics law: zero resolved
-- inputs REFUSE, they do not null).
--
-- Indexing matches 'applyPatchAt' exactly: @buf[y * 257 + x]@ is the height at
-- region coordinate @(x, y)@. That makes this an SL-coordinate query (X east,
-- Y north) which does NOT depend on the engine terrain frame, whose origin fix
-- is still Stage C — the one coordinate system in this pipeline that is known
-- to be right.
--
-- Takes 'tsHeightmapLock' for the four-corner read for the same reason
-- 'snapshotRegionHeightmap' does: 'applyPatchAt' pokes in place from the UDP
-- thread. Patch arrival is network-paced and the poke loop is one small blit,
-- so an uncontended take is the normal case.
{-# INLINE terrainHeightAtSL #-}
terrainHeightAtSL :: TerrainState -> Float -> Float -> IO (Maybe Float)
terrainHeightAtSL st !x !y = do
  pset <- readIORef (tsPatchSet st)
  mfp  <- readIORef (tsRegionHeightmap st)
  case mfp of
    _ | IntSet.null pset -> pure Nothing
    Nothing -> pure Nothing
    Just fp
      | not (x >= 0 && x <= 256 && y >= 0 && y <= 256) -> pure Nothing
      | otherwise ->
          withMVar (tsHeightmapLock st) $ \_ ->
            withForeignPtr fp $ \buf -> do
              let !gpe = gridsPerEdge
                  !x0  = max 0 (min 256 (floor x :: Int))
                  !y0  = max 0 (min 256 (floor y :: Int))
                  !x1  = min 256 (x0 + 1)
                  !y1  = min 256 (y0 + 1)
                  !fx  = x - fromIntegral x0
                  !fy  = y - fromIntegral y0
              h00 <- peekElemOff buf (y0 * gpe + x0)
              h10 <- peekElemOff buf (y0 * gpe + x1)
              h01 <- peekElemOff buf (y1 * gpe + x0)
              h11 <- peekElemOff buf (y1 * gpe + x1)
              let !ha = h00 + (h10 - h00) * fx
                  !hb = h01 + (h11 - h01) * fx
              pure (Just (ha + (hb - ha) * fy))

-- | Phase 4 (2026-05-19): snapshot the region heightmap as a flat
-- 257*257 = 66049 'Float' vector for oracle dump. Returns 'Nothing'
-- when the heightmap buffer has not yet been allocated (no real
-- LayerData arrived). Copies out of the 'ForeignPtr' into a fresh
-- 'VS.Vector' so the caller doesn't share the underlying buffer with
-- the UDP-write side.
snapshotRegionHeightmap :: TerrainState -> IO (Maybe (VS.Vector Float))
snapshotRegionHeightmap st = do
  mv <- readIORef (tsRegionHeightmap st)
  case mv of
    Nothing -> pure Nothing
    Just fp -> do
      let n = gridsPerEdge * gridsPerEdge
      vec <- withForeignPtr fp $ \src -> do
        dst <- mallocPlainForeignPtrBytes (n * 4)
        -- M12: hold the lock across the copy so a concurrent applyPatchAt
        -- poke loop can't tear the snapshot.
        withMVar (tsHeightmapLock st) $ \_ ->
          withForeignPtr dst $ \dstp ->
            copyBytes dstp src (n * 4)
        pure (VS.unsafeFromForeignPtr0 dst n)
      pure (Just vec)
