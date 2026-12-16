{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | engine-owned-draw DRAW-RECORD sub-slice 1 — ADDITIVE diagnostic oracle.
--
-- env OPENGIRL_DRAWREC_ORACLE (opt-IN, default OFF; read ONCE at startup). OFF
-- => every helper here is a no-op short-circuit, ZERO added engine calls / zero
-- cost. The oracle PROVES the engine can reconstruct the LOD-selector INPUTS
-- (objRadius, effDistance) identically to Haskell, so a later slice can move the
-- per-visible-object 'selectLODBuffers' FFI round-trip into the engine bit-
-- exactly. There is ONE selector (mesh_buffers_select_lod_impl, UNCHANGED) — the
-- oracle only checks that engine-reconstructed inputs produce the SAME pick.
--
-- Lives in its OWN module (NOT in DrawLoopParity.hs / SceneFFI.hs) per the
-- CLAUDE.md TP binary-layout sensitivity rule; ALL exports are {-# INLINE #-}'d.
--
-- SHAPE (Haskell-driven, additive): on a gated (mod-31, flag-on) frame the
-- draw loop calls 'drawRecOracleReset' once at the start, then for each visible
-- object being emitted calls 'drawRecOracleRecord' with (a) its draw KEY (the
-- SAME slot arithmetic the live add uses), (b) the mesh handle + the exact
-- (effDistance, effRadius) its 'selectLODBuffers' passed, (c) the raw scale +
-- distance + the riggedDistanceLod flag the engine reconstructs from, and (d)
-- the indexCount 'selectLODBuffers' actually returned. At frame end the loop
-- calls 'drawRecOracleCompare', which reads the engine's per-object records back
-- and runs Pass-A (key-set membership equality, HALT on mismatch) + Pass-B
-- (per-key {pickedLod, indexCount} EXACT-0 diff). Coverage is reported.
--
-- Keying (decode is OBSERVED, not computed here — the caller passes the SAME
-- meshId the live add uses): skinned/static = objLID*256 + slot. The key is
-- opaque to the engine; both sides
-- agree because the same key string is fed to the record + recovered on readback.
module Viewer.Frame.DrawRecOracle
  ( drawRecOracleEnabled       -- env CAF (read once)
  , drawRecRiggedDistanceLod    -- mirror of MeshCache.riggedDistanceLod (same env, same value)
  , DrawRecKey                  -- the per-object draw key (matches the live meshId)
  , drawRecKeyNormal            -- objLID*256+slot (asserts slot<256)
  , drawRecOracleReset          -- gated frame start: clear the engine accumulator
  , drawRecOracleRecord         -- per visible object: feed the engine its inputs + HS pick
  , drawRecOracleCompare        -- frame end: read back + Pass-A/Pass-B compare, report coverage
  ) where

import Control.Monad (when, unless)
import Data.IORef
import qualified Data.IntMap.Strict as IM
import Data.Word (Word8, Word32, Word64)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peekByteOff)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

import Renderer.MeshBuffersFFI (MeshBuffersH(..))

-- | The per-object draw key — the SAME 'meshId' value the live scene-graph add
-- pokes (DrawLoopBody.hs:1108). Held as a 'Word32'
-- because the live meshId is a 'Word32'; carried through both sides verbatim so
-- the key sets compare by exact identity, never by re-derivation.
type DrawRecKey = Word32

-- | env OPENGIRL_DRAWREC_ORACLE — opt-IN, default OFF. Read ONCE at startup (CAF).
-- OFF => the draw loop never calls any record/reset/compare helper => zero cost.
{-# NOINLINE drawRecOracleEnabled #-}
drawRecOracleEnabled :: Bool
drawRecOracleEnabled = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_DRAWREC_ORACLE"
  pure $! case mv of
    Just "1"    -> True
    Just "true" -> True
    _           -> False

-- | A LOCAL mirror of MeshCache.riggedDistanceLod — reads the SAME env var
-- (OPENGIRL_RIGGED_DISTANCE_LOD) with the SAME Just"1"/Just"true" parse, so it
-- yields the IDENTICAL Bool 'selectLODBuffers' uses internally to choose
-- effDistance/effRadius. Kept here (NOT imported from MeshCache) so the oracle
-- module does NOT force a new export on the TP-layout-sensitive MeshCache; both
-- are NOINLINE CAFs over the same key => provably the same value. The caller
-- passes THIS to drawRecOracleRecord so the engine's side-(b) reconstruction
-- branch tracks the selector's branch exactly. Default OFF (rigged => pick_high).
{-# NOINLINE drawRecRiggedDistanceLod #-}
drawRecRiggedDistanceLod :: Bool
drawRecRiggedDistanceLod = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_RIGGED_DISTANCE_LOD"
  pure $! case mv of
    Just "1"    -> True
    Just "true" -> True
    _           -> False

-- | Build the NORMAL skinned/static draw key: @objLID*256 + slot@. Asserts
-- @slot < 256@ (a distinct HALT below if it ever overflows, so an overflow can
-- never masquerade as a decode/membership bug). Matches DrawLoopBody.hs:1108.
{-# INLINE drawRecKeyNormal #-}
drawRecKeyNormal :: Word32 -> Int -> DrawRecKey
drawRecKeyNormal objLID slot
  | slot < 0 || slot >= 256 =
      error $ "[DRAWREC] FATAL slot overflow (normal): objLID=" ++ show objLID
           ++ " slot=" ++ show slot ++ " (must be 0..255) — key arithmetic broken"
  | otherwise = objLID * 256 + fromIntegral slot

-- ---------------------------------------------------------------------------
-- Engine FFI (direct SCENE_API symbols — same convention as scene_cull_*).
-- ---------------------------------------------------------------------------

foreign import ccall "scene_drawrec_oracle_sizeof_rec"
  c_drawrec_oracle_sizeof_rec :: IO Word32

foreign import ccall "scene_drawrec_oracle_reset"
  c_drawrec_oracle_reset :: IO ()

foreign import ccall "scene_drawrec_oracle_record"
  c_drawrec_oracle_record
    :: Word64      -- key
    -> Ptr ()      -- meshHandle (MeshBuffersC_S*)
    -> Float       -- hsEffDistance
    -> Float       -- hsEffRadius
    -> Float       -- scaleX
    -> Float       -- scaleY
    -> Float       -- scaleZ
    -> Float       -- dist
    -> Word32      -- riggedDistanceLod
    -> IO ()

foreign import ccall "scene_drawrec_oracle_count"
  c_drawrec_oracle_count :: IO Word32

foreign import ccall "scene_drawrec_oracle_get"
  c_drawrec_oracle_get :: Ptr () -> Word32 -> IO Word32

-- DrawRecOracleRec layout (pack(1), 24 bytes): key(u64)@0, lodHs(u32)@8,
-- icHs(u32)@12, lodEng(u32)@16, icEng(u32)@20. MUST match scene_draw_oracle.h.
drawRecRecBytes :: Int
drawRecRecBytes = 24

-- Readback cap — generous vs a busy TestVenue forced-rebuild visible set (~13k). A
-- cap hit makes the frame untrustworthy => oracle SKIP (loud-warned, never a
-- silent truncation), same discipline as SceneCullFFI [CULLCAP]/[EODCAP].
drawRecCap :: Int
drawRecCap = 65536

-- ---------------------------------------------------------------------------
-- Haskell-side per-frame record (objLID-keyed real selectLODBuffers ic).
-- ---------------------------------------------------------------------------

-- | The Haskell-side accumulator for the CURRENT gated frame: key -> the
-- indexCount 'selectLODBuffers' actually RETURNED (the ground-truth Haskell ic).
-- An 'IntMap' keyed on the (Word32) draw key (widened to Int — keys are < 2^32,
-- safe on 64-bit). Render-thread only; cleared by 'drawRecOracleReset'.
{-# NOINLINE drawRecHsRef #-}
drawRecHsRef :: IORef (IM.IntMap Word32)
drawRecHsRef = unsafePerformIO (newIORef IM.empty)

-- | One-shot boot sizeof check (proves the Haskell readback stride matches the
-- engine struct). Runs the first compare; HALTs on mismatch.
{-# NOINLINE drawRecSizeCheckedRef #-}
drawRecSizeCheckedRef :: IORef Bool
drawRecSizeCheckedRef = unsafePerformIO (newIORef False)

-- | Coverage: total objects fed AND number of gated frames that actually ran a
-- compare, so the report can state "diffed N of M frames" honestly.
{-# NOINLINE drawRecFramesRef #-}
drawRecFramesRef :: IORef (Int, Int)   -- (gatedFramesCompared, totalObjsDiffed)
drawRecFramesRef = unsafePerformIO (newIORef (0, 0))

-- | Gated frame START: clear BOTH the engine accumulator and the Haskell map.
-- No-op when the flag is off. Call EXACTLY once at the top of a mod-31 frame.
{-# INLINE drawRecOracleReset #-}
drawRecOracleReset :: IO ()
drawRecOracleReset
  | not drawRecOracleEnabled = pure ()
  | otherwise = do
      c_drawrec_oracle_reset
      writeIORef drawRecHsRef IM.empty

-- | Record ONE visible object being emitted. Feeds the engine the inputs it
-- reconstructs from (raw scale + dist + the rigged flag) PLUS the exact
-- (effDistance, effRadius) Haskell's 'selectLODBuffers' passed (so the engine
-- can recompute Haskell's pick), and stashes Haskell's REAL returned indexCount.
-- The 'lodBias' guardrail (M5): assert it is 1.0 — the engine LOD pick assumes
-- lodBias=1.0; if OPENGIRL_CROWD_LOD ever ships and writes a non-1.0 bias, this
-- HALTs and forces the per-avatar-bias marshal then. No-op when the flag is off.
--
--   key            : the live draw key (drawRecKeyNormal).
--   h              : the mesh handle (MeshBuffersH).
--   effDistance    : the effDistance selectLODBuffers passed (dist*lodBias on the
--                    rigged path with the flag, else 0.0 — caller passes verbatim).
--   effRadius      : the effRadius selectLODBuffers passed (max 0.5 r / 0.5).
--   sx,sy,sz       : the object's RAW scale (engine reconstructs objRadius).
--   dist           : the engine-space camera distance (engine reconstructs effDistance).
--   riggedFlag     : the riggedDistanceLod flag (the engine's side-(b) branch).
--   lodBias        : the per-avatar crowd-LOD bias (MUST be 1.0 this slice).
--   hsIndexCount   : the indexCount selectLODBuffers actually returned (HS ground truth).
{-# INLINE drawRecOracleRecord #-}
drawRecOracleRecord
  :: DrawRecKey -> MeshBuffersH
  -> Float -> Float            -- effDistance, effRadius (HS inputs)
  -> Float -> Float -> Float   -- sx, sy, sz (raw scale, engine reconstructs radius)
  -> Float                     -- dist (engine reconstructs effDistance)
  -> Bool                      -- riggedDistanceLod flag
  -> Float                     -- lodBias guardrail (must be 1.0)
  -> Word32                    -- hsIndexCount (real selectLODBuffers return)
  -> IO ()
drawRecOracleRecord key (MeshBuffersH p) effDistance effRadius sx sy sz dist riggedFlag lodBias hsIc
  | not drawRecOracleEnabled = pure ()
  | otherwise = do
      -- M5 guardrail: this slice's engine LOD pick assumes lodBias=1.0. If a
      -- future crowd-LOD feature writes a non-1.0 bias, the engine reconstruction
      -- would diverge silently — HALT here and force the bias marshal then.
      when (lodBias /= 1.0) $ do
        putStrLn $ "[DRAWREC] FATAL lodBias=" ++ show lodBias ++ " /= 1.0 for key="
                ++ show key ++ " — engine LOD pick assumes lodBias=1.0; if "
                ++ "OPENGIRL_CROWD_LOD ships, marshal per-avatar bias into the "
                ++ "selector feed before re-enabling this oracle."
        hFlush stdout
        error "[DRAWREC] lodBias != 1.0 guardrail"
      -- Record Haskell's ground-truth indexCount keyed by the SAME key.
      modifyIORef' drawRecHsRef (IM.insert (fromIntegral key) hsIc)
      -- Feed the engine (computes BOTH the HS-input pick and the reconstruction).
      c_drawrec_oracle_record
        (fromIntegral key) (castPtr p)
        effDistance effRadius sx sy sz dist
        (if riggedFlag then 1 else 0)

-- | Gated frame END: read back the engine's per-object records and run the
-- two-pass compare. Pass-A = key-set membership equality (HALT + log onlyH /
-- onlyE on mismatch). Pass-B = per-key {pickedLod, indexCount} EXACT-0 diff
-- across THREE checks: (1) hsIc == engine side-(a) icHs  [input-marshal sanity:
-- Haskell's real selectLODBuffers ic matches the engine recompute of Haskell's
-- own inputs => effDistance/effRadius marshaled correctly]; (2) lodHs == lodEng
-- [the migration target — the LOD LEVEL the reconstruction picked]; (3) icHs ==
-- icEng [index count]. Any divergence HALTs with the offending key + values.
--
-- Coverage: every gated compare bumps the frame counter; the periodic summary
-- (printed unconditionally on each compare, cheap) reports "diffed N frames,
-- objs/frame". No-op when the flag is off. Call once at the END of the mod-31
-- frame, after all objects have been emitted/recorded.
{-# INLINE drawRecOracleCompare #-}
drawRecOracleCompare :: Int -> IO ()
drawRecOracleCompare frameCount
  | not drawRecOracleEnabled = pure ()
  | otherwise = do
      -- One-shot stride check (HALT if the Haskell readback layout drifted from
      -- the engine struct — a 24-byte mismatch would scramble every field).
      checked <- readIORef drawRecSizeCheckedRef
      unless checked $ do
        szW <- c_drawrec_oracle_sizeof_rec
        when (fromIntegral szW /= drawRecRecBytes) $ do
          putStrLn $ "[DRAWREC] FATAL sizeof(DrawRecOracleRec)=" ++ show szW
                  ++ " /= Haskell stride " ++ show drawRecRecBytes
          hFlush stdout
          error "[DRAWREC] rec sizeof mismatch"
        writeIORef drawRecSizeCheckedRef True

      hsMap <- readIORef drawRecHsRef
      nEng  <- c_drawrec_oracle_count
      let nEngI = fromIntegral nEng :: Int
      if nEngI > drawRecCap
        then do
          putStrLn $ "[DRAWREC] WARN engine recs=" ++ show nEngI ++ " > cap "
                  ++ show drawRecCap ++ " — oracle SKIP this frame (readback "
                  ++ "would truncate; NOT a divergence)"
          hFlush stdout
        else allocaBytes (nEngI * drawRecRecBytes) $ \(buf :: Ptr Word8) -> do
          _ <- c_drawrec_oracle_get (castPtr buf) (fromIntegral nEngI)
          -- Decode the engine records into an IntMap key -> (lodHs,icHs,lodEng,icEng).
          let readRec :: Int -> IO (Int, (Word32, Word32, Word32, Word32))
              readRec i = do
                let off = i * drawRecRecBytes
                k      <- peekByteOff buf (off + 0)  :: IO Word64
                lodHs  <- peekByteOff buf (off + 8)  :: IO Word32
                icHs   <- peekByteOff buf (off + 12) :: IO Word32
                lodEng <- peekByteOff buf (off + 16) :: IO Word32
                icEng  <- peekByteOff buf (off + 20) :: IO Word32
                pure (fromIntegral k, (lodHs, icHs, lodEng, icEng))
          engPairs <- mapM readRec [0 .. nEngI - 1]
          let engMap = IM.fromList engPairs
              -- key-set membership via IM.member (no keysSet dependency).
              onlyH  = [ k | k <- IM.keys hsMap,  not (IM.member k engMap) ]
              onlyE  = [ k | k <- IM.keys engMap, not (IM.member k hsMap)  ]
          -- Pass-A: key-set membership equality.
          when (not (null onlyH) || not (null onlyE)) $ do
            putStrLn $ "[DRAWREC] PASS-A SETDIFF frame=" ++ show frameCount
                    ++ " |HS|=" ++ show (IM.size hsMap)
                    ++ " |ENG|=" ++ show (IM.size engMap)
                    ++ " onlyHaskell=" ++ show (take 16 onlyH)
                    ++ (if length onlyH > 16 then "..(+" ++ show (length onlyH - 16) ++ ")" else "")
                    ++ " onlyEngine="  ++ show (take 16 onlyE)
                    ++ (if length onlyE > 16 then "..(+" ++ show (length onlyE - 16) ++ ")" else "")
            hFlush stdout
            error "[DRAWREC] Pass-A key-set membership mismatch"
          -- Pass-B: per-key field diff (EXACT-0). Pass-A already proved key-set
          -- equality, so every engMap key is in hsMap (the fall-through case is
          -- defensive only).
          let checkKey k =
                case (IM.lookup k hsMap, IM.lookup k engMap) of
                  (Just hsIcReal, Just (lodHs, icHs, lodEng, icEng)) -> do
                    -- (1) input-marshal sanity: HS real ic == engine side-(a) recompute.
                    when (hsIcReal /= icHs) $ do
                      putStrLn $ "[DRAWREC] PASS-B MARSHAL frame=" ++ show frameCount
                              ++ " key=" ++ show k ++ " hsIc(real)=" ++ show hsIcReal
                              ++ " /= engine icHs=" ++ show icHs
                              ++ " — effDistance/effRadius marshaled to the engine differ "
                              ++ "from what selectLODBuffers used"
                      hFlush stdout
                      error "[DRAWREC] Pass-B input-marshal mismatch"
                    -- (2)+(3) reconstruction: lodHs==lodEng && icHs==icEng.
                    when (lodHs /= lodEng || icHs /= icEng) $ do
                      putStrLn $ "[DRAWREC] PASS-B RECON frame=" ++ show frameCount
                              ++ " key=" ++ show k
                              ++ " lodHs=" ++ show lodHs ++ " lodEng=" ++ show lodEng
                              ++ " icHs="  ++ show icHs  ++ " icEng="  ++ show icEng
                              ++ " — engine reconstruction of (objRadius,effDistance) "
                              ++ "diverged from Haskell's selector inputs"
                      hFlush stdout
                      error "[DRAWREC] Pass-B reconstruction mismatch"
                  _ -> pure ()   -- unreachable post Pass-A; defensive no-op
          mapM_ checkKey (IM.keys engMap)
          -- Coverage bookkeeping + periodic report.
          (frames0, objs0) <- readIORef drawRecFramesRef
          let !frames1 = frames0 + 1
              !objs1   = objs0 + nEngI
          writeIORef drawRecFramesRef (frames1, objs1)
          putStrLn $ "[DRAWREC] frame=" ++ show frameCount ++ " GREEN objs=" ++ show nEngI
                  ++ " | coverage: diffed " ++ show frames1 ++ " mod-31 frames, "
                  ++ show objs1 ++ " total obj-records (this frame's compare; "
                  ++ "cache-hit frames covered transitively — same persisted pick)"
          hFlush stdout
