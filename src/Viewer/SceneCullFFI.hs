{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | engine-owned-draw brick #2 SLICE 2 — Haskell side of the C++ cull.
--
-- Two pieces live here, deliberately split out of SceneFFI.hs / SceneResolve.hs
-- so the resolve module's TP-sensitive binary layout is untouched (CLAUDE.md
-- module-extraction rule):
--
--   * 'extractFrustumPlanes' — the ONE frustum-plane derivation, ported
--     bit-for-bit from 'frustumCull' (SceneResolve.hs:399-409). It produces the
--     24 plane floats (6 planes × {a,b,c,d}, in the frustumCull left/right/
--     bottom/top/near/far order). Both A/B sides consume the SAME floats: the
--     Haskell oracle path runs 'frustumCull' (which re-derives the planes from
--     the identical mat4LookAt × mat4Perspective), and the C++ 'scene_cull_and_diff'
--     receives these floats — so a last-ULP VP divergence can NEVER fail the EPS=0
--     set test on a margin-straddling object. The VP math is NOT re-derived in C++.
--
--   * 'sceneCull' — the FFI wrapper. Pokes the 24 planes + camPos into a small
--     persistent buffer, calls 'scene_cull_and_diff', and reads the in-frustum
--     lid set + parallel LOD tiers back via 'scene_cull_get_vis'.
--
-- All exported helpers are {-# INLINE #-}'d (GHC binary-layout sensitivity).
module Viewer.SceneCullFFI
  ( normalizeFrustumPlane
  , extractFrustumPlanes
  , sceneCull
  , sceneCullOrderedVisible
  , sceneCullDelta
  , sceneCullCommitLastVisible
  , sceneCullResetLastVisible
  , sceneCullGetLastVisibleCount
  , sceneCullGetLastVisible
  , c_scene_cull_and_diff
  , c_scene_cull_get_vis
  , c_scene_cull_get_delta
  , c_scene_cull_commit_lastvisible
  , c_scene_cull_reset_lastvisible
  , c_scene_cull_get_lastvisible_count
    -- cullSort RELOCATION INC-1
  , pokeResolvedCullRow
  , cullOrderRows
  , cullOrderMaxRows
  , cullOrderRowBytes
  , c_scene_cull_order_rows
  , c_scene_cull_order_abi
    -- cullSort RELOCATION INC-5 (engine-resident rows)
  , cullStateCreate
  , cullStateDestroy
  , cullStateRows
  , cullStateResident
  , cullOrderState
  , c_scene_cull_state_abi
  ) where

import Control.Monad (when)
import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word32, Word64)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Ptr (Ptr, nullPtr, castPtr, plusPtr)
import Foreign.Storable (peek, poke, pokeElemOff, peekElemOff, pokeByteOff, peekByteOff)
import Linear (M44, V4(..), (!*!))
import System.IO (hFlush, stdout)

import Viewer.Camera (Vec3, mat4LookAt, mat4Perspective, setProjLensShift, LensShift(..), columnMajorToM44, radians)
import Viewer.SceneTypes (SceneObject(..))   -- Brick 4: SceneObject(..)/soLocalID (NOT UdpCircuit)
import Viewer.SceneFFI (OutXform(..), outXformSize)   -- Brick 4: ordered-visible peek (persistent buffer passed by caller)

-- | Normalize a frustum plane once so the existing sphere predicate's radius
-- term has the same scale as the signed-distance expression. Point tests are
-- scale-invariant; sphere support is not. A degenerate plane keeps everything
-- (zero equation) rather than inventing a cull.
{-# INLINE normalizeFrustumPlane #-}
normalizeFrustumPlane :: V4 Float -> V4 Float
normalizeFrustumPlane (V4 a b c d) =
  let n = sqrt (a*a + b*b + c*c)
  in if n > 1e-20
       then let inv = 1 / n
            in V4 (a*inv) (b*inv) (c*inv) (d*inv)
       else V4 0 0 0 0

-- | Bit-for-bit port of the frustum-plane derivation in 'frustumCull'
-- (SceneResolve.hs:399-409). Returns the 24 plane floats:
--
--   planes = [ r3+r0, r3-r0, r3+r1, r3-r1, r3+r2, r3-r2 ]   -- L,R,B,T,N,F
--   where V4 r0 r1 r2 r3 = (vpProj !*! vpView)   -- rows of VP
--         vpView = columnMajorToM44 (mat4LookAt cam focus (0,1,0))
--         vpProj = columnMajorToM44 (setProjLensShift lensShift (mat4Perspective (radians 60) aspect 0.1 1000))
--         aspect = winW / max 1.0 winH
--
-- Flattened as [a0,b0,c0,d0, a1,b1,c1,d1, ...] (plane p's {a,b,c,d} contiguous).
-- The operation order, the 60° fov, the 0.1/1000 near/far, the 1.0 aspect floor,
-- and the !*! row order are IDENTICAL to frustumCull so 'sceneCull' and the
-- frustumCull oracle path agree to the last ULP.
{-# INLINE extractFrustumPlanes #-}
extractFrustumPlanes :: Vec3 -> Vec3 -> Int -> Int -> LensShift -> [Float]
extractFrustumPlanes actualCamEng focus winW winH lensShift =
  let aspect = fromIntegral winW / max 1.0 (fromIntegral winH) :: Float
      vpView = columnMajorToM44 (mat4LookAt actualCamEng focus (0, 1, 0))
      vpProj = columnMajorToM44 (setProjLensShift lensShift (mat4Perspective (radians 60) aspect 0.1 1000))
      V4 r0 r1 r2 r3 = vpProj !*! vpView  -- rows of VP
      -- Project #28: normalise once per cull context. The consumer's
      -- @signedDistance >= -(radius*1.5)@ is then the exact support-point
      -- sphere/plane test instead of spending only 1/|normal| of the radius.
      planes = map normalizeFrustumPlane
        [ r3 + r0    -- left
        , r3 - r0    -- right
        , r3 + r1    -- bottom
        , r3 - r1    -- top
        , r3 + r2    -- near
        , r3 - r2 ]  -- far
  in concatMap (\(V4 a b c d) -> [a, b, c, d]) planes

foreign import ccall "scene_cull_and_diff"
  c_scene_cull_and_diff
    :: Ptr Float   -- frustumPlanes (24)
    -> Ptr Float   -- camPos (3)
    -> Float       -- lodFactor (reserved)
    -> Word32      -- myAvLid
    -> Word64      -- tierTransGen (reserved)
    -> IO Word32   -- visible count

foreign import ccall "scene_cull_get_vis"
  c_scene_cull_get_vis
    :: Ptr Word32  -- lidsOut
    -> Ptr Word32  -- tiersOut
    -> Word32      -- maxOut
    -> IO Word32   -- visible count

-- Brick 4 (frameprep): distance-ordered visible readback. Emits one OutXform per
-- in-frustum lid (g_thisVis) in nearest-first order from g_resolvedXform.
-- Returns the TRUE visible count (caller: count > maxOut => cap-hit, fall back).
foreign import ccall "scene_resolve_get_ordered_visible"
  c_scene_resolve_get_ordered_visible
    :: Ptr OutXform   -- out (>= maxOut elements)
    -> Word32         -- maxOut (readback cap, elements)
    -> IO Word32      -- TRUE in-frustum count

-- | Run the C++ cull. Pokes the 24 plane floats + 3 camPos floats into a stack
-- buffer, calls 'scene_cull_and_diff' over the slice-1 g_resolvedCull snapshot,
-- then reads the in-frustum lids + parallel LOD tiers back. Returns
-- (visibleCount, trueReadbackCount, [(lid, tier)]). maxOut caps the readback;
-- the C++ getter ('scene_cull_get_vis') always RETURNS the true in-frustum count
-- but only memcpy's min(count, maxOut) elements — so a cap hit SILENTLY truncates
-- the readback (overflow lids missing => spurious onlyHaskell SETDIFF flood AND
-- the overflow lids are never tier-checked => a real divergence there is
-- INVISIBLE). Per the plan's never-silent-truncate rule we (a) emit a LOUD
-- [CULLCAP] WARN here when nBack > maxOut and (b) hand the true nBack back to the
-- caller so it can mark the frame cap-pinned (capHit) and discard it.
{-# INLINE sceneCull #-}
sceneCull
  :: [Float]   -- ^ 24 frustum-plane floats (from extractFrustumPlanes)
  -> Vec3      -- ^ engine-space camera position (tier distSq origin)
  -> Float     -- ^ lodFactor (reserved)
  -> Word32    -- ^ myAvLid (0 => no always-visible)
  -> Word64    -- ^ tierTransGen (reserved)
  -> Word32    -- ^ maxOut (readback cap, elements)
  -> IO (Word32, Word32, [(Word32, Word32)])
sceneCull planes (cx, cy, cz) lodFactor myAvLid tierTransGen maxOut =
  allocaBytes (24 * 4) $ \planePtr ->
  allocaBytes (3 * 4)  $ \camPtr ->
  allocaBytes (fromIntegral maxOut * 4) $ \lidsPtr ->
  allocaBytes (fromIntegral maxOut * 4) $ \tiersPtr -> do
    mapM_ (\(i, v) -> pokeElemOff planePtr i v) (zip [0..] (take 24 planes))
    pokeElemOff camPtr 0 cx
    pokeElemOff camPtr 1 cy
    pokeElemOff camPtr 2 cz
    !n <- c_scene_cull_and_diff planePtr camPtr lodFactor myAvLid tierTransGen
    !nBack <- c_scene_cull_get_vis lidsPtr tiersPtr maxOut
    -- Never-silent-truncate: a cap hit makes THIS oracle frame untrustworthy
    -- (overflow lids missing from the C++ readback). Warn loudly + flush so the
    -- live driver sees it; the caller also gets nBack to mark the frame capHit.
    when (nBack > maxOut) $ do
      putStrLn $ "[CULLCAP] WARN nBack=" ++ show nBack ++ " > maxOut=" ++ show maxOut
              ++ " — oracle frame UNTRUSTWORTHY (readback truncated; SETDIFF/TIERDIFF "
              ++ "on this frame are NOT valid — discard capHit=True frames)"
      hFlush stdout
    let nRead = fromIntegral (min nBack maxOut)
    pairs <- mapM (\i -> do
                      lid  <- peekElemOff lidsPtr  i
                      tier <- peekElemOff tiersPtr i
                      pure (lid, tier))
                  [0 .. nRead - 1]
    pure (n, nBack, pairs)

-- | Brick 4 (frameprep): read the C++ distance-ordered visible set DIRECTLY into
-- the production `visible` tuple list, skipping the full `resolved` rebuild + the
-- Haskell cull re-walk + the Haskell sortOn over the visible subset. Calls
-- 'scene_resolve_get_ordered_visible' (which stable-sorts g_thisVis by the captured
-- distSq, emit-order tie-break, and emits OutXform rows from g_resolvedXform), then
-- peeks nRead rows and re-zips each by localId against @nearbyFresh@ via the SAME
-- @columnMajorToM44@ un-transpose 'peekRows' uses — so the result tuples are
-- byte-identical to the OLD path's, and every downstream consumer
-- (DrawLoopBody/DrawEmit/picking) is unchanged.
--
-- Returns @(visible, trueVisCount, capHit)@. @capHit@ = (trueVisCount > maxOut):
-- the readback truncated → the caller DISCARDS this and falls back to the OLD
-- path for the frame (loud-warned, never silent). On the no-cap path
-- @length visible == trueVisCount@ and the list is nearest-first.
--
-- PRECONDITION: a 'scene_resolve_transforms' (fills g_resolvedXform) AND a
-- 'scene_cull_and_diff' (fills g_thisVis + g_thisVisDist) ran THIS frame on the
-- SAME inputs. The caller guards FRAMEPREP on (scResolveCppOn && sceneCullOn &&
-- the cull ran). Render-thread only.
{-# INLINE sceneCullOrderedVisible #-}
sceneCullOrderedVisible
  :: Ptr OutXform                 -- ^ persistent out buffer (>= maxOut elements; boot-allocated, reused — no per-frame alloc)
  -> Word32                       -- ^ maxOut (readback cap, elements)
  -> Map.Map Word32 SceneObject   -- ^ nearbyFresh (== peekRows' re-zip map)
  -> IO ([(SceneObject, Vec3, Float)], Word32, Bool)
sceneCullOrderedVisible outPtr maxOut nearbyFresh = do
    !nVis <- c_scene_resolve_get_ordered_visible outPtr maxOut
    let capHit = nVis > maxOut
    when capHit $ do
      putStrLn $ "[FRAMEPREP] WARN nVis=" ++ show nVis ++ " > maxOut=" ++ show maxOut
              ++ " — ordered readback truncated; frame falls back to the OLD path"
      hFlush stdout
    let nRead = fromIntegral (min nVis maxOut) :: Int
    -- Peek nRead rows in order (already visible + nearest-first). Build the list
    -- head-first by descending index so the final list is index-ascending
    -- (== sorted nearest-first). Strict-bang every transform field so the reused
    -- buffer is not read next frame through a thunk (peekRows' invariant).
    -- INC-4: the row peek is BY BYTE OFFSET, not through @Storable OutXform@, and
    -- the M44 is not built at all. The Storable peek's @mm@ field is a @[Float]@
    -- (@mapM (peekByteOff ...) [0..15]@ — the enumeration, 16 cons cells and 16
    -- boxed Floats) and 'columnMajorToM44' then boxed five more constructors on top
    -- of it, per visible row, per frame, for a shipped tuple that no longer has
    -- anywhere to put a matrix. Offsets are scene_resolve.h's pack(1) layout:
    -- localId 0, wc 68\/72\/76, wr 80. Bytes 4..67 (the matrix) are never touched;
    -- they stay where the engine wrote them and the draw builder reads them there.
    let go i acc
          | i < 0     = pure acc
          | otherwise = do
              let !rowP = castPtr outPtr `plusPtr` (i * outXformSize) :: Ptr Word8
              !lid <- peekByteOff rowP 0 :: IO Word32
              case Map.lookup lid nearbyFresh of
                Nothing -> go (i - 1) acc   -- orphaned row (defensive; provably dead)
                Just so -> do
                  !wx <- peekByteOff rowP 68 :: IO Float
                  !wy <- peekByteOff rowP 72 :: IO Float
                  !wz <- peekByteOff rowP 76 :: IO Float
                  !wr <- peekByteOff rowP 80 :: IO Float
                  let !t = (so, (wx, wy, wz), wr)
                  go (i - 1) (t : acc)
    visible <- go (nRead - 1) []
    pure (visible, nVis, capHit)

-- ============================================================================
-- engine-owned-draw brick #2 SLICE 3 — visFP + membership DIFF (engine-owned).
-- ============================================================================

foreign import ccall "scene_cull_get_delta"
  c_scene_cull_get_delta
    :: Ptr Word32  -- enteredOut
    -> Ptr Word32  -- nEntered   (true count, may exceed maxOut)
    -> Ptr Word32  -- departedOut
    -> Ptr Word32  -- nDeparted
    -> Ptr Word32  -- lodChangedOut
    -> Ptr Word32  -- nLodChanged
    -> Word32      -- maxOut
    -> IO Word64   -- visFP

foreign import ccall "scene_cull_commit_lastvisible"
  c_scene_cull_commit_lastvisible :: Int -> IO ()

foreign import ccall "scene_cull_reset_lastvisible"
  c_scene_cull_reset_lastvisible :: IO ()

foreign import ccall "scene_cull_get_lastvisible_count"
  c_scene_cull_get_lastvisible_count :: IO Word32

-- | Read back the engine-computed membership delta + the visFP fingerprint,
-- from the LAST 'sceneCull' ('scene_cull_and_diff') call. Returns
-- @(visFP, entered, departed, capHit)@ where @entered@/@departed@ are the
-- frustum-entered / frustum-exited lid sets (engine-owned diff against
-- g_lastVisible). @capHit@ is True if EITHER set's true count exceeded @maxOut@
-- (the readback truncated → discard the delta this frame, fall back to a full
-- re-emit; loud-warned). lodChanged is computed engine-side but not consumed by
-- the Haskell delta path (a tier flip re-emits via the visFP cache-miss), so it
-- is not read back here.
--
-- Does NOT swap g_lastVisible — that is 'sceneCullCommitLastVisible', fired
-- separately under the GAP-3 composite predicate at the lastVisibleLIDsRef
-- advance point.
{-# INLINE sceneCullDelta #-}
sceneCullDelta
  :: Word32                              -- ^ maxOut (per-set readback cap, elements)
  -> IO (Word64, IntSet, IntSet, Bool)   -- ^ (visFP, entered, departed, capHit)
sceneCullDelta maxOut =
  allocaBytes (fromIntegral maxOut * 4) $ \entPtr ->
  allocaBytes (fromIntegral maxOut * 4) $ \depPtr ->
  alloca $ \nEntPtr ->
  alloca $ \nDepPtr -> do
    -- lodChanged unused on the Haskell side: pass null + null-count.
    !visFP <- c_scene_cull_get_delta entPtr nEntPtr depPtr nDepPtr
                nullPtr nullPtr maxOut
    !nEnt <- peek nEntPtr
    !nDep <- peek nDepPtr
    let capHit = nEnt > maxOut || nDep > maxOut
    when capHit $ do
      putStrLn $ "[CULLCAP] WARN delta nEntered=" ++ show nEnt
              ++ " nDeparted=" ++ show nDep ++ " > maxOut=" ++ show maxOut
              ++ " — delta readback truncated; frame falls back to full re-emit"
      hFlush stdout
    let readSet ptr nTrue = do
          let nRead = fromIntegral (min nTrue maxOut)
          xs <- mapM (\i -> fromIntegral <$> peekElemOff ptr i) [0 .. nRead - 1]
          pure (IntSet.fromList xs)
    entered  <- readSet entPtr nEnt
    departed <- readSet depPtr nDep
    pure (visFP, entered, departed, capHit)

-- | GAP-3 swap gate: advance the engine-owned prev-frame set
-- (g_lastVisible := g_thisVis) IFF @commit@ is True. Pass the FULLY-EVALUATED
-- Haskell composite @retained2Cv2On && (retained2Cv2 || sgRebuilding)@ — the
-- IDENTICAL predicate the Haskell lastVisibleLIDsRef advance uses
-- (OpenGirl.hs:7478). The engine cannot re-derive it. One prev-frame owner.
{-# INLINE sceneCullCommitLastVisible #-}
sceneCullCommitLastVisible :: Bool -> IO ()
sceneCullCommitLastVisible commit =
  c_scene_cull_commit_lastvisible (if commit then 1 else 0)

-- | Drop the engine-owned prev-frame set (mirrors @writeIORef lastVisibleLIDsRef
-- IntSet.empty@ on TP / scene reset, OpenGirl.hs:5115).
{-# INLINE sceneCullResetLastVisible #-}
sceneCullResetLastVisible :: IO ()
sceneCullResetLastVisible = c_scene_cull_reset_lastvisible

-- | SLICE 3 post-TP probe (BLOCKER-2 hardening): the current size of the
-- engine-owned prev-frame set (g_lastVisible). An UN-GATED Haskell probe reads
-- this on the first few frames after a TP reset to prove the reset emptied
-- g_lastVisible (closes the stale-old-region-lids window the reset addresses).
{-# INLINE sceneCullGetLastVisibleCount #-}
sceneCullGetLastVisibleCount :: IO Word32
sceneCullGetLastVisibleCount = c_scene_cull_get_lastvisible_count

foreign import ccall "scene_cull_get_lastvisible"
  c_sceneCullGetLastVisible :: Ptr Word32 -> Word32 -> IO Word32

-- | EOD oracle (OPENGIRL_EOD_LASTVIS_ORACLE=1) — read back the engine-owned
-- prev-frame set g_lastVisible AS A MEMBERSHIP IntSet (lids only, sorted C++-side
-- = canonical). Returns @(membership, capHit)@; cap = 32768 (= 'cullCapS3'). A
-- cap hit means the readback truncated → the caller treats the frame as an
-- oracle-SKIP (never a silent truncation), loud-warned [EODCAP]. Diagnostic only;
-- proves g_lastVisible == the Haskell thisVisLIDs at EPS=0. Render-thread only.
{-# INLINE sceneCullGetLastVisible #-}
sceneCullGetLastVisible :: IO (IntSet, Bool)
sceneCullGetLastVisible =
  allocaBytes (32768 * 4) $ \buf -> do
    n <- c_sceneCullGetLastVisible buf 32768
    let capHit = n > 32768
        nRead  = fromIntegral (min n 32768)
    lids <- mapM (\i -> fromIntegral <$> peekElemOff buf i) [0 .. nRead - 1]
    when capHit $ do
      putStrLn "[EODCAP] g_lastVisible readback hit 32768 cap — oracle skip"
      hFlush stdout
    pure (IntSet.fromList lids, capHit)

-- ============================================================================
-- cullSort RELOCATION INC-1 — cull + nearest-first ORDER over CALLER rows.
-- ============================================================================

-- | Hard-correct row cap for both relocation buffers. @nearbyBufPtr@ is 65536
-- (OpenGirl.hs) ⇒ @objectsRaw ≤ 65536 ⇒ nearbyAll ⊆ ⇒ res ⊆@, so a bundle can
-- never exceed this. A cap hit is still LOUD (never a silent truncation) because
-- the ghost-growth object leak has been observed at objRaw = 33417.
cullOrderMaxRows :: Int
cullOrderMaxRows = 65536

-- | @sizeof(ResolvedCull)@ — the EXISTING 28-byte struct (scene_resolve.h:88-97).
-- No new input struct ⇒ no new sizeof guard; the existing @ResolvedCull@ check in
-- 'Viewer.SceneFFI.verifySceneSizes' already covers this layout.
cullOrderRowBytes :: Int
cullOrderRowBytes = 28

-- | Write ONE @ResolvedCull@ row at @rowsBuf + i*28@ from already-evaluated
-- scalars. Deliberately NOT @poke@ through the @Storable ResolvedCull@ instance
-- (SceneFFI.hs:431-455): that builds a boxed record first, which is ~26k
-- pointless allocations per bundle on the hot pack pass.
--
-- Offsets (pack(1)) — the SAME table as SceneFFI.hs's @ResolvedCull@ Storable:
--   0:  localId  (4)   4:  parentId (4)   8:  pcode (1)   9: _pad (3)
--  12:  wc[3]   (12)  24:  wr       (4)   => 28
-- The 3 pad bytes are zeroed: the engine never reads them, but leaving stale
-- bytes in a reused buffer makes a hex dump lie during bring-up.
{-# INLINE pokeResolvedCullRow #-}
pokeResolvedCullRow
  :: Ptr Word8   -- ^ rows buffer base
  -> Int         -- ^ row index i
  -> Word32      -- ^ localId
  -> Word32      -- ^ parentId
  -> Word8       -- ^ pcode
  -> Float -> Float -> Float   -- ^ wc x/y/z
  -> Float                     -- ^ wr
  -> IO ()
pokeResolvedCullRow rowsBuf !i !lid !pid !pc !wx !wy !wz !wr = do
  let !o = i * 28
  pokeByteOff rowsBuf (o + 0)  lid
  pokeByteOff rowsBuf (o + 4)  pid
  pokeByteOff rowsBuf (o + 8)  pc
  pokeByteOff rowsBuf (o + 9)  (0 :: Word8)
  pokeByteOff rowsBuf (o + 10) (0 :: Word8)
  pokeByteOff rowsBuf (o + 11) (0 :: Word8)
  pokeByteOff rowsBuf (o + 12) wx
  pokeByteOff rowsBuf (o + 16) wy
  pokeByteOff rowsBuf (o + 20) wz
  pokeByteOff rowsBuf (o + 24) wr

-- FFI SAFETY: 'unsafe' (the ccall default), matching 'c_scene_cull_and_diff' and
-- 'c_scene_resolve_transforms' — both of which already block their capability for
-- far longer than the ~1ms this call costs. The escape hatch, if a GC-sync stall
-- ever shows against -xn's already-39ms sync max, is 'safe' at ~100ns + a bound-
-- thread hop. Recorded here so nobody re-litigates it.
foreign import ccall "scene_cull_order_rows"
  c_scene_cull_order_rows
    :: Ptr Word8   -- rows (n * 28 bytes, ResolvedCull)
    -> Word32      -- n
    -> Ptr Float   -- frustumPlanes (24)
    -> Ptr Float   -- camPos (3)
    -> Word32      -- myAvLid
    -> Ptr Word32  -- orderOut (>= maxOut)
    -> Word32      -- maxOut
    -> IO Word32   -- TRUE nVis (> maxOut => cap hit, orderOut UNWRITTEN)

-- | FROZEN ABI token (== 1). Checked at boot by 'Viewer.SceneFFI.verifySceneSizes'
-- so a SKEWED DLL fails LOUD at boot rather than silently mid-frame.
foreign import ccall "scene_cull_order_abi"
  c_scene_cull_order_abi :: IO Word32

-- | Run the engine cull + nearest-first ordering over a CALLER-owned
-- @ResolvedCull@ row buffer the caller has already packed. The 24 plane floats
-- come from 'extractFrustumPlanes' — derived ONCE in Haskell and shipped down, so
-- both sides consume IDENTICAL planes and a margin-straddling object cannot fail
-- the byte-identity oracle.
--
-- Returns @(nVis, capHit)@ where @nVis@ is the TRUE visible count. @capHit@ =
-- @nVis > maxOut@: the engine left @orderOut@ UNWRITTEN and the caller must
-- DISCARD the frame's result and fall back — never a silent truncation
-- ('sceneCullOrderedVisible' capHit pattern). Worker-thread safe: the export is
-- caller-buffer-only and touches no engine file static.
{-# INLINE cullOrderRows #-}
cullOrderRows
  :: Ptr Word8    -- ^ packed rows buffer (worker-owned, persistent)
  -> Int          -- ^ nRes (rows packed)
  -> [Float]      -- ^ 24 frustum-plane floats (from 'extractFrustumPlanes')
  -> Vec3         -- ^ engine-space camera position
  -> Word32       -- ^ myAvLid (0 => no always-visible)
  -> Ptr Word32   -- ^ order out buffer (worker-owned, persistent)
  -> Int          -- ^ maxOut (elements)
  -> IO (Int, Bool)
cullOrderRows rowsBuf !nRes planes (cx, cy, cz) !myAvLid orderBuf !maxOut =
  allocaBytes (24 * 4) $ \planePtr ->
  allocaBytes (3 * 4)  $ \camPtr -> do
    mapM_ (\(i, v) -> pokeElemOff planePtr i v) (zip [0..] (take 24 planes))
    pokeElemOff camPtr 0 cx
    pokeElemOff camPtr 1 cy
    pokeElemOff camPtr 2 cz
    !nVis <- c_scene_cull_order_rows rowsBuf (fromIntegral nRes)
               planePtr camPtr myAvLid orderBuf (fromIntegral maxOut)
    let !n      = fromIntegral nVis :: Int
        !capHit = n > maxOut
    when capHit $ do
      -- ASCII ONLY (INC-2): this line fires exactly on the frame the relocation arm
      -- bails, and the caller's contract is "fall back to the proven Haskell path".
      -- A non-ASCII byte on a cp1252 stdout throws, and the throw would propagate out
      -- of buildBundle into the :809 try -- costing the WHOLE bundle instead of the
      -- cull+sort. The diagnostic must not be able to escalate the failure it reports.
      putStrLn $ "[CULLRELOC] WARN nVis=" ++ show n ++ " > maxOut=" ++ show maxOut
              ++ " -- order readback NOT written; frame discarded (no truncation)"
      hFlush stdout
    pure (n, capHit)

-- ============================================================================
-- cullSort RELOCATION INC-5 — ENGINE-RESIDENT ROWS on a worker-owned CullState.
-- ============================================================================
--
-- INC-1..3 packed the rows into a HASKELL-owned 'mallocBytes' buffer
-- ('rwCullRowsBuf') and passed that pointer down. INC-5 asks the engine for a
-- pointer to ITS OWN 'ResolvedCull' storage and packs directly there, so the
-- array the cull reads is engine-resident and persists across frames. Same
-- bytes, same 28-byte row, same offsets — the only difference is WHO owns the
-- memory, which is what unblocks binding the endgame consumer
-- (@scene_resolve_get_ordered_visible_ex@) with no further plumbing.
--
-- The full update contract, the residency invariant, the resync triggers and the
-- DLL-skew degradation ladder live in ONE place: @engine/scene_resolve.h@, the
-- INC-5 block. Do not re-state them here and let the two drift.

foreign import ccall "scene_cull_state_create"
  c_scene_cull_state_create :: IO (Ptr ())

foreign import ccall "scene_cull_state_destroy"
  c_scene_cull_state_destroy :: Ptr () -> IO ()

foreign import ccall "scene_cull_state_rows"
  c_scene_cull_state_rows
    :: Ptr ()      -- state
    -> Word32      -- minRows
    -> IO (Ptr Word8)   -- resident ResolvedCull base, or NULL => BAIL

foreign import ccall "scene_cull_state_resident"
  c_scene_cull_state_resident :: Ptr () -> IO Word32

foreign import ccall "scene_cull_order_state"
  c_scene_cull_order_state
    :: Ptr ()      -- state
    -> Word32      -- n (rows resident and written)
    -> Ptr Float   -- frustumPlanes (24)
    -> Ptr Float   -- camPos (3)
    -> Word32      -- myAvLid
    -> Ptr Word32  -- orderOut (>= maxOut)
    -> Ptr Word32  -- orderLidOut (>= 2*maxOut) or NULL
    -> Ptr Word32  -- lidAscOut (1 elem) or NULL
    -> Word32      -- maxOut
    -> IO Word32   -- TRUE nVis (> maxOut => cap hit, NOTHING written)

-- | FROZEN ABI token (== 1) for the INC-5 state contract. Its OWN token, checked
-- at boot by 'Viewer.SceneFFI.verifySceneSizes' alongside 'scene_cull_order_abi'
-- so a skewed DLL DISARMS the relocation arm at boot rather than bailing every
-- frame at runtime.
foreign import ccall "scene_cull_state_abi"
  c_scene_cull_state_abi :: IO Word32

-- | Create the worker's own 'CullState'. Called ONCE at worker spawn; the handle
-- outlives the session (the worker is a per-session singleton), so there is no
-- lifetime question and nothing to free on a hot path.
{-# INLINE cullStateCreate #-}
cullStateCreate :: IO (Ptr ())
cullStateCreate = c_scene_cull_state_create

-- | Destroy a 'CullState'. Present for completeness + symmetry; the shipped
-- worker never calls it (freeing a buffer the worker could still be inside is
-- the palette use-after-free shape, and the worker is per-session anyway).
{-# INLINE cullStateDestroy #-}
cullStateDestroy :: Ptr () -> IO ()
cullStateDestroy = c_scene_cull_state_destroy

-- | Pointer to the state's OWN resident row storage, grown to at least @nRows@.
-- 'nullPtr' means BAIL for this frame (null state, or over the engine's hard
-- 65536 cap) — never "skip", never "write anyway".
{-# INLINE cullStateRows #-}
cullStateRows :: Ptr () -> Int -> IO (Ptr Word8)
cullStateRows st !nRows = c_scene_cull_state_rows st (fromIntegral nRows)

-- | Rows the state currently has room for (drives @residentN=@).
{-# INLINE cullStateResident #-}
cullStateResident :: Ptr () -> IO Int
cullStateResident st = fromIntegral <$> c_scene_cull_state_resident st

-- | Cull + order over the state's RESIDENT rows. Returns
-- @(nVis, capHit, lidAscOk)@:
--
--   * @nVis@     — the TRUE visible count.
--   * @capHit@   — @nVis > maxOut@: NOTHING was written to either out buffer, so
--     the caller DISCARDS the frame and falls back (never a silent truncation).
--     This ALSO catches the engine's BAIL SENTINEL (@0xFFFFFFFF@, returned on a
--     null state or an @n@ beyond the resident size): the sentinel exceeds any
--     @maxOut@ by construction, so a bail needs no separate branch. It is a
--     sentinel and not @0@ precisely so it cannot be confused with a
--     legitimately empty frustum — a @0@ return would have shipped an empty
--     @visible@ as a correct frame.
--   * @lidAscOk@ — the emitted @(lid, rowIndex)@ pairs are STRICTLY ascending by
--     lid, i.e. the distinct-ascending precondition 'IntMap.fromDistinctAscList'
--     needs actually holds this frame. False => the caller builds its index the
--     ordinary way. This is a CHECKED precondition, not an assumption: SL
--     localIds recycle after KillObject.
--
-- Pass 'nullPtr' for @orderLidBuf@ to skip the lid-ascending sort entirely.
{-# INLINE cullOrderState #-}
cullOrderState
  :: Ptr ()       -- ^ worker's CullState handle
  -> Int          -- ^ nRes (rows written this frame)
  -> [Float]      -- ^ 24 frustum-plane floats (from 'extractFrustumPlanes')
  -> Vec3         -- ^ engine-space camera position
  -> Word32       -- ^ myAvLid (0 => no always-visible)
  -> Ptr Word32   -- ^ order out (worker-owned, >= maxOut)
  -> Ptr Word32   -- ^ (lid,idx) out (worker-owned, >= 2*maxOut) or 'nullPtr'
  -> Int          -- ^ maxOut (elements)
  -> IO (Int, Bool, Bool)
cullOrderState st !nRes planes (cx, cy, cz) !myAvLid orderBuf orderLidBuf !maxOut =
  allocaBytes (24 * 4) $ \planePtr ->
  allocaBytes (3 * 4)  $ \camPtr ->
  alloca               $ \ascPtr -> do
    mapM_ (\(i, v) -> pokeElemOff planePtr i v) (zip [0..] (take 24 planes))
    pokeElemOff camPtr 0 cx
    pokeElemOff camPtr 1 cy
    pokeElemOff camPtr 2 cz
    poke ascPtr (0 :: Word32)
    !nVis <- c_scene_cull_order_state st (fromIntegral nRes)
               planePtr camPtr myAvLid orderBuf orderLidBuf ascPtr
               (fromIntegral maxOut)
    !asc <- peek ascPtr
    let !n      = fromIntegral nVis :: Int
        !capHit = n > maxOut
    when capHit $ do
      -- ASCII ONLY, same reason as 'cullOrderRows': this fires on the frame the
      -- arm bails, and a cp1252 encoding throw here would propagate out of
      -- buildBundle and cost the WHOLE bundle instead of just the cull+sort.
      putStrLn $ "[CULLRELOC] WARN state nVis=" ++ show n ++ " > maxOut=" ++ show maxOut
              ++ " -- order readback NOT written; frame discarded (no truncation)"
      hFlush stdout
    pure (n, capHit, asc == 1 && not capHit)
