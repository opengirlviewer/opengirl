{-# LANGUAGE BangPatterns #-}
-- | Viewer.SlimSpine — the SlimObj spine store (off-heap arc S1, Unit 0).
--
-- A strict @IntMap SlimObj@ sibling of the per-frame objectsRaw map, maintained
-- coherently BY CONSTRUCTION: OpenGirl.hs builds it in the SAME four objectsRaw
-- build paths (terse patch / small delta / large delta / overflow full-scan),
-- from the SAME nearbyBufPtr slots, with the SAME membership decisions — each
-- path computes ONE membership Bool and applies it to BOTH inserts, so the two
-- keysets cannot diverge by predicate drift. Spine-only worker stages (S1 units
-- 1-5) read field DECISIONS from this store instead of forcing boxed
-- SceneObject records; the carried SceneObject references in bundle tuples are
-- unchanged this increment (the tuple-shape change is S2/S6).
--
-- The projection is marshal-free: 'peekSlimFromCso' peeks ONLY the spine fields
-- at their CSceneObject byte offsets (offset table at the Storable instance,
-- SceneFFI.hs) — it does NOT materialize CSceneObject or SceneObject. The three
-- 16-byte UUIDs (fullId/meshID/sculptID) are the only pinned allocations per
-- entry. NOTE the offsets here are CSceneObject's, NOT SlimObj's own pack(1)
-- layout: CSceneObject carries material\@21/clickAction\@22/vel\@72 which SlimObj
-- drops, so state reads \@23 (not 21), parentId \@24 (not 22), angVel \@84 (not
-- 66/72). Getting one of these wrong = garbage field = [SLIM-SPINE-ORACLE] /
-- stage-oracle drift, never silence.
--
-- Coherence gate: [SLIMSPINE-KEYS] (default-ON, mod-240 in OpenGirl.hs) asserts
-- the store's keyset equals objectsRaw's keyset exactly, via
-- 'slimSpineKeysAudit'. OPENGIRL_SLIMSPINE_NEGCTL=1 drops one entry pre-compare
-- to prove the comparator can fire (comparator-liveness, rule 9).

module Viewer.SlimSpine
  ( SlimSpine
    -- * Marshal-free spine projection
  , peekSlimFromCso
  , peekSlimAt
    -- * Flags
  , slimConsumersEnabled
  , slimObjectsEnabled
  , slimSpineNegCtlEnabled
    -- * [SLIMSPINE-KEYS] membership oracle
  , slimSpineKeysAudit
  , slimSpineSizeTripwire
  ) where

import Control.Monad (when)
import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IntMap
import Data.IntMap.Strict (IntMap)
import qualified Data.IntSet as IntSet
import Data.Word (Word32, Word8)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (peek, peekByteOff)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

import Viewer.SceneFFI (CSceneObject, CVolumeParams, SlimObj(..), cSceneObjectSize)

-- | The spine store: localId -> SlimObj, keyset-identical to objectsRaw.
type SlimSpine = IntMap SlimObj

-- | Master gate for the S1 slim-consumer arc (store build + stage reads).
-- Opt-OUT per CLAUDE.md: absent/1 = ON, @OPENGIRL_SLIM_CONSUMERS=0@ disables
-- (the A/B lever for the leg-3 validation). When off, the store is left empty
-- and every stage reads the boxed path exactly as before S1.
{-# NOINLINE slimConsumersEnabled #-}
slimConsumersEnabled :: Bool
slimConsumersEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_SLIM_CONSUMERS"
  let e = case v of { Just "0" -> False; Just "false" -> False; _ -> True }
  when (not e) $ putStrLn "[SLIM-CONSUMERS] DISABLED via OPENGIRL_SLIM_CONSUMERS=0 — boxed path (A/B baseline)"
  pure e

-- | S6 master gate (off-heap arc THE PAYOFF): when ON, the objectsRaw build
-- marshals NON-AVATAR objects SLIM (via 'peekSceneObjectSlim' — scalars + the 4
-- identity UUIDs, the 4 FAT fields left empty), eliminating ~92 of the ~97 pinned
-- ByteStrings/object of the cold-load full-scan storm that arms the RTS crash
-- (_STEP1_REMARSHAL_KILL_SPEC). Avatar ROOTS (soPCode == llPcodeAvatar) stay FULL
-- so 'readyTexSig' / 'resolveBakedTexFromAvatar' / readiness keep working
-- unchanged; slim non-avatar prims get their per-face material/tex via the S5
-- hydrate peek in getMaterialForFace''. **DEFAULT-ON** (opt-OUT per CLAUDE.md
-- features-default-on): the crash-fix SHIPPED — eyes-gate PASSED 2026-07-17 (yeuph:
-- "no new bugs, most performant build ever"; a test avatar's long-broken eyelashes rendered
-- better than ever via the fresh faceData read), de-arm PROVEN (slim 5/5 soaks flat
-- vs both boxed builds incl Saturday crashing naturally), marshal double-verified
-- (OA1 + OA2 adversarial). @OPENGIRL_SLIM_OBJECTS=0@ disables (A/B / rollback).
{-# NOINLINE slimObjectsEnabled #-}
slimObjectsEnabled :: Bool
slimObjectsEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_SLIM_OBJECTS"
  let e = case v of { Just "0" -> False; Just "false" -> False; _ -> True }
  when (not e) $ putStrLn "[SLIM-OBJECTS] DISABLED via OPENGIRL_SLIM_OBJECTS=0 — boxed full marshal (A/B baseline; crash returns)"
  pure e

-- | NEGCTL for [SLIMSPINE-KEYS] (gate-leg only): drop one slim entry before the
-- keyset compare — the oracle MUST then report driftN>=1, proving the
-- comparator is live. Default OFF.
{-# NOINLINE slimSpineNegCtlEnabled #-}
slimSpineNegCtlEnabled :: Bool
slimSpineNegCtlEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_SLIMSPINE_NEGCTL"
  let e = v == Just "1" || v == Just "true"
  when e $ putStrLn "[SLIMSPINE-KEYS] NEGCTL armed (OPENGIRL_SLIMSPINE_NEGCTL=1) — dropping one entry pre-compare"
  pure e

-- | Peek ONLY the SlimObj spine fields from a CSceneObject slot, at the
-- CSceneObject packed byte offsets. No CSceneObject/SceneObject
-- materialization; 3 UUID ByteStrings are the only per-entry allocations.
{-# INLINE peekSlimFromCso #-}
peekSlimFromCso :: Ptr CSceneObject -> IO SlimObj
peekSlimFromCso ptr = do
  lid  <- peekByteOff ptr 0    :: IO Word32
  fid  <- BS.packCStringLen (castPtr (plusPtr ptr 4), 16)
  pc   <- peekByteOff ptr 20   :: IO Word8
  st   <- peekByteOff ptr 23   :: IO Word8    -- CSO state@23 (21 is material)
  pid  <- peekByteOff ptr 24   :: IO Word32   -- CSO parentId@24
  px   <- peekByteOff ptr 32   :: IO Float
  py   <- peekByteOff ptr 36   :: IO Float
  pz   <- peekByteOff ptr 40   :: IO Float
  rx   <- peekByteOff ptr 44   :: IO Float
  ry   <- peekByteOff ptr 48   :: IO Float
  rz   <- peekByteOff ptr 52   :: IO Float
  rw   <- peekByteOff ptr 56   :: IO Float
  sx   <- peekByteOff ptr 60   :: IO Float
  sy   <- peekByteOff ptr 64   :: IO Float
  sz   <- peekByteOff ptr 68   :: IO Float
  avx  <- peekByteOff ptr 84   :: IO Float    -- CSO angVel@84 (72 is vel)
  avy  <- peekByteOff ptr 88   :: IO Float
  avz  <- peekByteOff ptr 92   :: IO Float
  vol  <- peek (castPtr (plusPtr ptr 96) :: Ptr CVolumeParams)
  fc   <- peekByteOff ptr 119  :: IO Word8
  tic  <- peekByteOff ptr 120  :: IO Word8
  hmid <- peekByteOff ptr 2025 :: IO Word8
  mid  <- BS.packCStringLen (castPtr (plusPtr ptr 2026), 16)
  isc  <- peekByteOff ptr 2042 :: IO Word8
  hsid <- peekByteOff ptr 2043 :: IO Word8
  sid  <- BS.packCStringLen (castPtr (plusPtr ptr 2044), 16)
  scty <- peekByteOff ptr 2060 :: IO Word8
  return $! SlimObj lid fid pc st pid
    px py pz rx ry rz rw sx sy sz avx avy avz
    vol fc tic hmid mid isc hsid sid scty

-- | Indexed variant over a CSceneObject slot buffer (the 'peekLocalID' shape):
-- slot stride is 'cSceneObjectSize'.
{-# INLINE peekSlimAt #-}
peekSlimAt :: Ptr CSceneObject -> Int -> IO SlimObj
peekSlimAt bufPtr i = peekSlimFromCso (bufPtr `plusPtr` (i * cSceneObjectSize))

-- | [SLIMSPINE-KEYS]: assert the slim store's keyset == objectsRaw's keyset
-- exactly. @rawKeys@ must be objectsRaw's keys ASCENDING (Map.keys). driftN =
-- |symmetric difference|; on mismatch prints the first 5 divergent lids. Under
-- NEGCTL one slim entry is dropped pre-compare (compare-side only — the store
-- itself is untouched), so a live comparator MUST report driftN>=1.
{-# INLINE slimSpineKeysAudit #-}
slimSpineKeysAudit :: Int -> [Word32] -> SlimSpine -> IO ()
slimSpineKeysAudit frameN rawKeys slim = do
  let slimCmp = if slimSpineNegCtlEnabled && not (IntMap.null slim)
                  then IntMap.deleteMin slim
                  else slim
      rawSet   = IntSet.fromDistinctAscList (map fromIntegral rawKeys)
      slimSet  = IntMap.keysSet slimCmp
      onlyRaw  = IntSet.difference rawSet slimSet
      onlySlim = IntSet.difference slimSet rawSet
      driftN   = IntSet.size onlyRaw + IntSet.size onlySlim
      first5   = take 5 (IntSet.toList onlyRaw ++ IntSet.toList onlySlim)
  putStrLn $ "[SLIMSPINE-KEYS] frame=" ++ show frameN
           ++ " raw=" ++ show (IntSet.size rawSet)
           ++ " slim=" ++ show (IntMap.size slimCmp)
           ++ " driftN=" ++ show driftN
           ++ " missRaw=" ++ show (IntSet.size onlyRaw)
           ++ " missSlim=" ++ show (IntSet.size onlySlim)
           ++ (if driftN == 0 then " OK" else " MISMATCH first5=" ++ show first5)
           ++ (if slimSpineNegCtlEnabled then " [NEGCTL]" else "")

-- | Merge-review edit (2026-07-17): fast-cadence size tripwire between full
-- audits. The element-level fallback sites (objAng/palPre/spinner/cullSort slim
-- misses) are total-but-uncounted inside PURE folds — instrumenting them would
-- perturb GHC-sensitive fold shapes, so divergence visibility between mod-240
-- audits comes from this O(1) size compare instead (any store/keyset divergence
-- shows as a size delta unless perfectly compensating — the full audit catches
-- that case). Element-level counting lands with the S6 successor oracles when
-- the fold shapes change anyway.
{-# INLINE slimSpineSizeTripwire #-}
slimSpineSizeTripwire :: Int -> Int -> SlimSpine -> IO ()
slimSpineSizeTripwire frameN rawSize slim =
  when (slimConsumersEnabled && IntMap.size slim /= rawSize) $
    putStrLn $ "[SLIMSPINE-SIZE] frame=" ++ show frameN
             ++ " raw=" ++ show rawSize
             ++ " slim=" ++ show (IntMap.size slim)
             ++ " DIVERGED (element fallbacks active until next full audit)"
