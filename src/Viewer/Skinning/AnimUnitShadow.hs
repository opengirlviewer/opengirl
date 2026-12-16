{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | S1d SHADOW harness support: feed marshalling, self-heal register, and the
-- BIT-EXACT pose compare for the engine-side anim pose-eval shadow
-- (engine anim_solve.cpp @Renderer_AnimEvalShadow@).
--
-- The shadow is a DIAGNOSTIC (design #5, HELD): default-OFF opt-in
-- @OPENGIRL_ANIMUNIT_SHADOW=1@. It re-runs @resolveJointPoses@ ENGINE-SIDE from
-- the S1c registry blobs and asserts the output is field-wise EXACT-0 (design #6)
-- against the still-live Haskell eval. It NEVER writes viewer state — the poses
-- the viewer renders remain the Haskell ones unconditionally. The eventual ship is
-- the fused S1e flip, not this. (A compare-only diagnostic harness is the one thing
-- allowed to default-off under the CLAUDE.md features-ship-default-ON rule.)
--
-- FEED ENTRY LAYOUT (32 bytes, native little-endian, matching the engine
-- @struct AnimPlaybackFeed@):
--   off 0  : animUuidHi  Word64
--   off 8  : animUuidLo  Word64
--   off 16 : localTime   Float   (apLocalTime -> eval t)
--   off 20 : globalTime  Float   (apGlobalTime -> easeWeight gt)
--   off 24 : stopping    Word32  (apStopping, 0/1)
--   off 28 : stopTime    Float   (apStopTime)
--
-- POSE SLOT LAYOUT (8 floats/joint, engine poseOut[159*8]):
--   [0..3] qw qx qy qz  (rotation quaternion, bit-for-bit)
--   [4..6] px py pz     (position; 0 when hasPos=0)
--   [7]    packed uint32 bits reinterpreted as float; bit0 = hasPos
--
-- HARD MODULE RULE: {-# INLINE #-} on every exported PURE function (GHC binary-
-- layout sensitivity breaks TP without it — same rule as Viewer.Skinning.AnimBlob).
-- The flag (unsafePerformIO/NOINLINE) and the IO harness are exempt.
module Viewer.Skinning.AnimUnitShadow
  ( animUnitShadowEnabled
  , animUnitShadowMaxPerFrame
  , animUnitShadowStride
  , animUnitEnabled
  , animUnitOracleEnabled
  , palSolveMtEnabled
  , palSolveMtOracleEnabled
  , palSolve2Enabled
  , palSolve2OracleEnabled
  , palSolve2NegctlEnabled
  , feedEntryBytes
  , poseFloatsPerJoint
  , animUnitFeedStructBytes
  , AnimFeedItem(..)
  , AnimUnitFeed(..)
  , ShadowMismatch(..)
  , ShadowOutcome(..)
  , AnimUnitOutcome(..)
  , buildAnimFeed
  , animFeedUuidCacheEnabled
  , animFeedNote
  , drainAnimFeedStats
  , pokeAnimFeed
  , compareShadowPoses
  , runShadowCompare
  , runAnimUnitFused
  , runAnimUnitSolveOracleInto
  , runAnimUnitRecoveryInto
  , runAnimUnitBatch
  , forcePalSolve2Feeds
  , palSolve2FeedByteDrift
  , takePalSolveAmdahl
  , takePalSkinBatchMs
  , selfHealMissed
  ) where

import Control.Monad (forM_, when, unless)
import Data.IORef (IORef, newIORef, readIORef, modifyIORef', atomicModifyIORef')
import System.IO (hFlush, stdout)
import Data.Bits (testBit)
import Data.Int (Int32)
import Data.List (foldl')
import Data.Word (Word8, Word32, Word64)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Vector (Vector)
import qualified Data.Vector as V
import Foreign
  ( Ptr, plusPtr, castPtr, nullPtr, advancePtr, alloca, allocaBytes, allocaArray
  , peek, peekArray, pokeArray, peekByteOff, pokeByteOff, withArray )
import GHC.Float (castFloatToWord32)
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)
import Linear (Quaternion(..), V3(..))

import Renderer.FFI
  ( rendererAnimEvalShadow, rendererAnimRegister
  , rendererAnimUnitRun, rendererAnimUnitSolveOracle
  , rendererAnimUnitRunBatch, rendererPalSolveAmdahlTake )
import Viewer.AnimationState (AvatarAnimState(..), AnimPlayback(..), JointPose(..))
import Viewer.AnimDecode (AnimAsset)
import Viewer.Skinning.AnimBlob (uuidToWord64Pair, serializeAnimAsset)
import qualified Viewer.Skinning.PalettePush as PP
import Viewer.Skeleton (skeletonBoneCount)
import LLCommon.UUID (uuidFromString, nullUUID)

-- | Opt-in shadow harness (@OPENGIRL_ANIMUNIT_SHADOW=1@, default-OFF).
{-# NOINLINE animUnitShadowEnabled #-}
animUnitShadowEnabled :: Bool
animUnitShadowEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_ANIMUNIT_SHADOW"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | Ship flag (design #11): the FUSED S1e engine eval+solve for fed avatars.
-- DEFAULT-ON opt-out (@OPENGIRL_ANIMUNIT=0@ => full legacy Haskell palette path).
-- Per FEATURES-SHIP-DEFAULT-ON — the oracle leg gates the git PUSH, not the code.
{-# NOINLINE animUnitEnabled #-}
animUnitEnabled :: Bool
animUnitEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_ANIMUNIT"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | Opt-in solve oracle (@OPENGIRL_ANIMUNIT_ORACLE=1@, default-OFF diagnostic): on a
-- 1-in-240 cadence for up to 4 fed avatars, re-run the full legacy Haskell path and
-- bit-compare all 159*16 worldMats floats against the engine solve (via the explicit-
-- distortions oracle FFI). Ship gate = driftN=0 over a soak. A diagnostic harness, so
-- default-off is allowed under the features-ship-default-ON rule.
{-# NOINLINE animUnitOracleEnabled #-}
animUnitOracleEnabled :: Bool
animUnitOracleEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_ANIMUNIT_ORACLE"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | PALSOLVE-MT ship flag (2026-07-11 threading arc, _THREADING_ARC_DESIGN_2026-07-11):
-- batch the per-avatar fused eval+solve+select CPU math into ONE engine call that runs
-- the proven PASS-A/B/C @job_parallel_for@ island, replacing the serial one-avatar-at-a-
-- time Phase-C @runAnimUnitFused@ loop. DEFAULT-ON opt-out (@OPENGIRL_PALSOLVE_MT=0@ =>
-- the exact per-avatar serial loop, byte-identical to pre-arc). Mirrors 'animUnitEnabled'
-- at :89 — per FEATURES-SHIP-DEFAULT-ON the oracle/Amdahl legs gate the PUSH, not the code.
{-# NOINLINE palSolveMtEnabled #-}
palSolveMtEnabled :: Bool
palSolveMtEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PALSOLVE_MT"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | PALSOLVE-MT diagnostic (@OPENGIRL_PALSOLVE_MT_ORACLE=1@, default-OFF): gates the
-- Haskell-side @[PALSOLVE-MT-SUBST]@ flag count-parity line (batched/substTrue/miss,
-- one bounded line every 240 frames) so an A/B flag toggle can confirm the batch
-- reproduces the serial arm's 'substantial' distribution into @frameAnimCacheRef@ (the
-- engine-side serial-vs-threaded worldMats oracle uses the same env). A diagnostic, so
-- default-OFF is allowed under the features-ship-default-ON rule.
{-# NOINLINE palSolveMtOracleEnabled #-}
palSolveMtOracleEnabled :: Bool
palSolveMtOracleEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PALSOLVE_MT_ORACLE"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | PALSOLVE2 ship flag (2026-07-11 threading arc, INCREMENT 2): the batch engine
-- reads every fed avatar's distortions/overrides from the S1b SLOT, never from the
-- 'AnimUnitFeed' struct (anim_solve.cpp:1804-1807; the serial-replay 'Renderer_AnimUnitRun'
-- takes no dist/ov args at all), so the per-avatar 954-float 'distortionsToFloats'
-- marshal + poke was pure DEAD render-thread work. INCREMENT 2 ELIDES it (feeds carry
-- @[]@ dist/ov) and assembles ALL avatars' feed arrays in ONE NF-forced pre-pass
-- ('forcePalSolve2Feeds') before the single batch call. DEFAULT-ON opt-out
-- (@OPENGIRL_PALSOLVE2=0@ => the exact v1 full marshal, byte-identical to increment 1).
-- Mirrors 'palSolveMtEnabled' — per FEATURES-SHIP-DEFAULT-ON the oracle/Amdahl legs gate
-- the PUSH, not the code.
{-# NOINLINE palSolve2Enabled #-}
palSolve2Enabled :: Bool
palSolve2Enabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PALSOLVE2"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | PALSOLVE2 diagnostic (@OPENGIRL_PALSOLVE2_ORACLE=1@, default-OFF): gates the
-- Haskell-side @[PALSOLVE2]@ marshal byte-parity line — on a sampled cadence it pokes
-- the pre-pass feed AND an independently re-marshalled reference ('buildAnimFeed') and
-- byte-compares the engine-consumed @AnimPlaybackFeed@ bytes (driftBytes=0 => the
-- pre-pass reproduces the engine input exactly; only the ignored dist/ov were dropped).
-- A diagnostic, so default-OFF is allowed under the features-ship-default-ON rule.
{-# NOINLINE palSolve2OracleEnabled #-}
palSolve2OracleEnabled :: Bool
palSolve2OracleEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PALSOLVE2_ORACLE"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | PALSOLVE2 negative control (@OPENGIRL_PALSOLVE2_NEGCTL=1@, default-OFF, throwaway):
-- 'palSolve2FeedByteDrift' flips ONE byte of the pre-pass feed before the compare so the
-- oracle MUST fire (driftBytes>0). Proves a green @[PALSOLVE2]@ line is a LIVE oracle, not
-- a dead one. Perturbs only the oracle SCRATCH (never the buffer handed to the batch), so
-- it never touches a rendered palette. Delete-when-done class.
{-# NOINLINE palSolve2NegctlEnabled #-}
palSolve2NegctlEnabled :: Bool
palSolve2NegctlEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PALSOLVE2_NEGCTL"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | Perf guard (design #4): cap shadow compares to this many recomputed avatars
-- per frame (round-robin), so a shadow leg never doubles the eval cost at a heavy
-- crowd.
animUnitShadowMaxPerFrame :: Int
animUnitShadowMaxPerFrame = 8
{-# INLINE animUnitShadowMaxPerFrame #-}

-- | Round-robin rotation period: an avatar is eligible 1 frame in this many,
-- rotating by frameCount, so all avatars are covered over N frames while the
-- per-frame count stays bounded by 'animUnitShadowMaxPerFrame'.
animUnitShadowStride :: Int
animUnitShadowStride = 8
{-# INLINE animUnitShadowStride #-}

-- | Bytes per marshalled feed entry (matches the engine @struct AnimPlaybackFeed@).
feedEntryBytes :: Int
feedEntryBytes = 32
{-# INLINE feedEntryBytes #-}

-- | Floats per joint in the engine poseOut buffer (== reserved poseScratch stride).
poseFloatsPerJoint :: Int
poseFloatsPerJoint = 8
{-# INLINE poseFloatsPerJoint #-}

-- | @sizeof(AnimUnitFeed)@ in bytes — the natural x64 alignment of the frozen contract
-- field order (see 'AnimUnitFeed' + @aufOff_*@). The engine (T1/T2) MUST declare the C
-- struct in this exact field order so the offsets agree. Documented as a coordination
-- point in the deliverable.
animUnitFeedStructBytes :: Int
animUnitFeedStructBytes = 80
{-# INLINE animUnitFeedStructBytes #-}

-- | One marshalled playing-anim feed entry + the asset for on-miss self-heal.
data AnimFeedItem = AnimFeedItem
  { fiHi       :: !Word64
  , fiLo       :: !Word64
  , fiLocal    :: !Float
  , fiGlobal   :: !Float
  , fiStopping :: !Word32
  , fiStopTime :: !Float
  , fiAsset    :: !AnimAsset   -- ^ re-registered on a registry miss (design #2)
  }

-- | Build the per-avatar feed in the CONTRACT order: @Map.toAscList@ over
-- @asPlaying@ = ascending animID-String key = EXACTLY @resolveJointPosesFast@'s
-- @Map.elems@ iteration order (the first-writer-wins tie-break order). The UUID
-- hi/lo come from parsing the map key back to an LLUUID (the key IS @uuidToString@
-- of the anim UUID; @uuidFromString@ round-trips it).
-- B2 / ANIMFEED-UUID (rung B2, 2026-08-12): the @(hi, lo)@ pair is now stored on the
-- playback at insert ('startAnimation'), so the shipped arm reads a field instead of
-- re-parsing a 36-char hex string per playing anim per fed avatar per frame
-- (~450 parses/frame at the @[P0-ENTROPY]@ census).
--
-- ⛔ @Map.toAscList (asPlaying st)@ IS UNCHANGED, and the key is still a 'String'. The
-- iteration order above is pinned as 'resolveJointPosesFast''s first-writer-wins
-- tie-break order; this rung ADDS FIELDS and touches neither the key type nor the
-- traversal. Everything except the source of @(hi, lo)@ is verbatim.
{-# INLINE buildAnimFeed #-}
buildAnimFeed :: AvatarAnimState -> [AnimFeedItem]
buildAnimFeed st =
  [ AnimFeedItem hi lo (apLocalTime pb) (apGlobalTime pb)
                 (if apStopping pb then 1 else 0) (apStopTime pb) (apAsset pb)
  | (k, pb) <- Map.toAscList (asPlaying st)
  , let (hi, lo) = if animFeedUuidCacheEnabled
                     then (apUuidHi pb, apUuidLo pb)
                     else uuidToWord64Pair (maybe nullUUID id (uuidFromString k))
  ]

-- | B2 ship flag. DEFAULT-ON opt-out: @OPENGIRL_ANIMFEED_UUIDCACHE=0@ restores the
-- per-frame parse byte-identically.
{-# NOINLINE animFeedUuidCacheEnabled #-}
animFeedUuidCacheEnabled :: Bool
animFeedUuidCacheEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_ANIMFEED_UUIDCACHE"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | B2 instruments. Window accumulators, drained by the @[ANIMFEED]@ emit.
--   1. Σ @uuidFromString@ parses 'buildAnimFeed' performed. PRIMARY BAR: exactly 0 on
--      the shipped arm.
--   2. feed-build call counter, driving the oracle cadence.
--   3. oracle @(cmp, mism)@.
{-# NOINLINE animFeedParseRef #-}
animFeedParseRef :: IORef Int
animFeedParseRef = unsafePerformIO (newIORef 0)

{-# NOINLINE animFeedCallRef #-}
animFeedCallRef :: IORef Int
animFeedCallRef = unsafePerformIO (newIORef 0)

{-# NOINLINE animFeedMismRef #-}
animFeedMismRef :: IORef (Int, Int)
animFeedMismRef = unsafePerformIO (newIORef (0, 0))

-- | ★ @[ANIMFEED-ORACLE]@ — the CROSS-SOURCE check, plus the parse counter.
--
-- Call once per feed build, on the render thread, with the state the feed was built
-- from. Two jobs:
--
-- (1) COUNT. On the parse arm, this feed cost @length items@ parses; on the cache arm it
--     cost 0. Counted from a length the poke path forces anyway — never once per
--     element, which would tax the control arm and bias the magnitude this rung is
--     judged on (the same discipline B1 used).
--
-- (2) ORACLE, and it must be a NEW one. @[PALSOLVE2]@'s byte-parity check compares the
--     pre-pass feed against a reference feed from a fresh 'buildAnimFeed' — after this
--     change BOTH SIDES USE THE NEW DERIVATION, so it goes TAUTOLOGICAL and would print
--     clean forever. It stays armed for its own, different purpose.
--     This compares two genuinely different origins:
--       A  @(apUuidHi, apUuidLo)@ — stored at insert, in 'startAnimation'
--       B  @uuidToWord64Pair (uuidFromString k)@ — derived NOW, from the live map key
--     A stale, stuck, wrong-entry or never-populated field fails B; a broken parser
--     fails A. Cadence 1-in-97 calls (prime, coprime with every occupied phase
--     30\/64\/97…—97 is itself occupied as a FRAME period, and this is a CALL counter,
--     so the two cannot beat against each other).
animFeedNote :: AvatarAnimState -> [AnimFeedItem] -> IO ()
animFeedNote st items = do
  let n = length items
  when (not animFeedUuidCacheEnabled) $ modifyIORef' animFeedParseRef (+ n)
  c <- atomicModifyIORef' animFeedCallRef (\x -> (x + 1, x + 1))
  when (c `mod` 97 == 0) $ do
    let entries = Map.toAscList (asPlaying st)
        bad = [ k | (k, pb) <- entries
                  , let (hi, lo) = uuidToWord64Pair (maybe nullUUID id (uuidFromString k))
                  , (apUuidHi pb, apUuidLo pb) /= (hi, lo) ]
    modifyIORef' animFeedMismRef (\(cm, mm) -> (cm + length entries, mm + length bad))
    unless (null bad) $ do
      putStrLn $ "[ANIMFEED-ORACLE] MISMATCH call=" ++ show c
              ++ " entries=" ++ show (length entries)
              ++ " bad=" ++ show (length bad)
              ++ " firstKey=" ++ take 8 (head bad)
      hFlush stdout

-- | Drain the B2 window accumulators: @(parses, calls, cmp, mism)@.
drainAnimFeedStats :: IO (Int, Int, Int, Int)
drainAnimFeedStats = do
  p <- atomicModifyIORef' animFeedParseRef (\x -> (0, x))
  c <- readIORef animFeedCallRef
  (cm, mm) <- atomicModifyIORef' animFeedMismRef (\x -> ((0, 0), x))
  pure (p, c, cm, mm)

-- | Poke feed items into a caller-allocated buffer of
-- @length items * feedEntryBytes@ bytes. Native little-endian (host = engine on
-- x86), matching the engine struct field-for-field.
{-# INLINE pokeAnimFeed #-}
pokeAnimFeed :: Ptr Word8 -> [AnimFeedItem] -> IO ()
pokeAnimFeed basePtr = go 0
  where
    go :: Int -> [AnimFeedItem] -> IO ()
    go _ [] = pure ()
    go !i (it:rest) = do
      let p = basePtr `plusPtr` (i * feedEntryBytes)
      pokeByteOff p 0  (fiHi it)
      pokeByteOff p 8  (fiLo it)
      pokeByteOff p 16 (fiLocal it)
      pokeByteOff p 20 (fiGlobal it)
      pokeByteOff p 24 (fiStopping it)
      pokeByteOff p 28 (fiStopTime it)
      go (i + 1) rest

-- | First differing 32-bit field: (jointIdx, fieldName, haskellBits, engineBits).
data ShadowMismatch = ShadowMismatch
  { smJoint   :: !Int
  , smField   :: !String
  , smHaskell :: !Word32
  , smEngine  :: !Word32
  } deriving (Show)

-- | Outcome of one avatar's shadow compare.
data ShadowOutcome
  = ShadowMissed  !Int                          -- ^ missCount (self-heal already fired)
  | ShadowCompared !Int !Float !(Maybe ShadowMismatch)
    -- ^ driftN (differing 32-bit fields), maxAbsDiff (numeric fields), firstMismatch

fieldNames :: [String]
fieldNames = ["rotW","rotX","rotY","rotZ","posX","posY","posZ","hasPos"]

-- | BIT-EXACT field compare of the Haskell poses (length 159) against the engine
-- poseOut floats (159*8). driftN = count of differing 32-bit fields across all
-- joints; maxAbsDiff = max |float diff| over the 7 numeric fields (the packed flag
-- excluded from the numeric metric); firstMismatch = first differing field in
-- joint-then-field order. (0, 0.0, Nothing) = bit-identical.
{-# INLINE compareShadowPoses #-}
compareShadowPoses :: Vector JointPose -> [Float] -> (Int, Float, Maybe ShadowMismatch)
compareShadowPoses poses engFloats
  | V.length poses /= skeletonBoneCount =
      ( skeletonBoneCount * poseFloatsPerJoint, 1/0
      , Just (ShadowMismatch (-1) "poses-length"
                (fromIntegral (V.length poses)) (fromIntegral skeletonBoneCount)) )
  | length engFloats /= skeletonBoneCount * poseFloatsPerJoint =
      ( skeletonBoneCount * poseFloatsPerJoint, 1/0
      , Just (ShadowMismatch (-1) "eng-length"
                (fromIntegral (length engFloats))
                (fromIntegral (skeletonBoneCount * poseFloatsPerJoint))) )
  | otherwise = foldl' jointStep (0, 0, Nothing) [0 .. skeletonBoneCount - 1]
  where
    engV = V.fromList engFloats
    jointStep (!d, !mx, !fm) j =
      let jp = poses V.! j
          Quaternion qw (V3 qx qy qz) = jpRotation jp
          (px, py, pz, hasPosW) = case jpPosition jp of
            Just (V3 a b c) -> (a, b, c, 1 :: Word32)
            Nothing         -> (0, 0, 0, 0)
          hBits = [ castFloatToWord32 qw, castFloatToWord32 qx
                  , castFloatToWord32 qy, castFloatToWord32 qz
                  , castFloatToWord32 px, castFloatToWord32 py
                  , castFloatToWord32 pz, hasPosW ]
          hFlt  = [ qw, qx, qy, qz, px, py, pz, 0 ]
          base  = j * poseFloatsPerJoint
          eFlt  = [ engV V.! (base + k) | k <- [0 .. poseFloatsPerJoint - 1] ]
          eBits = map castFloatToWord32 eFlt
          fieldStep (!dd, !mmx, !ffm) k =
            let hb   = hBits !! k
                eb   = eBits !! k
                mism = hb /= eb
                absd = if k == 7 then 0 else abs ((hFlt !! k) - (eFlt !! k))
                ffm' = case ffm of
                         Just _  -> ffm
                         Nothing -> if mism
                                    then Just (ShadowMismatch j (fieldNames !! k) hb eb)
                                    else Nothing
            in ( if mism then dd + 1 else dd, max mmx absd, ffm' )
      in foldl' fieldStep (d, mx, fm) [0 .. poseFloatsPerJoint - 1]

-- | Run the engine SHADOW eval for one recomputed avatar and compare it BIT-FOR-
-- BIT against @poses@ (the Haskell @resolveJointPoses@ output the viewer is using).
-- On a registry miss, self-heals (re-register each missed anim from its playback
-- @apAsset@ — we are on the render thread) and returns 'ShadowMissed' so the caller
-- skips the drift compare (it compares next frame, after the re-register lands).
-- Reads only — never mutates the viewer's poses.
runShadowCompare :: Word64 -> Word64 -> AvatarAnimState -> Vector JointPose -> IO ShadowOutcome
runShadowCompare avHi avLo st poses = do
  let items = buildAnimFeed st
      nFeed = length items
  allocaBytes (max 1 (nFeed * feedEntryBytes)) $ \feedP ->
    allocaArray (skeletonBoneCount * poseFloatsPerJoint) $ \poseP ->
      allocaArray 4 $ \metaP -> do
        pokeAnimFeed (castPtr feedP) items
        _ <- rendererAnimEvalShadow avHi avLo (castPtr feedP) (fromIntegral nFeed) poseP metaP
        meta <- peekArray 4 metaP
        let missCount = fromIntegral (idx0 meta) :: Int
            missMask  = idx1 meta :: Word32
        if missCount > 0
          then do
            selfHealMissed missMask items
            pure (ShadowMissed missCount)
          else do
            engFloats <- peekArray (skeletonBoneCount * poseFloatsPerJoint) poseP
            let (d, mx, fm) = compareShadowPoses poses engFloats
            pure (ShadowCompared d mx fm)
  where
    idx0 (x:_)     = x
    idx0 _         = 0
    idx1 (_:x:_)   = x
    idx1 _         = 0

-- | Re-register each missed anim (missMask bit i, i<32) from its cached
-- 'fiAsset' — the S1d/S1e registry-miss self-heal (design #2). We are on the
-- render thread, so the register FFI is safe to call inline.
selfHealMissed :: Word32 -> [AnimFeedItem] -> IO ()
selfHealMissed mask its =
  forM_ (zip [0 ..] its) $ \(i, it) ->
    when (i < (32 :: Int) && testBit mask i) $ do
      let blob = serializeAnimAsset (fiAsset it)
      BS.useAsCStringLen blob $ \(bp, bn) ->
        () <$ rendererAnimRegister (fiHi it) (fiLo it) (castPtr bp) (fromIntegral bn)

-- | Outcome of a fused engine run.
data AnimUnitOutcome
  = AUMiss !Int !Word32   -- ^ missCount, missMask (self-heal already fired)
  | AURan  !Bool          -- ^ substantial (any winning weight > 0.01)

-- | Run the FUSED engine eval+solve+gather-push for one fed avatar (the arc PRIZE).
-- Pokes the feed and calls @Renderer_AnimUnitRun@ (which reads the S1b slot
-- distortions/overrides, solves into the slot worldMats, mirrors into @mirrorOut@ for
-- legacy CPU readers, and reuses the S1a gather transport to push). On a registry
-- miss it self-heals (re-register each missed anim from its playback @apAsset@) and
-- returns 'AUMiss' so the caller runs the legacy fallback that frame. Render-thread only.
runAnimUnitFused :: Word64 -> Word64 -> [AnimFeedItem] -> Word32 -> Ptr Float -> IO AnimUnitOutcome
runAnimUnitFused avHi avLo items pid mirrorOut = do
  let nFeed = length items
  allocaBytes (max 1 (nFeed * feedEntryBytes)) $ \feedP ->
    allocaArray 4 $ \metaP -> do
      pokeAnimFeed (castPtr feedP) items
      _ <- rendererAnimUnitRun avHi avLo (castPtr feedP) (fromIntegral nFeed) pid mirrorOut metaP
      meta <- peekArray 4 metaP
      let missCount = fromIntegral (auIdx0 meta) :: Int
          missMask  = auIdx1 meta :: Word32
          subst     = auIdx2 meta /= 0
      if missCount > 0
        then do
          PP.palPushTime PP.PushHeal (selfHealMissed missMask items)
          pure (AUMiss missCount missMask)
        else pure (AURan subst)
  where
    auIdx0 (x:_)     = x
    auIdx0 _         = 0
    auIdx1 (_:x:_)   = x
    auIdx1 _         = 0
    auIdx2 (_:_:x:_) = x
    auIdx2 _         = 0

-- | Engine eval+solve with EXPLICIT distortions/overrides into a caller worldMats
-- buffer (@159*16@ row-major). No slot mutation, no push. For the ship-gate oracle:
-- the caller passes the SAME distortions'/overrides' its Haskell reference solve
-- uses, so a bit-compare of the two buffers isolates PURE eval+solve float
-- exactness (decoupled from S1b feed lag). Returns missCount (>0 => skip the compare).
runAnimUnitSolveOracleInto :: [AnimFeedItem] -> [Float] -> ([Int32], [Float]) -> Ptr Float -> IO Int
runAnimUnitSolveOracleInto items distFloats (ovIdx, ovPos) outWMp = do
  let nFeed = length items
  allocaBytes (max 1 (nFeed * feedEntryBytes)) $ \feedP ->
    allocaArray 4 $ \metaP ->
    withArray distFloats $ \distP ->
    withArray (if null ovIdx then [0] else ovIdx) $ \ovIdxP ->
    withArray (if null ovPos then [0] else ovPos) $ \ovPosP -> do
      pokeAnimFeed (castPtr feedP) items
      mc <- rendererAnimUnitSolveOracle (castPtr feedP) (fromIntegral nFeed)
              distP (fromIntegral (length distFloats))
              ovIdxP ovPosP (fromIntegral (length ovIdx))
              outWMp metaP
      pure (fromIntegral mc)

-- | PIN_RENDER: serial Phase C recovery after the original self-heal. This
-- reuses the explicit-input native full evaluator; it does not run the live
-- slot/feed dispatcher. The caller rejects all output when missCount is nonzero.
-- Every input array is fully poked before the FFI. Registry/skeleton ownership
-- remains with the render caller after the existing batch/mutation barrier.
{-# INLINE runAnimUnitRecoveryInto #-}
runAnimUnitRecoveryInto :: [AnimFeedItem] -> [Float] -> ([Int32], [Float])
                        -> Ptr Float -> IO (Word32, Bool)
runAnimUnitRecoveryInto items distFloats (ovIdx, ovPos) outWMp = do
  let nFeed = length items
      nDist = length distFloats
      nOv = length ovIdx
  if nDist /= skeletonBoneCount * 6 || length ovPos /= nOv * 3
    then pure (1, False)  -- malformed explicit snapshot: original recovery
    else allocaBytes (max 1 (nFeed * feedEntryBytes)) $ \(feedP :: Ptr Word8) ->
      allocaArray 4 $ \(metaP :: Ptr Word32) ->
      withArray distFloats $ \(distP :: Ptr Float) ->
      withArray (if null ovIdx then [0] else ovIdx) $ \(ovIdxP :: Ptr Int32) ->
      withArray (if null ovPos then [0] else ovPos) $ \(ovPosP :: Ptr Float) -> do
        pokeAnimFeed feedP items
        mc <- rendererAnimUnitSolveOracle feedP (fromIntegral nFeed :: Word32)
                distP (fromIntegral nDist :: Word32)
                ovIdxP ovPosP (fromIntegral nOv :: Word32) outWMp metaP
        metaMiss <- peekByteOff metaP 0 :: IO Word32
        subst <- peekByteOff metaP 8 :: IO Word32
        pure (max mc metaMiss, subst /= 0)

-- ---------------------------------------------------------------------------
-- PALSOLVE-MT — batched eval+solve+select (2026-07-11 threading arc)
-- ---------------------------------------------------------------------------

-- | One fed avatar's inputs for the batched engine PASS-A/B/C island — the Haskell
-- mirror of the C @AnimUnitFeed@ struct (the FROZEN FFI contract,
-- _THREADING_ARC_DESIGN_2026-07-11 §4). ONLY POD crosses the boundary: 'aufFeed'
-- flattens to the @AnimPlaybackFeed[]@ transport, 'aufMirrorOut' is the avatar's
-- render-allocated off-heap @worldMatsBuf'@ (disjoint per avatar) — NO lazy
-- 'AvatarAnimState'/'SceneObject' field is captured. 'aufDist'/'aufOvIdx'/'aufOvPos'
-- carry the avatar's distortions/overrides per the contract's struct fields; the engine
-- (both the threaded batch and the serial-replay @Renderer_AnimUnitRun@) reads them from
-- the S1b SLOT, NEVER from this struct, so under PALSOLVE2 (increment 2, default-ON) they
-- are ELIDED to @[]@ — the caller drops the ~954-float 'distortionsToFloats' marshal
-- entirely (see 'palSolve2Enabled'). With @OPENGIRL_PALSOLVE2=0@ the caller populates them
-- (byte-identical to increment 1). Providing real data or @[]@ is inert to the engine.
data AnimUnitFeed = AnimUnitFeed
  { aufHi        :: !Word64          -- ^ avatar UUID hi
  , aufLo        :: !Word64          -- ^ avatar UUID lo
  , aufPaletteId :: !Word32          -- ^ split-palette pid (@dlbSgAvatarPidRef@)
  , aufFeed      :: ![AnimFeedItem]  -- ^ playback feed (marshalled to @AnimPlaybackFeed[]@)
  , aufDist      :: ![Float]         -- ^ @distortionsToFloats@ (may be [])
  , aufOvIdx     :: ![Int32]         -- ^ override joint indices, ascending (may be [])
  , aufOvPos     :: ![Float]         -- ^ override positions, 3/entry, parallel to ovIdx
  , aufMirrorOut :: !(Ptr Float)     -- ^ per-avatar @worldMatsBuf'@ (disjoint; may be nullPtr)
  }

-- @AnimUnitFeed@ C-struct field byte offsets. Natural x64 alignment of the frozen field
-- order @{ u64 hi,lo; u32 paletteId; const AnimPlaybackFeed* feed; u32 feedCount;
-- const float* dist; const i32* ovIdx; const float* ovPos; u32 ovCount; float* mirrorOut }@
-- (paletteId + feedCount + ovCount each followed by 4 B of pad to 8-align the next
-- pointer). Total == 'animUnitFeedStructBytes' (80). NOT exported — internal marshal detail.
aufOff_hi, aufOff_lo, aufOff_paletteId, aufOff_feed, aufOff_feedCount,
  aufOff_dist, aufOff_ovIdx, aufOff_ovPos, aufOff_ovCount, aufOff_mirror :: Int
aufOff_hi        = 0
aufOff_lo        = 8
aufOff_paletteId = 16
aufOff_feed      = 24
aufOff_feedCount = 32
aufOff_dist      = 40
aufOff_ovIdx     = 48
aufOff_ovPos     = 56
aufOff_ovCount   = 64
aufOff_mirror    = 72

-- | PALSOLVE-MT: marshal the AoS 'AnimUnitFeed' array + a flat @outMeta@ buffer and
-- issue ONE @renderer_anim_unit_run_batch@ call (the engine runs serial slot-prep ->
-- @job_parallel_for@ worker solve -> serial FeedAvatar+gather+outMeta). Returns one
-- @(missCount, missMask, substantial, evaluatedJoints)@ per input avatar IN INPUT ORDER
-- (avatar @i@ <- @outMetaFlat[i*4 .. i*4+3]@) — the caller applies them in the same
-- order it collected them, which is the serial @skinWork@ iteration order (so batch
-- order == serial order). Per-avatar feed/dist/ov are packed into shared contiguous
-- buffers (bounded alloca, freed on return); each struct points into its own slice.
{-# INLINE runAnimUnitBatch #-}
runAnimUnitBatch :: [AnimUnitFeed] -> IO [(Int, Int, Bool, Int)]
runAnimUnitBatch []  = pure []
runAnimUnitBatch avs = do
  -- PIN_RENDER: includes sizing, allocation and POD pokes, before the unchanged
  -- palSkinBatchMs boundary. Diagnostics are off unless PERF_LOG/oracle is on.
  tMarshal0 <- PP.palPushStart
  let n         = length avs
      totalFeed = sum (map (length . aufFeed) avs)
      totalDist = sum (map (length . aufDist) avs)
      totalOv   = sum (map (length . aufOvIdx) avs)
      totalOvP  = sum (map (length . aufOvPos) avs)
  allocaBytes (n * animUnitFeedStructBytes)     $ \(structBase :: Ptr Word8) ->
    allocaBytes (max 1 (totalFeed * feedEntryBytes)) $ \(feedBase :: Ptr Word8) ->
    allocaArray (max 1 totalDist)                $ \(distBase :: Ptr Float) ->
    allocaArray (max 1 totalOv)                  $ \(ovIdxBase :: Ptr Int32) ->
    allocaArray (max 1 totalOvP)                 $ \(ovPosBase :: Ptr Float) ->
    allocaArray (n * 4)                          $ \(metaBase :: Ptr Word32) -> do
      let pokeOne :: Int -> Int -> Int -> Int -> [AnimUnitFeed] -> IO ()
          pokeOne !_  !_  !_  !_  []       = pure ()
          pokeOne !si !fi !di !oi (a:rest) = do
            let feedItems = aufFeed a
                nFeed     = length feedItems
                distL     = aufDist a
                nDist     = length distL
                ovIdxL    = aufOvIdx a
                ovPosL    = aufOvPos a
                nOv       = length ovIdxL
                feedP     = feedBase `plusPtr` (fi * feedEntryBytes)
                distP     = if nDist == 0 then nullPtr else distBase  `advancePtr` di
                ovIdxP    = if nOv   == 0 then nullPtr else ovIdxBase `advancePtr` oi
                ovPosP    = if nOv   == 0 then nullPtr else ovPosBase `advancePtr` (oi * 3)
                sP        = structBase `plusPtr` (si * animUnitFeedStructBytes)
            pokeAnimFeed feedP feedItems
            when (nDist > 0) $ pokeArray distP distL
            when (nOv   > 0) $ pokeArray ovIdxP ovIdxL
            when (nOv   > 0) $ pokeArray ovPosP ovPosL
            pokeByteOff sP aufOff_hi        (aufHi a)
            pokeByteOff sP aufOff_lo        (aufLo a)
            pokeByteOff sP aufOff_paletteId (aufPaletteId a)
            pokeByteOff sP aufOff_feed      feedP
            pokeByteOff sP aufOff_feedCount (fromIntegral nFeed :: Word32)
            pokeByteOff sP aufOff_dist      distP
            pokeByteOff sP aufOff_ovIdx     ovIdxP
            pokeByteOff sP aufOff_ovPos     ovPosP
            pokeByteOff sP aufOff_ovCount   (fromIntegral nOv :: Word32)
            pokeByteOff sP aufOff_mirror    (aufMirrorOut a)
            pokeOne (si + 1) (fi + nFeed) (di + nDist) (oi + nOv) rest
      pokeOne 0 0 0 0 avs
      PP.palPushEnd PP.PushMarshal tMarshal0
      tBatch0 <- getMonotonicTimeNSec
      _ <- rendererAnimUnitRunBatch structBase (fromIntegral n) metaBase
      tBatch1 <- getMonotonicTimeNSec
      modifyIORef' palSkinBatchNsRef (+ (tBatch1 - tBatch0))
      metaFlat <- peekArray (n * 4) metaBase
      pure (chunkMeta metaFlat)
  where
    chunkMeta :: [Word32] -> [(Int, Int, Bool, Int)]
    chunkMeta (m:mm:s:ej:rest) =
      (fromIntegral m, fromIntegral mm, s /= 0, fromIntegral ej) : chunkMeta rest
    chunkMeta _ = []

-- | PIN_RENDER timing only. Measures the SAME complete synchronous engine batch
-- boundary in every arm, including the old serial cliff and all chunk barriers.
-- Marshalling is outside; armed engine oracles are inside (disable for perf legs).
-- No lazy input moves threads. PerfTrace drains unconditionally once per frame.
{-# NOINLINE palSkinBatchNsRef #-}
palSkinBatchNsRef :: IORef Word64
palSkinBatchNsRef = unsafePerformIO (newIORef 0)

{-# INLINE takePalSkinBatchMs #-}
takePalSkinBatchMs :: IO Double
takePalSkinBatchMs = do
  ns <- atomicModifyIORef' palSkinBatchNsRef (\n -> (0, n))
  pure (fromIntegral ns / 1000000)

-- | PALSOLVE2 pre-pass (increment 2): NF-force EVERY avatar's feed POD (list spine +
-- the poked scalar fields + any surviving dist/ov arrays) BEFORE the one 'runAnimUnitBatch'
-- call, so 'pokeAnimFeed'/'pokeArray' write into the pinned buffer thunk-free on the render
-- thread — no lazy 'AnimPlayback' deref happens mid-poke. This mirrors the proven
-- @SkinWorkerPool@ NF-before-handoff discipline (Blocker A): the POD is fully evaluated on
-- the render thread; nothing lazy crosses into the pinned marshal. NO forkIO, NO GHC heap
-- to C workers — the batch's threading is entirely engine-side (PASS B). @fiAsset@ is NOT
-- forced (heavy, and 'pokeAnimFeed' never reads it — only the miss self-heal touches it).
-- Returns the same (now-evaluated) list for use at the call site.
{-# INLINE forcePalSolve2Feeds #-}
forcePalSolve2Feeds :: [AnimUnitFeed] -> IO [AnimUnitFeed]
forcePalSolve2Feeds feeds = do
  mapM_ forceOneFeed feeds     -- mapM_ walks the whole spine + forces each avatar's POD
  pure feeds
  where
    forceOneFeed a = do
      forceFeedItems (aufFeed a)
      forceFloats    (aufDist a)
      forceInts      (aufOvIdx a)
      forceFloats    (aufOvPos a)
    forceFeedItems []        = pure ()
    forceFeedItems (it:rest) =
      fiHi it `seq` fiLo it `seq` fiLocal it `seq` fiGlobal it `seq`
      fiStopping it `seq` fiStopTime it `seq` forceFeedItems rest
    forceFloats []     = pure ()
    forceFloats (x:xs) = x `seq` forceFloats xs
    forceInts []     = pure ()
    forceInts (x:xs) = x `seq` forceInts xs

-- | PALSOLVE2 marshal byte-parity oracle (increment 2): poke the pre-pass avatar's feed AND
-- an independently re-marshalled reference feed (a fresh 'buildAnimFeed' from the caller)
-- into two scratch buffers and count the differing bytes of the engine-consumed
-- @AnimPlaybackFeed@ block. 0 => the pre-pass reproduces EXACTLY the bytes the engine reads
-- (only the ignored dist/ov were elided, never the feed). A feed-length mismatch counts as
-- guaranteed drift. NEGCTL (@OPENGIRL_PALSOLVE2_NEGCTL@) flips one byte of the pre-pass copy
-- so the compare MUST fire — proving a green oracle is a LIVE one. Reads only scratch; never
-- touches the buffer handed to 'runAnimUnitBatch'. Render-thread only (bounded, sampled).
{-# INLINE palSolve2FeedByteDrift #-}
palSolve2FeedByteDrift :: AnimUnitFeed -> [AnimFeedItem] -> IO Int
palSolve2FeedByteDrift pre refItems = do
  let preItems = aufFeed pre
      nPre     = length preItems
      nRef     = length refItems
      nB       = nPre * feedEntryBytes
  if nPre /= nRef
    then pure (abs (nPre - nRef) * feedEntryBytes + 1)   -- length mismatch => guaranteed drift
    else allocaBytes (max 1 nB) $ \(pp :: Ptr Word8) ->
         allocaBytes (max 1 nB) $ \(rp :: Ptr Word8) -> do
           pokeAnimFeed pp preItems
           pokeAnimFeed rp refItems
           when (palSolve2NegctlEnabled && nB > 0) $ do
             b0 <- peekByteOff pp 0 :: IO Word8
             pokeByteOff pp (0 :: Int) (b0 + 1)          -- liveness: force a one-byte diff
           if nB <= 0
             then pure 0
             else do
               pb <- peekArray nB pp
               rb <- peekArray nB rp
               pure (length (filter id (zipWith (/=) pb rb)))

-- | PALSOLVE-MT Amdahl micro-split take: read+reset the engine island's per-frame span
-- timers (all MILLISECONDS) — @(mathMs, feedCopyMs, gatherMs)@. math = select+eval+solve,
-- feedCopy = FeedAvatar input copy, gather = push. The design §2.6 ship-gate falsifier
-- (ship iff median mathMs >= 0.5*median palPushMs). Call once per frame (mirrors
-- @ME.takeEvictionTimers@); the read zeroes the accumulators.
{-# INLINE takePalSolveAmdahl #-}
takePalSolveAmdahl :: IO (Double, Double, Double)
takePalSolveAmdahl =
  alloca $ \mp -> alloca $ \cp -> alloca $ \gp -> do
    rendererPalSolveAmdahlTake mp cp gp
    (,,) <$> peek mp <*> peek cp <*> peek gp
