{-# LANGUAGE BangPatterns #-}
-- | STAMP — CPU arc lane B, rung 2 (2026-09-23): the kept-touch pass (writer family W2) on the engine.
--
-- LEGACY (app/OpenGirl.hs, the MISSION-0 kept-visible touch pass, every 'keptTouchEvery' frames):
--
--   * TOUCH half (skip lanes only): @visMidSet@ = the visible list's mesh ids as a 'Set' (the C++ sort
--     @drawLoopMeshSet@ + @Set.fromDistinctAscList@, or the KTMEMO reuse), unioned into @mcTouchedRef@ and into
--     @visibleThisFrameRef@.
--   * WARM half (every due frame): @frustSet@ = the engine fp set materialised into Haskell
--     (@fpEngineMembers@), @cand = visMidSet ∪ frustSet@ (skip lane) or @frustSet \\ visMidSet@ (rebuild lane),
--     a batched WARM filter, then @touchMesh@ + @lookupMesh@ per WARM member.
--
-- HERE: the visible list is packed once into the engine kept vector (sorted + unique there) on the first demand
-- of a due frame, or reused under the unchanged KTMEMO rule; the touch half stamps it (touch + vis window); the
-- warm half runs entirely in the engine over the kept vector and @g_fpMids@ and hands back only the WARM list,
-- on which Haskell runs 'lookupMesh' (the promote path) in the legacy ascending order. No Haskell 'Set' is built.
--
-- DEMAND is mirrored exactly: the kept vector is built iff the legacy code forced @visMidSet@ (touch half ran,
-- or the warm half ran with a skip lane or a non-empty fp). On a due, non-reusing fire where nothing demands it
-- the memo is CLEARED (legacy parks a lazy thunk the engine cannot hold); the next fire builds fresh. Stated as a
-- deviation in the design memo §10.3.
--
-- ORACLES: @[KEPTSET-ORACLE]@ keeps its cadence (1-in-89 touch fires) and line, with arm=stamp; its "after" side
-- reads @peekTouchedSet ∪ engine pending@ and @visibleThisFrameRef ∪ engine window stamps@. Under
-- @OPENGIRL_STAMP_ORACLE=1@ the legacy sets are rebuilt in shadow (touch, vis) and the warm list is compared
-- against the legacy per-item WARM filter over the legacy cand ('ST.noteWarmCompare').
--
-- PIN: PIN_RENDER (hs-render only); the engine kernels are FREE. Called at the legacy block's position, so the
-- touch → warm order and every bracket are unchanged.
module Viewer.Frame.StampKept
  ( keptPass
  ) where

import Control.Monad (when, unless, forM_)
import Data.Int (Int64)
import Data.IORef
import Data.Word (Word64)
import qualified Data.Set as Set
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

import LLCommon.UUID (LLUUID)
import Viewer.MeshCache (MeshCache, lookupMesh, peekTouchedSet, warmMembers)
import Viewer.Win32 (queryPerformanceCounter)
import qualified Viewer.Frame.FrustSplit as FS
import qualified Viewer.Frame.Stamp as ST

-- | (visFP the kept vector was built under, fires since that build). Nothing = no valid kept vector.
{-# NOINLINE keptMemoRef #-}
keptMemoRef :: IORef (Maybe (Word64, Int))
keptMemoRef = unsafePerformIO (newIORef Nothing)

-- | Oracle only: the legacy Set the kept vector stands for (Set.fromList visMids at its build).
{-# NOINLINE shadowKeptRef #-}
shadowKeptRef :: IORef (Set.Set LLUUID)
shadowKeptRef = unsafePerformIO (newIORef Set.empty)

-- | One due fire of the kept-touch pass on the STAMP arm (caller: @keptTouchEvery > 0 && frameCount mod
-- keptTouchEvery == 0 && ST.stampKeptOn@).
{-# NOINLINE keptPass #-}
keptPass
  :: MeshCache
  -> IORef (Set.Set LLUUID)      -- ^ visibleThisFrameRef (read by the KEPTSET oracle only)
  -> Int                         -- ^ frameCount
  -> Word64                      -- ^ visFP
  -> Bool                        -- ^ dispatchSkipped
  -> [LLUUID]                    -- ^ visMids (lazy; forced only on a fresh build or an oracle fire)
  -> Bool -> Bool -> Int         -- ^ ktMemoEnabled, ktMemoNegctl, ktMemoMaxFires
  -> IORef (Int, Int, Int, Int)  -- ^ ktMemoStatRef (rebuilds, reuses, oracle compares, oracle mism)
  -> IORef Int                   -- ^ keptSetFireRef
  -> IORef (Int, Int)            -- ^ keptSetMismRef
  -> IORef Int64 -> IORef Int64  -- ^ keptTouchNsRef, keptWarmNsRef
  -> IO ()
keptPass mc visRef frameCount visFP dispatchSkipped visMids
         ktMemoEnabled ktMemoNegctl ktMemoMaxFires ktMemoStatRef
         keptSetFireRef keptSetMismRef keptTouchNsRef keptWarmNsRef = do
  mMemo <- readIORef keptMemoRef
  let reusing = ktMemoEnabled && case mMemo of
                  Just (fp0, age) -> ktMemoNegctl || (fp0 == visFP && age < ktMemoMaxFires)
                  Nothing         -> False
  builtRef <- newIORef False
  let ensureKept = unless reusing $ do
        b <- readIORef builtRef
        unless b $ do
          _ <- ST.keptSetFromList visMids
          when ST.stampOracleOn $ writeIORef shadowKeptRef $! Set.fromList visMids
          writeIORef builtRef True
  modifyIORef' ktMemoStatRef
    (\(rb, ru, oc, om) -> if reusing then (rb, ru + 1, oc, om) else (rb + 1, ru, oc, om))

  -- ── TOUCH half (skip lanes only), same guard as legacy ──
  when dispatchSkipped $ do
    tTouch0 <- queryPerformanceCounter
    ensureKept
    nFire <- atomicModifyIORef' keptSetFireRef (\n -> (n + 1, n + 1))
    let oracleFire = nFire `mod` 89 == 0
    before <- if not oracleFire then pure Nothing else do
      t0 <- Set.union <$> peekTouchedSet mc <*> ST.pendingMembers
      v0 <- Set.union <$> readIORef visRef <*> ST.windowMembers
      pure (Just ( foldl' (flip Set.insert) t0 visMids
                 , foldl' (flip Set.insert) v0 visMids ))
    ST.keptStamp
    when ST.stampOracleOn $ ST.shadowBoth =<< readIORef shadowKeptRef
    case before of
      Nothing -> pure ()
      Just (refTouch, refVis) -> do
        t1 <- Set.union <$> peekTouchedSet mc <*> ST.pendingMembers
        v1 <- Set.union <$> readIORef visRef <*> ST.windowMembers
        let symDiff a b = Set.size (Set.difference a b) + Set.size (Set.difference b a)
            !mism = symDiff refTouch t1 + symDiff refVis v1
        -- T2 (2026-10-27): bangs force the old fields (modifyIORef' alone forces only the pair).
        modifyIORef' keptSetMismRef (\(!c, !m) -> (c + 2, m + mism))
        putStrLn $ "[KEPTSET-ORACLE] f=" ++ show frameCount
                ++ " fire=" ++ show nFire
                ++ " arm=stamp negctl=False"
                ++ " stamped=" ++ show (length visMids)
                ++ " cmp=2 mism=" ++ show mism
        hFlush stdout
    tTouch1 <- queryPerformanceCounter
    modifyIORef' keptTouchNsRef (+ (tTouch1 - tTouch0))

  -- ── WARM half (every due frame), same demand rule as legacy ──
  tWarm0 <- queryPerformanceCounter
  fpN <- FS.fpEngineSize
  when (dispatchSkipped || fpN > 0) ensureKept
  (warm, candN) <- if dispatchSkipped || fpN > 0 then ST.keptWarm dispatchSkipped else pure ([], 0)
  when ST.stampOracleOn $ do
    -- legacy: cand from the legacy kept Set and the materialised fp set, per-item WARM filter
    kept <- readIORef shadowKeptRef
    frustSet <- if fpN > 0 then FS.fpEngineMembers else pure Set.empty
    let cand | dispatchSkipped = Set.toList (Set.union kept frustSet)
             | otherwise       = Set.toList (Set.difference frustSet kept)
    legacyWarm <- if null cand then pure [] else warmMembers mc cand
    ST.shadowTouchAdd (Set.fromList legacyWarm)
    ST.noteWarmCompare frameCount warm legacyWarm
  unless (null warm) $ do
    -- the engine already pending-touched them; lookupMesh is the promote path, in ascending order as before
    forM_ warm $ \mid -> () <$ lookupMesh mc mid
    when (frameCount `mod` 120 == 0) $ do
      putStrLn $ "[KeptTouch] f=" ++ show frameCount
              ++ " skip=" ++ show dispatchSkipped
              ++ " stamped=-1 arm=stamp"
              ++ " cand=" ++ show candN
              ++ " warmPromoted=" ++ show (length warm)
      hFlush stdout
  tWarm1 <- queryPerformanceCounter
  modifyIORef' keptWarmNsRef (+ (tWarm1 - tWarm0))

  -- ── memo bookkeeping (the KTMEMO rule; see the module header for the undemanded case) ──
  built <- readIORef builtRef
  writeIORef keptMemoRef $
    if reusing then fmap (\(fp0, age) -> (fp0, age + 1)) mMemo
    else if built && ktMemoEnabled then Just (visFP, 1)
    else Nothing
