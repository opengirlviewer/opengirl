{-# LANGUAGE BangPatterns #-}

-- |
-- Module: Viewer.Frame.CollectArrivals
--
-- M1 ARRIVAL LANE (2026-07-31) -- make CONTRIBUTIONS THAT ARRIVE FOR AN
-- ALREADY-VISIBLE OBJECT visible to the in-frustum texture ref count.
--
-- THE DEFECT (named by the Task #26 collectdiag witnesses, MeshEviction.hs
-- 'frustTexDeltaApply'):
--
-- @
--   contribAfter = union (fromList enteredContribs) (withoutKeys prevContrib leftS)
-- @
--
-- A lid present in BOTH swaps keeps its OLD contribution VERBATIM. The delta
-- re-scans only @entered = curLids \\ prevLids@. So every mutation of a STILL
-- VISIBLE object -- a TextureEntry landing, a late GLTF override, a late render
-- material, the async GLTF material cache filling in, and (the dominant login
-- class) an object that was in @visible@ but not yet in the C++ scene store when
-- it entered, whose contribution was therefore silently EMPTY -- is invisible to
-- the ref count until the object leaves and re-enters the frustum, or until the
-- periodic full reconcile fires (collect: every 16 swaps ~= 960 render frames
-- ~= 40-60 s).
--
-- WHY IT IS NOT COSMETIC: the published set is the ONLY writer of the engine's
-- LRU eviction protection (OpenGirl.hs 'rendererStampVisibleTextures' ->
-- @m_lastStampInFrustum@ -- see the WHITE-BODIES FIX 3 block, 2026-07-17, which
-- is the SAME class from a different publisher). An understated set = freshly
-- loaded, on-screen textures UNPROTECTED under VRAM pressure = evicted = the
-- object drops to white and is re-requested. Live 2026-07-31: at f=1019 the
-- incremental set held ~386 entries while the true in-frustum set was 3871; the
-- healing reconcile then corrected 3485 entries in one 66.65 ms frame.
--
-- THE FIX, and why there is NO cross-thread queue: every writer of an object's
-- texture/material content -- UDP ObjectUpdate, the GLTF-override message, the
-- attachment/HUD caches, S5 hydrate -- lands in the SAME C++ scene store
-- (scene_object_manager.cpp), on whatever thread it runs on, under the store's
-- own write lock. So the store IS the arrival sink, and the render thread can
-- simply ASK it what changed. 'withSceneObjectContentStamps' folds
-- (gltfOverrides, renderMaterials, textureIDs) per lid to one Word64 under a
-- single shared_lock; a lid whose stamp moved since its contribution was
-- captured is re-scanned, a lid whose stamp is unchanged provably cannot have
-- gained or lost a countable texture from the object side. That is complete BY
-- CONSTRUCTION over the object-side inputs -- no arrival call site is edited, so
-- none can be MISSED, and a future arrival path added anywhere still lands in
-- the store and is still caught. (The one input the store cannot see is the
-- Haskell-side GLTF material cache resolving matId -> baseColorTex; that is the
-- separate pending-material lane below.)
--
-- ORDERING DISCIPLINE -- LOAD-BEARING: the caller MUST read the stamps BEFORE it
-- reads the asset rows it captures contributions from. Then every stored stamp
-- is at-or-older-than the contribution stored beside it, so the worst case is a
-- redundant re-scan (safe). Reading stamps AFTER the assets inverts that and
-- would store a stamp NEWER than the contribution -- permanently stale, i.e. the
-- exact bug this module exists to remove.
--
-- SAFETY DIRECTION: re-scanning too much only costs work; re-scanning too little
-- drops eviction protection for on-screen textures. Every judgement call here
-- therefore leans toward re-scanning (missing stamp => changed, cap deferral
-- keeps the OLD stamp so the lid stays changed).
module Viewer.Frame.CollectArrivals
  ( collectArrivalsEnabled
  , collectArrivalCap
  , ArrivalScan(..)
  , emptyArrivalScan
  , scanArrivals
  , wokenByMaterial
  , updatePendingMats
  ) where

import Data.List (foldl')
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word8, Word32, Word64)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peekElemOff)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)
import Text.Read (readMaybe)

import LLCommon.UUID (LLUUID)
import Viewer.SceneFFI (withSceneObjectContentStamps)

-- | Ships DEFAULT-ON. @OPENGIRL_COLLECT_ARRIVALS=0@ is the opt-OUT and the
-- byte-identical A/B baseline leg: with it off the incrementals go back to
-- scanning ONLY entered lids (the pre-fix behaviour), because 'scanArrivals'
-- returns 'emptyArrivalScan' and every 'changed' set is empty.
{-# NOINLINE collectArrivalsEnabled #-}
collectArrivalsEnabled :: Bool
collectArrivalsEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_COLLECT_ARRIVALS"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | Per-swap cap on arrival re-scans (@OPENGIRL_COLLECT_ARRIVAL_CAP@, default
-- 4096; <=0 = uncapped). Bounds the ONE regression this fix can produce: during
-- a cold login/TP thousands of already-visible objects gain content at once, and
-- an uncapped lane would pay the whole 66 ms reconcile on EVERY swap instead of
-- once per 16. Deferred lids keep their PREVIOUS stamp, so they stay in the
-- changed set and are served on the following swaps -- bounded lag, never a
-- dropped arrival. Raise it to trade swap-frame cost for faster protection.
{-# NOINLINE collectArrivalCap #-}
collectArrivalCap :: Int
collectArrivalCap = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_COLLECT_ARRIVAL_CAP"
  pure $! case mv >>= readMaybe of
    Just v  -> v
    Nothing -> 4096

-- | Result of one arrival scan.
data ArrivalScan = ArrivalScan
  { asStamps   :: !(Map Word32 Word64)
    -- ^ Stamp map to STORE for the next swap. Contains an entry for every
    -- current lid the store knows about EXCEPT the ones deferred by the cap
    -- (those keep their previous stamp, or none) -- so "stamped" always means
    -- "the contribution stored beside it is current as of this stamp".
  , asChanged  :: !(Set Word32)
    -- ^ Persisting lids to re-scan THIS swap (already capped).
  , asDeferred :: !Int   -- ^ changed lids dropped by 'collectArrivalCap'
  , asNotFound :: !Int   -- ^ current lids absent from the C store
  , asGen      :: !Word64 -- ^ store generation the stamps were read under
  } deriving (Show)

emptyArrivalScan :: ArrivalScan
emptyArrivalScan = ArrivalScan Map.empty Set.empty 0 0 0

-- | Read fresh content stamps for the current lid set and diff them against the
-- stamps stored beside the last-captured contributions.
--
-- @entered@ lids are EXCLUDED from the changed set on purpose: the delta scans
-- them regardless, so flagging them would double-count the work. They still get
-- a stamp stored (their contribution is captured this swap).
--
-- @curLidsAsc@ MUST be strictly ascending -- the stamp map is built with
-- 'Map.fromDistinctAscList' (O(n), vs O(n log n) for a 16k-lid 'Map.fromList'
-- every swap).
{-# INLINE scanArrivals #-}
scanArrivals
  :: Map Word32 Word64  -- ^ stamps stored by the previous swap
  -> Set Word32         -- ^ lids that ENTERED this swap
  -> [Word32]           -- ^ ALL current lids, STRICTLY ASCENDING
  -> Int                -- ^ per-swap re-scan cap (<=0 = uncapped)
  -> IO ArrivalScan
scanArrivals _ _ [] _ = pure emptyArrivalScan
scanArrivals prevStamps entered curLidsAsc cap
  | not collectArrivalsEnabled = pure emptyArrivalScan
  | otherwise =
      withSceneObjectContentStamps curLidsAsc $ \gen fpPtr fdPtr -> do
        let uncapped = cap <= 0
            go :: Int -> [Word32]
               -> [(Word32, Word64)] -> [Word32] -> Int -> Int -> Int
               -> IO ArrivalScan
            go !_ [] accS accC !_ !nDef !nNF =
              pure $! ArrivalScan
                { asStamps   = Map.fromDistinctAscList (reverse accS)
                , asChanged  = Set.fromDistinctAscList (reverse accC)
                , asDeferred = nDef
                , asNotFound = nNF
                , asGen      = gen
                }
            go !i (lid:rest) accS accC !nTaken !nDef !nNF = do
              found <- peekElemOff fdPtr i :: IO Word8
              if found == 0
                -- Absent from the store: its contribution is empty on BOTH
                -- sides, and storing no stamp is what makes it re-scan the
                -- moment it lands. Not a change today.
                then go (i + 1) rest accS accC nTaken nDef (nNF + 1)
                else do
                  !fresh <- peekElemOff fpPtr i
                  if Set.member lid entered
                    then go (i + 1) rest ((lid, fresh) : accS) accC nTaken nDef nNF
                    else if Map.lookup lid prevStamps == Just fresh
                      then go (i + 1) rest ((lid, fresh) : accS) accC nTaken nDef nNF
                      else if uncapped || nTaken < cap
                        then go (i + 1) rest ((lid, fresh) : accS) (lid : accC)
                                (nTaken + 1) nDef nNF
                        -- Cap hit: keep the PREVIOUS stamp (or none) so this lid
                        -- stays changed and is served on a later swap.
                        else
                          let accS' = case Map.lookup lid prevStamps of
                                        Just old -> (lid, old) : accS
                                        Nothing  -> accS
                          in go (i + 1) rest accS' accC nTaken (nDef + 1) nNF
        go 0 curLidsAsc [] [] 0 0 0

-- | Pending-material lane: which lids that were recorded as referencing an
-- UNRESOLVED render material have had at least one of those materials resolve
-- since their contribution was captured.
--
-- This is the one arrival the C store cannot witness -- the object's
-- renderMaterial UUID list never changes, only the Haskell-side GLTF material
-- cache filling in @matId -> baseColorTex@ turns it into a countable texture.
-- Keyed by the lid's OWN unresolved ids (not by a global cache version) so a
-- material that never resolves -- a failed fetch -- never costs a re-scan.
{-# INLINE wokenByMaterial #-}
wokenByMaterial
  :: (LLUUID -> Bool)        -- ^ does this material id resolve to a real texture NOW
  -> Set Word32              -- ^ current lids
  -> Map Word32 [LLUUID]     -- ^ per-lid unresolved material ids at capture time
  -> [Word32]
wokenByMaterial resolvedNow cur pend
  | not collectArrivalsEnabled = []
  | otherwise =
      [ lid
      | (lid, mids) <- Map.toList pend
      , Set.member lid cur
      , any resolvedNow mids ]

-- | Fold the per-lid unresolved-material record forward: drop lids that left the
-- set, then replace the record for every lid re-scanned this swap (an empty list
-- deletes -- nothing left pending for it).
{-# INLINE updatePendingMats #-}
updatePendingMats
  :: Set Word32              -- ^ current lids (everything else is dropped)
  -> [(Word32, [LLUUID])]    -- ^ freshly captured records for re-scanned lids
  -> Map Word32 [LLUUID]
  -> Map Word32 [LLUUID]
updatePendingMats cur fresh pend = foldl' ins (Map.restrictKeys pend cur) fresh
  where
    ins m (lid, []) = Map.delete lid m
    ins m (lid, us) = Map.insert lid us m
