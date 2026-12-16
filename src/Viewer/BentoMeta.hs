-- | RUNG C3 (2026-09-23): the 60-frame bento meta recompute (hasBentoAttachments +
-- bakedMeshSizes), factored out of app/OpenGirl.hs so the INCREMENTAL form the viewer now runs
-- can be proven equal to the historical FULL walk it replaced. Both are generic over the monad
-- and the handle type: the viewer instantiates them with the mesh-cache FFI
-- ('Viewer.MeshCache.peekMesh', 'mbGetIsRigged', 'mbGetSkinJointCount', 'mbGetIndexCount');
-- app/BentoMetaSelftest.hs instantiates them with a synthetic mesh world (arrivals, evictions,
-- re-arrivals, LOD swaps that change index counts) and checks bakedMeshSizes equality on every
-- recompute.
--
-- Why the incremental form is equal on bakedMeshSizes BY CONSTRUCTION: the full walk's bms is a
-- max-fold over (baked index, index count) pairs of objects that are (a) meshed, (b) resident now
-- (peek = Just), (c) rigged, and (d) carry at least one baked-sentinel texture. An object failing
-- (d) contributes the empty list. The incremental form visits exactly the objects passing (d), and
-- reads (b), (c) and the index count from the CURRENT handle, as the full walk does. Nothing about
-- bms is cached. What IS cached is (rigged, joint count) per mesh UUID for hasBentoAttachments,
-- whose only consumer was the deleted [MeshVis] dump (reported, not gated).
module Viewer.BentoMeta
  ( BentoOps(..)
  , bentoFullWalk
  , bentoIncrWalk
  ) where

import Control.Monad (forM)
import Data.List (foldl')
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word32)

-- | The reads the recompute needs, per instantiation.
data BentoOps m mid h tex = BentoOps
  { boPeek     :: mid -> m (Maybe h)     -- ^ resident handle for a mesh UUID, if any
  , boIsRigged :: h -> m Bool
  , boJoints   :: h -> m Int             -- ^ only asked when rigged
  , boIndexCnt :: h -> m Word32
  , boBakedIdx :: tex -> Maybe Int       -- ^ baked-sentinel texture -> baked TE index
  }

-- | The historical walk (app/OpenGirl.hs before rung C3): every meshed object, residency
-- tested, 3-4 reads each. Returns (hasBentoAttachments, bakedMeshSizes).
{-# INLINE bentoFullWalk #-}
bentoFullWalk :: Monad m => BentoOps m mid h tex -> [(Maybe mid, [tex])] -> m (Bool, Map.Map Int Int)
bentoFullWalk ops objs = do
  metas <- forM [(mid, texs) | (Just mid, texs) <- objs] $ \(mid, texs) -> do
    mh <- boPeek ops mid
    case mh of
      Just h -> do
        rig <- boIsRigged ops h
        nj  <- if rig then boJoints ops h else pure 0
        ic  <- boIndexCnt ops h
        pure (Just (texs, rig, nj, ic))
      Nothing -> pure Nothing
  let ms  = [m | Just m <- metas]
      hba = any (\(_, rig, nj, _) -> rig && nj >= 74) ms
      bms = Map.fromListWith max
              [ (bi, fromIntegral ic :: Int)
              | (texs, True, _, ic) <- ms
              , t <- texs
              , Just bi <- [boBakedIdx ops t] ]
  pure (hba, bms)

-- | The incremental recompute. Returns (cache', hasBentoAttachments, bakedMeshSizes,
-- newPeeks, sentinelObjs).
--   * (rigged, joint count) is cached per mesh UUID the first time its handle is resident; a
--     steady scene issues no meta reads for it. hasBentoAttachments is answered from the cache.
--   * bakedMeshSizes: only the objects with a baked-sentinel texture, each residency-tested and
--     read (rigged, index count) from its CURRENT handle -- exactly the full walk's inputs.
{-# INLINE bentoIncrWalk #-}
bentoIncrWalk :: (Monad m, Ord mid)
              => BentoOps m mid h tex -> Map.Map mid (Bool, Int) -> [(Maybe mid, [tex])]
              -> m (Map.Map mid (Bool, Int), Bool, Map.Map Int Int, Int, Int)
bentoIncrWalk ops cache0 objs = do
  let meshIds = Set.fromList [mid | (Just mid, _) <- objs]
      unseen  = Set.toList (Set.filter (\m -> not (Map.member m cache0)) meshIds)
  added <- forM unseen $ \mid -> do
    mh <- boPeek ops mid
    case mh of
      Just h -> do
        rig <- boIsRigged ops h
        nj  <- if rig then boJoints ops h else pure 0
        pure (Just (mid, (rig, nj)))
      Nothing -> pure Nothing
  let cache = foldl' (\m (k, v) -> Map.insert k v m) cache0 [kv | Just kv <- added]
      sent  = [ (mid, bis)
              | (Just mid, texs) <- objs
              , let bis = [bi | t <- texs, Just bi <- [boBakedIdx ops t]]
              , not (null bis) ]
  bmsIn <- forM sent $ \(mid, bis) -> do
    mh <- boPeek ops mid
    case mh of
      Just h -> do
        rig <- boIsRigged ops h
        if rig
          then do ic <- boIndexCnt ops h
                  pure [(bi, fromIntegral ic :: Int) | bi <- bis]
          else pure []
      Nothing -> pure []
  let bms = Map.fromListWith max (concat bmsIn)
      hba = any (\m -> case Map.lookup m cache of
                         Just (r, nj) -> r && nj >= 74
                         Nothing      -> False) (Set.toList meshIds)
  pure (cache, hba, bms, length unseen, length sent)
