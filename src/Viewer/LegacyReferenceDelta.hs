{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
-- Exact immutable snapshot delta. Shared subtrees are the snapshot's retained
-- change journal: pointer equality is one-sided, never a correctness predicate.
-- Only the render thread examines the already-owned/forced bundle.
module Viewer.LegacyReferenceDelta
  ( snapshotDelta, mergeTexturePriorities, mergeTexturePublication, applyPriorityDelta, withTextureDistances, DemandIndex, emptyDemandIndex, updateDemand, demandValues ) where
import GHC.Exts (isTrue#, reallyUnsafePtrEquality#)
import qualified Data.Map.Strict as M
import qualified Data.Map.Internal as MI
import qualified Data.Set as S
import Data.Word
import LLCommon.UUID (LLUUID,uuidBytes)
import qualified Data.ByteString as BS
import Foreign (Ptr,castPtr,withArrayLen)
import qualified Viewer.TexturePriorityView as PV
import Foreign.C.Types (CFloat)

{-# INLINE same #-}
same :: a -> a -> Bool
same a b = isTrue# (reallyUnsafePtrEquality# a b)

-- Returns removed keys, new/replaced rows, and visited tree nodes. Equal
-- projections (e.g. texture publication only) emit no geometry row. Split aligns
-- rotations without assuming map key == object local ID. First seed/full
-- replacement visits N; an unrelated pubGen publication never participates.
{-# INLINE snapshotDelta #-}
snapshotDelta :: Ord k => (a -> a -> Bool) -> M.Map k a -> M.Map k a
              -> ([k], [(k,a)], Int)
snapshotDelta equal = go
  where
    go !old !new
      | same old new = ([],[],0)
    go MI.Tip new = ([],M.toAscList new,M.size new)
    go old MI.Tip = (M.keys old,[],M.size old)
    go old@(MI.Bin _ ko vo lo ro) (MI.Bin _ kn vn ln rn)
      | ko==kn = join kn (Just vo) vn (go lo ln) (go ro rn)
      | otherwise =
          let (l,v,r)=M.splitLookup kn old
          in join kn v vn (go l ln) (go r rn)
    join k v n (lr,lu,lc) (rr,ru,rc) =
      let changed=case v of Nothing->True;Just o->not(same o n || equal o n)
      in (lr++rr,lu++(if changed then [(k,n)] else [])++ru,lc+rc+1)

type Priority = (Float,Float)
type Bucket = (S.Set (Float,LLUUID),S.Set (Float,LLUUID))
data DemandIndex = DemandIndex
  !(M.Map LLUUID (S.Set LLUUID,Priority))
  !(M.Map LLUUID Bucket)
  !(M.Map LLUUID Priority)
  deriving (Eq,Show)

{-# INLINE emptyDemandIndex #-}
emptyDemandIndex :: DemandIndex
emptyDemandIndex = DemandIndex M.empty M.empty M.empty

{-# INLINE demandValues #-}
demandValues :: DemandIndex -> M.Map LLUUID Priority
demandValues (DemandIndex _ _ values)=values

-- One material's old/new contribution. Shared normal/spec UUIDs contribute once
-- per material; other materials using that UUID retain independent extrema.
{-# INLINE updateDemand #-}
updateDemand :: LLUUID -> Maybe (S.Set LLUUID,Priority) -> DemandIndex -> (DemandIndex,Bool)
updateDemand mid value original@(DemandIndex materials buckets values)
  | M.lookup mid materials==value = (original,False)
  | otherwise =
      let old=M.lookup mid materials
          tids=S.union (maybe S.empty fst old) (maybe S.empty fst value)
          remove bs Nothing=bs
          remove bs (Just(ts,(d,r)))=S.foldl' (\acc tid->
            M.update (\(ds,rs)->let ds'=S.delete(d,mid) ds;rs'=S.delete(r,mid) rs
                                in if S.null ds' then Nothing else Just(ds',rs')) tid acc) bs ts
          add bs Nothing=bs
          add bs (Just(ts,(d,r)))=S.foldl' (\acc tid->
            M.insertWith (\(a,b)(c,e)->(S.union a c,S.union b e))
              tid (S.singleton(d,mid),S.singleton(r,mid)) acc) bs ts
          buckets'=add (remove buckets old) value
          step (!acc,!changed) tid =
            let v=(\(ds,rs)->(fst(S.findMin ds),fst(S.findMax rs))) <$> M.lookup tid buckets'
                acc'=maybe (M.delete tid acc) (\p->M.insert tid p acc) v
            in (acc',changed || M.lookup tid values/=v)
          (values',changed)=S.foldl' step (values,False) tids
          materials'=maybe (M.delete mid materials) (\v->M.insert mid v materials) value
      in (DemandIndex materials' buckets' values',changed)

-- Exact primitive-priority overlay. Caller forces this inside the pump.
{-# INLINE mergeTexturePriorities #-}
mergeTexturePriorities
  :: (M.Map LLUUID Float,M.Map LLUUID Float,S.Set LLUUID,M.Map LLUUID Priority)
  -> PV.Pages LLUUID
  -> M.Map LLUUID Float -> M.Map LLUUID Float -> S.Set LLUUID
  -> [(LLUUID,Maybe Priority)] -> M.Map LLUUID Priority
  -> ((PV.View LLUUID,PV.View LLUUID),S.Set LLUUID)
mergeTexturePriorities old merged d s av delta demand =
  let (maps,changed,_,_)=mergeTexturePublication old merged d s av delta demand
  in (maps,changed)

{-# INLINE mergeTexturePublication #-}
mergeTexturePublication
  :: (M.Map LLUUID Float,M.Map LLUUID Float,S.Set LLUUID,M.Map LLUUID Priority)
  -> PV.Pages LLUUID
  -> M.Map LLUUID Float -> M.Map LLUUID Float -> S.Set LLUUID
  -> [(LLUUID,Maybe Priority)] -> M.Map LLUUID Priority
  -> ((PV.View LLUUID,PV.View LLUUID),S.Set LLUUID,[(LLUUID,(Int,Float))],M.Map LLUUID Float)
mergeTexturePublication (oldDist,oldSize,oldAv,_oldDemand) oldPages baseDist baseSize avatars delta demand =
 let(!deadD,!newD,_)=snapshotDelta(==)oldDist baseDist
    (!deadS,!newS,_)=snapshotDelta(==)oldSize baseSize
    changedAv=if same oldAv avatars then S.empty else S.union(S.difference oldAv avatars)(S.difference avatars oldAv)
    !affected=S.unions[S.fromList(map fst delta++deadD++map fst newD++deadS++map fst newS),changedAv]
    -- Empty class-change set means retain the already-published queue class.
    (!pages,!changed,prices,stamps)=PV.advance baseDist baseSize
       (if S.null changedAv then Nothing else Just avatars) affected demand oldPages
    (!ds,!rs)=PV.fromPages baseDist baseSize pages
 in((ds,rs),changed,prices,stamps)
{-# INLINE applyPriorityDelta #-}
applyPriorityDelta :: Ord k => [(k,Maybe a)] -> M.Map k a -> M.Map k a
applyPriorityDelta delta prior=M.mergeWithKey (\_ _ v->v) id (M.mapMaybe id) prior (M.fromList delta)

-- Shared actual distance-stamp POD serializer; callback is synchronous and
-- pointer lifetimes end here. Tests bind a CPU reader, production binds the
-- unchanged native distance-stamp entry point.
{-# INLINE withTextureDistances #-}
withTextureDistances :: M.Map LLUUID Float -> (Ptr Word8 -> Ptr CFloat -> Int -> IO ()) -> IO ()
withTextureDistances m f
  | M.null m=pure ()
  | otherwise=do
      let buf=BS.concat(map uuidBytes(M.keys m))
          n=M.size m
      if BS.length buf/=16*n then pure () else
        BS.useAsCString buf $ \pu->
          withArrayLen (map realToFrac(M.elems m)::[CFloat]) $ \count pd->
            f(castPtr pu)pd count
