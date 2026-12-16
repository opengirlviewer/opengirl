module Viewer.ChildScene
 ( ChildScene, newChildScene, admitSceneOffer, retireSceneLease, childLeaseActive
 , childSceneInsert, childSceneKill, childSceneTerse, childSceneSnapshot, stopChildScene
 , rehomeChildScene ) where

import Viewer.ChildRegionState
import Viewer.ChildObjectState
import Viewer.SceneRegionGuard
import Viewer.SceneTypes
import Viewer.SceneFFI
import Viewer.TextureAnimPublication
import Audio.LoopSoundIndex (publishLoopSoundInsert, publishLoopSoundKill)
import Viewer.ParticlePublication
import Viewer.ReflectionPublication
import LLCommon.UUID (LLUUID(..))
import LLPrimitive.TextureEntry (LLTextureEntry)
import Control.Exception (onException)
import Control.Monad (forM_,when,foldM)
import Data.IORef
import Data.Word
import qualified Data.Map.Strict as M

data State = State !Registry !ObjectLedger !Integer
data ChildScene = ChildScene !(IORef State) !(IORef (M.Map Word32 PrimLight))
failIO = ioError . userError

-- Caller installs this before any receiver or synthetic scene writer starts.
-- Publication epoch is captured independently from the nonzero circuit epoch.
newChildScene :: Word64 -> Word64 -> IORef (M.Map Word32 PrimLight) -> IO ChildScene
newChildScene epoch home lights = do
 r<-either failIO pure (beginEpoch epoch home)
 p<-particleEnqueueEpoch
 ref<-newIORef(State r emptyLedger p)
 let scene=ChildScene ref lights
 installRegionGuard (homeMutation scene)
 pure scene

removeRaw :: ChildScene -> Integer -> [Word32] -> IO ()
removeRaw _ _ [] = pure ()
removeRaw (ChildScene _ lights) epoch ids = withReflectionMutation $ do
 childSceneRemoveBatchRaw ids
 publishParticleKill epoch ids
 publishTextureAnimKill epoch ids
 publishLoopSoundKill epoch ids
 publishReflectionKill epoch ids
 atomicModifyIORef' lights (\m->(foldr M.delete m ids,()))

-- Registry invalidation precedes native removal; any failure remains fail-closed.
homeMutation :: ChildScene -> HomeSceneOp -> IO ()
homeMutation s@(ChildScene ref _) op = do
 State r b p<-readIORef ref
 case op of
  HomeSceneClear -> do
   writeIORef ref (State emptyRegistry emptyLedger p)
   removeRaw s p (M.elems(aliases r))
  -- Every ordinary home local ID sits far below the reserved child alias range,
  -- and reserveHome is the identity for those. Skipping the fold keeps this hook
  -- -- which now runs on EVERY home scene write, because child regions are on by
  -- default -- off the per-object cost of a Map rewrite it would then discard.
  HomeLocalIDs ids | all (< 0xf0000000) ids -> pure ()
  HomeLocalIDs _ | registryEpoch r==0 -> pure ()
  HomeLocalIDs ids -> do
   (r1,gone,dead)<-either failIO pure $ foldM step (r,[],[]) (filter(/=0)ids)
   let b1=foldl forgetLease b dead
   writeIORef ref(State r1 b1 p)
   removeRaw s p gone
 where
 step (r,ids,ls) lid=do
  (r1,more,dead)<-reserveHome r lid
  pure(r1,ids++more,ls++dead)

-- End this initial-child scope without imposing its identity guard on later
-- home-only sessions. Old child leases become invalid before native removals.
stopChildScene :: ChildScene -> IO ()
stopChildScene s@(ChildScene ref _) = withChildSceneOp $ do
 State r _ p<-readIORef ref
 writeIORef ref(State emptyRegistry emptyLedger p)
 removeRaw s p(M.elems(aliases r))

-- Re-bind this scene to a NEW home region after a teleport or a circuit reset.
-- Everything the previous home admitted is invalidated and removed from the
-- native scene FIRST, so no child object and no old lease can survive into the
-- new home's namespace. The publication epoch is re-read because the teleport
-- scene flush bumps it; carrying the stale one would reject every later insert.
-- The new epoch/home is validated before anything is torn down, so a bad re-home
-- request leaves the scene parked rather than half-armed.
rehomeChildScene :: ChildScene -> Word64 -> Word64 -> IO ()
rehomeChildScene s@(ChildScene ref _) epoch home = withChildSceneOp $ do
 r1<-either failIO pure (beginEpoch epoch home)
 State r _ p<-readIORef ref
 writeIORef ref(State emptyRegistry emptyLedger p)
 removeRaw s p(M.elems(aliases r))
 q<-particleEnqueueEpoch
 writeIORef ref(State r1 emptyLedger q)

admitSceneOffer :: ChildScene -> Word64 -> Offer -> IO (Either String (Lease,Bool))
admitSceneOffer (ChildScene ref _) epoch offer = withChildSceneOp $ do
 State r b p<-readIORef ref
 case admitOffer r epoch offer of
  Left e->pure(Left e)
  Right(r1,l,fresh)->writeIORef ref(State r1 b p)>>pure(Right(l,fresh))

retireUnlocked :: ChildScene -> Lease -> IO ()
retireUnlocked s@(ChildScene ref _) lease = do
 State r b p<-readIORef ref
 when (validLease r lease) $ do
  let(r1,removed)=retireLease r lease
  writeIORef ref(State r1 (forgetLease b lease) p)
  removeRaw s p removed

retireSceneLease :: ChildScene -> Lease -> IO ()
retireSceneLease s lease = withChildSceneOp (retireUnlocked s lease)

childLeaseActive :: ChildScene -> Lease -> IO Bool
childLeaseActive (ChildScene ref _) lease = withChildSceneOp $ do
 State r _ p<-readIORef ref
 now<-particleEnqueueEpoch
 pure(now==p && validLease r lease)

childSceneSnapshot :: ChildScene -> IO (Registry,ObjectLedger)
childSceneSnapshot (ChildScene ref _) = withChildSceneOp $ do
 State r b _<-readIORef ref
 pure(r,b)

-- The original UUID/shape/TE remain unchanged. Only native localID/parent
-- namespace and a root's region-origin translation differ from wire values.
childSceneInsert :: ChildScene -> Lease -> Word32 -> SceneObject -> Maybe PrimLight -> IO (Either String Word32)
childSceneInsert s@(ChildScene ref lights) lease seqNo obj light = withChildSceneOp $ do
 State r b p<-readIORef ref
 now<-particleEnqueueEpoch
 parentReady<-if soParentID obj==0 then pure True else
  case (M.lookup (offerHandle(leaseOffer lease),soParentID obj)(entries b),
        M.lookup (offerHandle(leaseOffer lease),soParentID obj)(aliases r)) of
   (Just entry,Just parentAlias)->do
    found<-sceneGetObject parentAlias
    let LLUUID parentUUID=entryUUID entry
    pure(maybe False (\c->csoFullId c==parentUUID && csoLocalId c==parentAlias) found)
   _->pure False
 if now/=p then pure(Left "child publication epoch changed") else
  if not parentReady then pure(Left "child parent not ready") else
  case planInsert r b lease seqNo (soLocalID obj) (soFullID obj) (soParentID obj) of
   Left e->pure(Left e)
   Right(r1,b1,lid,parent,removed)->case translatedPosition r lease (soParentID obj) (soPosX obj,soPosY obj,soPosZ obj) of
    Left e->pure(Left e)
    Right(x,y,z)->do
     existing<-sceneFindByUUID(soFullID obj)
     occupied<-sceneGetObject lid
     let owned= M.lookup (offerHandle(leaseOffer lease),soLocalID obj)(aliases r)==Just lid
     if existing/=0 && existing/=lid then pure(Left "child UUID already belongs to another scene identity") else
      if not owned && maybe False (const True) occupied then pure(Left "child alias occupied before insertion") else do
       let mapped=obj {soLocalID=lid,soParentID=parent,soPosX=x,soPosY=y,soPosZ=z}
       -- Retain the planned namespace before calling native code so exceptional
       -- cleanup knows every possibly reached identity. Publication follows readback.
       writeIORef ref(State r1 b1 p)
       (withReflectionMutation $ do
         removeRaw s p removed
         childSceneInsertRaw mapped
         actual<-sceneGetObject lid
         let LLUUID expectedUUID=soFullID obj
         let matches c = csoFullId c==expectedUUID && csoLocalId c==lid
                      && csoParentId c==parent
                      && (csoPosX c,csoPosY c,csoPosZ c)==(x,y,z)
                      && (csoScaleX c,csoScaleY c,csoScaleZ c)==(soScaleX obj,soScaleY obj,soScaleZ obj)
         when (maybe True (not . matches) actual)
              (failIO "child scene identity/parent/position/scale readback mismatch")
         publishParticleInsert p mapped
         publishTextureAnimInsert p mapped
         publishLoopSoundInsert p mapped
         publishReflectionInsert p mapped
         atomicModifyIORef' lights $ \m->(maybe (M.delete lid m) (\l->M.insert lid l m) light,())
         pure(Right lid)) `onException` retireUnlocked s lease

childSceneKill :: ChildScene -> Lease -> Word32 -> [Word32] -> IO (Either String ())
childSceneKill s@(ChildScene ref _) lease seqNo ids = withChildSceneOp $ do
 State r b p<-readIORef ref
 now<-particleEnqueueEpoch
 if now/=p then pure(Left "child publication epoch changed") else
  case planKill r b lease seqNo ids of
   Left e->pure(Left e)
   Right(r1,b1,removed)->do
    writeIORef ref(State r1 b1 p)
    (removeRaw s p removed>>pure(Right ())) `onException` retireUnlocked s lease

-- Terse never establishes a UUID. It can update only a full identity admitted
-- on this lease, and its packet sequence must be newer than that identity.
childSceneTerse :: ChildScene -> Lease -> Word32 -> Word32 -> [Float]
                -> [LLUUID] -> [LLTextureEntry] -> IO (Either String ())
childSceneTerse s@(ChildScene ref _) lease seqNo wire values tex faces = withChildSceneOp $ do
 State r b p<-readIORef ref
 now<-particleEnqueueEpoch
 let h=offerHandle(leaseOffer lease);key=(h,wire)
 if not(validLease r lease) || now/=p then pure(Left "stale child terse lease") else
  case (M.lookup key(entries b),M.lookup key(aliases r),values) of
   (Just entry,Just lid,[px,py,pz,vx,vy,vz,rx,ry,rz,rw,ax,ay,az])
    | all (\v->not(isNaN v||isInfinite v)) values
    , maybe True (newerSequence seqNo) (M.lookup key(stamps b)) ->
     case translatedPosition r lease (entryParent entry)(px,py,pz) of
      Left e->pure(Left e)
      Right(x,y,z)->do
       let b1=b {entries=M.insert key(entry {entrySequence=seqNo})(entries b),stamps=M.insert key seqNo(stamps b)}
       writeIORef ref(State r b1 p)
       (withReflectionMutation $ do
         childSceneUpdateTerseRaw lid x y z vx vy vz rx ry rz rw ax ay az
         when (not(null faces) || not(null tex))(childSceneUpdateTEByLidRaw lid tex faces)
         actual<-sceneGetObject lid
         let LLUUID expectedUUID=entryUUID entry
             matches c=csoFullId c==expectedUUID && csoLocalId c==lid
                    && (csoPosX c,csoPosY c,csoPosZ c)==(x,y,z)
         when(maybe True(not . matches)actual)(failIO "child terse readback mismatch")
         pure(Right ())) `onException` retireUnlocked s lease
   _->pure(Left "child terse lacks current full identity or is stale/malformed")
