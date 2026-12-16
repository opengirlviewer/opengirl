{-# LANGUAGE BangPatterns, ForeignFunctionInterface #-}
-- PIN_RENDER owns staging, preparation and finish. Readers borrow a bounded
-- immutable generation; acquiring a lease is one attempt, never a render wait.
module Viewer.NativeTextureProjection
 (Projection,Snapshot,Reader,Status(..),newProjection,withInput,stageUpdates,stageRaw
 ,withPrepared,withReader,lookupReader,queueAtReader,queueSize,legacySize
 ,reconcile,readCounters,sameSnapshot) where
import Control.Exception (mask,mask_,finally)
import Control.Monad (when)
import Data.Word
import Foreign
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
import LLCommon.UUID(LLUUID,uuidBytes,uuidFromBytes)
data Projection=Projection !(ForeignPtr ()) !(ForeignPtr Word8) !Word32
data Snapshot=Snapshot !Projection !Word32 !Word64
newtype Reader=Reader Snapshot
data Status=Ready|CapacityHold|LeaseHold|Invalid|Stale deriving(Eq,Show)
foreign import ccall unsafe "rich_projection_create" c_new :: Word32->Word32->Word32->IO(Ptr())
foreign import ccall unsafe "&rich_projection_destroy" c_delete :: FinalizerPtr ()
foreign import ccall unsafe "rich_projection_stage" c_stage :: Ptr()->Word64->Word64->Ptr Word8->Word32->IO Word32
foreign import ccall unsafe "rich_projection_raw" c_raw :: Ptr()->Word64->Word64->Ptr Word8->Word32->IO Word32
foreign import ccall unsafe "rich_projection_prepare" c_prepare :: Ptr()->Ptr Word32->Ptr Word64->IO Word32
foreign import ccall unsafe "rich_projection_finish" c_finish :: Ptr()->Word32->Word64->Word32->IO Word32
foreign import ccall unsafe "rich_projection_acquire" c_acquire :: Ptr()->Word32->Word64->IO Word32
foreign import ccall unsafe "rich_projection_release" c_release :: Ptr()->Word32->Word64->IO Word32
foreign import ccall unsafe "rich_projection_lookup" c_lookup :: Ptr()->Word32->Word64->Ptr Word8->Ptr Float->Ptr Word32->Ptr Word64->IO Word32
foreign import ccall unsafe "rich_projection_queue_at" c_at :: Ptr()->Word32->Word64->Word32->Ptr Word8->IO Word32
foreign import ccall unsafe "rich_projection_queue_size" c_size :: Ptr()->Word32->Word64->IO Word32
foreign import ccall unsafe "rich_projection_legacy_size" c_legacy :: Ptr()->Word32->Word64->IO Word32
foreign import ccall unsafe "rich_projection_reconcile" c_reconcile :: Ptr()->Word32->Word64->Word32->Word32->IO Word32
foreign import ccall unsafe "rich_projection_counters" c_counters :: Ptr()->Ptr Word64->Word32->IO Word32
{-# INLINE decode #-}
decode 1=Ready
decode 2=CapacityHold
decode 3=LeaseHold
decode 5=Stale
decode _=Invalid
{-# INLINE newProjection #-}
newProjection :: Word32->Word32->Word32->IO Projection
newProjection rows versions pending=do
 when(rows==0||rows>1048576||versions<2||versions>256||pending<rows||pending>4194304||
      toInteger pending*56>toInteger(maxBound::Int))(fail "projection capacity")
 raw<-c_new rows versions pending
 when(raw==nullPtr)(fail "projection safe-boundary allocation refused")
 owner<-newForeignPtr c_delete raw
 input<-mallocForeignPtrBytes(fromIntegral pending*56)
 pure(Projection owner input pending)
{-# INLINE withOwner #-}
withOwner (Projection owner _ _) = withForeignPtr owner
{-# INLINE withInput #-}
withInput :: Projection->(Ptr Word8->Word32->IO a)->IO a
withInput (Projection _ input capacity) action=withForeignPtr input(\p->action p capacity)
{-# INLINE stageUpdates #-}
stageUpdates :: Projection->Word64->Word64->Ptr Word8->Word32->IO Status
stageUpdates owner epoch gen p n=withOwner owner(\h->decode <$> c_stage h epoch gen p n)
{-# INLINE stageRaw #-}
stageRaw :: Projection->Word64->Word64->Ptr Word8->Word32->IO Status
stageRaw owner epoch gen p n=withOwner owner(\h->decode <$> c_raw h epoch gen p n)
-- Native finish is outside STM. Masking closes cancellation between accepted
-- Haskell publication and establishing the native current-generation reference.
-- The callback must not mutate native state or wait/retry for a reader.
{-# INLINE withPrepared #-}
withPrepared :: Projection->(Snapshot->IO Bool)->IO (Status,Bool)
withPrepared owner publish=mask_ $ withOwner owner $ \h->
 alloca $ \ps->alloca $ \pt->do
  result<-decode <$> c_prepare h ps pt
  if result/=Ready then pure(result,False) else do
   slot<-peek ps;token<-peek pt
   let snap=Snapshot owner slot token
   flip finally (c_release h slot token >> pure()) $ do
    accepted<-publish snap
    committed<-decode <$> c_finish h slot token(if accepted then 1 else 0)
    when(accepted&&committed/=Ready)(fail "projection generation invariant")
    pure(committed,accepted)
{-# INLINE withReader #-}
withReader :: Snapshot->(Reader->IO a)->IO(Maybe a)
withReader snap@(Snapshot owner slot token) action=mask $ \restore->withOwner owner $ \h->do
 got<-c_acquire h slot token
 if got==0 then pure Nothing else
  finally (Just <$> restore(action(Reader snap))) (c_release h slot token >> pure())
{-# INLINE lookupReader #-}
lookupReader :: Reader->LLUUID->IO(Maybe(Float,Float,Float,Float,Word32,Word64))
lookupReader (Reader(Snapshot owner slot token)) u=withOwner owner $ \h->
 BU.unsafeUseAsCString(uuidBytes u) $ \key->
 allocaArray 4 $ \v->alloca $ \f->alloca $ \identity->do
  found<-c_lookup h slot token(castPtr key)v f identity
  if found==0 then pure Nothing else do
   d<-peekElemOff v 0;r<-peekElemOff v 1;ld<-peekElemOff v 2;lr<-peekElemOff v 3
   flags<-peek f;life<-peek identity
   pure(Just(d,r,ld,lr,flags,life))
{-# INLINE queueAtReader #-}
queueAtReader :: Reader->Word32->IO(Maybe LLUUID)
queueAtReader(Reader(Snapshot owner slot token)) rank=withOwner owner $ \h->allocaBytes 16 $ \p->do
 found<-c_at h slot token rank p
 if found==0 then pure Nothing else uuidFromBytes <$> B.packCStringLen(castPtr p,16)
{-# INLINE queueSize #-}
queueSize :: Reader->IO Word32
queueSize(Reader(Snapshot owner slot token))=withOwner owner(\h->c_size h slot token)
{-# INLINE legacySize #-}
legacySize :: Reader->IO Word32
legacySize(Reader(Snapshot owner slot token))=withOwner owner(\h->c_legacy h slot token)
{-# INLINE reconcile #-}
reconcile :: Reader->Word32->Word32->IO Status
reconcile(Reader(Snapshot owner slot token)) first last=withOwner owner(\h->decode <$> c_reconcile h slot token first last)
{-# INLINE readCounters #-}
readCounters :: Projection->IO [Word64]
readCounters owner=withOwner owner $ \h->allocaArray 11 $ \p->do
 ok<-c_counters h p 11
 if ok==0 then fail "projection counters ABI" else peekArray 11 p
{-# INLINE sameSnapshot #-}
sameSnapshot :: Snapshot->Snapshot->Bool
sameSnapshot (Snapshot(Projection a _ _)s t)(Snapshot(Projection b _ _)u v)=a==b&&s==u&&t==v
