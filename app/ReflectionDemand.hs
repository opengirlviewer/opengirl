{-# LANGUAGE ForeignFunctionInterface #-}
module ReflectionDemand
 ( Header(..), Row(..), Expected(..), Requests(..), readHeader, readRow
 , validate, snapshot, headerBytes,rowBytes,capacity ) where
import Foreign
import Data.Int
import Data.Bits
import qualified Data.ByteString as B
import qualified Data.Set as S
import Control.Concurrent(isCurrentThreadBound)
import Control.Exception(mask_)
import Control.Monad(unless)
import LLCommon.UUID(LLUUID(..),nullUUID)

headerBytes,rowBytes,capacity :: Int
headerBytes=136
rowBytes=128
capacity=2048

data Header=Header
 { hEpoch,hAttempt,hTicket,hPublication,hGeneration,hSource :: !Word64
 , hScene,hTransform,hMaterial,hEnvironment,hFrame,hQpc :: !Word64
 , hCount,hAttempted,hGaps,hFlags :: !Word32
 , hProbe :: !LLUUID } deriving(Eq,Show)
data Row=Row
 { rKind,rReason,rFace,rLOD,rLocalID,rSourceLine :: !Word32
 , rObject,rAsset,rMaterial :: !LLUUID
 , rHandle :: !Word64, rDistance,rRadius :: !Float
 , rOperands :: !Word32 } deriving(Eq,Show)
data Expected=Expected
 { eEpoch,eAttempt,ePublication,eGeneration,eSource :: !Word64
 , eScene,eTransform,eMaterial,eEnvironment :: !Word64
 , eProbe :: !LLUUID } deriving(Eq,Show)
data Requests=Requests
 { textureRequests,meshRequests :: !(S.Set LLUUID)
 , volumeRequests,inspectionRows :: ![Row] } deriving(Eq,Show)

uuidAt p off=LLUUID <$> B.packCStringLen(castPtr(p `plusPtr` off),16)
layout p n=do
 s<-peekByteOff p 0::IO Word32
 v<-peekByteOff p 4::IO Word32
 unless(s==fromIntegral n && v==1)(fail "reflection demand layout/version mismatch")
readHeader :: Ptr a -> IO Header
readHeader p=do
 layout p headerBytes
 Header <$> peekByteOff p 8 <*> peekByteOff p 16 <*> peekByteOff p 24
  <*> peekByteOff p 32 <*> peekByteOff p 40 <*> peekByteOff p 48
  <*> peekByteOff p 56 <*> peekByteOff p 64 <*> peekByteOff p 72 <*> peekByteOff p 80
  <*> peekByteOff p 88 <*> peekByteOff p 96 <*> peekByteOff p 104 <*> peekByteOff p 108
  <*> peekByteOff p 112 <*> peekByteOff p 116 <*> uuidAt p 120
readRow :: Ptr a -> IO Row
readRow p=do
 layout p rowBytes
 z<-peekByteOff p 100::IO Word32
 zs<-mapM (peekByteOff p) [104,112,120]::IO[Word64]
 unless(z==0 && all(==0)zs)(fail "reflection demand reserved bytes nonzero")
 Row <$> peekByteOff p 8 <*> peekByteOff p 12 <*> peekByteOff p 16
  <*> peekByteOff p 20 <*> peekByteOff p 24 <*> peekByteOff p 28
  <*> uuidAt p 32 <*> uuidAt p 48 <*> uuidAt p 64 <*> peekByteOff p 80
  <*> peekByteOff p 88 <*> peekByteOff p 92 <*> peekByteOff p 96

-- Validate the entire coherent copy before deduplicating any request. This is
-- demand admission, never evidence of fetching/residency/cube completion.
validate :: Expected -> Header -> [Row] -> Either String Requests
validate e h rows
 | hEpoch h/=eEpoch e || eEpoch e==0 = Left "StaleEpoch"
 | hAttempt h==0 || (eAttempt e/=0 && hAttempt h/=eAttempt e) = Left "StaleAttempt"
 | hTicket h==0 = Left "MissingPreparationTicket"
 | hPublication h/=ePublication e || hGeneration h/=eGeneration e || hSource h/=eSource e
   || hProbe h/=eProbe e || hProbe h==nullUUID = Left "StaleProbePublication"
 | hScene h/=eScene e || hTransform h/=eTransform e || hMaterial h/=eMaterial e
   || hEnvironment h/=eEnvironment e = Left "StaleRevisions"
 | hFlags h .&. complement 31 /=0 = Left "UnknownFlags"
 | hFlags h .&. 26 /=0 = Left "OverflowStaleOrUnresolvedIdentity"
 | hFlags h .&. 1 ==0 = Left "IncompleteDemandCopy"
 | hCount h>fromIntegral capacity || hAttempted h/=hCount h || fromIntegral(hCount h)/=length rows = Left "IncompleteRowExtent"
 | hFlags h .&. 4 /=0 && not(null rows) = Left "PreparationOKWithUnsatisfiedRows"
 | otherwise = do
    mapM_ rowValid rows
    pure(Requests (S.fromList[rAsset r|r<-rows,rKind r==1,rReason r==10])
                  (S.fromList[rAsset r|r<-rows,rKind r==2,rReason r==20])
                  [r|r<-rows,(rKind r,rReason r)==(5,53)]
                  [r|r<-rows,not((rKind r,rReason r) `elem` [(1,10),(2,20),(5,53)])])
 where
  rowValid r
   | rFace r>5 || rLocalID r==0 || rObject r==nullUUID = Left "UnresolvedRowIdentity"
   | rLOD r/=maxBound && rLOD r>3 = Left "InvalidSelectedLOD"
   | rOperands r .&. complement 1 /=0 = Left "UnknownOperandFlags"
   | rOperands r .&. 1 /=0 && (not(all finite[rDistance r,rRadius r]) || rDistance r<0 || rRadius r<=0) = Left "InvalidSelectionOperands"
   | rOperands r==0 && (rDistance r/=0 || rRadius r/=0) = Left "UnobservedOperandsNonzero"
   | (rKind r,rReason r) `notElem` [(1,10),(2,20),(2,21),(2,22),(2,23),(3,30),(4,40),(5,50),(5,53)] = Left "UnsupportedReasonTuple"
   | rReason r==53 && (rAsset r/=nullUUID || rLOD r/=maxBound || rHandle r/=0) = Left "InvalidGeneratedVolumeOperands"
   | rKind r `elem` [1,2] && rAsset r==nullUUID = Left "MissingAssetIdentity"
   | rReason r `elem` [20,21,22] && rLOD r/=maxBound = Left "SelectionNotReached"
   | rReason r `elem` [10,20] && rHandle r/=0 = Left "MissingLookupWithHandle"
   | otherwise = Right ()
  finite f=not(isNaN f || isInfinite f)

foreign import ccall safe "renderer_reflection_demand_snapshot_v1"
 rawSnapshot :: Word64 -> Word64 -> Ptr () -> Ptr () -> Word32 -> IO Int32
-- Fixed262,280 bytes caller storage, aligned8. Never parse rows after API failure.
-- Native header-only CAPACITY/error result is retained as raw bytes, not a list.
snapshot :: Word64 -> Word64 -> IO (Int32,B.ByteString,Either String (Header,[Row]))
snapshot epoch attempt=mask_ $ do
 bound<-isCurrentThreadBound
 unless bound(fail "reflection demand snapshot requires bound OS thread")
 allocaBytesAligned headerBytes 8 $ \hp -> allocaBytesAligned (capacity*rowBytes) 8 $ \rp -> do
  fillBytes hp 0 headerBytes
  fillBytes rp 0 (capacity*rowBytes)
  pokeByteOff hp 0 (136::Word32);pokeByteOff hp 4 (1::Word32)
  rc<-rawSnapshot epoch attempt hp rp (fromIntegral capacity)
  raw<-B.packCStringLen(castPtr hp,headerBytes)
  if rc/=0 then pure(rc,raw,Left "NativeCopyUnavailable") else do
   h<-readHeader hp
   if hCount h>fromIntegral capacity || hAttempted h/=hCount h || hFlags h .&. 26/=0 || hFlags h .&. 1==0
    then pure(rc,raw,Left "IncompleteOverflowStaleOrUnresolvedCopy")
    else do
     rows<-mapM (readRow . (rp `plusPtr`) . (*rowBytes)) [0..fromIntegral(hCount h)-1]
     pure(rc,raw,Right(h,rows))
