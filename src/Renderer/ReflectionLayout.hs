module Renderer.ReflectionLayout
 ( ProbeKey(..), Revisions(..), Probe(..), Observation(..), withKey, withProbe
 , withPublication, readObservation, initializeObservation, supportedProbe ) where
import Foreign
import qualified Data.ByteString as B
import LLCommon.UUID (LLUUID,uuidBytes,nullUUID)
data ProbeKey=ProbeKey {keyEpoch:: !Word64,keyGeneration:: !Word64,keyUUID:: !LLUUID} deriving(Eq,Ord,Show)
data Revisions=Revisions !Word64 !Word64 !Word64 deriving(Eq,Ord,Show)
data Probe=Probe {probeKey:: !ProbeKey,probeSource:: !Word64,probeLID:: !Word32
 ,probeCenter:: !(Float,Float,Float),probeRadius:: !Float,probeRaw:: !B.ByteString
 ,probeRevisions:: !Revisions} deriving(Eq,Show)
data Observation=Observation
 {obsEpoch:: !Word64,obsObject:: !Word64,obsSource:: !Word64,obsReady:: !Word64
 ,obsCaptured:: !Revisions,obsState:: !Word32,obsStatus:: !Word32,obsMask:: !Word32
 ,obsPublication:: !Word64} deriving(Eq,Show)
supportedProbe p=let ProbeKey e g u=probeKey p;(x,y,z)=probeCenter p in
 e>0 && g>0 && u/=nullUUID && probeSource p>0 && probeLID p>0
 && probeRaw p==B.replicate 9 0 && all (\v->not(isNaN v||isInfinite v)) [x,y,z,probeRadius p] && probeRadius p>0
withZero n action=allocaBytesAligned n 8 $ \p->fillBytes p 0 n >> pokeByteOff p 0 (fromIntegral n::Word32) >> pokeByteOff p 4 (1::Word32) >> action p
putUUID p off u=B.useAsCString (uuidBytes u) $ \s->copyBytes (p `plusPtr` off) s 16
putKey p (ProbeKey e g u)=pokeByteOff p 8 e >> pokeByteOff p 16 g >> putUUID p 24 u
withKey k action=withZero 40 $ \p->putKey p k >> action p
withProbe a action
 | not(supportedProbe a)=ioError(userError "unsupported or invalid reflection probe")
 | otherwise=withZero 128 $ \p->do
  let ProbeKey e g u=probeKey a;Revisions s m v=probeRevisions a;(x,y,z)=probeCenter a
  pokeByteOff p 8 e;pokeByteOff p 16 g;pokeByteOff p 24 (probeSource a);putUUID p 32 u
  pokeByteOff p 48 (probeLID a);pokeByteOff p 52 (1::Word32)
  sequence_ [pokeByteOff p o (f::Float)|(o,f)<-zip [56,60,64,68] [x,y,z,probeRadius a]]
  B.useAsCString (probeRaw a) $ \b->copyBytes (p `plusPtr` 72) b 9
  pokeByteOff p 88 s;pokeByteOff p 96 m;pokeByteOff p 104 v
  action p
withPublication e (Revisions s m v) n action=withZero 48 $ \p->do
 pokeByteOff p 8 e;pokeByteOff p 16 s;pokeByteOff p 24 m;pokeByteOff p 32 v;pokeByteOff p 40 n;action p
initializeObservation p=fillBytes p 0 96 >> pokeByteOff p 0 (96::Word32) >> pokeByteOff p 4 (1::Word32)
readObservation p=do
 size<-peekByteOff p 0::IO Word32;ver<-peekByteOff p 4::IO Word32
 flags<-peekByteOff p 76::IO Word32;reserved<-peekByteOff p 88::IO Word64
 if size/=96 || ver/=1 || flags/=0 || reserved/=0 then ioError(userError "reflection observation layout/reserved mismatch") else pure ()
 e<-peekByteOff p 8;g<-peekByteOff p 16;s<-peekByteOff p 24;r<-peekByteOff p 32
 cr<-Revisions <$> peekByteOff p 40 <*> peekByteOff p 48 <*> peekByteOff p 56
 Observation e g s r cr <$> peekByteOff p 64 <*> peekByteOff p 68 <*> peekByteOff p 72 <*> peekByteOff p 80
