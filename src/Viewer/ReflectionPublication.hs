module Viewer.ReflectionPublication
 ( PublishedReflection(..), ReflectionPublication(..), readReflectionPublication
 , publishReflectionInsert, publishReflectionKill, withReflectionMutation, readReflectionMutation ) where
import Control.Exception (bracket_)
import Data.IORef
import System.IO.Unsafe (unsafePerformIO)
import qualified Data.Map.Strict as M
import Data.Word
import LLCommon.UUID (LLUUID)
import LLMessage.ReflectionProbe90
import Viewer.SceneTypes
import Viewer.ParticlePublication (particleEnqueueEpoch)

data PublishedReflection = PublishedReflection
 { reflectionEpoch :: !Integer, reflectionRevision :: !Integer, reflectionGeneration :: !Integer
 , reflectionUUID :: !LLUUID, reflectionLocalID :: !Word32
 , reflectionParams :: !ReflectionProbe90 } deriving (Eq,Show)
data ReflectionPublication = ReflectionPublication
 { probeEpoch :: !Integer, probeRevision :: !Integer
 , probeSources :: !(M.Map Word32 PublishedReflection)
 , probeRejected :: !Integer, probeLastFailure :: !(Maybe String) } deriving Show
empty e=ReflectionPublication e 0 M.empty 0 Nothing
{-# NOINLINE state #-}
state :: IORef ReflectionPublication
state=unsafePerformIO (newIORef (empty 0))
normalize e s=if probeEpoch s==e then s else empty e
-- Uses the actual scene enqueue/reset epoch, not a second independently reset clock.
-- Render preparation rechecks this epoch and the scene generation after its gather.
readReflectionPublication :: IO ReflectionPublication
readReflectionPublication=do
 e<-particleEnqueueEpoch
 atomicModifyIORef' state $ \s -> let t=normalize e s in (t,t)
-- Called after successful sceneInsert on both queued-live and direct-replay paths.
publishReflectionInsert :: Integer -> SceneObject -> IO ()
publishReflectionInsert e o=do
 current<-particleEnqueueEpoch
 if current/=e then pure () else atomicModifyIORef' state $ \s0 ->
  let s=normalize e s0;lid=soLocalID o
      es=M.update (\old->if reflectionUUID old==soFullID o then Just old else Nothing) lid (probeSources s)
      rev=probeRevision s+1;base=s {probeSources=es,probeRevision=rev}
      reject err=(base {probeSources=M.delete lid es,probeRejected=probeRejected s+1,probeLastFailure=Just err},())
  in case soReflectionExtraParams o of
   Nothing -> (base,())
   Just bytes -> case scanReflectionProbe90 bytes of
    Left err -> reject err
    Right Nothing -> (base {probeSources=M.delete lid es},())
    Right (Just p) | Just old<-M.lookup lid es, reflectionParams old==p -> (base,())
    Right (Just p) -> (base {probeSources=M.insert lid (PublishedReflection e rev (maybe rev reflectionGeneration (M.lookup lid es)) (soFullID o) lid p) es},())
publishReflectionKill :: Integer -> [Word32] -> IO ()
publishReflectionKill e lids=do
 current<-particleEnqueueEpoch
 if current/=e then pure () else atomicModifyIORef' state $ \s0 ->
  let s=normalize e s0 in (s {probeSources=foldr M.delete (probeSources s) lids,probeRevision=probeRevision s+1},())

-- Seqlock-style admission around scene mutation AND role publication. This closes
-- the gap in which scene insertion has returned but its metadata has not yet
-- published. Multiple writers are counted; the barrier never resets with epoch.
{-# NOINLINE mutation #-}
mutation :: IORef (Integer,Int)
mutation=unsafePerformIO (newIORef (0,0))
readReflectionMutation :: IO (Integer,Int)
readReflectionMutation=readIORef mutation
withReflectionMutation :: IO a -> IO a
withReflectionMutation=bracket_
 (atomicModifyIORef' mutation (\(n,k)->((n+1,k+1),())))
 (atomicModifyIORef' mutation (\(n,k)->((n+1,k-1),())))
