{-# LANGUAGE BangPatterns #-}
module Viewer.ParticlePublication
 ( particleEnqueueEpoch, resetParticlePublication, publishParticleInsert
 , publishParticleKill, readParticlePublication, PublishedParticle(..), ParticlePublication(..)) where
import Data.IORef
import System.IO.Unsafe (unsafePerformIO)
import qualified Data.Map.Strict as M
import qualified Data.ByteString as BS
import Data.Word
import LLCommon.UUID (LLUUID)
import LLMessage.PackedParticle86
import Viewer.SceneTypes

data PublishedParticle = PublishedParticle
 { ppEpoch :: !Integer, ppRevision :: !Integer, ppUUID :: !LLUUID
 , ppLocalID :: !Word32, ppDecoded :: !Decoded86 } deriving (Eq,Show)
data ParticlePublication = ParticlePublication
 { publicationEpoch :: !Integer, publicationRevision :: !Integer
 , publicationSources :: !(M.Map Word32 PublishedParticle)
 , publicationRejected :: !Integer, publicationLastFailure :: !(Maybe String) } deriving (Show)
{-# NOINLINE state #-}
state :: IORef ParticlePublication
state = unsafePerformIO (newIORef (ParticlePublication 0 0 M.empty 0 Nothing))
particleEnqueueEpoch :: IO Integer
particleEnqueueEpoch = publicationEpoch <$> readIORef state
readParticlePublication :: IO ParticlePublication
readParticlePublication = readIORef state
resetParticlePublication :: IO ()
resetParticlePublication = atomicModifyIORef' state $ \s ->
 (s { publicationEpoch=publicationEpoch s+1, publicationSources=M.empty },())
-- Native source capacity is256; reject rather than silently evict another identity.
-- Called only AFTER successful authoritative scene application, outside STM.
publishParticleInsert :: Integer -> SceneObject -> IO ()
publishParticleInsert epoch obj = atomicModifyIORef' state $ \s ->
 if epoch /= publicationEpoch s then (s,()) else
 let lid=soLocalID obj
     es=M.update (\old -> if ppUUID old==soFullID obj then Just old else Nothing) lid (publicationSources s)
     base=s { publicationSources=es, publicationRevision=publicationRevision s+1 }
     reject err=(base { publicationRejected=publicationRejected s+1,publicationLastFailure=Just err },())
 in case soParticleBlock obj of
  Nothing -> (base,())
  Just bytes | BS.null bytes -> (base { publicationSources=M.delete lid es },())
  Just bytes -> case decodeLegacy86 bytes of
   Left err -> reject err
   Right decoded | M.notMember lid es && M.size es>=256 -> reject "particle source capacity256 reached"
   Right decoded | Just old <- M.lookup lid es, ppDecoded old == decoded ->
    -- Ordinary repeated delivery is not a script restart. CRC/bytes are part
    -- of Decoded86 equality; a real changed payload gets a new revision below.
    (base,())
   Right decoded ->
    let rev=publicationRevision s+1
        entry=PublishedParticle epoch rev (soFullID obj) lid decoded
    in (base { publicationRevision=rev,publicationSources=M.insert lid entry es },())
publishParticleKill :: Integer -> [Word32] -> IO ()
publishParticleKill epoch lids = atomicModifyIORef' state $ \s ->
 if epoch /= publicationEpoch s then (s,()) else
 (s { publicationSources=foldr M.delete (publicationSources s) lids, publicationRevision=publicationRevision s+1 },())
