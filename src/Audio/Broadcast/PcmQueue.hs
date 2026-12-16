-- | Bounded PCM16 queue between capture and conversion/encoding.
-- A full queue never waits on the consumer. The controller must surface its
-- dropped-frame count; it must not call a lossy broadcast a clean stream.
module Audio.Broadcast.PcmQueue
  ( PcmQueue, PushResult(..), QueueStats(..)
  , newPcmQueue, tryPushPcm, readPcm, closePcmQueue, pcmQueueStats
  ) where

import Audio.Broadcast.Config (Mp3Profile, sampleRate, channels)
import Control.Concurrent.STM
import qualified Data.ByteString as B
import qualified Data.Sequence as S

data PushResult = Enqueued | Full | Closed | InvalidPcmAlignment
  deriving (Eq, Show)
data QueueStats = QueueStats
  { queuedFrames :: !Int, capacityFrames :: !Int
  , overflowFrames :: !Integer, discardedOnCloseFrames :: !Integer
  , highWaterFrames :: !Int, queueClosed :: !Bool
  } deriving (Eq, Show)
data State = State !(S.Seq B.ByteString) !QueueStats
data PcmQueue = PcmQueue !Int !(TVar State)

-- | Milliseconds of buffering. Duration is capped at two seconds; callers
-- cannot accidentally turn a paused encoder into an unbounded recording.
newPcmQueue :: Mp3Profile -> Int -> IO (Maybe PcmQueue)
newPcmQueue profile durationMs
  | durationMs < 1 || durationMs > 2000 = pure Nothing
  | otherwise = do
      let frames = (sampleRate profile * durationMs + 999) `div` 1000
          stats = QueueStats 0 frames 0 0 0 False
      state <- newTVarIO (State S.empty stats)
      pure (Just (PcmQueue (channels profile * 2) state))

tryPushPcm :: PcmQueue -> B.ByteString -> STM PushResult
tryPushPcm (PcmQueue stride ref) bytes = do
  State chunks stats <- readTVar ref
  let count = B.length bytes
      frames = count `div` stride
  if queueClosed stats then pure Closed
  else if count `mod` stride /= 0 then pure InvalidPcmAlignment
  else if count == 0 then pure Enqueued
  else if frames > capacityFrames stats - queuedFrames stats
    then do
      writeTVar ref (State chunks stats {overflowFrames=overflowFrames stats + toInteger frames})
      pure Full
    else do
      -- Own exactly the accepted bytes, not a slice retaining a large producer
      -- buffer. The strict sequence element forces the bounded copy now.
      let copied = B.copy bytes
          size = B.length copied
          occupied = queuedFrames stats + frames
      size `seq` writeTVar ref (State (chunks S.|> copied)
        stats {queuedFrames=occupied, highWaterFrames=max occupied (highWaterFrames stats)})
      pure Enqueued

-- | Blocks only the consumer. A close wakes a waiting reader and discards all
-- queued audio so stopping/reconnecting cannot replay stale sound.
readPcm :: PcmQueue -> STM (Maybe B.ByteString)
readPcm (PcmQueue stride ref) = do
  State chunks stats <- readTVar ref
  case S.viewl chunks of
    bytes S.:< rest -> do
      writeTVar ref (State rest stats {queuedFrames=queuedFrames stats - B.length bytes `div` stride})
      pure (Just bytes)
    S.EmptyL | queueClosed stats -> pure Nothing
             | otherwise -> retry

closePcmQueue :: PcmQueue -> STM ()
closePcmQueue (PcmQueue _ ref) = do
  State _ stats <- readTVar ref
  writeTVar ref (State S.empty stats
    { queuedFrames=0, queueClosed=True
    , discardedOnCloseFrames=discardedOnCloseFrames stats + toInteger (queuedFrames stats) })

pcmQueueStats :: PcmQueue -> STM QueueStats
pcmQueueStats (PcmQueue _ ref) = do
  State _ stats <- readTVar ref
  pure stats
