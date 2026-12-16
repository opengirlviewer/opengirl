-- PCM block selection is driven by captured source frames. The monotonic
-- clock supplies silence only after a system-loopback source has gone idle.
module Audio.Broadcast.ClockedPcm
  ( takeBlock, SourceClock(..), SourcePlan(..), newSourceClock
  , sourcePacketAt, sourcePlan, sourceBlockEmitted ) where
import qualified Data.ByteString as B

data SourceClock = SourceClock
  { sourceLastPacketNs :: !Integer, sourceSilenceDueNs :: !Integer }
  deriving (Eq,Show)
data SourcePlan = WaitForPacket | CapturedBlock | IdleSilenceBlock
  deriving (Eq,Show)
newSourceClock :: Integer -> SourceClock
newSourceClock now=SourceClock now (now+60000000)
sourcePacketAt :: Integer -> SourceClock -> SourceClock
sourcePacketAt now c=c{sourceLastPacketNs=max now (sourceLastPacketNs c)}
sourcePlan :: Bool -> Int -> Int -> Integer -> SourceClock -> SourcePlan
sourcePlan loopback blockFrames queuedFrames now c
  | blockFrames<=0 || queuedFrames<0 = WaitForPacket
  | queuedFrames>=blockFrames = CapturedBlock
  | loopback && now-sourceLastPacketNs c>=60000000
             && now>=sourceSilenceDueNs c = IdleSilenceBlock
  | otherwise = WaitForPacket
sourceBlockEmitted :: Integer -> SourceClock -> SourceClock
sourceBlockEmitted now c=c{sourceSilenceDueNs=now+20000000}

-- Padding is permitted only by the caller's explicit idle-loopback decision.
-- Active-source partial blocks wait for real samples; surplus stays queued.
takeBlock :: Int -> Int -> B.ByteString -> Either String (B.ByteString,B.ByteString,Int)
takeBlock frames channels pending
  | frames<1 || frames>48000 || channels<1 || channels>2 = Left "Invalid PCM block dimensions"
  | mod (B.length pending) (channels*2)/=0 = Left "Partial captured PCM frame"
  | otherwise =
      let wanted=frames*channels*2
          available=min wanted (B.length pending)
          missing=div (wanted-available) (channels*2)
      in Right (B.take wanted pending <> B.replicate (wanted-available) 0,B.drop wanted pending,missing)
