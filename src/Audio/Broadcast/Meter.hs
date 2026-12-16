-- PCM16 little-endian meters and bounded gain/microphone mix. No device I/O.
module Audio.Broadcast.Meter (measure, smoothRms, mixPcm) where
import Audio.Broadcast.Protocol
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits
import Data.Int (Int16)
sample :: B.ByteString -> Int -> Double
sample bytes i = fromIntegral (fromIntegral w :: Int16) / 32768
  where w = fromIntegral (B.index bytes i) .|. shiftL (fromIntegral (B.index bytes (i+1))) 8 :: Int
measure :: Int -> B.ByteString -> Meter
measure channels bytes
  | channels < 1 || channels > 2 || mod (B.length bytes) (channels*2) /= 0 = silentMeter
  | B.null bytes = silentMeter
  | otherwise = Meter pl pr (sqrt (sl/n)) (sqrt (sr/n)) clip
  where
    n = fromIntegral (div (B.length bytes) (channels*2))
    (pl,pr,sl,sr,clip) = foldl' step (0,0,0,0,False) [0,channels*2..B.length bytes-1]
    step (al,ar,ql,qr,c) i =
      let l=sample bytes i; r=sample bytes (i+if channels==1 then 0 else 2)
      in (max al (abs l),max ar (abs r),ql+l*l,qr+r*r,c || abs l>=0.99996 || abs r>=0.99996)
-- Mic bytes are aligned by the owning pump. Mono is copied to L/R;
-- incompatible sample rates are refused before streaming, never resampled
-- implicitly. Missing microphone frames are not silently fabricated.
mixPcm :: Int -> Int -> Mix -> B.ByteString -> B.ByteString -> Either String B.ByteString
mixPcm channels micChannels cfg source microphone
  | notElem channels [1,2] || notElem micChannels [1,2] = Left "Unsupported channel layout"
  | not (validMix cfg) = Left "Invalid gain or microphone"
  | mod (B.length source) (channels*2) /= 0 = Left "Partial source frame"
  | micEnabled cfg && B.length microphone /= frames*micChannels*2 = Left "Microphone/source frame mismatch"
  | otherwise = Right . BL.toStrict . BB.toLazyByteString $ foldMap frame [0..frames-1]
  where
    frames=div (B.length source) (channels*2)
    gain x=10 ** (x/20)
    frame i = foldMap (one i) [0..channels-1]
    one i channel =
      let s=sample source ((i*channels+channel)*2)*gain (sourceGainDb cfg)
          m | not (micEnabled cfg) || micMuted cfg = 0
            | micChannels==1 = sample microphone (i*2)
            | channels==1 = (sample microphone (i*4)+sample microphone (i*4+2))/2
            | otherwise = sample microphone ((i*micChannels+channel)*2)
          mixed=max (-1) (min (32767/32768) (s+m*gain (micGainDb cfg)))
      in BB.int16LE (round (mixed*32768))

-- Energy-domain300ms averaging; the displayed RMS tracks sustained level.
-- Peak markers/clipping remain explicitly labelled max-since-reset in the UI.
smoothRms :: Double -> Meter -> Meter -> Meter
smoothRms seconds current previous =
  let a=if seconds<=0 || isNaN seconds || isInfinite seconds then 1 else 1-exp (negate seconds/0.3)
      blend now old=sqrt (max 0 (a*now*now+(1-a)*old*old))
  in current{rmsL=blend (rmsL current) (rmsL previous),rmsR=blend (rmsR current) (rmsR previous)}
