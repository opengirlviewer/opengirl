{-# LANGUAGE OverloadedStrings, BangPatterns #-}
module Main where
import qualified OpenGirl.Env
import Audio.Broadcast.Protocol
import Audio.Broadcast.Meter
import Audio.Broadcast.ClockedPcm
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Aeson
import Control.Monad (unless)
import System.Exit (exitFailure)
check :: String -> Bool -> IO ()
check label ok = unless ok (putStrLn ("FAIL "++label) >> exitFailure)
pcm :: [Int] -> B.ByteString
pcm=BL.toStrict . BB.toLazyByteString . foldMap (BB.int16LE . fromIntegral)
near :: Double -> Double -> Bool
near a b=abs (a-b)<0.0001

-- Two hours of real-frame arrival counts, no giant PCM allocation or wall wait.
-- The same production readiness function is exercised for slower/faster clocks.
clockTrace :: (Bool -> Int -> Int -> Integer -> SourceClock -> SourcePlan)
           -> Integer -> (Integer,Integer,Integer,Int)
clockTrace decide ppm = go 1 0 0 0 0 (SourceClock 0 100000000)
  where
    steps=720000 :: Integer
    block=960
    drain now !pending !emitted !padding !clock = case decide True block pending now clock of
      WaitForPacket -> (pending,emitted,padding,clock)
      _ -> let taken=min block pending
           in drain now (pending-taken) (emitted+fromIntegral taken)
                (padding+fromIntegral (block-taken)) (sourceBlockEmitted now clock)
    go !k !produced !queued !emitted !padding !clock
      | k>steps = (produced,emitted,padding,queued)
      | otherwise =
          let now=k*10000000
              total=div (now*48000*(1000000+ppm)) 1000000000000000
              arrived=fromInteger (total-produced)
              seen=sourcePacketAt now clock
              (q,e,p,c)=drain now (queued+arrived) emitted padding seen
          in go (k+1) total q e p c

-- Deliberate old-policy counterexample: QPC demands another block regardless
-- of whether active source samples have arrived. This must not pass the bars.
qpcCounterexample :: Bool -> Int -> Int -> Integer -> SourceClock -> SourcePlan
qpcCounterexample _ block queued now clock
  | now<sourceSilenceDueNs clock = WaitForPacket
  | queued>=block = CapturedBlock
  | otherwise = IdleSilenceBlock

sourceClockControls :: IO ()
sourceClockControls = do
  let c=newSourceClock 0
  check "active partial block waits beyond20ms" (sourcePlan True 960 959 20000000 c==WaitForPacket)
  check "captured full block needs no clock deadline" (sourcePlan True 960 960 1 c==CapturedBlock)
  check "loopback idle waits60ms" (sourcePlan True 960 0 59999999 c==WaitForPacket)
  check "idle silence admitted explicitly" (sourcePlan True 960 0 60000000 c==IdleSilenceBlock)
  check "capture device never invents idle samples" (sourcePlan False 960 0 100000000 c==WaitForPacket)
  let next=sourceBlockEmitted 60000000 c
  check "idle silence cannot burst without a new deadline" (sourcePlan True 960 0 79000000 next==WaitForPacket)
  check "idle cadence20ms" (sourcePlan True 960 0 80000000 next==IdleSilenceBlock)
  check "real packet resumes source authority" (sourcePlan True 960 480 80000000 (sourcePacketAt 79000000 next)==WaitForPacket)
  mapM_ (\ppm -> do
    let (made,used,padded,pending)=clockTrace sourcePlan ppm
    check ("active clock drift conserves frames "++show ppm) (made==used+fromIntegral pending)
    check ("active clock drift never pads "++show ppm) (padded==0)
    check ("active clock drift bounded partial block "++show ppm) (pending>=0 && pending<960))
    [-50,0,50]
  let (_,_,oldPadding,_)=clockTrace qpcCounterexample (-50)
      (_,_,_,oldQueued)=clockTrace qpcCounterexample 50
  check "NEG old wall-clock policy exposes active silence insertion" (oldPadding>0)
  check "NEG old wall-clock policy accumulates source latency" (oldQueued>960)
  putStrLn "DJ_SOURCE_CLOCK_CPU_PASS active_frame_conservation_no_padding_idle_only_old_policy_negative"

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  sourceClockControls
  let left=pcm [16384,0,(-16384),0]; mono=pcm [8192,8192]
      input=measure 2 left
  check "idle loopback advances silence" (takeBlock 960 2 B.empty==Right (B.replicate 3840 0,B.empty,960))
  check "clock block preserves surplus samples" (takeBlock 1 2 left==Right (B.take 4 left,B.drop 4 left,0))
  check "clock block refuses partial input" (either (const True) (const False) (takeBlock 960 2 (B.singleton 1)))
  let Right (quiet,_,_)=takeBlock 2 2 B.empty
      soloMic=defaultMix{micEnabled=True,micEndpoint="owned-test",micGainDb=0}
  check "mic continues over idle system source" (mixPcm 2 1 soloMic quiet mono==Right (pcm [8192,8192,8192,8192]))
  let sustained=iterate (smoothRms 0.02 silentMeter{rmsL=1,rmsR=0}) silentMeter !! 15
  check "RMS average uses300ms energy response" (near (rmsL sustained) (sqrt (1-exp (-1))) && rmsR sustained==0)
  check "negative stream-health counters cannot hide a worker failure"
    (phaseName (normaliseSnapshot idleSnapshot{snapshotHealth=emptyStreamHealth{pcmPeakBytes=(-1)}})=="Uncertain")
  check "stream health roundtrips without credentials"
    (eitherDecode (encode idleSnapshot{snapshotHealth=emptyStreamHealth{sourceFramesCaptured=960,pcmPeakBytes=3840}})
      == Right (idleSnapshot{snapshotHealth=emptyStreamHealth{sourceFramesCaptured=960,pcmPeakBytes=3840}}))
  check "stereo separation" (near (peakL input) 0.5 && peakR input==0 && near (rmsL input) 0.5)
  check "partial input refusal" (mixPcm 2 1 defaultMix (B.singleton 0) B.empty /= Right B.empty)
  check "unity byte exact" (mixPcm 2 1 defaultMix left B.empty==Right left)
  let cfg=defaultMix{micEnabled=True,micEndpoint="owned-test",micGainDb=0}
  check "mono mic reaches both channels" (mixPcm 2 1 cfg left mono==Right (pcm [24576,8192,(-8192),8192]))
  check "muting preserves source bytes" (mixPcm 2 1 cfg{micMuted=True} left mono==Right left)
  check "missing mic refused" (either (const True) (const False) (mixPcm 2 1 cfg left B.empty))
  check "NaN gain refused" (not (validMix defaultMix{sourceGainDb=0/0}))
  check "huge gain refused" (not (validMix defaultMix{micGainDb=100}))
  check "clip indication" (clipped (measure 1 (pcm [32767,-32768])))
  let secret="private-control-secret"
      request=Start 12 False (Source "System" "owned-test") defaultMix defaultProfile secret
  check "private command roundtrip" (case eitherDecode (encode request) of
    Right (Start 12 False _ _ _ p) -> p==secret; _ -> False)
  check "profiles exclude credentials" (not (B.isInfixOf "private-control-secret" (BL.toStrict (encode [defaultProfile]))))
  check "Alt D default" (hotkeyMatches 0 68 False True False)
  check "autorepeat caller handled, other keys not swallowed" (not (hotkeyMatches 0 65 False True False))
  check "Ctrl D unchanged" (not (hotkeyMatches 0 68 True False False))
  check "Alt F4 unchanged" (not (hotkeyMatches 0 115 False True False))
  check "rebind Shift Alt D" (hotkeyMatches 1 68 False True True && not (hotkeyMatches 1 68 False True False))
  check "rebind Ctrl Alt D" (hotkeyMatches 2 68 True True False)
  check "bad binding returns default" (validHotkey 99==0 && validHotkey (-1)==0)
  check "uncertain broadcast remains visible" (broadcastVisible idleSnapshot{phaseName="Uncertain"})
  check "preparing broadcast remains visible" (broadcastVisible idleSnapshot{phaseName="Preparing"})
  check "unknown worker phase cannot hide broadcast" (broadcastVisible (normaliseSnapshot idleSnapshot{phaseName="unknown future state"}))
  check "invalid meter cannot reach renderer" (inputMeter (normaliseSnapshot idleSnapshot{inputMeter=silentMeter{peakL=0/0}})==silentMeter)
  check "closed broadcast hidden" (not (broadcastVisible idleSnapshot))
  check "failed broadcast stays visible until controller acknowledgement" (broadcastVisible idleSnapshot{sessionId=1,phaseName="Failed"})
  check "enumeration failure is not a broadcast" (not (broadcastVisible idleSnapshot{phaseName="Failed"}))
  putStrLn "DJ_PRODUCT_CPU_PASS meter_gain_mix_mute_clip_profile_secret_hotkey_visibility"
