-- | Duet 138 (2026-12-17): a sound whose GET fails for a passing reason (a 5xx,
-- the 499 the asset service sends under load, a timeout or a reset) is tried
-- again with backoff, as the Second Life Viewer does for every asset GET
-- (llcorehttp default policy: 5 retries, 1/2/4/5/5 s, httpcommon.cpp
-- isRetryable 499..599 plus transport errors).  A 4xx such as 404 is final at
-- once.  Before this, one failed try marked the sound failed for the session,
-- so it never played again.  Pure; no network.  Exit 0 = PASS.
--
-- Also (2026-12-21): what a downloaded body must look like to become a cache file
-- ('soundProblem'), and which lengths are played ('lengthProblem').  Before this,
-- any body of a 200 was kept and played.
module Main (main) where

import Control.Monad (unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.IORef
import Data.Maybe (isJust)
import System.Exit (exitFailure)
import Test.QuickCheck

import Audio.SoundFetchRetry (SoundTry(..), soundRetryDelay, retrySoundFetch)
import Audio.SoundFile (lengthProblem, maxSoundBytes, soundProblem)

-- | A sound file as far as 'soundProblem' reads it: first page (channels, rate), filler, last page (position).
soundFile :: Int -> Int -> Int -> Int -> BS.ByteString
soundFile channels rate filler samples = BS.concat
  [ BC.pack "OggS\0\2", BS.replicate 20 0, BS.pack [1, 30]
  , BC.pack "\1vorbis\0\0\0\0", BS.pack [fromIntegral channels], le 4 rate, BS.replicate 12 0, BS.pack [0xB8, 1]
  , BS.replicate filler 0x55
  , BC.pack "OggS\0\4", le 8 samples, BS.replicate 12 0, BS.pack [1, 1, 0] ]
  where le n v = BS.pack [fromIntegral (v `div` 256 ^ k) | k <- [0 .. n - 1 :: Int]]

-- | Run retrySoundFetch against a scripted server; returns (tries, pauses, last).
scripted :: [SoundTry] -> IO (Int, [Double], SoundTry)
scripted replies = do
  tries <- newIORef (0 :: Int)
  pauses <- newIORef []
  let oneTry n = do
        modifyIORef' tries (+ 1)
        pure (if n < length replies then replies !! n else last replies)
  final <- retrySoundFetch (\s -> modifyIORef' pauses (s :)) oneTry
  (,,) <$> readIORef tries <*> (reverse <$> readIORef pauses) <*> pure final

main :: IO ()
main = do
  failures <- newIORef (0 :: Int)
  let check name ok = do
        putStrLn ((if ok then "  ok   " else "  FAIL ") ++ name)
        unless ok (modifyIORef' failures (+ 1))

  r1 <- scripted [SoundHttp 503, SoundHttp 503, SoundHttp 200]
  check ("503, 503, 200 -> 3 tries, pauses 1 s then 2 s, got it " ++ show r1)
    (r1 == (3, [1, 2], SoundHttp 200))

  r2 <- scripted [SoundHttp 499, SoundTransport "timeout", SoundHttp 200]
  check ("499, timeout, 200 -> 3 tries, got it " ++ show r2)
    (r2 == (3, [1, 2], SoundHttp 200))

  r3 <- scripted [SoundHttp 502]
  check ("502 every time -> 6 tries (1 + 5 retries), pauses 1,2,4,5,5 " ++ show r3)
    (r3 == (6, [1, 2, 4, 5, 5], SoundHttp 502))

  r4 <- scripted [SoundHttp 404]
  check ("404 -> 1 try, no pause " ++ show r4) (r4 == (1, [], SoundHttp 404))

  r5 <- scripted [SoundHttp 200]
  check ("200 -> 1 try " ++ show r5) (r5 == (1, [], SoundHttp 200))

  let retryable t = case t of
        SoundHttp st -> st >= 499 && st <= 599
        SoundTransport _ -> True
      genTry = oneof [SoundHttp <$> choose (100, 699), pure (SoundTransport "x")]
      prop_gate = forAll (choose (0, 20)) $ \n -> forAll genTry $ \t ->
        let d = soundRetryDelay n t
        in if retryable t && n < 5
             then d == Just (min 5 (2 ^ n))
             else d == Nothing
  res <- quickCheckWithResult stdArgs { maxSuccess = 500, chatty = False } prop_gate
  check ("prop: retry only 499..599 / transport, 5 times, 1-2-4-5-5 s (" ++ show (numTests res) ++ " cases)")
    (isSuccess res)

  let kept = not . isJust . soundProblem
      refused = isJust . soundProblem
      real = soundFile 1 44100 60000 441000
  check "body: a 10 s mono sound is kept" (kept real)
  check "body: 30 s stereo at 48 kHz is kept" (kept (soundFile 2 48000 900000 1440000))
  check "body: empty, a web page, a bare OggS, another codec, a cut first page: refused"
    (all refused [BS.empty, BC.pack ("<html>" ++ replicate 500 ' '), BC.pack ("OggS" ++ replicate 500 '\0')
                 , BS.take 29 real <> BC.pack "OpusHead" <> BS.drop 37 real, BS.take 57 real])
  check "body: 0 or 6 channels, 0 or 4294967295 samples per second: refused"
    (all refused [soundFile 0 44100 0 100, soundFile 6 44100 0 100, soundFile 1 0 0 100, soundFile 1 4294967295 0 100])
  check "body: 120 s is kept, one sample more is refused, so is a position of -1"
    (kept (soundFile 1 44100 0 (120 * 44100)) && refused (soundFile 1 44100 0 (120 * 44100 + 1))
      && refused (soundFile 1 44100 0 (-1)))
  check "body: exactly the size limit is kept, one byte more is refused"
    (let pad k = soundFile 1 44100 (maxSoundBytes - BS.length (soundFile 1 44100 0 1) + k) 1
     in kept (pad 0) && refused (pad 1))
  check "length: 0 (the decoder can't tell), not a number, over 120 s: refused, once and looped"
    (all isJust [lengthProblem looped s | looped <- [False, True], s <- [0, -1, 0 / 0, 1 / 0, 120.01]])
  check "length: 10 ms to 120 s is played, once and looped"
    (not (any isJust [lengthProblem looped s | looped <- [False, True], s <- [0.01, 0.5, 30, 120]]))
  check "length: under 10 ms is played once, but not looped"
    (not (isJust (lengthProblem False 0.005)) && isJust (lengthProblem True 0.005))

  n <- readIORef failures
  if n == 0
    then putStrLn "SOUND_FETCH_RETRY PASS"
    else putStrLn ("SOUND_FETCH_RETRY FAIL (" ++ show n ++ ")") >> exitFailure
