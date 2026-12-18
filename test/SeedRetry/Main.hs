-- | seed-retry: the slow seed re-try that runs after a teleport's fast seed tries give up
-- (Duet queue item 140). A scripted seed answers 404 N times, then 200 with EventQueueGet;
-- the event queue must start, and the user hears one plain line if the outage lasts.
-- Virtual clock: a sleep moves the clock, a POST takes no time. No network.
module Main (main) where

import Control.Monad (forM_)
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.List (isInfixOf)
import System.Exit (exitFailure)

import Viewer.SeedRetry

data Run = Run
  { rEnd    :: SeedRetryEnd
  , rPosts  :: [Double]            -- clock time of each POST
  , rGot    :: [Map.Map String String]
  , rLines  :: [(Double, String)]  -- (clock, line) told to the user
  , rFails  :: Int
  }

okCaps, noEqCaps :: Map.Map String String
okCaps   = Map.fromList [("EventQueueGet", "https://sim/eqg"), ("GetTexture", "https://sim/tex")]
noEqCaps = Map.fromList [("GetTexture", "https://sim/tex")]

-- | answers: the seed's replies in order (the last one repeats); stopAfter: srStop says
-- "region changed" once this many POSTs have been made.
run :: [Either String (Map.Map String String)] -> Maybe Int -> IO Run
run answers stopAfter = do
  clock <- newIORef (0 :: Double)
  left  <- newIORef answers
  posts <- newIORef []
  got   <- newIORef []
  tells <- newIORef []
  fails <- newIORef (0 :: Int)
  let sr = SeedRetry
        { srPost = do
            t <- readIORef clock
            modifyIORef' posts (t :)
            as <- readIORef left
            case as of
              [a]      -> pure a
              (a : as') -> writeIORef left as' >> pure a
              []       -> pure (Left "HTTP 404")
        , srSleepUs  = \us -> modifyIORef' clock (+ fromIntegral us / 1e6)
        , srNowSec   = readIORef clock
        , srStop     = do
            n <- length <$> readIORef posts
            pure $ case stopAfter of
              Just k | n >= k -> Just "region changed"
              _               -> Nothing
        , srOnFail   = \_ -> modifyIORef' fails (+ 1)
        , srGotCaps  = \m -> modifyIORef' got (m :)
        , srTellUser = \l -> do t <- readIORef clock
                                modifyIORef' tells ((t, l) :)
        }
  end <- runSeedRetry sr
  Run end <$> (reverse <$> readIORef posts) <*> (reverse <$> readIORef got)
          <*> (reverse <$> readIORef tells) <*> readIORef fails

fourOhFour :: Int -> [Either String (Map.Map String String)]
fourOhFour n = replicate n (Left "HTTP 404") ++ [Right okCaps]

gaps :: [Double] -> [Double]
gaps ts = zipWith (-) (drop 1 ts) ts

main :: IO ()
main = do
  results <- newIORef ([] :: [(String, Bool)])
  let check name b = modifyIORef' results ((name, b) :)
      lostLines r = [l | (_, l) <- rLines r, l == seedRetryLostLine]
      backLines r = [l | (_, l) <- rLines r, l == seedRetryBackLine]

  -- 1. a short hiccup: 404 five times, then 200
  short <- run (fourOhFour 5) Nothing
  check "short hiccup: the event queue starts" (rEnd short == SeedRetryGotQueue)
  check "short hiccup: the fresh caps are handed over once" (rGot short == [okCaps])
  check "short hiccup: six POSTs, five failures" (length (rPosts short) == 6 && rFails short == 5)
  check "short hiccup: the user is not bothered" (null (rLines short))

  -- 2. a longer outage: 404 forty times (over a minute), then 200
  long <- run (fourOhFour 40) Nothing
  check "long outage: the event queue starts" (rEnd long == SeedRetryGotQueue && rGot long == [okCaps])
  check "long outage: exactly one 'stopped working' line" (length (lostLines long) == 1)
  check "long outage: that line comes only after 20 s of failing"
        (all (\(t, l) -> l /= seedRetryLostLine || t >= 20) (rLines long))
  check "long outage: one 'back' line once it works again" (length (backLines long) == 1)
  check "long outage: the 'back' line comes after the 'stopped working' line"
        (map snd (rLines long) == [seedRetryLostLine, seedRetryBackLine])

  -- 3. a very long outage: 404 four hundred times, then 200 (past the old 150-try stop)
  vlong <- run (fourOhFour 400) Nothing
  check "very long outage: the event queue still starts" (rEnd vlong == SeedRetryGotQueue && rGot vlong == [okCaps])
  check "very long outage: still only one 'stopped working' line" (length (lostLines vlong) == 1)
  let ts = rPosts vlong
  check "pace: never faster than one try every 2 s" (all (>= 2) (gaps ts))
  check "pace: never slower than one try every 30 s" (all (<= 30) (gaps ts))
  check "pace: after ten minutes, at most one try every 10 s"
        (all (>= 10) (gaps (filter (>= 600) ts)))

  -- 4. a 200 that lacks EventQueueGet is a failure; the re-try goes on
  noeq <- run (replicate 3 (Right noEqCaps) ++ [Right okCaps]) Nothing
  check "200 without EventQueueGet: counted as a failure, the re-try goes on"
        (rEnd noeq == SeedRetryGotQueue && rFails noeq == 3 && rGot noeq == [okCaps])

  -- 5. the region changes (or a teleport takes the queue) while it is failing
  stopped <- run (fourOhFour 400) (Just 3)
  check "stop: ends without starting a queue" (rEnd stopped == SeedRetryStopped "region changed" && null (rGot stopped))
  check "stop: nothing is sent after it stops" (length (rPosts stopped) == 3)
  stopped0 <- run (fourOhFour 5) (Just 0)
  check "stop before the first try: nothing sent, nothing told"
        (null (rPosts stopped0) && null (rLines stopped0))

  -- 6. the lines are plain words
  check "lines: the 'stopped working' line is plain and says what to do"
        (not (null seedRetryLostLine) && not ("EQG" `isInfixOf` seedRetryLostLine)
         && "log" `isInfixOf` seedRetryLostLine)
  check "lines: the 'back' line is a real line" (not (null seedRetryBackLine))

  rs <- reverse <$> readIORef results
  forM_ rs $ \(n, b) -> putStrLn ((if b then "  ok   " else "  FAIL ") ++ n)
  let bad = length (filter (not . snd) rs)
  if bad == 0
    then putStrLn ("PASS seed-retry (" ++ show (length rs) ++ " checks)")
    else do
      putStrLn ("FAIL seed-retry: " ++ show bad ++ " of " ++ show (length rs))
      exitFailure
