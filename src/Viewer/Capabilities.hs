{-# LANGUAGE OverloadedStrings #-}
-- | Seed capability → individual capability URLs.
-- POSTs an LLSD XML array of cap names to the seed cap, parses the
-- LLSD XML map response to extract individual capability URLs.
module Viewer.Capabilities
  ( requestCapabilities
  , requestCapabilitiesBounded
  , capsFetchDeadlineUs
  , capsTeleportDeadlineUs
  , requestCapabilitiesOnce
  ) where

import Control.Concurrent (forkFinally, forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, tryTakeMVar)
import Control.Exception (SomeAsyncException(..), SomeException, evaluate, fromException, throwIO, try)
import Control.DeepSeq (force)
import qualified Data.Map.Strict as Map
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Viewer.ReplayHttpClient as HC
import Viewer.HttpErrorText (showHttpError)
import qualified Network.HTTP.Types.Status as HT
import GHC.Clock (getMonotonicTimeNSec)
import System.IO (hFlush, stdout)
import System.Timeout (timeout)

import LLCommon.LLSD
import LLCommon.LLSDSerialize (deserialize)
import Viewer.HttpThrottle (httpLbsCaptured)

-- | Request individual capability URLs from the seed capability.
-- POSTs an LLSD array of capability names, returns a map of name->URL.
-- Tries up to 5 times on 404 / 5xx / error, sleeping 3, 6, 12, 16 s between tries (37 s) and never after the last.
-- If caps still fail, caller should trigger a full re-login.
requestCapabilities :: HC.Manager -> String -> [String] -> IO (Map.Map String String)
requestCapabilities mgr seedCap names = do
  let bodyXML = BS8.pack $ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<llsd>\n<array>\n"
                ++ concatMap (\n -> "<string>" ++ n ++ "</string>\n") names
                ++ "</array>\n</llsd>\n"
  go mgr bodyXML 3 5
  where
    go _mgr _body _delaySec 0 = do
      putStrLn "[Caps] All retries exhausted"
      hFlush stdout
      pure Map.empty
    go mgr body delaySec attemptsLeft = do
      result <- try $ do
        req0 <- HC.parseRequest seedCap
        let req = req0
                  { HC.method = "POST"
                  , HC.requestBody = HC.RequestBodyBS body
                  , HC.requestHeaders =
                      [ ("Content-Type", "application/llsd+xml")
                      , ("Accept", "application/llsd+xml")
                      ]
                  , HC.responseTimeout = HC.responseTimeoutMicro (30 * 1000000)
                  }
        -- httpLbsCaptured tees the request+response into the .nrpcap when
        -- OPENGIRL_NETCAPTURE_PATH is set, so the seed-cap LLSD map response
        -- lands in the capture. NetworkReplay.harvestCapsByName scans
        -- HTTP_RESP bodies for an LLSD map containing known cap names and
        -- merges into rsiCapsByName — populates ExtEnvironment +
        -- EnvironmentSettings + all other caps for replay-mode EEP.
        httpLbsCaptured req mgr
      case result :: Either SomeException (HC.Response LBS.ByteString) of
        -- A kill is not a failed try: an abandoned fetch must end here, not sleep and POST again.
        Left e | Just (SomeAsyncException _) <- fromException e -> throwIO e
        Left e -> do
          putStrLn $ "[Caps] HTTP error: " ++ showHttpError e ++ " (retrying in " ++ show delaySec ++ "s)"
          hFlush stdout
          if attemptsLeft > 1 then threadDelay (delaySec * 1000000) else pure ()   -- F0a: no sleep after the last try
          go mgr body (min 16 (delaySec * 2)) (attemptsLeft - 1)
        Right resp -> do
          let status = HT.statusCode (HC.responseStatus resp)
              bodyBytes = LBS.toStrict (HC.responseBody resp)
          -- R2-21: retry the whole 5xx range (500/504 included), not just
          -- 502/503. A 500 during region spin-up previously fell through to an
          -- immediate empty-caps return → the TP path applied empty caps with no
          -- retry (lost EventQueueGet + InterestList) and login forced a full
          -- re-login. Only fatal 4xx (≠404) should fail fast.
          if status == 404 || (status >= 500 && status < 600)
            then do
              putStrLn $ "[Caps] HTTP " ++ show status ++ " (retrying in " ++ show delaySec ++ "s, " ++ show (attemptsLeft - 1) ++ " left)"
              hFlush stdout
              -- F0a: no sleep after the last try. It bought nothing: the next call only prints "All retries exhausted"
              -- (16 of the walk-in crossing's 54 s frozen frame loop; glassXing1 L11455 -> L11482).
              if attemptsLeft > 1 then threadDelay (delaySec * 1000000) else pure ()
              go mgr body (min 16 (delaySec * 2)) (attemptsLeft - 1)
            else if status < 200 || status >= 300
              then do
                putStrLn $ "[Caps] HTTP " ++ show status
                hFlush stdout
                pure Map.empty
              else do
                -- H8: deserialize + extractCapMap run on the caps-fetch thread
                -- OUTSIDE the HTTP `try` above, over untrusted server data. A
                -- malformed/truncated seed-cap response could throw from a parser
                -- partial or a lazily-forced thunk and crash the thread during
                -- login/TP. Wrap deserialize + the deep-force of the extracted
                -- map in `try` so any throw degrades to an empty map (caller
                -- retries / re-logins) instead of killing the thread.
                outcome <- try (evaluate (force (extractCapMap <$> deserialize bodyBytes)))
                             :: IO (Either SomeException (Either String (Map.Map String String)))
                case outcome of
                  Left ex -> do
                    putStrLn $ "[Caps] LLSD deserialize/parse threw: " ++ show ex
                    hFlush stdout
                    pure Map.empty
                  Right (Left err) -> do
                    putStrLn $ "[Caps] LLSD parse error: " ++ err
                    hFlush stdout
                    pure Map.empty
                  Right (Right caps) -> do
                    putStrLn $ "[Caps] Got " ++ show (Map.size caps) ++ " capabilities"
                    putStrLn $ "[Caps] Names: " ++ show (Map.keys caps)
                    -- [CAPS-INV] the two caps the server-backed outfit work needs (requested since 10-21);
                    -- one line so a run log answers "granted?" without parsing the name list.
                    let grant n = n ++ "=" ++ (if Map.member n caps then "granted" else "absent")
                    putStrLn $ "[CAPS-INV] " ++ unwords (map grant ["InventoryAPIv3", "UpdateAvatarAppearance"])
                    hFlush stdout
                    pure caps

-- | The whole seed fetch (all tries, headers and body) may hold its caller this long: 45 s.
capsFetchDeadlineUs :: Int
capsFetchDeadlineUs = 45 * 1000000

-- | The same limit inside a teleport, where the wait still stops the picture: 20 s. It cuts the last two of the
-- five tries (they start at 21 s and 37 s when the sim answers 404 at once); the EQG health worker carries on
-- from the banked seed, every 2 s and off the render thread.
capsTeleportDeadlineUs :: Int
capsTeleportDeadlineUs = 20 * 1000000

-- | 'requestCapabilities' with a bound on the caller's wait (audit S1-1: a sim that stalled this fetch froze
-- the render thread inside a teleport). Left = the reason there are no caps; Right = the map, already in
-- normal form ('requestCapabilities' gives an empty one when its tries run out).
--
-- Why a worker, and not a timeout around the fetch: a Windows socket read is a blocking foreign call, and an
-- exception thrown at the reading thread lands only when the read returns. That defeats System.Timeout there,
-- http-client's own responseTimeout included. 'takeMVar' is interruptible, so THIS wait does end.
-- (tpcaps-stall-selftest, on Windows.)
--
-- PIN_SOLE_FORCER(domain = this one call's response body, its LLSD parse and the caps map): the worker is the
-- sole forcer. The inputs are forced here before the fork, the result is forced on the worker before it is
-- handed over, and each call has its own box, so an abandoned worker shares no thunk with a later call.
-- The caller keeps its own class (PIN_RENDER on the teleport path) and forces nothing of the domain while it
-- waits. The killer is FREE (ThreadId in, nothing out).
{-# INLINE requestCapabilitiesBounded #-}
requestCapabilitiesBounded :: Int -> HC.Manager -> String -> [String]
                           -> IO (Either String (Map.Map String String))
requestCapabilitiesBounded deadlineUs mgr seedCap0 names0 = do
  (seedCap, names) <- evaluate (force (seedCap0, names0))
  box <- newEmptyMVar
  -- forkFinally: the box is ALWAYS filled, so the caller never waits on a box nobody holds.
  worker <- forkFinally (requestCapabilities mgr seedCap names >>= evaluate . force) (putMVar box)
  waited <- timeout deadlineUs (takeMVar box)
  -- An answer that landed in the same instant as the deadline still counts.
  answer <- maybe (tryTakeMVar box) (pure . Just) waited
  case answer of
    Just (Right caps) -> pure (Right caps)
    Just (Left ex)    -> pure (Left ("seed fetch threw: " ++ take 100 (show ex)))
    Nothing -> do
      let why = "seed fetch exceeded " ++ show (deadlineUs `div` 1000000) ++ " s; abandoned"
      putStrLn ("[Caps] " ++ why)
      hFlush stdout
      -- Never kill from here: killThread blocks its caller until the exception lands ([TPFIX] 2026-11-08,
      -- TeleportHandler Phase 1), which is the very wait this function bounds.
      t0 <- getMonotonicTimeNSec
      _ <- forkIO $ do
        killThread worker
        t1 <- getMonotonicTimeNSec
        putStrLn ("[Caps] abandoned seed fetch: kill delivered ms=" ++ show ((t1 - t0) `div` 1000000))
        hFlush stdout
      pure (Left why)

-- | ONE seed-cap POST, no retry and no sleep (safe for a worker that owns its
-- own cadence). Left = human-readable failure (HTTP status or exception);
-- Right = parsed caps. 30 s response timeout as in 'requestCapabilities'.
requestCapabilitiesOnce :: HC.Manager -> String -> [String]
                        -> IO (Either String (Map.Map String String))
requestCapabilitiesOnce mgr seedCap names = do
  let body = BS8.pack $ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<llsd>\n<array>\n"
                ++ concatMap (\n -> "<string>" ++ n ++ "</string>\n") names
                ++ "</array>\n</llsd>\n"
  result <- try $ do
    req0 <- HC.parseRequest seedCap
    let req = req0
              { HC.method = "POST"
              , HC.requestBody = HC.RequestBodyBS body
              , HC.requestHeaders =
                  [ ("Content-Type", "application/llsd+xml")
                  , ("Accept", "application/llsd+xml")
                  ]
              , HC.responseTimeout = HC.responseTimeoutMicro (8 * 1000000)
              }
    httpLbsCaptured req mgr
  case result :: Either SomeException (HC.Response LBS.ByteString) of
    Left e -> pure (Left ("HTTP error: " ++ take 100 (showHttpError e)))
    Right resp -> do
      let status = HT.statusCode (HC.responseStatus resp)
      if status < 200 || status >= 300
        then pure (Left ("HTTP " ++ show status))
        else do
          outcome <- try (evaluate (force (extractCapMap <$> deserialize (LBS.toStrict (HC.responseBody resp)))))
                       :: IO (Either SomeException (Either String (Map.Map String String)))
          pure $ case outcome of
            Left ex          -> Left ("parse threw: " ++ take 100 (show ex))
            Right (Left err) -> Left ("parse error: " ++ err)
            Right (Right m)  -> Right m

-- | Extract a map of string→string from an LLSD map value.
extractCapMap :: LLSD -> Map.Map String String
extractCapMap (LLSDMap m) = Map.mapMaybe extractString m
  where
    extractString (LLSDString s) = Just s
    extractString _              = Nothing
extractCapMap _ = Map.empty
