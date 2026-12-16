{-# LANGUAGE OverloadedStrings #-}
-- | Seed capability → individual capability URLs.
-- POSTs an LLSD XML array of cap names to the seed cap, parses the
-- LLSD XML map response to extract individual capability URLs.
module Viewer.Capabilities
  ( requestCapabilities
  , requestCapabilitiesOnce
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try, evaluate)
import Control.DeepSeq (force)
import qualified Data.Map.Strict as Map
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Viewer.ReplayHttpClient as HC
import qualified Network.HTTP.Types.Status as HT
import System.IO (hFlush, stdout)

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
        Left e -> do
          putStrLn $ "[Caps] HTTP error: " ++ show e ++ " (retrying in " ++ show delaySec ++ "s)"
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
    Left e -> pure (Left ("HTTP error: " ++ take 100 (show e)))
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
