{-# LANGUAGE OverloadedStrings #-}
-- | netcap-privacy-selftest — QuickCheck of the record-time privacy filter in the network capture
-- writer (Duet item 69, 2026-12-13; 'Viewer.NetCapPrivacy' wired into 'Viewer.NetworkCapture').
--
-- MODEL. A random SYNTHETIC session (no real capture, no real names): the viewer's own agent, 1-5
-- other agents with made-up names, objects they own, and a random mix of the records that carry
-- names, chat and IM text: AgentMovementComplete, ChatFromSimulator (agent and object),
-- ChatFromViewer (send), ImprovedInstantMessage in and out, UUIDNameRequest / UUIDNameReply,
-- AgentDataUpdate, ObjectUpdate (avatar with a NameValue name and title, prim with an owner),
-- CoarseLocationUpdate, event-queue ChatterBoxInvitation and DisplayNameUpdate, an HTTP display-name
-- lookup (ids= query, LLSD XML body), a bake-texture fetch (agent id in the path), and "noise"
-- packets of an unknown message that carry already-seen agent ids in binary and text form. UDP
-- datagrams get random zero-coding, reliable and appended-ack flags. Frame markers are interleaved.
--
-- Every session is written TWICE through the real capture writer: once with the filter on (default)
-- and once with OPENGIRL_NETCAP_PRIVACY=0.
--
-- PROPERTIES.
--  (a) NO LEAK. The filtered file holds none of the names, display names, group titles, chat text,
--      IM text or IM binary-bucket text, and no agent UUID in 16-byte or 36-character form (either
--      case), and no person-to-person IM session id (the XOR of two agent ids).
--  (b) CONSISTENT REPLAY. With M = the stand-in map (agents numbered in order of first appearance):
--      every record of the filtered file equals the session with M applied and the text redacted
--      (names become "Avatar P000k" with k = M's index for that agent, chat / IM text becomes
--      empty), record for record, same order, nothing dropped; and the real replay loader
--      ('Viewer.NetworkReplay') loads it, takes the viewer's own agent id from the first
--      AgentMovementComplete as M(self), delivers exactly those UDP and event-queue records, and
--      answers each HTTP request by its filtered URL with the expected body.
--  (c) The offline scrubber ('scrubCapture') turns the unfiltered file into the filtered one
--      (records equal up to timestamps), and is idempotent on a filtered file.
--
-- NEGATIVE CONTROL. Property (a) run on the UNFILTERED file must fail on every session. Exit 0 only
-- when (a), (b), (c) pass and the control fails.
--
-- DOCUMENTED LIMIT (printed, not a pass condition): an agent id that first appears in a field the
-- filter does not know, before any known carrier names it, is written raw.

module Main (main) where

import qualified OpenGirl.Env
import Control.Monad (forM, forM_, unless, when)
import Data.IORef
import Data.List (nub)
import Data.Word (Word16)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.Map.Strict as Map
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeFile, doesFileExist)
import System.Environment (setEnv, unsetEnv)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hFlush, stdout)
import Test.QuickCheck

import LLCommon.LLSD (LLSD(..))
import qualified Viewer.NetCapPrivacy as P
import qualified Viewer.NetworkCapture as NC
import qualified Viewer.NetworkReplay as NR

-- The synthetic session model, record builders, normalised records and the leak search live in
-- app/NetCapSynth.hs (moved unchanged, Duet item 77), shared with the release-copy selftest.
import NetCapSynth

-- ============================================================
-- Driving the real capture writer and the real replay loader
-- ============================================================

-- ============================================================
-- Driving the real capture writer and the real replay loader
-- ============================================================

writeCapture :: FilePath -> Bool -> [Call] -> IO ()
writeCapture path privOn calls = do
  setEnv "OPENGIRL_NETCAPTURE_PATH" path
  if privOn then unsetEnv "OPENGIRL_NETCAP_PRIVACY" else setEnv "OPENGIRL_NETCAP_PRIVACY" "0"
  NC.initCaptureFromEnv
  forM_ calls $ \c -> case c of
    CFrame n -> NC.captureFrameMarker n
    CRecv p  -> NC.captureUdpRecv p
    CSend p  -> NC.captureUdpSend p
    CEqg n b -> NC.captureEqgEvent n b
    CHttp url rb st ct body -> do
      rid <- NC.captureHttpReqAlloc "GET" url rb
      NC.captureHttpResp rid st ct body
  NC.closeCaptureSingleton
  unsetEnv "OPENGIRL_NETCAPTURE_PATH"
  unsetEnv "OPENGIRL_NETCAP_PRIVACY"


data Replayed = Replayed
  { rAgent :: Maybe BS.ByteString
  , rSess  :: Maybe BS.ByteString
  , rUdp   :: [BS.ByteString]
  , rEqg   :: [(String, LLSD)]
  , rHttp  :: [Maybe (Word16, BS.ByteString, Body)]
  }

replayFile :: FilePath -> [String] -> IO (Maybe Replayed)
replayFile path urls = do
  ok <- NR.initReplayFromArgs ["--replay-mode", "--replay-capture", path]
  if not ok then pure Nothing else do
    mi <- NR.getReplayedSessionInfo
    NR.advanceReplayToFrame maxBound
    udp <- drain NR.takeNextReplayUdp
    eqg <- drain NR.takeNextReplayEqg
    hs  <- forM urls $ \u -> fmap (\(st, ct, b) -> (st, ct, body0 ct b)) <$> NR.lookupReplayHttpResponse u
    NR.closeReplaySingleton
    pure $ Just Replayed
      { rAgent = mi >>= NR.rsiAgentId, rSess = mi >>= NR.rsiSessionId
      , rUdp = udp, rEqg = eqg, rHttp = hs }
  where
    drain take' = go []
      where go acc = take' >>= maybe (pure (reverse acc)) (\x -> go (x : acc))


-- ============================================================
-- Properties
-- ============================================================

data Outcome = Outcome
  { oLeaksOn  :: [String]
  , oLeaksOff :: [String]
  , oRecsOk   :: Either String ()
  , oReplayOk :: Either String ()
  , oScrubOk  :: Either String ()
  }

runSession :: FilePath -> Session -> IO Outcome
runSession dir s = do
  let evs   = sEvents s
      m     = standIns evs
      real  = concatMap (render realView) evs
      priv  = concatMap (render (privView m)) evs
      onP   = dir ++ "/on.nrpcap"
      offP  = dir ++ "/off.nrpcap"
  writeCapture onP True real
  writeCapture offP False real
  onB  <- BS.readFile onP
  offB <- BS.readFile offP
  let check lbl cond = if cond then Right () else Left lbl
      recsOk = do
        (hOn, rOn)   <- either (Left . ("filtered file: " ++)) Right (P.parseCapture onB)
        (hOff, rOff) <- either (Left . ("unfiltered file: " ++)) Right (P.parseCapture offB)
        check "header byte 24 marks the filtered file" (BS.index hOn 24 == 1 && BS.index hOff 24 == 0)
        check "unfiltered file reproduces the session record for record (harness)"
              (map normRec rOff == expectedRecs real)
        let got = map normRec rOn; want = expectedRecs priv
        unless (got == want) $ Left (firstDiff got want)
        check "request ids pair responses" (reqIdsPair rOn)
        let idxs = [ k | P.CRUdp _ _ _ p <- rOn, k <- standInsIn p ]
        check "stand-in indices are exactly 1..n" (nub idxs `subsetOf` [1 .. Map.size m])
  rep <- replayFile onP [ u | CHttp u _ _ _ _ <- priv ]
  let replayOk = case rep of
        Nothing -> Left "replay loader refused the filtered file"
        Just r -> do
          check "replay: own agent id = M(self) from the first AgentMovementComplete"
                (rAgent r == Just (vId (privView m) (agId (sSelf s))))
          -- [SESSION-ID] 12-19 (Envy): the session id is a secret now, so replay sees its stand-in
          check "replay: session id = its stand-in M(session)" (rSess r == Just (vId (privView m) (sSess s)))
          check "replay: UDP records delivered = expected filtered records" (rUdp r == [ p | CRecv p <- priv ])
          check "replay: event-queue records delivered = expected" (rEqg r == [ (n, b) | CEqg n b <- priv ])
          check "replay: each filtered URL answers with its expected body"
                (rHttp r == [ Just (st, ct, body0 ct b) | CHttp _ _ st ct b <- priv ])
      scrubOk = do
        (scrubbed, _, _) <- P.scrubCapture offB
        (_, rS)  <- P.parseCapture scrubbed
        (_, rOn) <- P.parseCapture onB
        check "scrub(unfiltered) = filtered, record for record" (map normRec rS == map normRec rOn)
        (again, _, _) <- P.scrubCapture onB
        check "scrub is idempotent on a filtered file" (again == onB)
  pure Outcome { oLeaksOn = leaks s onB, oLeaksOff = leaks s offB
               , oRecsOk = recsOk, oReplayOk = replayOk, oScrubOk = scrubOk }
  where
    subsetOf xs ys = all (`elem` ys) xs

standInsIn :: BS.ByteString -> [Int]
standInsIn p = [ k | i <- [0 .. BS.length p - 16], Just k <- [P.standInIndexOf (BS.take 16 (BS.drop i p))] ]

firstDiff :: [NRec] -> [NRec] -> String
firstDiff got want =
  case [ (i, g, w) | (i, g, w) <- zip3 [0 :: Int ..] got want, g /= w ] of
    ((i, g, w) : _) -> "record " ++ show i ++ " differs:\n  got  " ++ take 600 (show g) ++ "\n  want " ++ take 600 (show w)
    [] -> "record count differs: got " ++ show (length got) ++ ", want " ++ show (length want)

-- ============================================================
-- main
-- ============================================================

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  tmp <- getTemporaryDirectory
  let dir = tmp ++ "/netcap-privacy-selftest"
  createDirectoryIfMissing True dir
  negHits <- newIORef (0 :: Int)
  negRuns <- newIORef (0 :: Int)
  let prop = forAll genSession $ \s -> ioProperty $ do
        o <- runSession dir s
        modifyIORef' negRuns (+ 1)
        unless (null (oLeaksOff o)) (modifyIORef' negHits (+ 1))
        pure $ counterexample (show s) $
          conjoin
            [ counterexample ("(a) LEAK in the filtered file: " ++ show (oLeaksOn o)) (null (oLeaksOn o))
            , counterexample ("(b) " ++ either id (const "") (oRecsOk o)) (oRecsOk o == Right ())
            , counterexample ("(b) " ++ either id (const "") (oReplayOk o)) (oReplayOk o == Right ())
            , counterexample ("(c) " ++ either id (const "") (oScrubOk o)) (oScrubOk o == Right ())
            ]
  putStrLn "netcap-privacy-selftest: (a) no leak, (b) consistent replay, (c) offline scrub = record-time filter"
  hFlush stdout
  r <- quickCheckWithResult stdArgs { maxSuccess = 300, chatty = True } prop
  runs <- readIORef negRuns
  hits <- readIORef negHits
  putStrLn $ "NEGATIVE CONTROL: unfiltered file leaked on " ++ show hits ++ " of " ++ show runs ++ " sessions (must be all)"
  -- Documented limit: an id first seen in an unknown field, before any known carrier, stays raw.
  hole <- orderingHole dir
  putStrLn $ "DOCUMENTED LIMIT (not a pass condition): unknown-field id written before any known carrier "
          ++ (if hole then "is written RAW, as documented" else "was replaced (limit no longer holds; update FINDINGS)")
  forM_ ["on.nrpcap", "off.nrpcap", "hole.nrpcap"] $ \f -> do
    let p = dir ++ "/" ++ f
    forM_ ["", ".idx", ".meshfetch.jsonl", ".rendermaterials.jsonl"] $ \ext -> do
      ex <- doesFileExist (p ++ ext)
      when ex (removeFile (p ++ ext))
  let passed = isSuccess r && hits == runs && runs > 0
  if passed then putStrLn "RESULT: PASS" >> exitSuccess else putStrLn "RESULT: FAIL" >> exitFailure

orderingHole :: FilePath -> IO Bool
orderingHole dir = do
  a <- generate genAgent
  f <- generate genFrm
  let p = dir ++ "/hole.nrpcap"
      noise = CRecv (datagram f (med 250 <> bs "early:" <> bs (agId a)))
      reply = CRecv (datagram f (low 236 <> B.word8 1 <> bs (agId a) <> v1 (z (agFirst a)) <> v1 (z (agLast a))))
  writeCapture p True [noise, reply]
  b <- BS.readFile p
  pure (agId a `BS.isInfixOf` b && not (agFirst a `BS.isInfixOf` b))



