{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | EventQueueGet long-poll client.
-- Modern SL sims send many messages (including ParcelProperties) via HTTP
-- long-poll instead of UDP. The viewer POSTs to the EventQueueGet capability
-- URL and the sim holds the connection until events are available.
module Viewer.EventQueue
  ( EQCallback(..)
  , runEventQueue
  -- HC#3.3 synchronous-replay-processing: OpenGirl.hs constructs a
  -- replay-mode handler closure that synthesizes the same LLSDMap envelope
  -- as the long-poll branch and routes through dispatchOne.
  , dispatchOne
  , selectTeleportFailureReason
  ) where

import Viewer.LaunchManifest (maskAvatarName, maskGroupId, redactCapUrl, redactStreamUrl)
import Control.Concurrent (threadDelay, forkIO)
import Control.DeepSeq (force)
import Control.Exception (SomeException, SomeAsyncException, try, fromException, finally, throwIO)
import Control.Monad (when, unless)
import Data.IORef
import Data.Maybe (fromMaybe)
import System.Timeout (timeout)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTime)
import Numeric (showHex)
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import qualified Viewer.ReplayHttpClient as HC
import Viewer.HttpErrorText (showHttpError)
import qualified Network.HTTP.Types.Status as HT
import System.IO (hFlush, stdout)

import LLCommon.LLSD
import LLCommon.LLSDSerialize (deserialize)
import LLCommon.UUID (uuidToString, nullUUID)
import LLMessage.RegionHandle (regionHandleFromBinary)
import qualified Viewer.NetworkCapture as NetCap
import qualified Viewer.NetworkReplay as NetReplay
import Viewer.InventoryDirty (notifyInventoryDirty)
import Viewer.ParcelMusicCore (markUnreadNumbers, ParcelGeneral, parcelGeneralFromReply, generalSummary, replyIsOwnLand)
import Viewer.ParcelMusicTap (offerParcelReply)
import qualified Viewer.CircuitHealth as CH
import Viewer.TeleportFailurePolicy (selectTeleportFailureReason)
import qualified Data.Map.Strict as MapL

-- | Callbacks for events received via EventQueueGet.
data EQCallback = EQCallback
  { eqOnChildEvent :: !(String -> LLSD -> IO ())
  , eqOnParcelProperties :: !(Int -> String -> String -> String -> ParcelGeneral -> IO ())
    -- ^ localID, parcelName, parcelDesc, musicURL, About Land's General fields (forced)
  , eqOnTeleportFinish   :: !(String -> Int -> Word64 -> String -> Int -> Int -> IO ())
    -- ^ simIP, simPort, regionHandle, seedCap, simAccess, teleportFlags
  , eqOnTeleportLocal    :: !(Float -> Float -> Float -> Float -> Float -> Float -> Int -> IO ())
    -- ^ posX, posY, posZ, lookAtX, lookAtY, lookAtZ, teleportFlags (same-region TP)
  , eqOnTeleportFailed   :: !(String -> String -> IO ())
    -- ^ display reason (human sentence, else the alert token), alert token
  , eqOnGenericMessage    :: !(LLSD -> IO ())
    -- ^ Raw GSM body — CallbackWiring handles method dispatch + scene graph write
  , eqOnChatterBoxInvitation :: !(String -> String -> String -> String -> Int -> IO ())
    -- ^ sessionID, fromID, fromName, message, dialogType
  , eqOnChatterBoxSessionStart :: !(String -> Bool -> IO ())
    -- ^ sessionID, success
  , eqOnChatterBoxSessionEvent :: !(String -> String -> String -> Bool -> IO ())
    -- ^ sessionID, event, error code, success
  , eqOnChatterBoxAgentListUpdate :: !(String -> [(String, String)] -> IO ())
    -- ^ sessionID, [(agentID, transition "ENTER"/"LEAVE")]
  , eqOnCrossedRegion    :: !(String -> Int -> Word64 -> String -> Int -> IO ())
    -- ^ simIP, simPort, regionHandle, seedCap, simAccess
  , eqOnObjectAnimation  :: !(String -> [(String, Int)] -> IO ())
    -- ^ objectID (UUID string), [(animID string, sequenceID)]
  , eqOnAgentGroupDataUpdate :: !([(String, String)] -> IO ())
    -- ^ The agent's AUTHORITATIVE group list: [(groupID string, groupName)].
    -- Sent after login and again on every membership change. The login
    -- reply's @group-list@ is only a seed and is often partial, so this
    -- REPLACES the list rather than merging into it.
  }

-- | Run the EventQueueGet long-poll loop. Blocks until the stop ref is False
-- or the capability becomes unreachable. Should be run in a forked thread.
-- Takes its OWN stop ref (not shared) so old loops can be stopped independently.
--
-- 2026-08-02 wedge rework (see memory/HANDOFF_PARTIAL_DELIVERY_2026-08-02.md):
--   * `label` tags every line this loop prints — the wedged-session log had
--     three interleaved anonymous loops and attribution cost half the forensics.
--   * The loop now RELEASES its queue (final POST with done=true, the LL
--     protocol's teardown handshake) on every exit path except queue-dead.
--     Before, teardown just abandoned the long-poll: the origin sim kept our
--     queue (and an outstanding poll) alive through the next teleport's
--     arrival handshake, and on TP #4 the destination invalidated the fresh
--     session — presence died grid-side (IMs → email) while UDP zombie-streamed.
--   * TeleportFinish/CrossedRegion SELF-TERMINATE the loop after dispatch:
--     the handoff to a new region is the end of this queue's life by
--     definition; waiting for an external stop flag left a live poll on the
--     origin for up to 60s.
--   * 410 Gone = the sim closed this queue: terminal immediately, no retries.
--   * A 404 is retried twice (cap re-registration blip) and is then terminal.
--     Recovery beyond that (seed-cap re-fetch, user-visible zombie warning)
--     belongs to the health checker, which can mint a NEW url — re-polling a
--     deregistered cap can never succeed and burned 20 minutes in the wedge.
--   * Async kill (killThread from the TP path) is rethrown, not swallowed:
--     `try @SomeException` used to eat ThreadKilled and keep polling.
runEventQueue :: HC.Manager -> String -> String -> IORef Bool -> CH.CircuitHealth -> EQCallback -> IO ()
runEventQueue mgr label eqgUrl aliveRef circuitHealth cb = do
  loopId <- CH.circuitHealthEqgStart circuitHealth label
  let tag = "[EQG " ++ label ++ "|" ++ capSuffix eqgUrl ++ "] "
      say s = putStrLn (tag ++ s) >> hFlush stdout
  say $ "starting at " ++ redactCapUrl eqgUrl
  lastAckRef <- newIORef 0
  releasedRef <- newIORef False    -- release sent (or queue known dead)
  -- The release POST runs on its OWN forked thread: the TP path killThreads
  -- THIS loop, and on the first soak the async kill landed inside the
  -- release's HTTP call and aborted it ("release attempt failed: thread
  -- killed") — the one POST the teardown exists to send. A detached thread
  -- outlives the kill; the ≤4s bounded POST completes on its own.
  let releaseQueue reason = do
        done <- atomicModifyIORef' releasedRef (\d -> (True, d))
        unless done $ do
          replayActive <- NetReplay.isReplayActive
          if replayActive
            then say "[REPLAY-EGRESS-BLOCK] site=eqg.release"
            else do
              ack <- readIORef lastAckRef
              _ <- forkIO $ do
                r <- try (releasePoll mgr eqgUrl ack)
                     :: IO (Either SomeException ())
                case r of
                  Right () -> say $ "released queue (done=true, ack=" ++ show ack
                                   ++ ", " ++ reason ++ ")"
                  Left e   -> say $ "release attempt failed (" ++ reason ++ "): "
                                   ++ take 80 (showHttpError e)
              pure ()
      markDead = writeIORef releasedRef True  -- sim closed it; nothing to release
  loop loopId tag say releaseQueue markDead lastAckRef mgr 0 0 0 0
    `finally` (do
      CH.circuitHealthEqgSetPhase circuitHealth loopId CH.EqgStopped
      releaseQueue "loop exit")
  where
    -- R2-19: separate errCount (HTTP/parse errors, stop at 10) from
    -- notFoundCount (404 cap-expiry, terminal after 2). They were one counter, so a
    -- few transient HTTP errors during a TP teardown plus one cap-expired 404
    -- tripped the 404 threshold and killed the queue spuriously. Each path
    -- resets the other's streak.
    -- heldStreak = consecutive held 5xx polls (see the held-5xx branch). LOG
    -- ONLY: it never stops or escalates the loop. Every other outcome goes
    -- through `continue`, which ends the streak.
    loop loopId tag say releaseQueue markDead lastAckRef mgr ackId errCount notFoundCount heldStreak = do
      let continue a e n = loop loopId tag say releaseQueue markDead lastAckRef mgr a e n 0
      alive <- readIORef aliveRef
      if not alive
        then say "shutting down (stop flag)"
        else do
          -- Network-replay hook (Phase 2a): when active, drain replay EQG
          -- queue instead of HTTP-polling the sim.
          replayActive <- NetReplay.isReplayActive
          if replayActive
            then do
              CH.circuitHealthEqgSetPhase circuitHealth loopId CH.EqgPolling
              mEv <- NetReplay.takeNextReplayEqg
              case mEv of
                Just (msgName, body) -> do
                  CH.circuitHealthEqgSetPhase circuitHealth loopId CH.EqgDispatching
                  let synthEvent = LLSDMap (MapL.fromList
                        [ ("message", LLSDString msgName)
                        , ("body", body)
                        ])
                  dispatchOne cb synthEvent
                  continue ackId errCount notFoundCount
                Nothing -> do
                  threadDelay 100000  -- 100ms poll cadence
                  continue ackId errCount notFoundCount
            else do
              CH.circuitHealthEqgSetPhase circuitHealth loopId CH.EqgPolling
              pollStart <- getMonotonicTime
              result <- try (pollOnce mgr eqgUrl ackId)
              heldSec <- subtract pollStart <$> getMonotonicTime
              case result :: Either SomeException (Int, Maybe Int, LLSD, Bool) of
                Left exc
                  -- killThread from the TP teardown path MUST win: the
                  -- blanket `try` used to swallow ThreadKilled and keep the
                  -- loop (and its origin-sim long-poll) alive after teleport.
                  | Just (_ :: SomeAsyncException) <- fromException exc -> do
                      say "killed (async) — exiting"
                      throwIO exc
                  | otherwise -> do
                  -- HTTP response timeout = normal long-poll expiry, treat like 502
                  let isTimeout = case fromException exc of
                        Just (HC.HttpExceptionRequest _ HC.ResponseTimeout) -> True
                        _ -> False
                  if isTimeout
                    then do
                      CH.circuitHealthNoteEqgTimeout circuitHealth loopId
                      continue ackId 0 0  -- retry immediately, reset error counts
                    else do
                      let ec = errCount + 1
                      say $ "error (#" ++ show ec ++ "): " ++ showHttpError exc
                      if ec >= 10
                        then say "too many consecutive errors, stopping"
                        else do
                          CH.circuitHealthEqgSetPhase circuitHealth loopId CH.EqgBackoff
                          threadDelay (min 30000000 (ec * 3000000))  -- backoff: 3s, 6s, 9s... max 30s
                          continue ackId ec 0
                Right (status, newIdM, llsd, parsedOk) -> do
                  -- A poll that delivered nothing to dispatch and was not held (R2-18):
                  -- count it as an error, back off 3 s, 6 s, ... (max 30 s), stop after
                  -- 10 in a row. The ack is unchanged. Every no-dispatch outcome below
                  -- goes here except 502/404/410 and a HELD quiet poll (heldEmpty), so
                  -- none can hot-loop.
                  let failedPoll what stopLine = do
                        let ec = errCount + 1
                        say (what ec)
                        if ec >= 10
                          then say stopLine
                          else do
                            CH.circuitHealthEqgSetPhase circuitHealth loopId CH.EqgBackoff
                            threadDelay (min 30000000 (ec * 3000000))
                            continue ackId ec 0
                      -- A reply the sim HELD >= 10 s that carries nothing to dispatch is
                      -- a quiet poll, as a 502 is: reset the counts, re-poll at once,
                      -- same ack. It cannot hot-loop (the sim held it). LOG ONLY:
                      -- heldStreak never stops or escalates the loop.
                      heldEmpty kind = do
                        CH.circuitHealthNoteEqgTimeout circuitHealth loopId
                        let hs = heldStreak + 1 :: Int
                        when (hs `mod` 10 == 0) $
                          say $ "held " ++ kind ++ " streak " ++ show hs ++ " (status " ++ show status
                                ++ ", held " ++ show (round heldSec :: Int) ++ " s): treated as empty polls"
                        loop loopId tag say releaseQueue markDead lastAckRef mgr ackId 0 0 hs
                      hasEvents = case mapGet "events" llsd of
                        LLSDArray _ -> True
                        _           -> False
                  if status == 502
                    then do
                      CH.circuitHealthNoteEqgTimeout circuitHealth loopId
                      -- 502 = normal long-poll timeout, just retry immediately
                      continue ackId 0 0
                    else if status == 410
                    then do
                      -- 410 Gone = the sim closed this queue (agent left the
                      -- region or the sim released the session). Terminal for
                      -- this loop, immediately: the wedged session retried a
                      -- Gone queue as a generic parse error. Recovery (fresh
                      -- caps, or surfacing a dead session) is the health
                      -- checker's job — it can mint a new URL; we cannot.
                      say "410 Gone — sim closed this queue, exiting"
                      markDead
                    else if status == 404
                    then do
                      -- 404 = capability expired (common after TP). One quick
                      -- retry pair for a re-registration blip, then terminal.
                      let nfc = notFoundCount + 1
                      say $ "404 capability expired (retry #" ++ show nfc ++ ")"
                      if nfc >= 2
                        then do
                          say "404 persisted — capability is gone, exiting"
                          markDead
                        else do
                          CH.circuitHealthEqgSetPhase circuitHealth loopId CH.EqgBackoff
                          threadDelay (nfc * 3000000)  -- 3s
                          continue ackId 0 nfc
                    else if not (is2xx status) && heldQuiet5xx status heldSec
                    then do
                      -- HELD 5xx = a quiet long poll that expired with the wrong
                      -- status. The documented quiet answer is 502 after ~20-30 s
                      -- (SL wiki EventQueueGet); some sims send 500 instead. ALPHA
                      -- WM2 2026-11-05: every quiet poll in one agni region came
                      -- back 500 after a 30-60 s hold, ten in a row stopped this
                      -- queue in ~8 min, and a TP out of the region could not
                      -- finish. So: the 502 path (reset the counts, re-poll at
                      -- once, same ack). Only after >= 10 s of hold: R2-18 below
                      -- backs off and stops so that a FAST failure cannot hot-loop
                      -- the sim, and that is why the threshold exists. A held poll
                      -- cannot hot-loop; fast 5xx keep R2-18's backoff + stop.
                      -- Its body is never read: a non-2xx reply is never dispatched
                      -- (2026-12-17), so an LLSD body makes it no less an empty poll.
                      heldEmpty "5xx"
                    else if not parsedOk
                    then
                      -- R2-18: unparseable body on a non-502/404 status. The old
                      -- code passed ackId through with errCount reset to 0, so it
                      -- re-POSTed the same ack forever with no backoff and never
                      -- hit the stop. Count it as an error and back off.
                      failedPoll (\ec -> "unparseable body (#" ++ show ec ++ "), status " ++ show status)
                                 "too many parse failures, stopping"
                    else if not (is2xx status)
                    then
                      -- Any other non-2xx: never dispatched, whatever the body, and
                      -- the ack is unchanged. Until 2026-12-17 an LLSD body on such a
                      -- status was dispatched and its id acked.
                      failedPoll (\ec -> "status " ++ show status ++ " with an LLSD body (#" ++ show ec
                                         ++ "): not dispatched, ack " ++ show ackId ++ " kept")
                                 "too many failed polls, stopping"
                    else case newIdM of
                      -- Dispatch ONLY a 2xx carrying an events array AND an integer id;
                      -- the ack becomes that id, verbatim.
                      Just newAckId | hasEvents ->
                        if ackId /= 0 && newAckId == ackId
                          then
                            -- The batch we already acked, sent again: its events were
                            -- dispatched when it first came, so drop it. (Ack 0 is the
                            -- first poll's: nothing acked yet, so nothing to resend.)
                            failedPoll (\ec -> "id " ++ show newAckId ++ " == last ack: resend dropped (#"
                                               ++ show ec ++ ")")
                                       "too many failed polls, stopping"
                          else do
                            -- A LOWER id than our ack: the sim restarted its queue. Its
                            -- new batch is real, so take it and ack its id.
                            when (newAckId < ackId) $
                              say $ "id " ++ show newAckId ++ " < last ack " ++ show ackId
                                    ++ ": sim reset, accepted"
                            CH.circuitHealthEqgSetPhase circuitHealth loopId CH.EqgDispatching
                            -- Record the id we will owe as an ack BEFORE dispatch, so
                            -- a release fired from any exit path acks what we consumed.
                            writeIORef lastAckRef newAckId
                            -- Process events. TeleportFinish/CrossedRegion end this
                            -- queue's life by definition: release NOW and exit rather
                            -- than leaving a live long-poll on the region we are
                            -- leaving (the 2026-08-02 wedge).
                            sawHandoff <- dispatchEvents cb llsd
                            if sawHandoff
                              then do
                                say "teleport handoff dispatched — releasing this region's queue"
                                releaseQueue "handoff"
                              else continue newAckId 0 0
                      _ ->
                        -- A 2xx without an events array or without an integer id:
                        -- skipped, ack unchanged. (The old code dispatched it and, with
                        -- no id, acked ackId + 1: an id the sim never sent.) HELD >= 10 s
                        -- = a quiet poll (a sim may answer quiet polls this way; ten R2-18
                        -- errors would stop the queue in a quiet region = a TP hang): warn
                        -- on the first of a streak, then heldEmpty. FAST = R2-18.
                        let missing = case (newIdM, hasEvents) of
                              (Nothing, True) -> "an integer id"
                              (Just _, _)     -> "an events array"
                              _               -> "an events array or an integer id"
                            what = "status " ++ show status ++ " without " ++ missing
                        in if heldSec >= heldQuietSec
                             then do
                               when (heldStreak == 0) $
                                 say $ what ++ ", held " ++ show (round heldSec :: Int)
                                       ++ " s: a quiet poll, skipped, ack " ++ show ackId ++ " kept"
                               heldEmpty "2xx skip"
                             else failedPoll (\ec -> what ++ " (#" ++ show ec ++ "): skipped, ack "
                                                     ++ show ackId ++ " kept")
                                             "too many failed polls, stopping"

-- | Single long-poll request. Returns (httpStatus, the body's integer id,
-- responseBody, parsedOk). R2-18: parsedOk=False distinguishes an unparseable
-- body from a legitimately-empty one so the caller can back off instead of
-- hot-re-acking. No integer id = Nothing: the caller never invents one.
pollOnce :: HC.Manager -> String -> Int -> IO (Int, Maybe Int, LLSD, Bool)
pollOnce mgr url ackId = do
  req0 <- HC.parseRequest url
  let bodyXML = BS8.pack $ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<llsd><map>"
                ++ "<key>ack</key><integer>" ++ show ackId ++ "</integer>"
                ++ "<key>done</key><boolean>false</boolean>"
                ++ "</map></llsd>\n"
      req = req0
        { HC.method = "POST"
        , HC.requestBody = HC.RequestBodyBS bodyXML
        , HC.requestHeaders =
            [ ("Content-Type", "application/llsd+xml")
            , ("Accept", "application/llsd+xml")
            ]
        , HC.responseTimeout = HC.responseTimeoutMicro (60 * 1000000)  -- 60s client timeout (must exceed server's ~30s long-poll)
        }
  resp <- HC.httpLbs req mgr
  let status = HT.statusCode (HC.responseStatus resp)
      bodyBytes = LBS.toStrict (HC.responseBody resp)
  if status == 502
    then return (502, Nothing, LLSDUndefined, True)
    else case deserialize bodyBytes of
      Left err -> do
        putStrLn $ "[EQG] LLSD parse error: " ++ err
        hFlush stdout
        return (status, Nothing, LLSDUndefined, False)
      Right llsd -> do
        let newId = case mapGet "id" llsd of
              LLSDInteger i -> Just (fromIntegral i)
              _             -> Nothing
        -- A ParcelProperties event whose text had a number our XML reader could not read
        -- exactly is marked, so the DJ parcel music write refuses it (never writes a made-up 0).
        return (status, newId, markUnreadNumbers bodyBytes llsd, True)

-- | A 500 / 503 / 504 answered after the sim held the poll >= 10 s: a quiet
-- long poll that expired with the wrong status, whatever its body. 10 s:
-- documented quiet expiries take ~20-30 s, and a real fault answers at once.
heldQuiet5xx :: Int -> Double -> Bool
heldQuiet5xx status heldSec = status `elem` [500, 503, 504] && heldSec >= heldQuietSec

-- | Held this long (s) with nothing to dispatch = a quiet poll, not a fault.
heldQuietSec :: Double
heldQuietSec = 10

-- | Only a 2xx reply is ever dispatched.
is2xx :: Int -> Bool
is2xx status = status >= 200 && status < 300

-- | Final POST releasing a queue: same envelope as a poll but done=true —
-- the LL teardown handshake. The sim completes/expires any outstanding poll
-- and frees the queue instead of holding it (and the agent's connection
-- state) until a server-side timeout. Short client timeout: this is
-- best-effort cleanup on paths that are already tearing down.
releasePoll :: HC.Manager -> String -> Int -> IO ()
releasePoll mgr url ackId = do
  req0 <- HC.parseRequest url
  let bodyXML = BS8.pack $ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<llsd><map>"
                ++ "<key>ack</key><integer>" ++ show ackId ++ "</integer>"
                ++ "<key>done</key><boolean>true</boolean>"
                ++ "</map></llsd>\n"
      req = req0
        { HC.method = "POST"
        , HC.requestBody = HC.RequestBodyBS bodyXML
        , HC.requestHeaders =
            [ ("Content-Type", "application/llsd+xml")
            , ("Accept", "application/llsd+xml")
            ]
        , HC.responseTimeout = HC.responseTimeoutMicro (3 * 1000000)
        }
  r <- timeout (4 * 1000000) (HC.httpLbs req mgr)
  case r of
    Just _  -> pure ()
    Nothing -> pure ()  -- release is advisory; never block teardown on it

-- | Last chunk of the cap URL — enough to tell two queues apart in the log
-- without printing whole capability UUIDs every line.
capSuffix :: String -> String
capSuffix url =
  let trimmed = reverse (takeWhile (/= '/') (reverse (takeWhile (/= '?') url)))
  in if length trimmed > 8 then drop (length trimmed - 8) trimmed else trimmed

-- | Dispatch events from the LLSD response to callbacks. Returns True when a
-- region-handoff event (TeleportFinish / CrossedRegion) was dispatched — the
-- caller must release this queue and exit.
dispatchEvents :: EQCallback -> LLSD -> IO Bool
dispatchEvents cb llsd = do
  let events = case mapGet "events" llsd of
        LLSDArray arr -> V.toList arr
        _             -> []
  flags <- mapM (dispatchOne' cb) events
  pure (or flags)

-- | Dispatch a single event (public shim for the replay path).
dispatchOne :: EQCallback -> LLSD -> IO ()
dispatchOne cb event = () <$ dispatchOne' cb event

-- | Dispatch a single event. Returns True for region-handoff events that end
-- the current queue's life (TeleportFinish, CrossedRegion).
dispatchOne' :: EQCallback -> LLSD -> IO Bool
dispatchOne' cb event = do
  -- Fix#3 Path A: force asString result so msgName doesn't retain event.
  let !msgName = force (asString (mapGet "message" event))
      body    = mapGet "body" event
  -- Network-replay capture: tee per-event when active.
  NetCap.captureEqgEvent msgName body
  case msgName of
    "ParcelProperties" -> handleParcelProperties cb body
    "ParcelOverlay"    -> pure ()  -- ignore for now
    "TeleportFinish"   -> handleEQTeleportFinish cb body
    "EnableSimulator"  -> eqOnChildEvent cb msgName body
    "EstablishAgentCommunication" -> eqOnChildEvent cb msgName body
    "__OpenGirlChildRegionV1" -> do
      replay <- NetReplay.isReplayActive
      when replay (eqOnChildEvent cb msgName body)
    -- [NAME-SCRUB 2026-12-16] captures made before the rename name the record this way (LLMessage.ChildRegionCapture).
    "__BabygirlChildRegionV1" -> do
      replay <- NetReplay.isReplayActive
      when replay (eqOnChildEvent cb msgName body)
    "TeleportLocal"    -> handleEQTeleportLocal cb body
    "TeleportFailed"   -> do
      -- Fix#3 Path A: force each asString at decode-time.
      let info = arrayGet 0 (mapGet "Info" body)
          !reason = force (asString (mapGet "Reason" info))
          alertInfo = arrayGet 0 (mapGet "AlertInfo" body)
          !alertMsg = force (asString (mapGet "Message" alertInfo))
          !extraParams = force (asString (mapGet "ExtraParams" alertInfo))
      putStrLn $ "[EQG] TeleportFailed: reason=" ++ show reason ++ " alert=" ++ show alertMsg ++ " extra=" ++ show extraParams
      hFlush stdout
      let displayReason = selectTeleportFailureReason reason alertMsg
      eqOnTeleportFailed cb displayReason alertMsg
    -- Phase 0D additions:
    "GenericMessage"        -> eqOnGenericMessage cb body
    "LargeGenericMessage"   -> eqOnGenericMessage cb body
    "ChatterBoxInvitation"  -> handleChatterBoxInvitation cb body
    "ChatterBoxSessionStartReply" -> handleChatterBoxSessionStart cb body
    "ChatterBoxSessionEventReply" -> handleChatterBoxSessionEvent cb body
    "ChatterBoxSessionAgentListUpdates" -> handleChatterBoxAgentList cb body
    "CrossedRegion"         -> handleCrossedRegion cb body
    "ObjectAnimation"       -> handleObjectAnimation cb body
    "AgentGroupDataUpdate"  -> handleAgentGroupDataUpdate cb body
    "BulkUpdateInventory"   -> handleBulkUpdateInventory body
    _ -> do
      putStrLn $ "[EQG] Unhandled event: " ++ msgName
      hFlush stdout
  -- Region-handoff events end the current queue's life: the caller releases
  -- the queue and exits its loop instead of re-polling the origin sim.
  pure (msgName == "TeleportFinish" || msgName == "CrossedRegion")

-- | [INVPRE] BulkUpdateInventory is the server's echo of an inventory change (a move, rename, new
-- folder or received item). Only the touched FOLDER ids are taken (each changed folder, its parent,
-- and every changed item's folder); the background preload worker re-fetches those folders. No-op
-- until the worker has started, and it never starts under replay.
handleBulkUpdateInventory :: LLSD -> IO ()
handleBulkUpdateInventory body = do
  let idsAt blockKey fieldKey = case mapGet blockKey body of
        LLSDArray arr -> [ uuidToString u | b <- V.toList arr, let u = asUUID (mapGet fieldKey b), u /= nullUUID ]
        _ -> []
      !fids = force (Map.keys (Map.fromList [ (f, ()) | f <- idsAt "FolderData" "FolderID" ++ idsAt "FolderData" "ParentID"
                                                              ++ idsAt "ItemData" "FolderID" ]))
  putStrLn ("[INVPRE] BulkUpdateInventory: " ++ show (length fids) ++ " folder(s) marked stale")
  hFlush stdout
  notifyInventoryDirty fids

-- | Parse region info block (shared between TeleportFinish and CrossedRegion).
-- Returns (simIP, simPort, regionHandle, seedCap, simAccess).
parseRegionInfo :: LLSD -> (String, Int, Word64, String, Int)
parseRegionInfo info = (simIpStr, simPort, regionHandle, seedCap, simAccess)
  where
    simIpBin = mapGet "SimIP" info
    -- Fix#3 Path A: force each extractor before tuple assembly at top.
    !simIpStr = case simIpBin of
      LLSDBinary bs | BS8.length bs >= 4 ->
        let b = BS8.unpack bs
        in show (fromEnum (b !! 0)) ++ "." ++ show (fromEnum (b !! 1)) ++ "."
           ++ show (fromEnum (b !! 2)) ++ "." ++ show (fromEnum (b !! 3))
      _ -> force (asString simIpBin)
    !simPort = fromIntegral (asInteger (mapGet "SimPort" info)) :: Int
    !seedCap = force (asString (mapGet "SeedCapability" info))
    !simAccess = fromIntegral (asInteger (mapGet "SimAccess" info)) :: Int
    regionHandleBin = mapGet "RegionHandle" info
    -- Network byte order (LLMessage.RegionHandle); this was read little-endian until 10-24.
    regionHandle = case regionHandleBin of
      LLSDBinary bs -> fromMaybe 0 (regionHandleFromBinary bs)
      _ -> 0

-- | Parse TeleportFinish from EventQueueGet LLSD body.
handleEQTeleportFinish :: EQCallback -> LLSD -> IO ()
handleEQTeleportFinish cb body = do
  let info = arrayGet 0 (mapGet "Info" body)
      (simIpStr, simPort, regionHandle, seedCap, simAccess) = parseRegionInfo info
      -- Fix#3 Path A: force tpFlags at decode-time.
      !tpFlags = fromIntegral (asInteger (mapGet "TeleportFlags" info)) :: Int
      (globalX, globalY) = (regionHandle `div` 4294967296, regionHandle `mod` 4294967296)
  putStrLn $ "[EQG] TeleportFinish: sim=" ++ simIpStr ++ ":" ++ show simPort
            ++ " seedCap=" ++ redactCapUrl seedCap
  putStrLn $ "[TP-COORD] RegionHandle=0x" ++ showHex regionHandle ""
            ++ " origin=(" ++ show globalX ++ "," ++ show globalY ++ ")"
  hFlush stdout
  eqOnTeleportFinish cb simIpStr simPort regionHandle seedCap simAccess tpFlags

-- | Parse TeleportLocal (same-region teleport) from EventQueueGet LLSD body.
-- Mirrors the UDP handleTeleportLocal path: Info[0] carries Position/LookAt/
-- TeleportFlags. Same-region TPs usually arrive over the UDP circuit; this
-- covers the EQG-delivered variant so agent position/camera still updates.
-- Guarded on a well-formed Info map so a malformed/empty body can't fling the
-- camera to the region corner (0,0,0).
handleEQTeleportLocal :: EQCallback -> LLSD -> IO ()
handleEQTeleportLocal cb body =
  case arrayGet 0 (mapGet "Info" body) of
    info@(LLSDMap _) -> do
      let pos  = mapGet "Position" info
          look = mapGet "LookAt" info
          -- Fix#3 Path A: force each coord at decode-time.
          !px = realToFrac (asReal (arrayGet 0 pos)) :: Float
          !py = realToFrac (asReal (arrayGet 1 pos)) :: Float
          !pz = realToFrac (asReal (arrayGet 2 pos)) :: Float
          !lx = realToFrac (asReal (arrayGet 0 look)) :: Float
          !ly = realToFrac (asReal (arrayGet 1 look)) :: Float
          !lz = realToFrac (asReal (arrayGet 2 look)) :: Float
          !flags = fromIntegral (asInteger (mapGet "TeleportFlags" info)) :: Int
      putStrLn $ "[EQG] TeleportLocal: pos=(" ++ show px ++ "," ++ show py ++ "," ++ show pz
               ++ ") lookat=(" ++ show lx ++ "," ++ show ly ++ "," ++ show lz ++ ")"
               ++ " flags=0x" ++ showHex flags ""
      hFlush stdout
      eqOnTeleportLocal cb px py pz lx ly lz flags
    _ -> do
      putStrLn "[EQG] TeleportLocal: missing/invalid Info block — ignoring"
      hFlush stdout

-- | Parse ParcelProperties from EventQueueGet LLSD body.
handleParcelProperties :: EQCallback -> LLSD -> IO ()
handleParcelProperties cb body = do
  -- The DJ parcel music write matches its own snapshot/readback replies here (by SequenceID).
  offerParcelReply body
  if replyIsOwnLand body
    then ownLandReply cb body
    else putStrLn "[EQG] ParcelProperties: a parcel the avatar bumped into, not its own land: ignored" >> hFlush stdout

-- | The land the avatar is in: its name, rights and music are the ones the viewer shows and plays.
ownLandReply :: EQCallback -> LLSD -> IO ()
ownLandReply cb body = do
  -- Fix#3 Path A: force each asString at decode-time so parcel data
  -- passed to the callback doesn't retain the body LLSD parse-tree.
  let parcelData = arrayGet 0 (mapGet "ParcelData" body)
      !localId  = if mapHas "LocalID" parcelData
                    then fromIntegral (asInteger (mapGet "LocalID" parcelData))
                    else (-1)
      !name     = force (asString (mapGet "Name" parcelData))
      !desc     = force (asString (mapGet "Desc" parcelData))
      !musicURL = force (asString (mapGet "MusicURL" parcelData))
      -- Strict fields read with bangs: WHNF here forces every value (this thread is its sole forcer).
      !general  = parcelGeneralFromReply body
  putStrLn $ "[EQG] ParcelProperties: localID=" ++ show localId
    ++ " name=" ++ show name ++ " desc=" ++ show desc ++ " music=" ++ show (redactStreamUrl musicURL)
    ++ " " ++ generalSummary general
  hFlush stdout
  eqOnParcelProperties cb localId name desc musicURL general

-- | Handle ChatterBoxInvitation (group IM session invitation).
-- Body: { instantmessage: { message_params: { from_id, from_name, message, type } }, session_id }
handleChatterBoxInvitation :: EQCallback -> LLSD -> IO ()
handleChatterBoxInvitation cb body = do
  -- Fix#3 Path A: force extractor thunks at decode-time.
  let !sessionId = force (asString (mapGet "session_id" body))
      im = mapGet "instantmessage" body
      params = mapGet "message_params" im
      !fromId = force (asString (mapGet "from_id" params))
      !fromName = force (asString (mapGet "from_name" params))
      !message = force (asString (mapGet "message" params))
      !dialogType = fromIntegral (asInteger (mapGet "type" params)) :: Int
  putStrLn $ "[EQG] ChatterBoxInvitation: session=" ++ maskGroupId sessionId
           ++ " from=" ++ maskAvatarName fromName ++ " dialog=" ++ show dialogType
  hFlush stdout
  eqOnChatterBoxInvitation cb sessionId fromId fromName message dialogType

-- | Handle ChatterBoxSessionStartReply.
-- Body: { session_id, success, temp_session_id, error }.  [IMC-3] A no names the chat by temp_session_id, the ID our
-- start carried (for a group: its own ID); Linden's viewer reads only that one then (llimview.cpp:4071 and :4112).
handleChatterBoxSessionStart :: EQCallback -> LLSD -> IO ()
handleChatterBoxSessionStart cb body = do
  -- Fix#3 Path A: force both extractors at decode-time.
  let !success = asBoolean (mapGet "success" body)
      !sessionId = force (asString (mapGet (if success then "session_id" else "temp_session_id") body))
      !err = force (asString (mapGet "error" body))
  putStrLn $ "[EQG] ChatterBoxSessionStart: session=" ++ maskGroupId sessionId
           ++ " success=" ++ show success ++ (if success then "" else " error=" ++ show err)
  hFlush stdout
  eqOnChatterBoxSessionStart cb sessionId success

-- | [IMC-3] Handle ChatterBoxSessionEventReply: the grid's answer to something we did in a chat, a typed line above all.
-- Body: { session_id, event, success, error }
handleChatterBoxSessionEvent :: EQCallback -> LLSD -> IO ()
handleChatterBoxSessionEvent cb body = do
  let !sessionId = force (asString (mapGet "session_id" body))
      !event = force (asString (mapGet "event" body))
      !err = force (asString (mapGet "error" body))
      !success = asBoolean (mapGet "success" body)
  putStrLn $ "[EQG] ChatterBoxSessionEvent: session=" ++ maskGroupId sessionId ++ " event=" ++ show event
           ++ " success=" ++ show success ++ " error=" ++ show err
  hFlush stdout
  eqOnChatterBoxSessionEvent cb sessionId event err success

-- | Handle ChatterBoxSessionAgentListUpdates.
-- Body: { session_id, agent_updates: { UUID: { transition: "ENTER"|"LEAVE" } } }
handleChatterBoxAgentList :: EQCallback -> LLSD -> IO ()
handleChatterBoxAgentList cb body = do
  -- Fix#3 Path A: force sessionId + walk agents list to NF at decode.
  let !sessionId = force (asString (mapGet "session_id" body))
      updatesMap = mapGet "agent_updates" body
      agentKeys = case updatesMap of
        LLSDMap m -> Map.keys m
        _         -> []
      !agents = force [ (k, asString (mapGet "transition" (mapGet k updatesMap)))
                      | k <- agentKeys ]
  putStrLn $ "[EQG] ChatterBoxAgentList: session=" ++ maskGroupId sessionId
           ++ " agents=" ++ show (length agents)
  hFlush stdout
  eqOnChatterBoxAgentListUpdate cb sessionId agents

-- | Handle AgentGroupDataUpdate — the agent's authoritative group list.
--
-- WHY THIS EXISTS (2026-09-13): the Groups panel was permanently empty for
-- accounts whose login reply carried no @group-list@ (it is optional and often
-- partial), while group NOTICES kept arriving over IM — so the button showed a
-- badge over a blank table. @gsGroups@ used to be written by exactly one
-- writer, the login seed. This is the real one.
--
-- Body shape (LL event-queue message, per the message template's blocks):
--   AgentData:    [ { AgentID } ]
--   GroupData:    [ { GroupID, GroupName, GroupInsigniaID, GroupPowers,
--                     AcceptNotices, Contribution, ListInProfile } , ... ]
--   NewGroupData: [ { ListInProfile } , ... ]   -- parallel to GroupData
--
-- Only GroupID + GroupName feed the panel; the rest is carried by the group
-- profile path. An entry with a null/unparseable GroupID is dropped rather
-- than shown as a nameless row.
handleAgentGroupDataUpdate :: EQCallback -> LLSD -> IO ()
handleAgentGroupDataUpdate cb body = do
  let groupArr = case mapGet "GroupData" body of
        LLSDArray arr -> V.toList arr
        _             -> []
      -- Fix#3 Path A: force the whole list to NF at decode so no thunk over
      -- the event body escapes into the GUI IORef.
      !groups = force [ (uuidToString gid, gname)
                      | g <- groupArr
                      , let gid = asUUID (mapGet "GroupID" g)
                      , gid /= nullUUID
                      , let gname = asString (mapGet "GroupName" g)
                      ]
  eqOnAgentGroupDataUpdate cb groups

-- | Handle CrossedRegion (sim border crossing).
-- Body: { RegionData: [{ SimIP, SimPort, RegionHandle, SeedCapability, SimAccess }],
--         Info: [{ Position, LookAt }] }
handleCrossedRegion :: EQCallback -> LLSD -> IO ()
handleCrossedRegion cb body = do
  let regionData = arrayGet 0 (mapGet "RegionData" body)
      (simIpStr, simPort, regionHandle, seedCap, simAccess) = parseRegionInfo regionData
  putStrLn $ "[EQG] CrossedRegion: sim=" ++ simIpStr ++ ":" ++ show simPort
           ++ " seedCap=" ++ redactCapUrl seedCap
  hFlush stdout
  eqOnCrossedRegion cb simIpStr simPort regionHandle seedCap simAccess

-- | Handle ObjectAnimation (animated attachments).
-- Body: { Sender: UUID, AnimationList: [{ AnimID: UUID, AnimSequenceID: int }] }
handleObjectAnimation :: EQCallback -> LLSD -> IO ()
handleObjectAnimation cb body = do
  -- Fix#3 Path A: force senderId + walk anims list at decode-time.
  let !senderId = force (asString (mapGet "Sender" body))
      animList = case mapGet "AnimationList" body of
        LLSDArray arr -> V.toList arr
        _             -> []
      !anims = force [ (asString (mapGet "AnimID" a), fromIntegral (asInteger (mapGet "AnimSequenceID" a)) :: Int)
                     | a <- animList ]
  putStrLn $ "[EQG] ObjectAnimation: sender=" ++ take 8 senderId
           ++ " anims=" ++ show (length anims)
  hFlush stdout
  eqOnObjectAnimation cb senderId anims
