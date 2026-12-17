{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | DJ panel "Check this land" / "Play my stream on this land" / "Put the old music back":
-- the parcel MusicURL write (preregs memory/lanes/lane-ALPHA_DJ_MUSICURL_PREREG_2026-10-24.md
-- and memory/lanes/lane-ALPHA_DJ_MUSICURL_CAP_PREREG_2026-10-24.md).
--
-- One operation at a time, each on its own thread off the click; nothing runs per frame.
-- Every write: a fresh ParcelProperties reply for the parcel (asked by LocalID, matched by
-- a SequenceID never used before), a restore card on disk, then ONE POST to the region's
-- ParcelPropertiesUpdate cap carrying every documented key of that reply except MusicURL,
-- then readbacks whose WHOLE body is diffed against the snapshot. Anything but MusicURL
-- moving = STOP. If a key the UDP update carries moved (the parcel flags above all), the
-- snapshot goes back over the proven UDP update AT ONCE: the cap is never trusted to fix its
-- own misread. If only keys the UDP update cannot carry moved, the snapshot goes back over
-- the cap, then over UDP if that leaves a UDP-carried key off. The UDP update never writes
-- new music (it cannot carry the media block; measured 10-24: it turned Media Loop on).
-- Nothing retries by itself or follows a teleport.
module Viewer.ParcelMusic
  ( installParcelMusic
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (forM_, void, when)
import Data.IORef
import Data.Int (Int32)
import Data.List (intercalate, isPrefixOf)
import Data.Maybe (isJust)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Word (Word64)
import qualified Network.HTTP.Types.Status as HT
import System.Directory (createDirectoryIfMissing)
import System.IO (hFlush, stdout)
import System.Timeout (timeout)

import LLCommon.LLSD (LLSD(..))
import LLCommon.LLSDSerialize (serializeXML)
import LLCommon.UUID (LLUUID, uuidToString)
import Viewer.ParcelMusicCore
import Viewer.ParcelMusicTap
import Viewer.LaunchManifest (maskUuidsIn, redactStreamUrl, redactUrlsIn)
import qualified Viewer.ReplayHttpClient as HC
import Viewer.TeleportFFI (teleportIsActive, teleportHasPending)
import Viewer.UdpCircuit
  ( UdpConfig(..), sendParcelPropertiesRequestByID, sendParcelPropertiesUpdate )

-- | The region capability the write goes to (requested at login and after every teleport).
capName :: String
capName = "ParcelPropertiesUpdate"

-- | The music we replaced, for "Put the old music back" (this session only).
data Saved = Saved
  { svRegion  :: !Word64
  , svLocalId :: !Int32
  , svOld     :: !BS.ByteString
  , svNew     :: !BS.ByteString
  }

data PM = PM
  { pmCfg     :: !UdpConfig
  , pmHttp    :: !HC.Manager
  , pmCaps    :: !(IO (Map.Map String String))       -- ^ this region's caps, read at each click
  , pmWaiters :: !(IORef (Map.Map Int32 (MVar LLSD)))
  , pmNextTag :: !(IORef Int32)
  , pmParcel  :: !(IORef (Maybe (Int32, Word64)))  -- ^ the agent's parcel + region, newest agent-parcel reply
  , pmPos     :: !(IORef (Maybe (Float, Float, Word64)))  -- ^ x, y + region of the newest agent-parcel request
  , pmLand    :: !(IORef (Maybe LandView, Int))     -- ^ the newest agent-parcel reply as shown, + its generation
  , pmAlerts  :: !(IORef (Maybe [String]))          -- ^ Just while a write is being checked
  , pmStatus  :: !(IORef T.Text)
  , pmBusy    :: !(IORef Bool)
  , pmSaved   :: !(IORef (Maybe Saved))
  }

-- | A readback verdict. Moved: after a write, the keys that moved unexpectedly (or a "(...)"
-- note); after a restore, the keys still off the snapshot.
data Check = Checked | Unchanged | Moved [String]

data Outcome
  = Applied
  | NotApplied [String]
  | NotSent T.Text
  | StoppedRestored [String]
  | StoppedRestoredUdp [String] [String]   -- ^ moved; still off, keys only About Land can set
  | StoppedNotRestored [String] [String]   -- ^ moved; still off

-- | Everything one write may send, built (or refused) BEFORE anything is sent.
data Plan = Plan
  { plCap     :: !String         -- ^ the cap URL read at the click (never logged)
  , plRegion  :: !Word64
  , plWrite   :: !LLSD           -- ^ CAP body: the snapshot with the changed keys replaced
  , plCapBack :: !LLSD           -- ^ CAP body: the snapshot itself
  , plUdpBack :: !BS.ByteString  -- ^ UDP update: the snapshot's 19 fields (restore only)
  , plChanged :: ![(String, LLSD)]  -- ^ the CAP keys this write changes, with their new values
  }

installParcelMusic :: UdpConfig -> HC.Manager -> IO (Map.Map String String) -> IO ()
installParcelMusic cfg http caps = do
  pm <- PM cfg http caps <$> newIORef Map.empty <*> newIORef (-20000) <*> newIORef Nothing
               <*> newIORef Nothing <*> newIORef (Nothing, 0) <*> newIORef Nothing <*> newIORef ""
               <*> newIORef False <*> newIORef Nothing
  installParcelMusicHooks (onReply pm) (onAlert pm) (onPos pm) ParcelMusicOps
    { pmoCheck   = runOp pm "check" (checkOp pm)
    , pmoApply   = \url password -> runOp pm "apply" (applyOp pm url password)
    , pmoRestore = runOp pm "restore" (restoreOp pm)
    , pmoEdit    = \edits -> runOp pm "edit" (editOp pm edits)
    , pmoView    = do
        (land, gen) <- readIORef (pmLand pm)
        ParcelMusicView True <$> readIORef (pmBusy pm) <*> (isJust <$> readIORef (pmSaved pm))
                             <*> readIORef (pmStatus pm) <*> pure land <*> pure gen
    }

say :: String -> IO ()
say s = putStrLn ("[PARCEL-MUSIC] " ++ s) >> hFlush stdout

-- | A raw parcel reply or request body in the log: every address cut to scheme + host
-- (the music / media URL, any cap) and every key as a tag (the owner, the land group).
rawForLog :: String -> String
rawForLog = maskUuidsIn . redactUrlsIn

-- | Written forced: the panel reads it on the render thread.
setStatus :: PM -> T.Text -> IO ()
setStatus pm t = writeIORef (pmStatus pm) $! t

-- | Replies to our periodic request by avatar position (SequenceID -10000) and the sim's own
-- agent-parcel updates (SequenceID >= 0) name the agent's parcel; a reply carrying one of
-- our own tags wakes the request waiting for it.
onReply :: PM -> LLSD -> IO ()
onReply pm body = case replySequenceId body of
  Nothing -> pure ()
  Just sq
    | sq == -10000 || sq >= 0 -> forM_ (replyLocalId body) $ \lid -> do
        rh <- readIORef (ucRegionHandle (pmCfg pm))
        writeIORef (pmParcel pm) (Just (lid, rh))
        -- Sole forcer: the view is built and forced here, on the EQ thread; the panels
        -- (render thread) only read finished values.
        view <- evaluate (landView (ucAgentId (pmCfg pm)) rh body)
        forM_ view (void . evaluate)   -- strict fields: the whole view
        atomicModifyIORef' (pmLand pm) (\(old, gen) ->
          if old == view then ((old, gen), ()) else ((view, gen + 1), ()))
    | otherwise -> do
        waiter <- Map.lookup sq <$> readIORef (pmWaiters pm)
        forM_ waiter $ \mv -> do
          -- Sole forcer: the EQ thread forces our tagged reply in full before the op thread
          -- sees it, so no lazy part of it is ever forced by two threads.
          _ <- evaluate (length (show body))
          void (tryPutMVar mv body)
          -- A readback of the agent's own parcel is the newest word on it: the panels show it
          -- at once instead of after the next periodic agent-parcel reply.
          here <- readIORef (pmParcel pm)
          rh <- readIORef (ucRegionHandle (pmCfg pm))
          forM_ (replyLocalId body) $ \lid -> when (here == Just (lid, rh)) $ do
            view <- evaluate (landView (ucAgentId (pmCfg pm)) rh body)
            forM_ view (void . evaluate)
            atomicModifyIORef' (pmLand pm) (\(old, gen) ->
              if old == view || view == Nothing then ((old, gen), ()) else ((view, gen + 1), ()))

-- | The land view from one agent-parcel reply (Nothing if the reply cannot be read).
landView :: LLUUID -> Word64 -> LLSD -> Maybe LandView
landView me rh body = case (parcelFieldsFromReply body, parcelMediaFromReply body) of
  (Right f, Right m) -> Just LandView
    { lvLocalId = fromIntegral (pfLocalId f), lvRegion = rh
    , lvName = bytesText (pfName f), lvMusicURL = bytesText (pfMusicURL f)
    , lvMediaURL = bytesText (pfMediaURL f), lvMediaType = bytesText (pmType m)
    , lvMediaDesc = bytesText (pmDesc m), lvMediaID = T.pack (uuidToString (pfMediaID f))
    , lvMediaWidth = fromIntegral (pmWidth m), lvMediaHeight = fromIntegral (pmHeight m)
    , lvMediaLoop = pmLoop m /= 0, lvAutoScale = pfMediaAutoScale f /= 0
    , lvObscureMedia = pmObscureMedia m /= 0, lvObscureMusic = pmObscureMusic m /= 0
    , lvOwnedByUs = replyOwnerId body == Just me }
  _ -> Nothing

onAlert :: PM -> String -> IO ()
onAlert pm msg = atomicModifyIORef' (pmAlerts pm) (\a -> (fmap (++ [msg]) a, ()))

-- | The x/y of each agent-parcel request (already forced by its sender) + the region then.
onPos :: PM -> Float -> Float -> IO ()
onPos pm x y = do
  rh <- readIORef (ucRegionHandle (pmCfg pm))
  x `seq` y `seq` rh `seq` writeIORef (pmPos pm) (Just (x, y, rh))

runOp :: PM -> String -> IO () -> IO ()
runOp pm name act = do
  start <- atomicModifyIORef' (pmBusy pm) (\b -> (True, not b))
  if not start
    then say ("IGNORED op=" ++ name ++ ": another parcel operation is running")
    else void $ forkIO $ do
      r <- try act
      case r of
        Left (e :: SomeException) -> do
          say ("RESULT op=" ++ name ++ " outcome=ERROR " ++ take 200 (redactUrlsIn (show e)))
          setStatus pm "Something went wrong; see the log. Nothing more will be sent."
        Right () -> pure ()
      writeIORef (pmBusy pm) False

refuse :: PM -> String -> T.Text -> IO ()
refuse pm op why = do
  say ("RESULT op=" ++ op ++ " outcome=REFUSED " ++ T.unpack why)
  setStatus pm why

teleporting :: IO Bool
teleporting = (||) <$> teleportIsActive <*> teleportHasPending

-- | Checked immediately before every send. Nothing = send: no teleport under way, still the
-- snapshot's region, and (for the cap) the same cap URL as at the click (a caps swap in
-- between means another region's caps).
sendGuard :: PM -> Word64 -> Maybe String -> IO (Maybe T.Text)
sendGuard pm rh mcap = do
  tp <- teleporting
  rhNow <- readIORef (ucRegionHandle (pmCfg pm))
  capNow <- Map.lookup capName <$> pmCaps pm
  pure $ if tp then Just "A teleport is under way."
    else if rhNow /= rh then Just "The region changed."
    else if isJust mcap && capNow /= mcap then Just "The region's parcel settings service changed (a teleport?)."
    else Nothing

-- | One ParcelPropertiesRequestByID under a tag never used before (a late reply to an
-- earlier request cannot be taken for this one). Nothing after 10 s.
ask :: PM -> Int32 -> IO (Maybe (Int32, LLSD))
ask pm lid = do
  tag <- atomicModifyIORef' (pmNextTag pm) (\t -> (t - 1, t - 1))
  mv <- newEmptyMVar
  atomicModifyIORef' (pmWaiters pm) (\m -> (Map.insert tag mv m, ()))
  sendParcelPropertiesRequestByID (pmCfg pm) tag lid
  r <- timeout 10000000 (takeMVar mv)
  atomicModifyIORef' (pmWaiters pm) (\m -> (Map.delete tag m, ()))
  pure (fmap ((,) tag) r)

-- | A fresh snapshot of parcel @lid@ in the current region. Left = refuse (nothing sent).
snapshot :: PM -> Int32 -> IO (Either T.Text (Word64, LLSD, ParcelFields))
snapshot pm lid = do
  rh <- readIORef (ucRegionHandle (pmCfg pm))
  r <- ask pm lid
  case r of
    Nothing -> pure (Left "The region did not answer the parcel check within 10 s. Nothing was changed.")
    Just (tag, body) -> do
      say ("SNAPSHOT tag=" ++ show tag ++ " localID=" ++ show lid ++ " region=" ++ show rh ++ " raw=" ++ rawForLog (show body))
      pure $ case parcelFieldsFromReply body of
        Left why -> Left ("Not safe to change this land's music: " <> T.pack why <> ". Nothing was changed.")
        Right f
          | pfLocalId f /= lid -> Left "The region answered for a different parcel. Nothing was changed."
          | otherwise -> Right (rh, body, f)

-- | The agent's parcel (newest agent-parcel reply, this region).
agentParcel :: PM -> IO (Either T.Text Int32)
agentParcel pm = do
  mp <- readIORef (pmParcel pm)
  rh <- readIORef (ucRegionHandle (pmCfg pm))
  pure $ case mp of
    Nothing -> Left "No parcel information yet. Wait a few seconds and try again."
    Just (lid, seen)
      | seen /= rh -> Left "The parcel information is from another region. Wait a few seconds and try again."
      | otherwise -> Right lid

-- | The newest agent-parcel request's position must lie in the snapshot's box, same region
-- (Envy 10-24: a stale agent parcel after a teleport race is refused).
agentInside :: PM -> Word64 -> LLSD -> IO (Maybe T.Text)
agentInside pm rh body = do
  mp <- readIORef (pmPos pm)
  pure $ case (mp, replyAABB body) of
    (Nothing, _) -> Just "Your position is not known yet. Wait a few seconds and try again. Nothing was changed."
    (_, Nothing) -> Just "The region did not say where this parcel is. Nothing was changed."
    (Just (x, y, prh), Just box)
      | prh /= rh -> Just "Your position is from another region. Wait a few seconds and try again. Nothing was changed."
      | not (insideAABB box (realToFrac x, realToFrac y)) ->
          Just "You are not standing on this parcel. Wait a few seconds and try again. Nothing was changed."
      | otherwise -> Nothing

-- | The cap URL and every body one write may need: the snapshot with @edits@ laid over it
-- (only the keys whose value really changes), the snapshot itself for a CAP restore, and
-- its 19 fields for a UDP restore. @typed@ = a person typed these values: they must also
-- pass 'editShapeProblem'. Left = refuse, nothing sent.
makePlan :: PM -> Word64 -> LLSD -> ParcelFields -> [(String, LLSD)] -> Bool -> IO (Either T.Text Plan)
makePlan pm rh body f edits typed = do
  caps <- pmCaps pm
  let cfg = pmCfg pm
      notSafe why = Left ("Not safe to change this land: " <> T.pack why <> ". Nothing was changed.")
  pure $ case Map.lookup capName caps of
    Nothing -> Left "This region does not offer the parcel settings service. Nothing was changed."
    Just _ | Just why <- hiddenUrlProblem body -> Left (T.pack why <> " Nothing was changed.")
    Just cap -> case ( capBodyWithEdits body edits, capBodyFromReply body (pfMusicURL f)
                     , encodeParcelUpdateBody (ucAgentId cfg) (ucSessionId cfg) f ) of
      (Left why, _, _)
        | why == nothingToChange -> Left "Nothing to change: the land already has these values."
        | otherwise -> notSafe why
      (_, Left why, _) -> notSafe why
      (_, _, Nothing) -> notSafe "the restore could not carry every field"
      (Right (w, changed), Right b, Just u)
        | typed, (why : _) <- [ p | Just p <- map editShapeProblem changed ] ->
            Left (T.pack why <> " Nothing was changed.")
        | otherwise -> Right (Plan cap rh w b u changed)

writeCard :: PM -> Word64 -> LLSD -> ParcelFields -> IO (Either String FilePath)
writeCard pm rh body f = do
  now <- getCurrentTime
  region <- readIORef (ucRegionName (pmCfg pm))
  let dir = "parcel_restore_cards"
      path = dir ++ "/" ++ formatTime defaultTimeLocale "%Y%m%d-%H%M%S" now
                 ++ "_" ++ show (pfLocalId f) ++ ".txt"
      card = restoreCardText (formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S UTC" now) region rh body f
  r <- try (createDirectoryIfMissing True dir >> BS.writeFile path (TE.encodeUtf8 (T.pack card)))
  pure $ case r of
    Left (e :: SomeException) -> Left (take 120 (show e))
    Right () -> Right path

parcelName :: ParcelFields -> T.Text
parcelName f = if BS.null (pfName f) then "this land" else bytesText (pfName f)

musicOr :: BS.ByteString -> T.Text
musicOr s = if BS.null s then "none" else bytesText s

checkOp :: PM -> IO ()
checkOp pm = do
  setStatus pm "Checking this land..."
  ep <- agentParcel pm
  case ep of
    Left why -> refuse pm "check" why
    Right lid -> snapshot pm lid >>= \s -> case s of
      Left why -> refuse pm "check" why
      Right (rh, body, f) -> writeCard pm rh body f >>= \c -> case c of
        Left e -> refuse pm "check" ("Could not save the restore card (" <> T.pack e <> ").")
        Right path -> do
          let media = case parcelMediaFromReply body of
                Right m -> "mediaLoop=" ++ show (pmLoop m) ++ " mediaType=" ++ show (bytesText (pmType m))
                Left why -> "media=unreadable(" ++ why ++ ")"
          say ("CHECK localID=" ++ show lid ++ " " ++ fieldSummary f ++ " " ++ media ++ " card=" ++ path)
          say ("RESULT op=check outcome=CHECKED localID=" ++ show lid)
          setStatus pm ("Checked " <> parcelName f <> ": music " <> musicOr (pfMusicURL f)
                        <> ". Its settings are saved on a restore card. Nothing was changed.")

applyOp :: PM -> T.Text -> T.Text -> IO ()
applyOp pm url password = do
  setStatus pm "Checking this land..."
  tp <- teleporting
  ep <- agentParcel pm
  case ep of
    _ | tp -> refuse pm "apply" "A teleport is under way. Nothing was changed."
    Left why -> refuse pm "apply" why
    Right lid -> snapshot pm lid >>= \s -> case s of
      Left why -> refuse pm "apply" why
      Right (rh, body, f) -> do
        inside <- agentInside pm rh body
        case (inside, listenerUrlProblem url password (pfMusicURL f)) of
          (Just why, _) -> refuse pm "apply" why
          (_, Just why) -> refuse pm "apply" why
          (Nothing, Nothing) -> do
            let new = TE.encodeUtf8 (T.strip url)
            p <- makePlan pm rh body f [("music_url", musicValue new)] False
            case p of
              Left why -> refuse pm "apply" why
              Right plan -> writeCard pm rh body f >>= \c -> case c of
                Left e -> refuse pm "apply" ("Could not save the restore card (" <> T.pack e <> "). Nothing was changed.")
                Right path -> do
                  say ("SAVED-OLD localID=" ++ show lid ++ " region=" ++ show rh
                       ++ " old=" ++ show (redactStreamUrl (T.unpack (bytesText (pfMusicURL f)))) ++ " card=" ++ path)
                  setStatus pm ("Setting the music on " <> parcelName f <> "...")
                  o <- changeSettings pm "apply" body f plan
                  case o of
                    Applied -> do
                      writeIORef (pmSaved pm) (Just (Saved rh lid (pfMusicURL f) new))
                      setStatus pm ("Done: " <> parcelName f <> " now plays " <> bytesText new
                                    <> ". The old music is saved: Put the old music back restores it.")
                    NotApplied _ -> do
                      -- Saved anyway: the region may still apply it after our checks. Put the old
                      -- music back re-reads the land and only writes if our URL is really there.
                      writeIORef (pmSaved pm) (Just (Saved rh lid (pfMusicURL f) new))
                      setStatus pm (outcomeText o <> " If it changes later, Put the old music back still works.")
                    other -> setStatus pm (outcomeText other)

restoreOp :: PM -> IO ()
restoreOp pm = do
  ms <- readIORef (pmSaved pm)
  rhNow <- readIORef (ucRegionHandle (pmCfg pm))
  tp <- teleporting
  case ms of
    _ | tp -> refuse pm "restore" "A teleport is under way. Nothing was changed."
    Nothing -> refuse pm "restore" "There is no saved music to put back."
    Just sv
      | svRegion sv /= rhNow ->
          refuse pm "restore" "The land whose music was changed is in another region. Go back there to put the old music back."
      | otherwise -> do
          setStatus pm "Checking this land..."
          s <- snapshot pm (svLocalId sv)
          case s of
            Left why -> refuse pm "restore" why
            Right (rh, body, f)
              | pfMusicURL f == svOld sv -> do
                  writeIORef (pmSaved pm) Nothing
                  refuse pm "restore" ("The old music is already playing here (" <> musicOr (svOld sv)
                                       <> "). Nothing to put back.")
              | pfMusicURL f /= svNew sv -> do
                  writeIORef (pmSaved pm) Nothing
                  refuse pm "restore" ("The music here was changed since (now " <> musicOr (pfMusicURL f)
                                       <> "). Not overwriting it.")
              | otherwise -> makePlan pm rh body f [("music_url", musicValue (svOld sv))] False >>= \p -> case p of
                  Left why -> refuse pm "restore" why
                  Right plan -> writeCard pm rh body f >>= \c -> case c of
                    Left e -> refuse pm "restore" ("Could not save the restore card (" <> T.pack e <> "). Nothing was changed.")
                    Right path -> do
                      say ("RESTORING localID=" ++ show (svLocalId sv) ++ " to old=" ++ show (redactStreamUrl (T.unpack (bytesText (svOld sv))))
                           ++ " card=" ++ path)
                      o <- changeSettings pm "restore" body f plan
                      case o of
                        Applied -> do
                          writeIORef (pmSaved pm) Nothing
                          setStatus pm ("Done: the old music is back (" <> musicOr (svOld sv) <> ").")
                        other -> setStatus pm (outcomeText other)

musicValue :: BS.ByteString -> LLSD
musicValue = LLSDString . T.unpack . bytesText

-- | DJ panel Loop box / About Land > Media: change the CAP keys a person set. Fresh snapshot;
-- only keys whose value really differs from it are written and may move (typed values must
-- pass 'editShapeProblem'). No rights check of ours: the sim decides (Envy 10-24).
editOp :: PM -> [(String, LLSD)] -> IO ()
editOp pm edits = do
  setStatus pm "Checking this land..."
  tp <- teleporting
  ep <- agentParcel pm
  case ep of
    _ | tp -> refuse pm "edit" "A teleport is under way. Nothing was changed."
    Left why -> refuse pm "edit" why
    Right lid -> snapshot pm lid >>= \s -> case s of
      Left why -> refuse pm "edit" why
      Right (rh, body, f) -> do
        inside <- agentInside pm rh body
        case inside of
          Just why -> refuse pm "edit" why
          Nothing -> makePlan pm rh body f edits True >>= \p -> case p of
            Left why -> refuse pm "edit" why
            Right plan -> writeCard pm rh body f >>= \c -> case c of
              Left e -> refuse pm "edit" ("Could not save the restore card (" <> T.pack e <> "). Nothing was changed.")
              Right path -> do
                let change = T.pack (intercalate ", " (map describeEdit (plChanged plan)))
                say ("EDIT localID=" ++ show lid ++ " changing=" ++ show (plChanged plan) ++ " card=" ++ path)
                setStatus pm ("Changing " <> parcelName f <> " (" <> change <> ")...")
                o <- changeSettings pm "edit" body f plan
                setStatus pm $ case o of
                  Applied -> "Done: " <> parcelName f <> " now has " <> change
                             <> ". The old values are saved on a restore card."
                  other -> outcomeText other

-- | Write the plan's CAP body (the snapshot with only the changed keys replaced) and check
-- it: only the changed keys may move. On any other movement put the snapshot back: over UDP
-- at once when a UDP-carried key moved (the cap is never trusted to fix its own misread);
-- over the cap when only keys UDP cannot carry moved, then over UDP if that leaves a
-- UDP-carried key off. Never a cap write after the UDP restore: it would send the same
-- flags again.
changeSettings :: PM -> String -> LLSD -> ParcelFields -> Plan -> IO Outcome
changeSettings pm op snapBody f plan = do
  g <- sendGuard pm (plRegion plan) (Just (plCap plan))
  outcome <- case g of
    Just why -> pure (NotSent why)
    Nothing -> do
      say ("WRITE op=" ++ op ++ " route=CAP localID=" ++ show lid
           ++ concat [ " " ++ p ++ " " ++ show (snapValue p) ++ " -> " ++ show v | (p, v) <- paths ]
           ++ " (every other documented key copied from the snapshot)")
      (r, alerts) <- writeAndCheck pm lid snapBody writeTargets False (postCap pm (plCap plan) (plWrite plan))
      case r of
        Checked -> pure Applied
        Unchanged -> pure (NotApplied alerts)
        Moved keys -> do
          let step = restoreStep keys
          say ("STOP op=" ++ op ++ " moved=" ++ show keys ++ " -> putting the snapshot back over " ++ routeName step)
          case step of
            UdpRestore -> udpBack keys
            CapRestore -> capBack keys
  say ("RESULT op=" ++ op ++ " outcome=" ++ outcomeTag outcome ++ " localID=" ++ show lid)
  pure outcome
  where
    lid = pfLocalId f
    -- (readback path, new value) of every changed key; the CAP and readback values agree in type.
    paths = [ (p, v) | (k, v) <- plChanged plan, Just p <- [lookup k editablePaths] ]
    snapValue p = maybe LLSDUndefined id (replyValueAt snapBody p)
    writeTargets = [ (p, v, [snapValue p]) | (p, v) <- paths ]
    backTargets = [ (p, snapValue p, [v]) | (p, v) <- paths ]
    routeName UdpRestore = "UDP (a key the UDP update carries moved: the cap is not trusted to fix it)"
    routeName CapRestore = "the CAP (only keys the UDP update cannot carry moved)"
    capBack keys = do
      g <- sendGuard pm (plRegion plan) (Just (plCap plan))
      case g of
        Just why -> pure (StoppedNotRestored keys ["(restore not sent: " ++ T.unpack why ++ ")"])
        Nothing -> do
          say ("RESTORE op=" ++ op ++ " route=CAP (the snapshot's own keys)")
          (r2, _) <- writeAndCheck pm lid snapBody backTargets True (postCap pm (plCap plan) (plCapBack plan))
          case r2 of
            Checked -> pure (StoppedRestored keys)
            Moved off | restoreStep off == CapRestore -> pure (StoppedNotRestored keys off)
            _ -> do
              say ("STOP op=" ++ op ++ " the CAP restore left a UDP-carried key off -> putting the snapshot back over UDP")
              udpBack keys
    udpBack keys = do
      g <- sendGuard pm (plRegion plan) Nothing
      case g of
        Just why -> pure (StoppedNotRestored keys ["(UDP restore not sent: " ++ T.unpack why ++ ")"])
        Nothing -> do
          say ("RESTORE op=" ++ op ++ " route=UDP (the snapshot's 19 fields; restore only; it turns Media Loop on)")
          (r3, _) <- writeAndCheck pm lid snapBody backTargets True
                       (sendParcelPropertiesUpdate (pmCfg pm) (plUdpBack plan) >> pure Nothing)
          pure $ case r3 of
            Checked -> StoppedRestored keys
            Moved off | not (any udpCarried off) -> StoppedRestoredUdp keys off
            Moved off -> StoppedNotRestored keys off
            Unchanged -> StoppedNotRestored keys (map fst paths)

-- | Run @send@, then up to 3 readbacks 2 s apart, each judged against the snapshot and the
-- changed paths (path, value wanted, values it may still hold). Checked = every changed path
-- at its target and nothing else moved (counters excepted).
-- A write (@restoring@ False): Moved = keys outside the set moved or a changed path became a
-- value nobody wrote (at the first such readback), PARTIAL (some changed paths landed, some
-- not, after 3 tries), or no readback at all; Unchanged = none of them landed, nothing else
-- moved (NOT APPLIED).
-- A restore (@restoring@ True): keeps reading until its changed paths land, then Moved = the
-- keys still off the snapshot.
writeAndCheck :: PM -> Int32 -> LLSD -> [(String, LLSD, [LLSD])] -> Bool -> IO (Maybe String)
              -> IO (Check, [String])
writeAndCheck pm lid snapBody targets restoring send = do
  writeIORef (pmAlerts pm) (Just [])
  note <- send
  r <- loop (1 :: Int) Nothing
  alerts <- maybe [] id <$> atomicModifyIORef' (pmAlerts pm) (\a -> (Nothing, a))
  forM_ alerts $ \a -> say ("ALERT during the write: " ++ a)
  pure (r, maybe id (:) note alerts)
  where
    changed = [ p | (p, _, _) <- targets ]
    off j = if restoring then jOutside j ++ jBecame j ++ jNotYet j else jOutside j ++ jBecame j
    loop n lastJ
      | n > 3 = pure $ case lastJ of
          Nothing -> Moved ["(no readback in 3 tries)"]
          Just j
            | restoring || not (null (jOutside j)) -> Moved (off j)
            | otherwise -> maybe Unchanged Moved (partialAfterWrite changed (jNotYet j))
      | otherwise = do
          threadDelay 2000000
          rb <- ask pm lid
          case rb of
            Nothing -> do
              say ("READBACK try=" ++ show n ++ " no answer")
              loop (n + 1) lastJ
            Just (tag, body) -> do
              let j = judgeReadback snapBody targets body
                  d = parcelReplyDiff snapBody body
              say ("READBACK tag=" ++ show tag ++ " try=" ++ show n
                   ++ " outside=" ++ show (jOutside j) ++ " became=" ++ show (jBecame j)
                   ++ " notYet=" ++ show (jNotYet j) ++ " counters=" ++ show (rdVolatileKeys d)
                   ++ " raw=" ++ rawForLog (show body))
              if judgeApplied j then pure Checked
              else if not (null (jBecame j)) then pure (Moved (off j))
              else if not (null (jOutside j)) && (null (jNotYet j) || not restoring) then pure (Moved (off j))
              else loop (n + 1) (Just j)

-- | POST one CAP body. The whole body is logged; the cap URL never is. Just a note for the
-- panel when the reply was not 2xx; the readbacks decide the outcome either way.
postCap :: PM -> String -> LLSD -> IO (Maybe String)
postCap pm url body = do
  let xml = serializeXML body
  say ("CAPBODY " ++ rawForLog (show (bytesText xml)))
  r <- try $ do
    req0 <- HC.parseRequest url
    let req = req0
              { HC.method = "POST"
              , HC.requestBody = HC.RequestBodyBS xml
              , HC.requestHeaders =
                  [ ("Content-Type", "application/llsd+xml")
                  , ("Accept", "application/llsd+xml")
                  ]
              , HC.responseTimeout = HC.responseTimeoutMicro (30 * 1000000)
              }
    HC.httpLbs req (pmHttp pm)
  case r of
    Left (e :: SomeException) -> do
      let note = "the request failed: " ++ take 200 (hideCap (show e))
      say ("CAP-REPLY " ++ note)
      pure (Just note)
    Right resp -> do
      let code = HT.statusCode (HC.responseStatus resp)
          text = take 300 (T.unpack (bytesText (LBS.toStrict (HC.responseBody resp))))
      say ("CAP-REPLY http=" ++ show code ++ " body=" ++ rawForLog (show text))
      pure (if code >= 200 && code < 300 then Nothing else Just ("HTTP " ++ show code ++ ": " ++ text))
  where
    -- A cap URL is a bearer secret: hide it (whole, its path, its last segment) in whatever
    -- an exception prints.
    capPath = dropWhile (/= '/') (drop 3 (dropWhile (/= ':') url))
    lastSeg = reverse (takeWhile (/= '/') (reverse url))
    secrets = filter ((>= 8) . length) [url, capPath, lastSeg]
    hideCap [] = []
    hideCap s@(c : cs) = case [ p | p <- secrets, p `isPrefixOf` s ] of
      (p : _) -> "<cap>" ++ hideCap (drop (length p) s)
      [] -> c : hideCap cs

outcomeTag :: Outcome -> String
outcomeTag o = case o of
  Applied -> "APPLIED"
  NotApplied _ -> "NOT-APPLIED"
  NotSent why -> "REFUSED " ++ T.unpack why ++ " Nothing was sent."
  StoppedRestored ks -> "STOPPED-RESTORED moved=" ++ show ks
  StoppedRestoredUdp ks ks2 -> "STOPPED-RESTORED-UDP moved=" ++ show ks ++ " handFix=" ++ show ks2
  StoppedNotRestored ks ks2 -> "STOPPED-RESTORE-FAILED moved=" ++ show ks ++ " still=" ++ show ks2

outcomeText :: Outcome -> T.Text
outcomeText o = case o of
  Applied -> "Done."
  NotApplied alerts ->
    "This land didn't accept the change (no rights here?)."
    <> (if null alerts then "" else " The region said: " <> T.pack (unwords alerts))
  NotSent why -> why <> " Nothing was changed."
  StoppedRestored ks ->
    stopped ks <> ". The old settings were put back and checked. Nothing was changed."
  StoppedRestoredUdp ks ks2 ->
    stopped ks <> ". The old settings were put back, except " <> names ks2
    <> ": set those in About Land > Media (the restore card in parcel_restore_cards has the old values)."
  StoppedNotRestored ks _ ->
    stopped ks <> ", and the old settings could NOT be put back. The restore card in"
    <> " parcel_restore_cards has every old value."
  where
    -- A PARTIAL write (see 'partialAfterWrite') moved nothing else: say so, not "other settings".
    stopped ks
      | any ("partial:" `isPrefixOf`) ks = "Stopped: only part of the change landed"
      | otherwise = "Stopped: other land settings moved too (" <> names ks <> ")"
    names = T.pack . intercalate ", " . map pathLabel . filter (not . ("partial:" `isPrefixOf`))
