{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Phase 0C: Callback wiring extracted from OpenGirl.hs.
-- All writeIORef (ucOnX udpCfg) callback closures, bundled via CallbackContext.
module Viewer.CallbackWiring
  ( -- * Context record
    CallbackContext(..)
    -- * Wiring
  , wireCallbacks
  , makeEQCallback
    -- * EEP environment
  , resetEEPForRegion
  , fetchAndApplyEEP
  , publishEEPApplyReady
  ) where

import qualified Viewer.GUI.PeopleController as PeopleController
import Data.IORef
import Data.Word (Word8, Word16, Word32, Word64)
import Data.Int (Int32)
import Data.Bits (shiftR, (.&.))
import Control.Monad (when, unless, forM, forM_, forever)
import Control.Exception (evaluate, try, catch, finally, onException, SomeException)
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (MVar, readMVar, withMVar, modifyMVar_, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (atomically, readTVar, writeTVar)
import System.IO (hFlush, stdout)
import Data.Time.Clock (getCurrentTime, diffUTCTime)
import Data.List (foldl')
import Numeric (showFFloat, showHex)
import GHC.Float (castFloatToWord32)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Sequence as Seq
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Vector as V
import qualified Viewer.ReplayHttpClient as HC
import qualified Viewer.LandmarkAsset as LA
import qualified Network.HTTP.Types.Status as HT
import qualified Viewer.NetworkReplay as NetReplay
import qualified Viewer.ScriptPermissions as SP
import qualified Viewer.LiveScript as LS
import qualified Viewer.AccountBlockList as ABL
import Viewer.HttpThrottle (httpLbsCaptured)
import Viewer.StrictPublish (atomicModifyIORefForced, atomicWriteIORefForced)
import Linear (V3(..))

import LLCommon.UUID (LLUUID, uuidToString, uuidFromString, uuidBytes, isNull, nullUUID)
import LLCommon.LLSD (LLSD(..), mapGet, asInteger, asString, asUUID)
import LLCommon.LLSDSerialize (serializeXML, deserialize)
import LLMessage.RegionHandle (gridToRegionHandle, fromRegionHandle)
import Viewer.UdpCircuit
import Viewer.ParcelMusic (installParcelMusic)
import Viewer.LaunchManifest (maskAvatarId, maskFreeText, maskGroupId, redactStreamUrl)
import Viewer.ParcelMusicCore (ParcelGeneral(..))
import Viewer.NameLookup (LookupKind(..), nearbyNames)
import Viewer.SceneTypes
import Viewer.SceneFFI (sceneUpdateGLTFOverride, sceneGetObject, cToSceneObject)
import Viewer.Skeleton (lookupJointIndex)
import Viewer.VisualParams (AvatarDistortions(..), decodeVisualParams)
import Viewer.Avatar.Live (ownShownRef, previewHookRef, unsavedFileRef)
import Viewer.Avatar.SaveShape (Shown(..))
import Viewer.Avatar.UnsavedShape (unsavedFile)
import Viewer.Skinning.AvatarSlot (avatarSlotFeedEnabled)
import Viewer.AnimationCache (AnimCache, requestAnimation)
import Viewer.AnimationState (AvatarAnimState, emptyAnimState, updateSignaledAnims)
import qualified Viewer.AnimeshAnim as AA
import Audio.SoundCache (SoundCache, triggerSound)
import Audio.WorkerClient (AudioWorker)
import Viewer.MusicSwitch (applyMusic)
import Viewer.EventQueue (EQCallback(..))
import Viewer.TeleportFFI (teleportSetPending, teleportGetPhase, teleportReset, tpRequested)
import Viewer.TeleportHandler
  ( TeleportRetryController, teleportStartRequest
  , teleportRequestSucceeded, teleportRequestFailed, classifyTeleportFailure )
import Viewer.GUI.PanelState
import Viewer.GUI.MapTeleport (MapWishAnswer(..), takeMapTeleport, dropMapTeleportMoved)
import Viewer.InventoryHandler (publishNodes, invEntryChars)
import Viewer.GUI.MessageWiring
import Viewer.RLVState (RLVStateData(rlvEnabled, rlvHiddenChat))
import Viewer.RLV (parseRLVMessage, RLVParseResult(..), processRLVMessage, rlvIsCommandChat, rlvHideFromChat)
import Viewer.RLVEarly (RLVEarlyQueue, RLVLine(..), rlvEarlyOffer)
import Viewer.AvatarAttachmentCache (AttachmentCache)
import Viewer.TextureCache (TextureCache, requestEnvironmentTextures)
import Renderer.Types (SkyParams(..), EnvironmentParams(..), WaterParams(..))
import Viewer.SkyCompute (computeSkyFromSun)
import Viewer.EEPParser (FixedSky, keepFixedSky, forgetFixedSky, parseEnvironmentSettings, parseExtEnvironment, defaultSkyParams, defaultWaterParams
                        , DayCycle(..), parseDayCycleSky, interpSkyAt, waterInForce
                        , workedOutSky)
import Viewer.EnvironmentSettings
  ( EnvironmentCapability(..), EnvironmentScope(..), EnvironmentSettings(..)
  , EnvironmentFetchState(..), EnvironmentReply(..)
  , replySettings, environmentPending, answerLimit, watchForAnswer
  , decodeEnvironmentSettings, defaultEnvironmentFetchState
  , summarizeEnvironmentState, activateEffectiveEnvironment
  , parcelEnvironmentUrl
  )

-- | All IORefs/TVars captured by the callback closures in main.
data CallbackContext = CallbackContext
  { ccUdpCfg               :: !UdpConfig
  , ccGuiState             :: !GUIState
  , ccLogConsole           :: !(String -> IO ())
  , ccLogConsoleInfo       :: !(String -> IO ())
  , ccAvatarDistortionsRef :: !(IORef (Map.Map LLUUID AvatarDistortions))
  , ccPaletteInvalidQueueRef :: !(IORef [LLUUID])
    -- S1b engine per-avatar appearance slot feed queue. The appearance callback
    -- appends the avatar UUID (pure data — never calls the engine on the UDP
    -- thread); the render thread drains it and feeds the engine slot.
  , ccAvatarSlotFeedQueueRef :: !(IORef [LLUUID])
  , ccAvatarAnimStateRef   :: !(IORef (Map.Map LLUUID AvatarAnimState))
  , ccVacuumAnimSetRef     :: !(Maybe (IORef (Set.Set LLUUID)))
  , ccViewerAssetCapRef    :: !(IORef String)
  , ccAnimCache            :: !AnimCache
  , ccSoundCache           :: !(Maybe SoundCache)
  , ccAudioWorker          :: !(Maybe AudioWorker)
  , ccParcelStreamRef      :: !(IORef (Maybe String))  -- active music URL (committed)
  , ccCapsMVar             :: !(MVar (Map.Map String String))
  , ccHttpMgr              :: !HC.Manager
  , ccInvState             :: !InventoryState
  , ccAgentFirstName       :: !String
  , ccAgentLastName        :: !String
  , ccRLVStateData         :: !(Maybe RLVStateData)
  , ccRLVEarly             :: !(Maybe RLVEarlyQueue)  -- ^ RLV B1 (c): lines queue here until the RLV actions exist (OpenGirl drains it)
  , ccAttachmentCache      :: !(Maybe AttachmentCache)
  , ccSkyParamsRef         :: !(IORef SkyParams)
  , ccWaterParamsRef       :: !(IORef WaterParams)
  , ccEnvParamsRef         :: !(IORef EnvironmentParams)
  , ccFixedSky             :: !(FixedSky (SkyParams, EnvironmentParams))
    -- ^ The region's own fixed sky: the render loop writes the time buttons' skies over the two refs above.
  , ccSunDirTargetRef      :: !(IORef (Float, Float, Float))
  , ccSunPhaseRef          :: !(IORef Float)
  , ccEEPCapUrlRef         :: !(IORef String)
  , ccEEPActiveRef         :: !(IORef Bool)
  , ccTextureCache         :: !TextureCache
  , ccGetTextureCapRef     :: !(IORef String)
  , ccEEPEnabled           :: !Bool
    -- ^ FREE immutable session configuration; default True, diagnostic opt-out.
  , ccEEPApplyGate         :: !(MVar Bool)
    -- ^ PIN_SEQ(renderer-ready -> eep-apply). False during renderer init; the
    --   sole StageRendererReady publication changes it to True. The MVar also
    --   serializes all later environment and TextureCache application.
  , ccEnvironmentSettingsRef :: !(IORef EnvironmentFetchState)
    -- ^ Renderer-independent EEP state for the future render rung.
  , ccRegionEnvironmentRef :: !(IORef EnvironmentReply)
  , ccParcelEnvironmentRef :: !(IORef EnvironmentReply)
  , ccParcelLocalIdRef     :: !(IORef (Maybe Int))
  , ccEnvironmentEpochRef  :: !(IORef Word64)
  , ccParcelEpochRef       :: !(IORef Word64)
  , ccBakedTexCacheRef     :: !(IORef [LLUUID])
  , ccDayCycleRef          :: !(IORef (Maybe DayCycle))
    -- ^ Parsed EEP day cycle for the current region (Nothing = static/no cycle).
    --   When present + EEP active, SimulatorViewerTimeMessage advances the sky.
  , ccRegionTimeRef        :: !(IORef (Double, Float))
  , ccTeleportRetry        :: !TeleportRetryController
    -- ^ (regionTimeSec, secPerDay) — latest region day clock from the time message.
  }

recordVacuumAnims :: Maybe (IORef (Set.Set LLUUID)) -> [LLUUID] -> IO ()
recordVacuumAnims Nothing _ = pure ()
recordVacuumAnims (Just seenRef) animIds =
  atomicModifyIORef' seenRef $ \seen ->
    let !seen' = foldl' (flip Set.insert) seen animIds
    in (seen', ())

-- | Local helper: format a Float to 4 decimal places.
showF :: Float -> String
showF x = showFFloat (Just 4) x ""

-- | Refresh landmark populations only while the Landmarks panel is open (an immediate pass at the
-- open, then every five minutes; a pass stops early when the panel closes). Landmarks P4
-- (lane-GUI 2026-12-17): a landmark's region comes from its ASSET (Viewer.LandmarkAsset), read at
-- most 4 at a time and only for landmarks whose region is not in the on-disk cache yet; then one
-- paced MapItemRequest per UNIQUE region. Counts are published per landmark asset id
-- (wmsLandmarkPopulations), which is all the panel reads.
-- r2 (12-17): a record that names its region by id only (every live-grid landmark) gets its handle
-- from RegionHandleRequest -> RegionIDAndHandleReply: one request per unique region id, at most 4
-- outstanding, only while the panel is open, kept in a session map; a region with no reply is asked
-- again on the next pass. The disk cache keeps asset -> region (handle or id).
-- PIN class: PIN_SOLE_FORCER(landmark-population loop state). The loop thread is the only reader
-- and writer of its region cache and unread set; each short asset-read worker forces only its own
-- HTTP result (a strict FetchOutcome), so no thunk is shared between threads. The published map's
-- values are strict and forced here before the write. The region-id -> handle session map is
-- written only by the UDP thread's RegionIDAndHandleReply callback, via atomicModifyIORefForced
-- (Data.Map.Strict, Word64 values: the stored map holds no thunk), and read only by this loop.
landmarkPopulationLoop
  :: UdpConfig -> GUIState -> IORef String -> HC.Manager -> (String -> IO ()) -> IO ()
landmarkPopulationLoop udpCfg guiState capRef mgr logInfo = do
  handlesRef <- newIORef Nothing      -- asset id (lower case) -> region; Nothing = disk cache not read yet
  unreadRef <- newIORef Set.empty     -- assets whose read failed for good this session (404, no region line)
  detailLeftRef <- newIORef (2 :: Int) -- asset reads still to log in full this session
  rowsLineRef <- newIORef ""          -- the last "[Landmarks] Rows:" line (logged only when it changes)
  regionIdsRef <- newIORef Map.empty  -- region id (lower case) -> handle, this session (0 = the sim knows no such region)
  writeIORef (ucOnRegionIDAndHandleReply udpCfg) $ \rid h ->
    let !key = T.pack (uuidToString rid)
    in atomicModifyIORefForced regionIdsRef (\m -> (Map.insert key h m, ()))
  forever $ do
    let wms = gsWorldMap guiState
    panelOpen <- landmarksPanelOpen guiState
    active <- readIORef (wmsLandmarkPopRefreshActive wms)
    lastRefresh <- readIORef (wmsLandmarkPopLastRefresh wms)
    now <- getCurrentTime
    let due = case lastRefresh of
                Nothing -> True
                Just t  -> diffUTCTime now t >= 300
    when (panelOpen && due && not active) $ do
      writeIORef (wmsLandmarkPopRefreshActive wms) True
      (refreshLandmarkPopulations udpCfg guiState capRef mgr handlesRef unreadRef detailLeftRef rowsLineRef
         regionIdsRef logInfo
         `catch` \(e :: SomeException) ->
            logInfo ("[Landmarks] Population refresh failed: " ++ take 200 (show e)))
        `finally` writeIORef (wmsLandmarkPopRefreshActive wms) False
    threadDelay 5000000

landmarksPanelOpen :: GUIState -> IO Bool
landmarksPanelOpen guiState =
  Map.findWithDefault False "Landmarks" <$> readIORef (gsPanelOpen guiState)

setLandmarkPopulationRefreshing
  :: WorldMapState -> [T.Text] -> IO ()
setLandmarkPopulationRefreshing wms keys =
  atomicModifyIORef' (wmsLandmarkPopulations wms) $ \old ->
    let fresh = Map.fromList
          [ (key, case Map.lookup key old of
                    Just p  -> p { lmpRefreshing = True }
                    Nothing -> LandmarkPopulation Nothing Nothing True)
          | key <- keys ]
    in (fresh, ())

finishLandmarkPopulationUnknown :: WorldMapState -> T.Text -> IO ()
finishLandmarkPopulationUnknown wms key =
  atomicModifyIORef' (wmsLandmarkPopulations wms) $ \m ->
    (Map.adjust (\p -> p { lmpRefreshing = False }) key m, ())

finishLandmarkPopulationCounts :: WorldMapState -> [T.Text] -> Int -> IO ()
finishLandmarkPopulationCounts wms keys !count = do
  now <- getCurrentTime
  let !p = LandmarkPopulation (Just count) (Just now) False
  atomicModifyIORef' (wmsLandmarkPopulations wms) $ \m ->
    (foldl' (\acc key -> Map.insert key p acc) m keys, ())

-- | Wait for the matching MapItemReply. Replies carry no request id, so the
-- refresher deliberately keeps exactly one request in flight. A short settle
-- after the first matching packet also lets a multi-packet cluster list finish.
awaitLandmarkPopulation :: WorldMapState -> T.Text -> Int -> IO (Maybe Int)
awaitLandmarkPopulation wms key attempts = do
  inFlight <- readIORef (wmsLandmarkPopInFlight wms)
  case inFlight of
    Just (key', _, _, _, True) | key' == key -> do
      threadDelay 350000
      atomicModifyIORef' (wmsLandmarkPopInFlight wms) $ \m ->
        case m of
          Just (k, _, _, total, _) | k == key -> (Nothing, Just total)
          _                                   -> (m, Nothing)
    _ | attempts <= 0 -> do
          atomicModifyIORef' (wmsLandmarkPopInFlight wms) $ \m ->
            case m of
              Just (k, _, _, _, _) | k == key -> (Nothing, ())
              _                               -> (m, ())
          pure Nothing
      | otherwise -> threadDelay 100000 >> awaitLandmarkPopulation wms key (attempts - 1)

-- | One region's count, published to every landmark asset in that region.
queryLandmarkPopulation
  :: UdpConfig
  -> WorldMapState
  -> ((Word16, Word16), [T.Text])
  -> IO Bool
queryLandmarkPopulation udpCfg wms ((gx, gy), assets) = do
  let key = LA.landmarkGridKey (gx, gy)
  writeIORef (wmsLandmarkPopInFlight wms) (Just (key, gx, gy, 0, False))
  sent <- try (sendMapItemRequest udpCfg mapItemAgentLocations
                 (regionHandleFromGrid gx gy))
            :: IO (Either SomeException ())
  result <- case sent of
    Left _ -> do
      writeIORef (wmsLandmarkPopInFlight wms) Nothing
      pure Nothing
    Right _ -> awaitLandmarkPopulation wms key 30
  case result of
    Just count -> finishLandmarkPopulationCounts wms assets count >> pure True
    Nothing    -> mapM_ (finishLandmarkPopulationUnknown wms) assets >> pure False

-- | Read the given landmark assets, at most 4 at a time; stops between batches when the panel closes.
readLandmarkAssets
  :: HC.Manager -> String -> IO Bool -> [T.Text] -> IO [(T.Text, LA.FetchOutcome, LA.FetchDetail)]
readLandmarkAssets mgr capUrl stillOpen = go
  where
    go [] = pure []
    go ids = do
      open <- stillOpen
      if not open
        then pure []
        else do
          let (batch, rest) = splitAt 4 ids
          vars <- forM batch $ \assetId -> do
            v <- newEmptyMVar
            _ <- forkIO $ do
              r <- try (LA.fetchLandmarkRegion mgr capUrl assetId)
              (!o, !d) <- either (\(e :: SomeException) -> pure (LA.LmTransport, LA.transportDetail e)) pure r
              putMVar v (assetId, o, d)
            pure v
          done <- mapM takeMVar vars
          (done ++) <$> go rest

-- | r2: ask the sim for the handles of the given region ids (lower-case UUID text), in waves of at
-- most 4 (at most 4 outstanding); the replies land in the map via the RegionIDAndHandleReply
-- callback. r3: the wave loop is 'LA.resolveInWaves' (a wave with no answer at all is asked again
-- after 15 s, then 30 s); this supplies the UDP send, the sleep and the reads. An id still without
-- a reply stays out of the map and is asked again on the next pass. Returns (requests sent, waves
-- asked again).
resolveRegionHandles :: UdpConfig -> IO Bool -> IORef (Map.Map T.Text Word64) -> [T.Text] -> IO (Int, Int)
resolveRegionHandles udpCfg stillOpen repliesRef =
  LA.resolveInWaves send (\ms -> threadDelay (ms * 1000)) stillOpen (readIORef repliesRef)
  where
    send t = case uuidFromString (T.unpack t) of
      Just rid | not (isNull rid) -> do
        _ <- (try (sendRegionHandleRequest udpCfg rid) :: IO (Either SomeException ()))
        pure True
      _ -> pure False

refreshLandmarkPopulations
  :: UdpConfig -> GUIState -> IORef String -> HC.Manager
  -> IORef (Maybe (Map.Map T.Text LA.LandmarkRegion)) -> IORef (Set.Set T.Text)
  -> IORef Int -> IORef String
  -> IORef (Map.Map T.Text Word64)
  -> (String -> IO ()) -> IO ()
refreshLandmarkPopulations udpCfg guiState capRef mgr handlesRef unreadRef detailLeftRef rowsLineRef
                           regionIdsRef logInfo = do
  let wms = gsWorldMap guiState
      lower = T.toLower
  -- Landmarks C1: the account's landmarks, by asset (several items can share one asset).
  landmarks <- slmRows <$> readIORef (gsServerLandmarks guiState)
  let assetIds = Set.toAscList (Set.fromList
        [ slAssetId lm | lm <- landmarks, LA.validAssetId (slAssetId lm) ])
      badIds = [ slAssetId lm | lm <- landmarks, not (LA.validAssetId (slAssetId lm)) ]
      isNullId t = not (T.null t) && T.all (\c -> c == '0' || c == '-') t
      rowsLine = "[Landmarks] Rows: " ++ show (length landmarks) ++ " landmark(s), "
                 ++ show (length assetIds) ++ " asset(s), " ++ show (length badIds)
                 ++ " without a valid asset id (null " ++ show (length (filter isNullId badIds))
                 ++ ", empty " ++ show (length (filter T.null badIds))
                 ++ ", other " ++ show (length (filter (\t -> not (T.null t) && not (isNullId t)) badIds)) ++ ")"
  lastRowsLine <- readIORef rowsLineRef
  when (rowsLine /= lastRowsLine) $ writeIORef rowsLineRef rowsLine >> logInfo rowsLine
  setLandmarkPopulationRefreshing wms assetIds
  -- The disk cache is read on the first pass (the panel's first open this session), not at login.
  cache0 <- readIORef handlesRef >>= \c -> case c of
    Just m -> pure m
    Nothing -> do
      m <- LA.loadLandmarkRegionCache
      logInfo ("[Landmarks] Region cache: " ++ show (Map.size m) ++ " landmark(s) known")
      pure m
  unread <- readIORef unreadRef
  capUrl <- readIORef capRef
  let missing = [ a | a <- assetIds, Map.notMember (lower a) cache0, Set.notMember (lower a) unread ]
  fetched <- if null capUrl || null missing
               then pure []
               else readLandmarkAssets mgr capUrl (landmarksPanelOpen guiState) missing
  let newRegions = [ (lower a, r) | (a, LA.LmRegion r, _) <- fetched ]
      gaveUp = [ lower a | (a, o, _) <- fetched, not (isRegion o), not (LA.fetchOutcomeRetries o) ]
      isRegion o = case o of { LA.LmRegion _ -> True; _ -> False }
      outcomeClass o = case o of
        LA.LmRegion (LA.LmRegionHandle _) -> "ok-handle"
        LA.LmRegion (LA.LmRegionId _)     -> "ok-region-id"
        LA.LmNoRegion  -> "no-region-line"
        LA.LmHttp st   -> "http-" ++ show st
        LA.LmTransport -> "no-answer"
      classes = Map.toList (Map.fromListWith (+) [ (outcomeClass o, 1 :: Int) | (_, o, _) <- fetched ])
  -- The first 2 reads of a session in full: what the server actually answered (asset id only).
  detailLeft <- readIORef detailLeftRef
  let detailed = take detailLeft fetched
  forM_ detailed $ \(a, o, d) ->
    logInfo ("[Landmarks] Asset read " ++ T.unpack (lower a) ++ ": " ++ outcomeClass o
             ++ " " ++ LA.describeFetchDetail d)
  writeIORef detailLeftRef (detailLeft - length detailed)
  LA.appendLandmarkRegionCache newRegions
  let !cache = foldl' (\m (a, r) -> Map.insert a r m) cache0 newRegions
  writeIORef handlesRef (Just cache)
  modifyIORef' unreadRef (\s -> foldl' (flip Set.insert) s gaveUp)
  unless (null fetched) $
    logInfo ("[Landmarks] Asset reads: " ++ show (length fetched) ++ " of " ++ show (length missing)
             ++ " " ++ show classes)
  when (null capUrl && not (null missing)) $
    logInfo "[Landmarks] Asset reads waiting: no ViewerAsset capability yet"
  -- r2: region ids -> handles. Only ids with no answer yet this session are asked (a zero answer
  -- counts as an answer: the sim knows no such region).
  known0 <- readIORef regionIdsRef
  let wantIds = Set.toAscList (Set.fromList
        [ rid | a <- assetIds, Just (LA.LmRegionId rid) <- [Map.lookup (lower a) cache]
              , Map.notMember rid known0 ])
  (asked, askedAgain) <- resolveRegionHandles udpCfg (landmarksPanelOpen guiState) regionIdsRef wantIds
  known <- readIORef regionIdsRef
  let answers = [ hh | rid <- wantIds, Just hh <- [Map.lookup rid known] ]
      answered = length answers
  -- Counts only: like the asset-read lines, no region id or position reaches the log.
  unless (null wantIds) $
    logInfo ("[Landmarks] Region handles: " ++ show (length wantIds) ++ " region id(s) to resolve, "
             ++ show asked ++ " asked (" ++ show askedAgain ++ " wave(s) asked again), "
             ++ show answered ++ " answered ("
             ++ show (length (filter (== 0) answers)) ++ " with handle 0), "
             ++ show (length wantIds - answered) ++ " left for the next pass")
  -- One MapItemRequest per region; every landmark asset in it gets the count.
  let handleOf a = case Map.lookup (lower a) cache of
        Just (LA.LmRegionHandle h) -> Just h
        Just (LA.LmRegionId rid)   -> case Map.lookup rid known of
                                        Just h | h /= 0 -> Just h
                                        _               -> Nothing
        Nothing                    -> Nothing
      byGrid = Map.toList (Map.fromListWith (++)
        [ (LA.gridOfRegionHandle h, [a]) | a <- assetIds, Just h <- [handleOf a] ])
      noRegion = [ a | a <- assetIds, Nothing <- [handleOf a] ]
  mapM_ (finishLandmarkPopulationUnknown wms) noRegion
  let queryAll [] acc = pure (reverse acc)
      queryAll (target : rest) acc = do
        open <- landmarksPanelOpen guiState
        if not open
          then do
            mapM_ (finishLandmarkPopulationUnknown wms) (concatMap snd (target : rest))
            pure (reverse acc)
          else do
            ok <- queryLandmarkPopulation udpCfg wms target
            threadDelay 100000
            queryAll rest (ok : acc)
  results <- queryAll byGrid []
  unless (null assetIds) $ logInfo $ "[Landmarks] Population refresh: " ++ show (length (filter id results)) ++ "/"
         ++ show (length byGrid) ++ " regions counted (" ++ show (length assetIds) ++ " landmarks, "
         ++ show (length noRegion) ++ " without a known region)"
  -- The five-minute clock starts only after a pass over a loaded list with the panel still open: with
  -- no landmarks loaded yet (no network at all) or the panel closed part way, the next pass comes at
  -- the loop's next 5 s tick after the panel is open again.
  stillOpen <- landmarksPanelOpen guiState
  when (stillOpen && not (null assetIds)) $ do
    finishedAt <- getCurrentTime
    writeIORef (wmsLandmarkPopLastRefresh wms) (Just finishedAt)

-- | Wire all 31 ucOn* callbacks on the UdpConfig.
{-# INLINE wireCallbacks #-}
wireCallbacks :: CallbackContext -> IO ()
wireCallbacks ctx = do
  -- Unpack context into local bindings so callback bodies are verbatim copies.
  let udpCfg = ccUdpCfg ctx
      guiState = ccGuiState ctx
      logConsole = ccLogConsole ctx
      logConsoleInfo = ccLogConsoleInfo ctx
      avatarDistortionsRef = ccAvatarDistortionsRef ctx
      paletteInvalidQueueRef = ccPaletteInvalidQueueRef ctx
      avatarSlotFeedQueueRef = ccAvatarSlotFeedQueueRef ctx
      avatarAnimStateRef = ccAvatarAnimStateRef ctx
      viewerAssetCapRef = ccViewerAssetCapRef ctx
      animCache = ccAnimCache ctx
      mSoundCache = ccSoundCache ctx
      mAudioWorker = ccAudioWorker ctx
      parcelStreamRef = ccParcelStreamRef ctx
      capsMVar = ccCapsMVar ctx
      httpMgr = ccHttpMgr ctx
      invState = ccInvState ctx
      first = ccAgentFirstName ctx
      lastN = ccAgentLastName ctx
      teleportRetry = ccTeleportRetry ctx
      vacuumAnimSetRef = ccVacuumAnimSetRef ctx
      dbgLog msg = putStrLn msg >> hFlush stdout

  -- 1. Wire AvatarAppearance callback
  ownShapeLogRef <- newIORef (0 :: Word64, 0 :: Int)   -- [OWN-SHAPE] (region entry, lines printed in it)
  -- "My avatar" (Viewer.GUI.AvatarEditor) draws its unsaved numbers through this, on hs-render, with the same three
  -- writes as the callback below. No shape of ours in the map = a teleport has just emptied it: the server sends it again,
  -- and the window asks anew then.
  writeIORef previewHookRef $ \change -> do
    let self = ucAgentId udpCfg
    drawn <- Map.lookup self <$> readIORef avatarDistortionsRef
    forM_ (change <$> drawn) $ \shape -> do
      _ <- evaluate (V.foldl' (\a (V3 x y z) -> a + x + y + z) 0 (adScales shape))
      _ <- evaluate (V.foldl' (\a (V3 x y z) -> a + x + y + z) 0 (adOffsets shape))
      atomicModifyIORefForced avatarDistortionsRef (\m -> (Map.insert self shape m, ()))
      atomicModifyIORefForced paletteInvalidQueueRef (\q -> (self : q, ()))
      when avatarSlotFeedEnabled $ atomicModifyIORefForced avatarSlotFeedQueueRef (\q -> (self : q, ()))
  -- Its unsaved changes go into a file of this account. A replay is nobody's login and has none.
  replaying <- NetReplay.isReplayActive
  unless replaying $ unsavedFile (ucAgentId udpCfg) >>= writeIORef unsavedFileRef . Just
  writeIORef (ucOnAppearance udpCfg) $ \senderId vpBytes tailA -> do
    -- The appearance hover is no slider, so it joins the shape here. No hover block = 0, as the reference does.
    let !distortions = (decodeVisualParams vpBytes)
          { adAppearanceHover = case atHover tailA of { Just (V3 _ _ hz) -> hz; Nothing -> 0 } }
    -- Force vector elements to NF to prevent lazy thunks leaking into shared IORef.
    -- Without this, render thread evaluating thunks concurrently with UDP thread
    -- causes GHC optimistic blackholing race → heap corruption → AV.
    _ <- evaluate (V.foldl' (\a (V3 x y z) -> a + x + y + z) 0 (adScales distortions))
    _ <- evaluate (V.foldl' (\a (V3 x y z) -> a + x + y + z) 0 (adOffsets distortions))
    -- Sweep batch 1: forced publish (Viewer.StrictPublish), so hs-render never
    -- reads a selector thunk of this write.
    atomicModifyIORefForced avatarDistortionsRef (\m -> (Map.insert senderId distortions m, ()))
    -- Queue palette invalidation for render thread (don't free here — use-after-free race)
    atomicModifyIORefForced paletteInvalidQueueRef (\q -> (senderId : q, ()))
    -- S1b: queue the engine per-avatar appearance-slot feed for the render thread.
    -- Pure UUID cons (mirrors paletteInvalidQueueRef) — the engine feed FFI runs
    -- only on the render-thread drain, NEVER here on the UDP thread (design #3).
    -- The distortions payload is read from avatarDistortionsRef at drain time (it
    -- was NF-forced + written just above). Default-ON opt-out.
    when avatarSlotFeedEnabled $
      atomicModifyIORefForced avatarSlotFeedQueueRef (\q -> (senderId : q, ()))
    -- [OWN-SHAPE] when our own shape comes back after an arrival: one line per message, no ids, at most 20 per region.
    when (senderId == ucAgentId udpCfg) $ do
      -- A save in "My avatar" waits for this answer: the numbers, and the version of the outfit they were made from.
      forM_ (atCofVersion tailA) $ \v -> do
        _ <- evaluate (foldl' (\u b -> b `seq` u) () vpBytes)
        atomicWriteIORefForced ownShownRef (Just $! Shown (fromIntegral v) vpBytes)
      entry <- regionEntryGen
      age   <- regionEntryAge
      nLine <- atomicModifyIORef' ownShapeLogRef $ \(e, k) ->
                 let !k' = if e == entry then k + 1 else 1 in ((entry, k'), k')
      when (nLine <= 20) $ do
        putStrLn $ "[OWN-SHAPE] params=" ++ show (length vpBytes)
          ++ " cof=" ++ maybe "none" show (atCofVersion tailA)
          ++ " hover=" ++ maybe "none" (\(V3 _ _ hz) -> showFFloat (Just 3) hz "") (atHover tailA)
          ++ " t=" ++ showFFloat (Just 2) age ""
        hFlush stdout
    -- Store our own visual param bytes for the avatar editor
    ourIdStr <- readIORef (gsOurAgentId guiState)
    when (uuidToString senderId == ourIdStr) $
      writeIORef (gsOurAppearanceBytes guiState) (Just vpBytes)
    when False $ putStrLn $ "[Appearance] " ++ show (length vpBytes) ++ " params for " ++ maskAvatarId (uuidToString senderId)
      ++ " joints=" ++ show (V.length (adScales distortions))
      ++ " nonzero=" ++ show (V.length (V.filter (/= V3 0 0 0) (adScales distortions)))
    -- Debug: compare against oracle scales for ALL joints with non-default scale
    let oracleScales = Map.fromList
          [ ("mPelvis",       V3 1.150 0.986 0.996)
          , ("mSpine1",       V3 1.150 0.986 0.996)
          , ("mSpine2",       V3 1.150 0.986 0.996)
          , ("mTorso",        V3 1.150 1.150 0.7985)
          , ("mSpine3",       V3 1.150 1.150 0.7985)
          , ("mSpine4",       V3 1.150 1.150 0.7985)
          , ("mChest",        V3 1.1858 1.1432 1.0985)
          , ("mNeck",         V3 1.0829 1.0687 1.1294)
          , ("mHead",         V3 1.016 1.016 1.016)
          , ("mSkull",        V3 1.016 1.016 1.016)
          , ("mEyeRight",     V3 0.950528 0.950 0.950)
          , ("mEyeLeft",      V3 0.950528 0.950 0.950)
          , ("mFaceRoot",     V3 1.016 1.0372 0.9948)
          , ("mFaceEyeAltRight",  V3 0.950528 0.950 0.950)
          , ("mFaceEyeAltLeft",   V3 0.950528 0.950 0.950)
          , ("mFaceForeheadLeft",  V3 1.016 2.016 0.980)
          , ("mFaceForeheadRight", V3 1.016 2.016 0.980)
          , ("mFaceEyebrowOuterLeft",   V3 1.016 1.016 1.266)
          , ("mFaceEyebrowCenterLeft",  V3 0.986 1.016 1.266)
          , ("mFaceEyebrowInnerLeft",   V3 0.986 1.016 1.266)
          , ("mFaceEyebrowOuterRight",  V3 1.016 1.016 1.266)
          , ("mFaceEyebrowCenterRight", V3 0.986 1.016 1.266)
          , ("mFaceEyebrowInnerRight",  V3 0.986 1.016 1.266)
          , ("mFaceEyeLidUpperLeft",  V3 1.016 0.889 0.738)
          , ("mFaceEyeLidLowerLeft",  V3 1.141 1.014 1.113)
          , ("mFaceEyeLidUpperRight", V3 1.016 0.889 0.738)
          , ("mFaceEyeLidLowerRight", V3 1.141 1.014 1.113)
          , ("mFaceEar1Left",   V3 1.110 1.110 1.110)
          , ("mFaceEar1Right",  V3 1.110 1.110 1.110)
          , ("mFaceNoseLeft",   V3 1.016 1.226 1.016)
          , ("mFaceNoseCenter", V3 1.068 1.543 1.386)
          , ("mFaceNoseRight",  V3 1.016 1.226 1.016)
          , ("mFaceCheekLowerLeft",  V3 1.016 1.396 1.016)
          , ("mFaceCheekUpperLeft",  V3 0.791 0.866 0.866)
          , ("mFaceCheekLowerRight", V3 1.016 1.396 1.016)
          , ("mFaceCheekUpperRight", V3 0.791 0.866 0.866)
          , ("mFaceChin",       V3 1.016 1.691 1.141)
          , ("mFaceLipLowerLeft",   V3 1.267 1.016 1.2675)
          , ("mFaceLipLowerRight",  V3 1.267 1.016 1.2675)
          , ("mFaceLipLowerCenter", V3 1.267 1.016 1.2675)
          , ("mFaceJawShaper",  V3 1.016 1.184 1.016)
          , ("mFaceLipUpperLeft",   V3 1.192 1.016 0.974118)
          , ("mFaceLipUpperRight",  V3 1.192 1.016 0.974118)
          , ("mFaceLipCornerLeft",  V3 1.192 1.016 1.080)
          , ("mFaceLipCornerRight", V3 1.192 1.016 1.080)
          , ("mFaceLipUpperCenter", V3 1.192 1.016 1.115294)
          , ("mFaceEyecornerInnerLeft",  V3 1.141 1.141 1.141)
          , ("mFaceEyecornerInnerRight", V3 1.141 1.141 1.141)
          , ("mFaceNoseBridge", V3 1.053 1.4238 1.586)
          , ("mCollarLeft",   V3 1.000 1.700 1.000)
          , ("mShoulderLeft", V3 1.150 1.4436 1.150)
          , ("mElbowLeft",    V3 1.150 1.1822 1.150)
          , ("mCollarRight",  V3 1.000 1.700 1.000)
          , ("mShoulderRight",V3 1.150 1.4436 1.150)
          , ("mElbowRight",   V3 1.150 1.1822 1.150)
          , ("mHipRight",     V3 1.245 1.245 1.153)
          , ("mKneeRight",    V3 1.230 1.230 1.203)
          , ("mHipLeft",      V3 1.245 1.245 1.153)
          , ("mKneeLeft",     V3 1.230 1.230 1.203)
          , ("mGroin",        V3 1.290 1.145 1.058)
          , ("mTail1",        V3 1.075 1.068 1.150)
          , ("mTail2",        V3 1.075 1.1172 1.150)
          , ("mTail3",        V3 1.075 1.1336 1.150)
          , ("mTail4",        V3 1.075 1.150 1.150)
          , ("mTail5",        V3 1.075 1.150 1.150)
          , ("mTail6",        V3 1.075 1.150 1.150)
          ] :: Map.Map String (V3 Float)
        showV3 (V3 x y z) = "(" ++ showFFloat (Just 3) x "" ++ ", "
          ++ showFFloat (Just 3) y "" ++ ", " ++ showFFloat (Just 3) z "" ++ ")"
        maxErr (V3 a b c) (V3 x y z) = maximum [abs(a-x), abs(b-y), abs(c-z)]
    when False $ putStrLn "[Appearance] Oracle comparison (mismatches > 0.01):"
    let mismatches = [ (name, ourScale, oracleScale)
                     | (name, oracleScale) <- Map.toAscList oracleScales
                     , let idx = maybe 0 id (lookupJointIndex name)
                           ourDelta = if idx < V.length (adScales distortions) then adScales distortions V.! idx else V3 0 0 0
                           V3 dx dy dz = ourDelta
                           ourScale = V3 (1+dx) (1+dy) (1+dz)
                     , maxErr ourScale oracleScale > 0.01
                     ]
    when False $ if null mismatches
      then putStrLn "  ALL MATCH (within 0.01)"
      else forM_ mismatches $ \(name, ourScale, oracleScale) ->
        putStrLn $ "  MISMATCH " ++ name ++ ": ours=" ++ showV3 ourScale ++ " oracle=" ++ showV3 oracleScale

  -- 2. Wire AvatarAnimation callback
  writeIORef (ucOnAnimation udpCfg) $ \senderId anims -> do
    -- Patch 93 [AgentName V0.6+ T-pose oracle]: input-gate. When
    -- OPENGIRL_REPLAY_TPOSE=1, ignore server anim packets entirely —
    -- skip state mutation + asset-fetch. Output-gate at resolveJointPoses
    -- callsites in OpenGirl.hs is the load-bearing defense; this gate
    -- is defense-in-depth + saves wasted cap-server queries.
    tposeMode <- NetReplay.getReplayTPoseMode
    unless tposeMode $ do
      let animStrs = [(uuidToString aid, sid) | (aid, sid) <- anims]
      -- Session-cumulative demand is required at recording end: an animation
      -- satisfied from disk cache never appears in the .nrpcap, and may have
      -- stopped (left asPlaying) before shutdown.
      recordVacuumAnims vacuumAnimSetRef (map fst anims)
      -- Forced publish (sweep batch 1): the IORef holds the evaluated map, not a
      -- selector thunk of this write (atomicModifyIORef' stored one, despite the bang).
      atomicModifyIORefForced avatarAnimStateRef $ \stMap ->
        let old = maybe emptyAnimState id (Map.lookup senderId stMap)
            (new, _starts, _stops) = updateSignaledAnims old animStrs
            !result = Map.insert senderId new stMap
        in (result, ())
      -- Request fetch for all animation UUIDs
      viewerAssetCap' <- readIORef viewerAssetCapRef
      mapM_ (\(aid, _) -> requestAnimation animCache viewerAssetCap' aid) anims

  -- 2b. Wire ObjectAnimation (High 30): an animated-mesh linkset's animations (lane-PET-B H2,
  -- PETB-P0-RESULT d73a4def). POD only on this thread: the vacuum set (so a capture's bundle
  -- gets the pet's anims, which it never did) and the AnimeshAnim inbox. The render thread
  -- resolves the sender prim to its animesh owner and fetches (Viewer.AnimeshAnim).
  writeIORef (ucOnObjectAnimation udpCfg) $ \senderId anims -> do
    tposeModeO <- NetReplay.getReplayTPoseMode
    unless tposeModeO $ do
      recordVacuumAnims vacuumAnimSetRef (map fst anims)
      AA.objAnimEnqueueU senderId anims

  -- 3. Wire GUI message callbacks
  writeIORef (ucOnChat udpCfg) $ \fromName message chatType sourceType srcId -> do
    -- An RLV command line (owner-say '@...' from an object) is processed below,
    -- not shown: relays and collars re-send restrictions constantly and they
    -- flooded local chat. Only while RLV is on, and only on this binding, which
    -- is the one that also dispatches; the early-boot binding in OpenGirl.hs
    -- has no dispatch, so it keeps showing these lines. Counted, not logged.
    rlvOn <- maybe (pure False) (readIORef . rlvEnabled) (ccRLVStateData ctx)
    if rlvHideFromChat rlvOn chatType sourceType message
      then mapM_ (\st -> atomicModifyIORef' (rlvHiddenChat st) (\n -> (n + 1, ()))) (ccRLVStateData ctx)
      else wireChat guiState logConsole (uuidToString srcId) fromName sourceType chatType message
    -- RLV: intercept @-commands from a worn/owned object. RLV objects command
    -- the viewer via llOwnerSay, which arrives as wire ChatType 8
    -- (CHAT_TYPE_OWNER) with sourceType 2 (CHAT_SOURCE_OBJECT). (The old
    -- guard chatType==4 was CHAT_TYPE_START/start-typing — never carries '@'
    -- text — so no command ever reached the dispatcher.)
    case ccRLVStateData ctx of
      Just rlvSt | rlvIsCommandChat chatType sourceType message -> do
        let msgT = T.pack message
            srcT = T.pack (uuidToString srcId)
            nameT = T.pack fromName
        -- NB: processRLVMessage is (st, message, sourceUUID, sourceName). The
        -- args were previously (srcT, nameT, msgT) — the UUID was parsed as the
        -- command and every RLV message fell out as RLVNotRLV. That swap silently
        -- disabled the ENTIRE RLV subsystem; this is the load-bearing fix.
        -- RLV B1 (c): until OpenGirl publishes the RLV actions and drains the
        -- early queue, the line joins that queue (in order) instead.
        queued <- maybe (pure False) (\q -> rlvEarlyOffer q (RLVLine msgT srcT nameT)) (ccRLVEarly ctx)
        unless queued $ do
          _ <- processRLVMessage rlvSt msgT srcT nameT
          pure ()
      _ -> pure ()
  writeIORef (ucOnOnline udpCfg) $ \agentIds isOnline ->
    wireOnlineNotification guiState logConsoleInfo (map uuidToString agentIds) isOnline
  writeIORef (ucOnNearby udpCfg) $ \positions agentIds youIdx -> do
    wireNearbyUpdate guiState positions (map uuidToString agentIds) youIdx
    -- Request display names for any UUIDs not in the name cache
    nameCache <- readIORef (gsNameCache guiState)
    let unknown = filter (\u -> not (Map.member (uuidToString u) nameCache) && not (isNull u)) agentIds
    -- In a replay nobody answers. The people of a shared recording have a name without asking.
    replaying <- if null unknown then pure False else NetReplay.isReplayActive
    let (asked, named) = nearbyNames replaying unknown
    forM_ named $ \(u, (firstName, lastName)) -> wireNameReply guiState (uuidToString u) firstName lastName
    unless (null asked) $
      sendUUIDNameRequest udpCfg asked
  writeIORef (ucOnNameReply udpCfg) $ \agentId firstName lastName ->
    wireNameReply guiState (uuidToString agentId) firstName lastName
  writeIORef (ucOnGroupNameReply udpCfg) $ \groupId name ->
    wireGroupNameReply guiState (uuidToString groupId) name
  writeIORef (ucOnIM udpCfg) $ \fromAgentId fromName message dialog imSessionId -> do
    let partnerKey = uuidBytes fromAgentId
        groupKey = uuidBytes imSessionId
        fromAgentIdStr = uuidToString fromAgentId
    wireInstantMessage guiState logConsole logConsoleInfo
      partnerKey groupKey fromAgentIdStr fromName message dialog
    -- Busy mode: one automatic answer per person
    answerWhenBusy guiState (sendInstantMessage udpCfg fromAgentId imSessionId (first ++ " " ++ lastN))
      partnerKey fromAgentIdStr dialog

  -- 3b. The same for a message written while we were offline: no busy answer, its own time, one toast for all
  writeIORef (ucOnStoredIM udpCfg) $ wireStoredMessage guiState logConsole logConsoleInfo

  -- 4. Wire sound trigger callback (one-shot sounds from SoundTrigger + PreloadSound)
  case mSoundCache of
    Nothing -> pure ()
    Just sndCache -> do
      writeIORef (ucOnSoundTrigger udpCfg) $ \soundId posX posY posZ gain -> do
        muted <- readIORef (gsWorldSoundMuted guiState)
        unless muted $ do
          viewerAssetCap' <- readIORef viewerAssetCapRef
          putStrLn $ "[SND] Trigger: " ++ take 8 (uuidToString soundId)
                   ++ " pos=(" ++ showF posX ++ "," ++ showF posY ++ "," ++ showF posZ
                   ++ ") gain=" ++ showF gain
          hFlush stdout
          triggerSound sndCache viewerAssetCap' soundId posX posY posZ gain

  -- 5. Wire ObjectPropertiesFamily callback
  writeIORef (ucOnObjectProps udpCfg) $ \localId name ownerUUID desc groupUUID ownerMask nextOwnerMask saleType salePrice -> do
    -- [LIVE-SCRIPT] dev-only tap (FREE: one forced POD event into the step runner's inbox; a no-op
    -- stub in the user flavor). It matches our own rez by owner + name, never printed.
    LS.liveScriptOnProps localId ownerUUID name
    fullIdStr <- if null name then pure "" else do
      -- H3: ucSceneGraph (sg) is empty at steady state — recover the fullId from
      -- the authoritative C++ scene via the handler-resolved localId, not the
      -- empty TVar (which always yielded "").
      mso <- sceneGetObject localId
      case mso of
        Just cso -> let fid = uuidToString (soFullID (cToSceneObject cso))
                    in guiCacheObjectName guiState fid (T.pack name) >> pure fid
        Nothing -> pure ""
    wireObjectProperties guiState logConsole fullIdStr localId name
      (uuidToString ownerUUID) desc
      (uuidToString groupUUID) ownerMask nextOwnerMask saleType salePrice
      (\ownerStr -> case uuidFromString ownerStr of
         Just uid -> sendUUIDNameRequest udpCfg [uid]
         Nothing  -> pure ())

  -- 6. Wire MoneyBalanceReply callback
  writeIORef (ucOnMoneyBalance udpCfg) $ \balance _credit desc ->
    wireMoneyBalance guiState logConsoleInfo balance desc

  -- 6b. Wire PayPriceReply (lane-PAY): an object's own pay amounts fill its open Pay window
  writeIORef (ucOnPayPriceReply udpCfg) $ \pp -> do
    applied <- guiApplyPayPrice guiState pp
    unless applied $ putStrLn "[PAYPRICE] reply ignored: no Pay window is waiting on that object (another object, or a late / repeated reply)"

  -- 6c. The account's block list (Viewer.AccountBlockList): the loaded list into the mutes, a mute made here to the grid
  writeIORef (ucOnBlockList udpCfg) $ \es ->
    guiAddAccountBlocks guiState
      [ (uuidToString u, T.unpack (ABL.beName e))
      | e <- es, Just u <- [ABL.beId e], Set.member u (ABL.blockedPeople [e]) ]
  writeIORef (gsMuteToGrid guiState) $ \on uuid name ->
    forM_ (uuidFromString uuid) $ \who ->
      (if on then sendBlockPerson else sendUnblockPerson) udpCfg who name

  -- 7. Wire ScriptDialog callback
  writeIORef (ucOnScriptDialog udpCfg) $ \objectId objName message channel buttons ->
    wireScriptDialog guiState logConsole (uuidBytes objectId) objName message channel buttons

  -- 7b. Wire LoadURL (llLoadURL): a prompt with the object, its owner, the message and the URL; opens only on Open
  writeIORef (ucOnLoadURL udpCfg) $ \m ->
    wireLoadURL guiState (requestPartyNames udpCfg) logConsole m

  -- 7c. Wire ScriptTeleportRequest (llMapDestination): a prompt with the object and the place; teleports only on
  -- the person's Teleport click (EventHandlers)
  writeIORef (ucOnScriptTeleport udpCfg) $ \m ->
    wireScriptTeleport guiState logConsole m

  -- 8. Wire SimStats callback
  writeIORef (ucOnSimStats udpCfg) $ \simF physF tdil scripts objects ->
    wireSimStats guiState simF physF tdil scripts objects

  -- 9. Wire ParcelProperties callback (UDP path)
  writeIORef (ucOnParcelProps udpCfg) $ \localId pName pDesc musicURL ownerStr groupStr area pflags saleP cat -> do
    putStrLn $ "[PARCEL] LocalID=" ++ show localId
      ++ " Name=" ++ show pName ++ " Music=" ++ show (redactStreamUrl musicURL)
    hFlush stdout
    -- Legacy UDP route (modern sims use the EventQueue): its values as decoded there.
    wireParcelProperties guiState (requestPartyNames udpCfg) pName pDesc musicURL ParcelGeneral
      { pgOwner = uuidFromString ownerStr, pgGroup = uuidFromString groupStr, pgGroupOwned = Nothing
      , pgArea = Just (fromIntegral area), pgFlags = Just pflags
      , pgSalePrice = Just (fromIntegral saleP), pgCategory = Just (fromIntegral cat) }
    handleParcelChange ctx localId
    mapM_ (applyMusic guiState True) mAudioWorker   -- the land's music: play it, or not (Viewer.MusicSwitch)

  -- 9b. DJ panel parcel music write (Check this land / Play my stream on this land /
  -- Put the old music back): hooks for its snapshot/readback replies and alerts; the write
  -- goes over this region's ParcelPropertiesUpdate cap (read at each click).
  installParcelMusic udpCfg httpMgr (readMVar capsMVar)

  -- 10. Wire AvatarProperties callback
  writeIORef (ucOnAvatarProps udpCfg) $ \avatarId imageId flImageId partnerId aboutText flText bornOn profileURL flags readToEnd ->
    wireAvatarProperties guiState (uuidToString avatarId)
      (uuidToString imageId) (uuidToString flImageId) (uuidToString partnerId)
      aboutText flText bornOn profileURL flags readToEnd
      (\pStr -> case uuidFromString pStr of
         Just pid -> sendUUIDNameRequest udpCfg [pid]
         Nothing  -> pure ())

  -- 11. Event search: DirEventsReply callback
  writeIORef (ucOnDirEventsReply udpCfg) $ \results -> do
    let ess = gsEventSearch guiState
    writeIORef (essSearching ess) False
    let newResults = map (\(eid, name, date, unixT, flags) ->
          EventSearchResult
            { esrEventID    = eid
            , esrName       = T.pack name
            , esrDate       = T.pack date
            , esrUnixTime   = unixT
            , esrEventFlags = flags
            , esrOwnerID    = ""
            }) results
    atomicModifyIORef' (essResults ess) $ \existing ->  -- B2b: atomic search-result append (callback thread)
      (foldl' (Seq.|>) existing newResults, ())
    logConsoleInfo $ "[Events] Received " ++ show (length results) ++ " results"

  -- 12. Event search: EventInfoReply callback
  writeIORef (ucOnEventInfoReply udpCfg) $ \eid creator name category desc date dateUTC dur cover amount simName gx gy gz flags -> do
    let ess = gsEventSearch guiState
        detail = EventDetail
          { edEventID    = eid
          , edCreator    = T.pack creator
          , edName       = T.pack name
          , edCategory   = T.pack category
          , edDesc       = T.pack desc
          , edDate       = T.pack date
          , edDateUTC    = dateUTC
          , edDuration   = dur
          , edCover      = cover
          , edAmount     = amount
          , edSimName    = T.pack simName
          , edGlobalX    = gx
          , edGlobalY    = gy
          , edGlobalZ    = gz
          , edEventFlags = flags
          }
    writeIORef (essEventDetail ess) (Just detail)
    logConsoleInfo $ "[Events] Detail: " ++ name
    -- Auto-teleport only when the user PRESSED Teleport before the details came in (SEARCH-TP
    -- 12-13: a result click never sets this), and only for the event still selected.
    doTp <- readIORef (essAutoTeleport ess)
    selEvt <- readIORef (essSelectedEvent ess)
    when (doTp && selEvt == Just eid) $ do
      writeIORef (essAutoTeleport ess) False
      let gridX = floor (gx / 256) :: Int
          gridY = floor (gy / 256) :: Int
          rx = gx - fromIntegral (gridX * 256)
          ry = gy - fromIntegral (gridY * 256)
          handle = gridToRegionHandle (fromIntegral gridX) (fromIntegral gridY)
      teleportStartRequest teleportRetry $
        sendTeleportToRegion udpCfg handle (realToFrac rx) (realToFrac ry) (realToFrac gz)
      logConsoleInfo $ "[Events] Auto-teleporting to " ++ simName

  -- 13. People search: DirPeopleReply callback
  writeIORef (ucOnDirPeopleReply udpCfg) $ \qid rows -> do
    accepted <- PeopleController.receivePeopleReply (gsPeopleSearch guiState) (T.pack (uuidToString qid)) rows
    let witness = "[People] " ++ (if accepted then "Accepted " else "Ignored obsolete reply ")
          ++ show (length rows) ++ " records qid=" ++ uuidToString qid
    logConsoleInfo witness
    putStrLn witness

  -- 14. Places search: DirPlacesReply callback
  writeIORef (ucOnDirPlacesReply udpCfg) $ \results -> do
    let plss = gsPlacesSearch guiState
    writeIORef (plssSearching plss) False
    let newResults = map (\(pid, name, forSale, auction, dwell) ->
          PlacesSearchResult
            { plsrParcelID = T.pack pid
            , plsrName     = T.pack name
            , plsrDwell    = dwell
            , plsrForSale  = forSale
            , plsrAuction  = auction
            }) results
    atomicModifyIORef' (plssResults plss) $ \existing ->  -- B2b: atomic search-result append (callback thread)
      (foldl' (Seq.|>) existing newResults, ())
    logConsoleInfo $ "[Places] Received " ++ show (length results) ++ " results"

  -- 15. Map block reply callback (also handles MapNameRequest results)
  writeIORef (ucOnMapBlockReply udpCfg) $ \results -> do
    guiAddMapRegions guiState results
    logConsoleInfo $ "[Map] Received " ++ show (length results) ++ " map blocks"
    -- DEBUG: write to file with grid coords
    let regionNames = [(gx, gy, name) | (gx, gy, name, _, _, _) <- results]
    dbgLog $ "[MAP-DBG] Reply " ++ show (length results) ++ " regions: " ++ show (take 10 regionNames)
    -- Check for pending name search and auto-center on first match
    let wms = gsWorldMap guiState
    pending <- readIORef (wmsPendingSearch wms)
    case pending of
      Just needle -> do
        -- c5: the exact name first, else the first name containing the text (it only centres the map).
        -- G5 M5 (2026-12-13): cleared only on a MATCH. Every MapBlockReply comes here, including the
        -- replies to the map's own block requests for the view, so clearing on the first reply let an
        -- unrelated block reply eat the search: "after 5 s nothing visible happened". No match in
        -- WorldMap.mapSearchTimeoutSecs = "not found" in the panel (the render's timeout).
        case pickRegionForMap needle (\(_, _, n) -> T.pack n)
               [(gx, gy, name) | (gx, gy, name, _, _, _) <- results] of
          Just (gx, gy, name) -> do
            writeIORef (wmsPendingSearch wms) Nothing
            worldMapCentreOn wms (fromIntegral gx) (fromIntegral gy)   -- G5 M5b: stays centred there
            writeIORef (wmsFoundRegion wms) (Just (fromIntegral gx, fromIntegral gy))
            writeIORef (wmsSearchNote wms) ("Found " <> T.pack name)
            guiLogInfo guiState $ "[Map] Found: " ++ name
          Nothing -> dbgLog $ "[MAP-DBG] reply had no match for " ++ maskFreeText (T.unpack needle) ++ " (search stays pending)"
      Nothing -> pure ()

    -- Check for pending teleport and auto-TP on first match
    pendingTp <- readIORef (wmsPendingTeleport wms)
    dbgLog $ "[MAP-DBG] pendingTp=" ++ show (fmap (maskFreeText . T.unpack . mwRegion) pendingTp)
    case pendingTp of
      Just _ -> do
        -- c5 (lane-BUG 2026-11-23): TP only on an EXACT region name (any case). The first block whose
        -- name CONTAINED the text used to win ("/tp Dore" -> DoReMiFaSoL); now it only suggests.
        -- The wish is taken in one step, and an answer after its end time takes nothing (MapTeleport).
        answer <- takeMapTeleport wms (\(_, _, n) -> T.pack n)
                    [(gx, gy, name) | (gx, gy, name, _, _, _) <- results]
        dbgLog $ "[MAP-DBG] pick=" ++ case answer of
          WishGo _ _ -> "exact"
          WishSuggest _ ms -> "suggest " ++ show (length ms)
          WishNotYet -> "none"
        case answer of
          WishGo wish (gx, gy, name) -> do
            let (_, tpx, tpy, tpz) = mapWishPlace wish
            let handle = gridToRegionHandle (fromIntegral gx) (fromIntegral gy)
            dbgLog $ "[MAP-DBG] TELEPORTING! handle=" ++ show handle ++ " gx=" ++ show gx ++ " gy=" ++ show gy ++ " pos=(" ++ show tpx ++ "," ++ show tpy ++ "," ++ show tpz ++ ")"
            -- Send via USM cap with Position/LookAt as binary Vec3 (12 bytes each)
            caps0 <- readMVar capsMVar
            case Map.lookup "UntrustedSimulatorMessage" caps0 of
              Just usmUrl -> do
                _ <- forkIO $ do
                  let encF32 f = let w = castFloatToWord32 f in BS.pack [fromIntegral (w .&. 0xFF), fromIntegral ((w `shiftR` 8) .&. 0xFF), fromIntegral ((w `shiftR` 16) .&. 0xFF), fromIntegral ((w `shiftR` 24) .&. 0xFF)]
                      rhBytes = BS.pack [fromIntegral (handle .&. 0xFF), fromIntegral ((handle `shiftR` 8) .&. 0xFF), fromIntegral ((handle `shiftR` 16) .&. 0xFF), fromIntegral ((handle `shiftR` 24) .&. 0xFF), fromIntegral ((handle `shiftR` 32) .&. 0xFF), fromIntegral ((handle `shiftR` 40) .&. 0xFF), fromIntegral ((handle `shiftR` 48) .&. 0xFF), fromIntegral ((handle `shiftR` 56) .&. 0xFF)]
                      posBytes = BS.concat [encF32 tpx, encF32 tpy, encF32 tpz]
                      lookBytes = BS.concat [encF32 1.0, encF32 0.0, encF32 0.0]
                      tpBody = LLSDMap $ Map.fromList
                        [ ("message", LLSDString "TeleportLocationRequest")
                        , ("body", LLSDMap $ Map.fromList
                            [ ("AgentData", LLSDArray $ V.singleton $ LLSDMap $ Map.fromList
                                [ ("AgentID", LLSDUUID (ucAgentId udpCfg))
                                , ("SessionID", LLSDUUID (ucSessionId udpCfg))
                                ])
                            , ("Info", LLSDArray $ V.singleton $ LLSDMap $ Map.fromList
                                [ ("RegionHandle", LLSDBinary rhBytes)
                                , ("Position", LLSDBinary posBytes)
                                , ("LookAt", LLSDBinary lookBytes)
                                ])
                            ])
                        ]
                  -- The handle's raw bytes as sent: proves its byte order from the wire (lane-ALPHA 10-24).
                  dbgLog $ "[TP-USM] Sending TeleportLocationRequest via USM (binary vec3) handle=" ++ show handle
                        ++ " rhBytes=" ++ concatMap (\b -> (if b < 16 then "0" else "") ++ showHex b "") (BS.unpack rhBytes)
                  r <- try $ do
                    req0 <- HC.parseRequest usmUrl
                    let req = req0 { HC.method = "POST", HC.requestBody = HC.RequestBodyBS (serializeXML tpBody), HC.requestHeaders = [("Content-Type","application/llsd+xml"),("Accept","application/llsd+xml")], HC.responseTimeout = HC.responseTimeoutMicro (15*1000000) }
                    httpLbsCaptured req httpMgr
                  case r :: Either SomeException (HC.Response LBS.ByteString) of
                    Left e -> dbgLog $ "[TP-USM] Error: " ++ take 200 (show e)
                    Right resp -> dbgLog $ "[TP-USM] HTTP " ++ show (HT.statusCode (HC.responseStatus resp))
                pure ()
              Nothing -> dbgLog "[TP-USM] No USM cap!"
            -- Also try UDP
            teleportStartRequest teleportRetry $
              sendTeleportToRegion udpCfg handle tpx tpy tpz
            guiLogInfo guiState $ "[Teleport] Teleporting to " ++ name
              ++ " (" ++ show (round tpx :: Int) ++ "," ++ show (round tpy :: Int) ++ "," ++ show (round tpz :: Int) ++ ")"
          WishSuggest wish cands ->
            -- No exact name in this reply: the wish is over, suggest; never teleport (Envy 10:28).
            guiLogWarn guiState $ didYouMeanLine (mwRegion wish) [T.pack n | (_, _, n) <- cands]
          WishNotYet -> pure ()  -- this reply was for a different map area, or it came too late
      Nothing -> pure ()

  -- 15b. Live landmark populations. MapItemReply has no request handle, so the
  -- five-minute refresher above sends one region at a time and this callback
  -- accepts only blocks whose global coordinates map back to that region. An
  -- empty reply is the protocol's useful zero-population answer.
  writeIORef (ucOnMapItemReply udpCfg) $ \itemType blocks ->
    when (itemType == mapItemAgentLocations) $ do
      let blockGrid (gxm, gym, _iid, _extra, _extra2, _nm) =
            ( fromIntegral (gxm `div` 256) :: Word16
            , fromIntegral (gym `div` 256) :: Word16 )
      atomicModifyIORef' (wmsLandmarkPopInFlight (gsWorldMap guiState)) $ \m ->
        case m of
          Just (key, gx, gy, total, sawReply) ->
            let matching = [ fromIntegral extra :: Int
                           | block@(_gxm, _gym, _iid, extra, _extra2, _nm) <- blocks
                           , blockGrid block == (gx, gy)
                           , extra > 0 ]
                sawMatching = null blocks || any ((== (gx, gy)) . blockGrid) blocks
            in if sawMatching
                 then (Just (key, gx, gy, total + sum matching, True), ())
                 else (Just (key, gx, gy, total, sawReply), ())
          Nothing -> (Nothing, ())

  -- 16. Wire GroupMembersReply callback
  writeIORef (ucOnGroupMembersReply udpCfg) $ \groupId totalCount members -> do
    let gidStr = uuidToString groupId
        memberInfos = map (\(aid, title, online, owner) ->
          GroupMemberInfo
            { gmiAgentId  = uuidToString aid
            , gmiName     = T.pack (uuidToString aid)  -- placeholder, resolve via name cache
            , gmiTitle    = T.pack title
            , gmiIsOnline = online
            , gmiIsOwner  = owner
            }) members
    guiSetGroupMembers guiState gidStr memberInfos
    -- Request name resolution for all members (batch)
    let memberIds = map (\(aid, _, _, _) -> aid) members
    unless (null memberIds) $ sendUUIDNameRequest udpCfg memberIds
    logConsoleInfo $ "[Groups] Received " ++ show (length members) ++ "/" ++ show totalCount ++ " members"

  -- AgentGroupDataUpdate over UDP (Low #389). Same wiring as the event-queue
  -- form: modern SL sims use the EQ, OpenSim/older sims use UDP, and whichever
  -- arrives replaces the list.
  writeIORef (ucOnAgentGroupDataUpdate udpCfg) $ \groups ->
    wireAgentGroupDataUpdate guiState logConsoleInfo "udp" groups

  writeIORef (ucOnGroupProfileReply udpCfg) $ \groupId name charter showInList founderId memberFee openEnroll money memberCount roleCount -> do
    let gpd = GroupProfileData
          { gpdGroupId     = uuidToString groupId
          , gpdName        = T.pack name
          , gpdCharter     = T.pack charter
          , gpdFounderId   = uuidToString founderId
          , gpdFounderName = T.pack (uuidToString founderId)  -- resolve via name cache
          , gpdMemberCount = memberCount
          , gpdRoleCount   = roleCount
          , gpdMemberFee   = memberFee
          , gpdOpenEnroll  = openEnroll
          , gpdShowInList  = showInList
          , gpdMoney       = money
          }
    guiSetGroupProfile guiState gpd
    -- Request founder name resolution
    unless (isNull founderId) $ sendUUIDNameRequest udpCfg [founderId]
    -- Also request role data and titles for this group
    sendGroupRoleDataRequest udpCfg groupId
    sendGroupTitlesRequest udpCfg groupId
    logConsoleInfo $ "[Groups] Profile: " ++ name ++ " (" ++ show memberCount ++ " members)"

  writeIORef (ucOnGroupRoleDataReply udpCfg) $ \groupId roles -> do
    let groupIdStr = uuidToString groupId
        roleInfos = [ GroupRoleInfo rid (T.pack rname) (T.pack rtitle) (T.pack rdesc) rmembers
                    | (rid, rname, rtitle, rdesc, rmembers) <- roles ]
    guiSetGroupRoles guiState groupIdStr roleInfos
    logConsoleInfo $ "[Groups] Roles: " ++ show (length roles) ++ " roles for " ++ maskGroupId groupIdStr

  writeIORef (ucOnGroupTitlesReply udpCfg) $ \groupId titles -> do
    let groupIdStr = uuidToString groupId
        titleInfos = [ GroupTitleInfo rid (T.pack title) sel
                     | (rid, title, sel) <- titles ]
    guiSetGroupTitles guiState groupIdStr titleInfos
    logConsoleInfo $ "[Groups] Titles: " ++ show (length titles) ++ " titles for " ++ maskGroupId groupIdStr

  -- 16b. Wire ParcelInfoReply callback → PlacesSearchState detail
  writeIORef (ucOnParcelInfoReply udpCfg) $ \parcelId name desc simName gx gy gz dwell area salePrice ownerId flags -> do
    let pd = PlaceDetail
          { pdParcelID   = T.pack parcelId
          , pdName       = T.pack name
          , pdDesc       = T.pack desc
          , pdSimName    = T.pack simName
          , pdSnapshotID = "00000000-0000-0000-0000-000000000000"  -- not in reply; would need GetTexture cap
          , pdGlobalX    = gx
          , pdGlobalY    = gy
          , pdGlobalZ    = gz
          , pdTraffic    = dwell
          , pdArea       = area
          , pdSalePrice  = salePrice
          , pdOwnerID    = T.pack ownerId
          , pdFlags      = flags
          }
    let pls = gsPlacesSearch guiState
    writeIORef (plssPlaceDetail pls) (Just pd)
    logConsoleInfo $ "[Search] ParcelInfo: " ++ name ++ " @ " ++ simName
    -- Auto-teleport only when the user PRESSED Teleport before the details came in (SEARCH-TP
    -- 12-13: a result click never sets this), and only for the place still selected.
    doTp <- readIORef (plssAutoTeleport pls)
    selIdx <- readIORef (plssSelectedIdx pls)
    results <- readIORef (plssResults pls)
    let selectedParcel = fmap plsrParcelID (selIdx >>= \i -> Seq.lookup i results)
    when (doTp && selectedParcel == Just (pdParcelID pd)) $ do
      writeIORef (plssAutoTeleport pls) False
      let gridX = floor (gx / 256) :: Int
          gridY = floor (gy / 256) :: Int
          rx = gx - fromIntegral (gridX * 256)
          ry = gy - fromIntegral (gridY * 256)
          handle = gridToRegionHandle (fromIntegral gridX) (fromIntegral gridY)
      teleportStartRequest teleportRetry $
        sendTeleportToRegion udpCfg handle (realToFrac rx) (realToFrac ry) (realToFrac gz)
      logConsoleInfo $ "[Search] Auto-teleporting to " ++ simName

  -- 17. Wire GroupNoticesListReply callback
  writeIORef (ucOnGroupNoticesListReply udpCfg) $ \groupId notices -> do
    n <- wireGroupNoticesList guiState groupId notices
    logConsoleInfo $ "[Groups] Notices: " ++ show n ++ " for " ++ maskGroupId (uuidToString groupId)

  -- 18. ChangeUserRights: a friend changed what we may do, or the region confirms what we changed for a friend
  writeIORef (ucOnGrantRights udpCfg) (wireFriendRightsUpdate guiState logConsoleInfo (ucAgentId udpCfg))

  writeIORef (ucOnDirGroupsReply udpCfg) $ \results -> do
    guiAddGroupSearchResults guiState results
    logConsoleInfo $ "[Groups] Search returned " ++ show (length results) ++ " groups"

  -- Labels, the DEBIT warning and the toast payload all come from the one table of
  -- public PERMISSION_* constants in Viewer.ScriptPermissions (QC-pinned in Viewer.Properties).
  writeIORef (ucOnScriptQuestion udpCfg) $ \taskId itemId objName ownerName questions -> do
    let qw = fromIntegral questions :: Word32
        payload = SP.encodeScriptPermPayload (uuidBytes taskId) (uuidBytes itemId) qw
                    -- For the "take L$" question. One line each: a name can't add a line or an owner of its own.
                    <> TE.encodeUtf8 (T.pack (oneLine objName ++ "\0" ++ oneLine ownerName))
        oneLine = map (\ch -> if ch < ' ' then ' ' else ch)
    _ <- guiAddQuestionToast guiState (T.pack "Script Permission")
      (T.pack $ SP.scriptPermPromptBody objName ownerName qw)
      (T.pack "Grant", T.pack "Deny") payload 120
    logConsoleInfo $ "[Script] " ++ objName ++ " requests permissions 0x" ++ showHex qw ""
                  ++ ": " ++ (case SP.scriptPermLabels qw of
                                [] -> "none"
                                ls -> foldr1 (\a b -> a ++ "; " ++ b) ls)

  -- 19. Wire UpdateCreateInventoryItem → add to inventory + recent items
  writeIORef (ucOnInventoryUpdate udpCfg) $ \itemId folderId name assetType assetId desc createdAt flags -> do
    let iidStr = uuidToString itemId
        fidStr = uuidToString folderId
        aidStr = uuidToString assetId
        entry = InvEntryItem name iidStr assetType assetType aidStr desc "" 0 0 createdAt "" flags  -- no last owner on this path
    -- Add to folder's children ONCE, as evaluated data ([LOW267-OFFSET]). Before the parse fix these
    -- entries were filed under a shifted folder id that no folder reads; now they land in real buckets,
    -- where the fetch workers merge (de-dup by id) and publish by CAS. So: a same-id entry is dropped
    -- first, the entry is forced whole here, and the swap goes through InventoryHandler.publishNodes.
    _ <- evaluate (invEntryChars entry + assetType + createdAt + flags)
    publishNodes invState [fidStr] $ \m ->
      Map.insert fidStr
        (entry : filter (\e -> case e of InvEntryItem { ieItemId = i } -> i /= iidStr; _ -> True)
                        (Map.findWithDefault [] fidStr m))
        m
    -- Track in recent items
    guiAddRecentItem invState entry
    -- Notify user
    guiLogInfo guiState $ "[Inventory] Received: " ++ name
    logConsoleInfo $ "[INV] New item: " ++ name ++ " → " ++ take 8 fidStr

  -- 20. Teleport callbacks
  writeIORef (ucOnTeleportFinish udpCfg) $ \simIp simPort regionHandle seedCap simAccess tpFlags -> do
    putStrLn $ "[TP] TeleportFinish received: " ++ simIp ++ ":" ++ show simPort
    hFlush stdout
    teleportRequestSucceeded teleportRetry
    noteHandOff (Just regionHandle)
    teleportSetPending simIp simPort regionHandle seedCap simAccess tpFlags
  writeIORef (ucOnTeleportFailed udpCfg) $ \reason alertToken -> do
    teleportRequestClear
    guiLogInfo guiState $ "Teleport failed: " ++ reason
    logConsoleInfo $ "[TP] Failed: " ++ reason
    teleportRequestFailed teleportRetry (classifyTeleportFailure alertToken reason) reason
  writeIORef (ucOnTeleportLocal udpCfg) $ \px py pz _lx _ly _lz _flags -> do
    countTpArrival
    teleportRequestSucceeded teleportRetry
    -- [TPLOCAL] A same-region TP ends here: no TeleportFinish follows. Close a C++ 'Requested' phase
    -- (only the AutoTP harness sets it, AutoTP.hs) so it does not sit 'active' until AutoTP's 60 s reset.
    tpPhLocal <- teleportGetPhase
    when (tpPhLocal == tpRequested) teleportReset
    standFromGround udpCfg
    guiLogInfo guiState $ "Teleported to (" ++ show (round px :: Int) ++ ", "
      ++ show (round py :: Int) ++ ", " ++ show (round pz :: Int) ++ ")"

  -- 21. KillObject callback
  writeIORef (ucOnKillObject udpCfg) $ \killedIds -> do
    logConsole $ "[Kill] " ++ show (length killedIds) ++ " objects removed"
    -- Animesh senders (lane-PET-B step 1.1): queue the watched lids for the render thread,
    -- which makes those senders dormant. POD only; nothing is freed here.
    AA.objAnimNoteKilled killedIds

  -- SimulatorViewerTimeMessage: keep the region day clock fresh (the draw loop's
  -- day-cycle interpolation reads regionTimeRef every frame) and, when no EEP
  -- environment is active, feed the fallback sun-direction target that
  -- computeSkyFromSun interpolates toward.
  -- SL sends sun direction in SL coordinates (X=East, Y=North, Z=Up).
  -- Engine frame = the scene/camera frame (Viewer.Camera.slToEnginePos):
  -- engineX=-slY, engineY=slZ, engineZ=-slX. [SUNFRAME lane-HPSCENE 2026-12-14]
  -- was (slX, slZ, -slY), which drew the sun 90 deg off in azimuth.
  let eepActiveRef = ccEEPActiveRef ctx
      sunDirTargetRef = ccSunDirTargetRef ctx
      sunPhaseRef = ccSunPhaseRef ctx
      regionTimeRef = ccRegionTimeRef ctx
  writeIORef (ucOnTimeMessage udpCfg) $ \(slX, slY, slZ) phase !regionTimeSec !secPerDay -> do
    writeIORef regionTimeRef (regionTimeSec, secPerDay)
    eepActive <- readIORef eepActiveRef
    unless eepActive $ do
      writeIORef sunDirTargetRef (negate slY, slZ, negate slX)
      writeIORef sunPhaseRef phase

  -- No network queries in replay. A normal live viewer gets one lightweight
  -- refresher thread; it sleeps unless the Landmarks panel is open and due.
  replayActive <- NetReplay.isReplayActive
  -- Its "[Landmarks]" lines go to the viewer log (stdout) as well as the Console: the 12-17
  -- lmA look drew no populations and its log could not say why.
  unless replayActive $ do
    let landmarkLog s = logConsoleInfo s >> putStrLn s >> hFlush stdout
    _ <- forkIO $ landmarkPopulationLoop udpCfg guiState viewerAssetCapRef (ccHttpMgr ctx) landmarkLog
    pure ()

-- | About Land's name lookups (wireParcelProperties): people over UUIDNameRequest,
-- groups over UUIDGroupNameRequest.
{-# INLINE requestPartyNames #-}
requestPartyNames :: UdpConfig -> [(LookupKind, LLUUID)] -> IO ()
requestPartyNames udpCfg wanted = do
  sendUUIDNameRequest udpCfg [u | (AgentName, u) <- wanted]
  sendUUIDGroupNameRequest udpCfg [u | (GroupName, u) <- wanted]

-- | Build the EQCallback record for EventQueueGet long-poll.
{-# INLINE makeEQCallback #-}
makeEQCallback :: CallbackContext -> EQCallback
makeEQCallback ctx =
  let guiState = ccGuiState ctx
      logConsole = ccLogConsole ctx
      logConsoleInfo = ccLogConsoleInfo ctx
      teleportRetry = ccTeleportRetry ctx
      mAudioWorker = ccAudioWorker ctx
      parcelStreamRef = ccParcelStreamRef ctx
  in EQCallback
    { eqOnChildEvent = \name body -> readIORef (ucChildEvent (ccUdpCfg ctx)) >>= (\f -> f name body)
    , eqOnParcelProperties = \localId pName pDesc musicURL general -> do
        putStrLn $ "[EQG-PARCEL] LocalID=" ++ show localId
          ++ " Name=" ++ show pName ++ " Music=" ++ show (redactStreamUrl musicURL)
        hFlush stdout
        wireParcelProperties guiState (requestPartyNames (ccUdpCfg ctx)) pName pDesc musicURL general
        handleParcelChange ctx localId
        mapM_ (applyMusic guiState True) mAudioWorker   -- the land's music: play it, or not (Viewer.MusicSwitch)
    , eqOnTeleportFinish = \simIp simPort regionHandle seedCap simAccess tpFlags -> do
        let (originX, originY) = fromRegionHandle regionHandle
        putStrLn $ "[TP-EQG] TeleportFinish: " ++ simIp ++ ":" ++ show simPort
                 ++ " regionHandle=" ++ show regionHandle
                 ++ " origin=(" ++ show originX ++ "," ++ show originY ++ ")"
        hFlush stdout
        teleportRequestClear
        teleportRequestSucceeded teleportRetry
        noteHandOff (Just regionHandle)
        teleportSetPending simIp (fromIntegral simPort) regionHandle seedCap (fromIntegral simAccess) (fromIntegral tpFlags)
    , eqOnTeleportLocal = \px py pz lx ly _lz _flags -> do
        countTpArrival
        teleportRequestClear
        teleportRequestSucceeded teleportRetry
        -- [TPLOCAL] same as the UDP TeleportLocal callback above.
        tpPhLocal <- teleportGetPhase
        when (tpPhLocal == tpRequested) teleportReset
        -- Same-region TP delivered via EQG: mirror the UDP handleTeleportLocal
        -- camera update so agent position tracks even when the local TP arrives
        -- through EventQueueGet rather than the UDP circuit.
        let udpCfg = ccUdpCfg ctx
        standFromGround udpCfg
        atomically $ writeTVar (ucCameraSL udpCfg) (px, py, pz, lx, ly, 0)
        guiLogInfo guiState $ "Teleported to (" ++ show (round px :: Int) ++ ", "
          ++ show (round py :: Int) ++ ", " ++ show (round pz :: Int) ++ ")"
        logConsoleInfo $ "[TP-EQG] TeleportLocal pos=(" ++ show px ++ "," ++ show py ++ "," ++ show pz ++ ")"
    , eqOnTeleportFailed = \reason alertToken -> do
        teleportRequestClear
        guiLogInfo guiState $ "Teleport failed: " ++ reason
        logConsoleInfo $ "[TP] Failed: " ++ reason
        teleportRequestFailed teleportRetry (classifyTeleportFailure alertToken reason) reason

    -- Phase 0D additions:

    , eqOnGenericMessage = \body -> do
        -- GSM via EQG: try to extract method + GLTF override data
        -- The body format may have id/te/od inline, or method + nested data.
        -- Try inline first (id/te/od directly in body).
        let localIDField = asInteger (mapGet "id" body)
            localID = fromIntegral localIDField :: Word32
            teArray = case mapGet "te" body of
              LLSDArray arr -> V.toList arr
              _             -> []
            odArray = case mapGet "od" body of
              LLSDArray arr -> V.toList arr
              _             -> []
        if localID /= 0 && not (null teArray)
          then do
            -- Inline GLTF override format (id/te/od)
            let faceOverrides = [ (fromIntegral (asInteger te) :: Word8,
                                   extractBaseColor od)
                                | (te, od) <- zip teArray odArray ]
            -- B0 (scene-graph→C++ migration 2026-06-16): the EQG-path ucSceneGraph
            -- TVar mutate + bumpGeneration is DELETED — it hit the (empty-at-steady-
            -- state) TVar so `mutated` was ~always False, and ucSceneGen is a dead
            -- counter (readGeneration has zero callers; the render cache invalidates
            -- on the C++ scene generation). It was the 2nd of the 3 named GHC-
            -- blackholing-AV scene-graph publish sites. The authoritative write is the
            -- sceneUpdateGLTFOverride FFI below (the UDP path already does only this).
            -- See [[project_scenegraph_cpp_migration_scope_2026-06-16]].
            -- [OVR-BC] factors first, as on the UDP path (UdpCircuit.applyGLTFOverrideFactors).
            mapM_ (\(te, od) -> applyGLTFOverrideFactors localID (fromIntegral (asInteger te)) od)
                  (zip teArray odArray)
            mapM_ (\(fi, mUUID) -> case mUUID of
              Just uuid | not (isNull uuid) -> sceneUpdateGLTFOverride localID fi uuid
              -- [OVR-MRE] gap 3a, as on the UDP path: no base texture clears a prior one.
              _ -> sceneUpdateGLTFOverride localID fi nullUUID
              ) faceOverrides
            logConsole $ "[EQG-GSM] GLTF override obj=" ++ show localID
                       ++ " faces=" ++ show (length faceOverrides)
          else do
            -- Unknown GSM body structure — log for debugging
            let method = asInteger (mapGet "method" body)
            logConsole $ "[EQG-GSM] method=0x" ++ showHex (fromIntegral method :: Word16) ""
                       ++ " (no inline id/te/od)"

    -- GROUP CHAT WIRING (2026-08-02). These three previously held inline lambdas
    -- that SHADOWED the wireChatterBox* functions in MessageWiring: the latter two
    -- only logged, and the first wrote gsIMSessions but never gsGroupChatSessions.
    -- Since ChatPanel.hs intersects those two maps, the Group Chat panel stayed
    -- empty forever while the messages themselves arrived fine in the IM window.
    -- The wire functions now own this logic (including the toast that used to live
    -- here) and key by uuidBytes, matching every other session-keyed writer.
    , eqOnChatterBoxInvitation = \sessionIdStr fromIdStr fromName message dialogType -> do
        logConsoleInfo $ "[EQG] ChatterBox: " ++ fromName ++ " (dialog " ++ show dialogType ++ ")"
        wireChatterBoxInvitation guiState logConsoleInfo
          sessionIdStr fromIdStr fromName message dialogType

    , eqOnChatterBoxSessionStart = \sessionIdStr success -> do
        logConsoleInfo $ "[EQG] ChatterBox session: " ++ maskGroupId sessionIdStr
                       ++ " success=" ++ show success
        wireChatterBoxSessionStart guiState logConsoleInfo sessionIdStr success

    , eqOnChatterBoxSessionEvent = wireChatterBoxSessionEvent guiState logConsoleInfo

    , eqOnChatterBoxAgentListUpdate = \sessionIdStr agents -> do
        logConsoleInfo $ "[EQG] ChatterBox agents: session=" ++ maskGroupId sessionIdStr
                       ++ " " ++ show (length agents) ++ " updates"
        wireChatterBoxAgentListUpdate guiState logConsoleInfo (sendUUIDNameRequest (ccUdpCfg ctx)) sessionIdStr agents

    , eqOnCrossedRegion = \simIp simPort regionHandle seedCap simAccess -> do
        logConsoleInfo $ "[EQG] CrossedRegion: " ++ simIp ++ ":" ++ show simPort
        dropMapTeleportMoved guiState
        noteHandOff Nothing  -- a border is no teleport: nobody stands up (Viewer.UdpCircuit.arriveByTeleport)
        teleportSetPending simIp (fromIntegral simPort) regionHandle seedCap (fromIntegral simAccess) 0

    , eqOnAgentGroupDataUpdate = \groups ->
        -- The authoritative group list. Replaces the login seed — see
        -- wireAgentGroupDataUpdate for why the seed is not enough.
        wireAgentGroupDataUpdate guiState logConsoleInfo "eq" groups

    , eqOnObjectAnimation = \objectIdStr anims -> do
        recordVacuumAnims (ccVacuumAnimSetRef ctx)
          [ animId
          | (animIdStr, _) <- anims
          , Just animId <- [uuidFromString animIdStr]
          ]
        logConsoleInfo $ "[EQG] ObjectAnimation: obj=" ++ take 8 objectIdStr
                       ++ " anims=" ++ show (length anims)
        -- Same inbox as the UDP High 30 path (no capture carries this one; kept so an EQG
        -- delivery is never dropped). T-pose gate as for AvatarAnimation.
        tposeModeE <- NetReplay.getReplayTPoseMode
        unless tposeModeE $ AA.objAnimEnqueue objectIdStr anims
    }

-- | Extract base color texture UUID from a GLTF override LLSD entry.
-- The 'tex' field is an array of 4 UUIDs: [baseColor, normal, ORM, emissive].
extractBaseColor :: LLSD -> Maybe LLUUID
extractBaseColor (LLSDMap m) =
  case Map.lookup "tex" m of
    Just (LLSDArray arr) | V.length arr >= 1 ->
      let uuid = asUUID (arr V.! 0)
      in if isNull uuid then Nothing else Just uuid
    _ -> Nothing
extractBaseColor _ = Nothing

-- | Clear the prior region/parcel state at the synchronous caps boundary.
-- Epoch bumps invalidate in-flight HTTP responses before the new worker starts.
-- The old region's sky and water stay on the screen until the new region's
-- answer (or its failure) is in, 15 s at most; with EEP off nothing is asked for.
-- PIN class: PIN_SEQ(region-epoch-reset -> eep-apply).
{-# INLINE resetEEPForRegion #-}
resetEEPForRegion :: CallbackContext -> String -> IO ()
resetEEPForRegion ctx reason = do
  regionEpoch <- atomicModifyIORef' (ccEnvironmentEpochRef ctx) $ \epoch ->
    let next = epoch + 1 in (next, next)
  atomicModifyIORef' (ccParcelEpochRef ctx) (\epoch -> (epoch + 1, ()))
  writeIORef (ccRegionEnvironmentRef ctx) $
    if ccEEPEnabled ctx then ReplyPending regionEpoch else ReplyNone
  writeIORef (ccParcelEnvironmentRef ctx) ReplyNone
  writeIORef (ccParcelLocalIdRef ctx) Nothing
  regionHint <- currentRegionHint ctx
  applyEffectiveEnvironment ctx regionHint reason
  when (ccEEPEnabled ctx) $ limitAnswer ctx "region" regionEpoch (ccRegionEnvironmentRef ctx)

-- | Sky and water don't wait for an answer longer than 'answerLimit'.
-- PIN class: FREE while it waits; showing goes through applyEffectiveEnvironment
-- and its gate like every other apply.
limitAnswer :: CallbackContext -> String -> Word64 -> IORef EnvironmentReply -> IO ()
limitAnswer ctx scope epoch replyRef = do
  _ <- forkIO $ watchForAnswer answerLimit epoch replyRef $ do
    putStrLn $ "[EEP-NET] " ++ scope ++ ": no answer in "
      ++ show (answerLimit `div` 1000000) ++ " s, shown without it until it comes"
    hFlush stdout
    regionHint <- currentRegionHint ctx
    applyEffectiveEnvironment ctx regionHint (scope ++ "-answer-late")
  pure ()

-- | Publish renderer readiness exactly once, then flush the latest decoded
-- region/parcel state (or defaults) through the same application gate.
-- PIN_SEQ(renderer-ready -> eep-apply): this is the only False -> True edge.
{-# INLINE publishEEPApplyReady #-}
publishEEPApplyReady :: CallbackContext -> IO ()
publishEEPApplyReady ctx = do
  regionHint <- currentRegionHint ctx
  modifyMVar_ (ccEEPApplyGate ctx) $ \_ -> do
    -- Nothing is on the screen yet, so there is nothing to keep.
    applyDefaultEnvironment ctx regionHint "renderer-ready"
    pure True
  applyEffectiveEnvironment ctx regionHint "renderer-ready"

-- | Fetch the region environment from ExtEnvironment or EnvironmentSettings.
-- Tries the modern capability first and fails over to the legacy capability.
-- PIN class: PIN_SOLE_FORCER(eep-response/<region-epoch>). Each reset mints a
-- disjoint epoch; this worker alone forces that epoch's HTTP body and decoded
-- response until it writes the reply to 'ccRegionEnvironmentRef'. From then on
-- the reply belongs to the apply node: the parcel worker and the 15 s limiter
-- read it too, but only inside 'applyEffectiveEnvironment', one thread at a time
-- under 'ccEEPApplyGate'. Responses are accepted only while the captured epoch
-- is current.
{-# INLINE fetchAndApplyEEP #-}
fetchAndApplyEEP :: CallbackContext -> IO ()
fetchAndApplyEEP ctx = do
  regionEpoch <- readIORef (ccEnvironmentEpochRef ctx)
  regionHint <- currentRegionHint ctx
  writeIORef (ccEnvironmentSettingsRef ctx) $
    defaultEnvironmentFetchState regionHint "fetch-pending"
  caps <- readMVar (ccCapsMVar ctx)
  envCapUrl <- readIORef (ccEEPCapUrlRef ctx)
  let attempts =
        [ ( ExtEnvironmentCapability
          , Map.findWithDefault "" "ExtEnvironment" caps
          , "ExtEnvironment"
          , [ "eep_dump_ExtEnvironment.llsd.xml"
            , "eep_dump_ExtEnvironment_region.llsd.xml" ] )
        , ( LegacyEnvironmentCapability, envCapUrl, "EnvironmentSettings"
          , ["eep_dump_EnvironmentSettings_region.llsd.xml"] )
        ]
      available = filter (not . null . attemptUrl) attempts
      attemptUrl (_, url, _, _) = url
      stillCurrent = (== regionEpoch) <$> readIORef (ccEnvironmentEpochRef ctx)
      giveUp reason = do
        current <- stillCurrent
        when current $ do
          writeIORef (ccRegionEnvironmentRef ctx) ReplyNone
          applyEffectiveEnvironment ctx regionHint reason
      tryAvailable [] failures = do
        giveUp $ case reverse failures of
          []        -> "cap-unavailable"
          failure:_ -> failure
      tryAvailable ((source, url, capName, dumpPaths):rest) failures = do
        putStrLn $ "[EEP-NET] requesting scope=region cap=" ++ capName
        hFlush stdout
        result <- fetchEEPFromUrl ctx url source capName
        current <- stillCurrent
        if not current
          then putStrLn "[EEP-NET] discarded stale region response"
          else case result of
            Right (settings, bodyBytes)
              | ParcelEnvironment _ <- esScope settings ->
                  tryAvailable rest ("unexpected-parcel-scope" : failures)
              | otherwise -> do
                  dumpEnvironmentBody dumpPaths bodyBytes
                  writeIORef (ccRegionEnvironmentRef ctx) (ReplySettings settings)
                  applyEffectiveEnvironment ctx regionHint "region-loaded"
            Left failure -> do
              putStrLn $ "[EEP-NET] " ++ capName ++ " unavailable: " ++ failure
              hFlush stdout
              tryAvailable rest (failure : failures)
  tryAvailable available [] `onException` giveUp "fetch-exception"

-- | Observe one authoritative parcel LocalID. Duplicate UDP/EQG notifications
-- are coalesced; on a real change the sky and water stay as they are while the
-- parcel query runs, then the parcel's own or the region's take over.
-- PIN class: PIN_SOLE_FORCER(eep-response/<region-epoch>/<parcel-epoch>).
-- The atomic parcel epoch admits at most one fetch/decode worker per domain.
-- Once written to 'ccParcelEnvironmentRef' the reply belongs to the apply node,
-- like the region's.
handleParcelChange :: CallbackContext -> Int -> IO ()
handleParcelChange ctx parcelId = when (ccEEPEnabled ctx && parcelId >= 0) $ do
  changed <- atomicModifyIORef' (ccParcelLocalIdRef ctx) $ \old ->
    if old == Just parcelId then (old, False) else (Just parcelId, True)
  when changed $ do
    parcelEpoch <- atomicModifyIORef' (ccParcelEpochRef ctx) $ \epoch ->
      let next = epoch + 1 in (next, next)
    regionEpoch <- readIORef (ccEnvironmentEpochRef ctx)
    writeIORef (ccParcelEnvironmentRef ctx) (ReplyPending parcelEpoch)
    limitAnswer ctx "parcel" parcelEpoch (ccParcelEnvironmentRef ctx)
    regionHint <- currentRegionHint ctx
    applyEffectiveEnvironment ctx regionHint "parcel-fetch-pending"
    _ <- forkIO $ fetchParcelEnvironment ctx regionHint regionEpoch parcelEpoch parcelId
      `catch` \(e :: SomeException) -> do
        putStrLn $ "[EEP-NET] parcel fetch exception: " ++ take 100 (show e)
        hFlush stdout
        latest <- readIORef (ccParcelEpochRef ctx)
        when (latest == parcelEpoch) $ do
          writeIORef (ccParcelEnvironmentRef ctx) ReplyNone
          applyEffectiveEnvironment ctx regionHint "parcel-fetch-exception"
    pure ()

fetchParcelEnvironment :: CallbackContext -> String -> Word64 -> Word64 -> Int -> IO ()
fetchParcelEnvironment ctx regionHint regionEpoch parcelEpoch parcelId = do
  caps <- readMVar (ccCapsMVar ctx)
  let capUrl = Map.findWithDefault "" "ExtEnvironment" caps
      selectedUrl = parcelEnvironmentUrl capUrl parcelId
  result <- if null capUrl
    then pure (Left "cap-unavailable")
    else do
      putStrLn $ "[EEP-NET] requesting scope=parcel localID=" ++ show parcelId
      hFlush stdout
      fetchEEPFromUrl ctx selectedUrl ExtEnvironmentCapability "ExtEnvironment parcel"
  currentRegionEpoch <- readIORef (ccEnvironmentEpochRef ctx)
  currentParcelEpoch <- readIORef (ccParcelEpochRef ctx)
  currentParcelId <- readIORef (ccParcelLocalIdRef ctx)
  let current = currentRegionEpoch == regionEpoch
             && currentParcelEpoch == parcelEpoch
             && currentParcelId == Just parcelId
  if not current
    then putStrLn "[EEP-NET] discarded stale parcel response"
    else do
      case result of
        Right (settings, bodyBytes)
          | esScope settings == ParcelEnvironment parcelId -> do
              dumpEnvironmentBody ["eep_dump_ExtEnvironment_parcel.llsd.xml"] bodyBytes
              writeIORef (ccParcelEnvironmentRef ctx) (ReplySettings settings)
              putStrLn $ "[EEP-NET] parcel override loaded localID=" ++ show parcelId
        Right (settings, _) -> do
          writeIORef (ccParcelEnvironmentRef ctx) ReplyNone
          putStrLn $ "[EEP-NET] parcel override absent: scope=" ++ show (esScope settings)
        Left failure -> do
          writeIORef (ccParcelEnvironmentRef ctx) ReplyNone
          putStrLn $ "[EEP-NET] parcel override absent: " ++ failure
      hFlush stdout
      applyEffectiveEnvironment ctx regionHint "parcel-response"

-- | Fetch and decode environment data from a specific captured capability URL.
fetchEEPFromUrl
  :: CallbackContext
  -> String
  -> EnvironmentCapability
  -> String
  -> IO (Either String (EnvironmentSettings, BS.ByteString))
fetchEEPFromUrl ctx capUrl source capName = do
  result <- try $ do
    req0 <- HC.parseRequest capUrl
    let req = req0
          { HC.method = "GET"
          , HC.requestHeaders = [("Accept", "application/llsd+xml")]
          , HC.responseTimeout = HC.responseTimeoutMicro (10 * 1000000)
          }
    httpLbsCaptured req (ccHttpMgr ctx)
  case result :: Either SomeException (HC.Response LBS.ByteString) of
    Left e -> pure (Left ("http-error:" ++ take 100 (show e)))
    Right resp -> do
      let status = HT.statusCode (HC.responseStatus resp)
          bodyBytes = LBS.toStrict (HC.responseBody resp)
      if status < 200 || status >= 300
        then pure (Left ("http-" ++ show status))
        else do
          putStrLn $ "[EEP-NET] " ++ capName ++ " response bytes="
            ++ show (BS.length bodyBytes)
          hFlush stdout
          if BS.null bodyBytes
            then pure (Left "empty-response")
            else case deserialize bodyBytes of
              Left err -> pure (Left ("llsd-decode:" ++ err))
              Right llsd -> case decodeEnvironmentSettings source llsd of
                Left err -> pure (Left ("environment-decode:" ++ err))
                Right settings -> pure (Right (settings, bodyBytes))

-- | Persist only a decoded, current response.  A stale request may still land
-- in netcapture, but it must never overwrite the evidence file for the
-- environment that actually won the epoch/scope guards.
dumpEnvironmentBody :: [FilePath] -> BS.ByteString -> IO ()
dumpEnvironmentBody dumpPaths bodyBytes = forM_ dumpPaths $ \dumpPath -> do
  dumpResult <- try (BS.writeFile dumpPath bodyBytes)
    :: IO (Either SomeException ())
  case dumpResult of
    Left e -> putStrLn $ "[EEP-NET] dump skipped " ++ dumpPath
      ++ ": " ++ take 100 (show e)
    Right () -> pure ()

currentRegionHint :: CallbackContext -> IO String
currentRegionHint ctx = T.unpack <$> readIORef (gsRegionNameCache (ccGuiState ctx))

-- Ordering edge: PIN_SEQ(renderer-ready -> eep-apply); the gate stays False
-- until StageRendererReady. Apply node: PIN_SOLE_FORCER(eep-effective-environment).
-- The MVar admits only one live forcer; the environment refs are the latest-value
-- pending queue, so readiness flushes an early response. The TextureCache
-- handoff below is unreachable throughout renderer construction.
applyEffectiveEnvironment :: CallbackContext -> String -> String -> IO ()
applyEffectiveEnvironment ctx regionHint fallbackReason =
  withMVar (ccEEPApplyGate ctx) $ \rendererReady ->
    when rendererReady $ do
      region <- readIORef (ccRegionEnvironmentRef ctx)
      parcel <- readIORef (ccParcelEnvironmentRef ctx)
      if environmentPending region parcel
        then do
          putStrLn $ "[EEP-RENDER] " ++ fallbackReason
            ++ ": answer on its way, sky and water stay as they are"
          hFlush stdout
        else do
          selected <- activateEffectiveEnvironment requestAssets applySettings
            (replySettings region) (replySettings parcel)
          case selected of
            Nothing -> requestAssets [] [] >> applyDefaultEnvironment ctx regionHint fallbackReason
            Just _  -> pure ()
  where
    -- Asked with none too: then the pictures of the environment before are not wanted any more.
    requestAssets waveIds assetIds = do
      getTextureCap <- readIORef (ccGetTextureCapRef ctx)
      if null getTextureCap
        then unless (null assetIds) $ putStrLn $ "[EEP-TEX] skipped " ++ show (length assetIds)
          ++ " assets: GetTexture unavailable"
        else do
          queued <- requestEnvironmentTextures (ccTextureCache ctx) getTextureCap waveIds assetIds
          unless (null assetIds) $ putStrLn $ "[EEP-TEX] requested=" ++ show (length assetIds)
            ++ " queued=" ++ show queued ++ " waves=" ++ show (length waveIds)
      hFlush stdout
    applySettings settings = do
      let fetched = EnvironmentFetched regionHint settings
          capName = case esScope settings of
            ParcelEnvironment parcelId -> "ExtEnvironment parcel:" ++ show parcelId
            RegionEnvironment -> "ExtEnvironment region"
            UnknownEnvironmentScope -> "EnvironmentSettings region"
          parser = case esSource settings of
            ExtEnvironmentCapability -> parseExtEnvironment
            LegacyEnvironmentCapability -> parseEnvironmentSettings
      writeIORef (ccEnvironmentSettingsRef ctx) fetched
      putStrLn (summarizeEnvironmentState fetched)
      hFlush stdout
      applyEnvironmentToExistingRenderer ctx parser capName (esPayload settings)

applyDefaultEnvironment :: CallbackContext -> String -> String -> IO ()
applyDefaultEnvironment ctx regionHint reason = do
  let sky = defaultSkyParams
      (sx, sy, sz) = spSunDirection sky
      (slR, slG, slB) = spSunlightColor sky
      noData = defaultEnvironmentFetchState regionHint reason
  writeIORef (ccDayCycleRef ctx) Nothing
  writeIORef (ccEEPActiveRef ctx) False
  writeIORef (ccSkyParamsRef ctx) sky
  writeIORef (ccWaterParamsRef ctx) defaultWaterParams
  writeIORef (ccEnvParamsRef ctx) $ EnvironmentParams
    (sx, sy, sz) (slR * 3.0, slG * 3.0, slB * 3.0) 0.25
  writeIORef (ccSunDirTargetRef ctx) (sx, sy, sz)
  writeIORef (ccEnvironmentSettingsRef ctx) noData
  putStrLn (summarizeEnvironmentState noData)
  hFlush stdout

-- | Apply the selected region/parcel payload through the shared sky/water
-- parser and day-cycle handoff.
-- PIN class: PIN_SOLE_FORCER(eep-effective-environment). Part of the apply node:
-- it runs only under 'ccEEPApplyGate', so one thread at a time opens the
-- payloads. That is a settings worker or the 15 s limiter, and at start-up the
-- render thread itself, before its first frame.
-- Ordering edge, the hand-over to the render thread:
-- PIN_SEQ(eep-apply -> frame-read). Day, sky and water are worked out to their
-- last number before they are written ('workedOut', 'workedOutSky', the bangs in
-- 'parseWaterSettings' and 'blendWater'), so a frame only reads them and never
-- starts work that this node may be doing too.
applyEnvironmentToExistingRenderer
  :: CallbackContext
  -> (LLSD -> Maybe (SkyParams, WaterParams))
  -> String
  -> LLSD
  -> IO ()
applyEnvironmentToExistingRenderer ctx parser capName llsd = do
  (rtSec, _) <- readIORef (ccRegionTimeRef ctx)
  regionReply <- fmap esPayload . replySettings <$> readIORef (ccRegionEnvironmentRef ctx)
  let (waterFrom, water) = waterInForce llsd regionReply (realToFrac rtSec)
  putStrLn $ "[EEP-WATER] " ++ capName ++ ": water=" ++ waterFrom
    ++ " fogColor=" ++ show (wpFogColor water) ++ " fogDensity=" ++ show (wpFogDensity water)
    ++ " normalScale=" ++ show (wpNormalScale water)
    ++ " fresnel=" ++ show (wpFresnelScale water, wpFresnelOffset water)
  case parseDayCycleSky llsd of
    Just dc -> do
      writeIORef (ccDayCycleRef ctx) (Just dc)
      writeIORef (ccWaterParamsRef ctx) $! water
      applyParsedSky ctx (interpSkyAt dc rtSec)
      forgetFixedSky (ccFixedSky ctx)
      putStrLn $ "[EEP-RENDER] " ++ capName ++ ": day cycle with "
        ++ show (map length (dcSkyTracks dc)) ++ " sky keyframes by track"
        ++ " (altitudes=" ++ show (dcTrackAltitudes dc) ++ ", day_length="
        ++ show (round (dcDayLength dc) :: Int) ++ "s offset="
        ++ show (round (dcDayOffset dc) :: Int) ++ "s, water keyframes="
        ++ show (length (dcWaterFrames dc)) ++ ") active"
      hFlush stdout
    Nothing -> do
      writeIORef (ccDayCycleRef ctx) Nothing
      case parser llsd of
        Nothing -> do
          putStrLn $ "[EEP-RENDER] " ++ capName ++ ": no sky settings found"
          hFlush stdout
          regionHint <- currentRegionHint ctx
          applyDefaultEnvironment ctx regionHint "no-sky-in-reply"
          writeIORef (ccWaterParamsRef ctx) $! water
        Just (sky, _) -> do
          writeIORef (ccWaterParamsRef ctx) $! water
          applyParsedSky ctx sky

-- | Apply parsed sky params to all IORefs + log a one-line summary. Used on the
-- initial EEP fetch/apply (login / cross-region TP). Per-frame day-cycle
-- interpolation writes the sky IORefs directly in the draw loop (no logging).
-- The sky is worked out before the first write: the render thread reads it at
-- once, while this thread still reads it for the log.
applyParsedSky :: CallbackContext -> SkyParams -> IO ()
applyParsedSky ctx parsedSky = do
  let !sky = workedOutSky parsedSky
      !(sx, sy, sz) = spSunDirection sky
      !(slR, slG, slB) = spSunlightColor sky
      !(ccR, ccG, ccB) = spCloudColor sky
  writeIORef (ccSkyParamsRef ctx) sky
  let !env = EnvironmentParams
        { epSunDirection    = (sx, sy, sz)
        , epSunColor        = (slR * 3.0, slG * 3.0, slB * 3.0)
        , epAmbientIntensity = let (_, _, ab) = spAmbientColor sky
                               in max 0.1 ab
        }
  writeIORef (ccEnvParamsRef ctx) env
  keepFixedSky (ccFixedSky ctx) (sky, env)
  writeIORef (ccSunDirTargetRef ctx) (sx, sy, sz)
  writeIORef (ccEEPActiveRef ctx) True
  -- bug-fsi-cloudy-sky 2026-05-17 side-fix: sun-at-horizon (elev≈0) is dawn/dusk,
  -- not night. Off-by-one: `elev > 0` excluded the horizon case, but `>= 0` also
  -- insufficient because quaternion → direction math produces float jitter:
  -- sun_rotation=[0,-0.707107,0,0.707107] → slZ = 1 - 2*qy² ≈ -6e-7 (slightly
  -- negative due to qy² = 0.50000... + epsilon). Need a small-epsilon tolerance
  -- so sun-near-horizon classifies as dawn/dusk despite float-precision drift.
  -- Threshold = -0.05 ≈ -3° below mathematical horizon (well within atmospheric
  -- refraction territory; real-world dusk extends past geometric horizon anyway).
  let elev = sy
      timeStr | elev > 0.3   = "day"
              | elev > -0.05 = "dawn/dusk"
              | otherwise    = "night"
  putStrLn $ "[EEP] Applied: sun=("
    ++ showFFloat (Just 2) sx "" ++ ","
    ++ showFFloat (Just 2) sy "" ++ ","
    ++ showFFloat (Just 2) sz "" ++ ") "
    ++ timeStr
    ++ " stars=" ++ showFFloat (Just 2) (spStarBrightness sky) ""
    ++ " moon=" ++ showFFloat (Just 2) (spMoonBrightness sky) ""
    -- bug-fsi-cloudy-sky 2026-05-17: surface cloud parsing for live-diagnostic
    ++ " cloudDensity=" ++ showFFloat (Just 3) (spCloudDensity sky) ""
    ++ " cloudShadow=" ++ showFFloat (Just 3) (spCloudShadow sky) ""
    ++ " cloudColor=(" ++ showFFloat (Just 2) ccR "" ++ "," ++ showFFloat (Just 2) ccG "" ++ "," ++ showFFloat (Just 2) ccB "" ++ ")"
  hFlush stdout
