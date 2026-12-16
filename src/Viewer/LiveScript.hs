{-# LANGUAGE BangPatterns      #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Viewer.LiveScript: zero-hands live legs. DEV FLAVOR ONLY (cabal -f +dev-tools -> BG_DEV_TOOLS).
--
-- == Steps
--
-- @OPENGIRL_LIVE_SCRIPT=\<file\>@ runs one step per line, in order, in a live session:
--
-- > wait <s> | wear <item> | rez <item> <dx> <dy> <dz> | unpack <box item>
-- > touch <rezzed item> start|stop | run <s> | stand | return <rezzed item> | logout
--
-- Blank lines and lines whose first word starts with @#@ are skipped. An item name is the
-- inventory name exactly (its words re-joined by one space); a "rezzed item" is one this
-- script rezzed. @run@ is auto-run (RUN speed, "Viewer.AutoRun"), never a walk.
--
-- == Prints (never a name, never a uuid)
--
-- > [LIVE-SCRIPT] start steps=<N> | parse fail line=<k> | no file | end rc=ok|fail|stop n=<k> t=<s>
-- > [LIVE-STEP] n=<k> op=<op> rc=ok|fail|stop t=<s>       (t = seconds since the script started)
-- > [LIVE-GRANT] skip mask=0x<hex> reason=task|mask
--
-- Any fail or stop ends the script: no retry, no second variant.
--
-- == Grant, unpack, rez (Envy rulings 2026-11-18, lane-BUG handoff alpha-fr)
--
-- * Grant is not a step. A Script Permission toast is accepted ONLY when its task id is the
--   last touched object's full id AND its asked mask is exactly PERMISSION_TRIGGER_ANIMATION
--   (16). The accept is the user's own Grant click, replayed as a ButtonClicked event through
--   the existing toast handler. Anything else: no answer + one skip line.
-- * Unpack accepts the box's own Object Offer toast (IM 9 -> answer 10, the existing Accept
--   path), matched by the box's object name. None up yet: one touch of the box, then 30 s.
--   No task-inventory copy.
-- * Rez: one FetchInventory2 for the item's masks / flags / sale fields, then RezObject
--   (Low 293, zerocoded, BypassRaycast 1, RayStart = own position, RayEnd = own position +
--   offset, CRC 0). Our object = a new root prim near RayEnd whose ObjectPropertiesFamily reply
--   says owner == us and name == the item (matched here, never printed). None in 30 s = stop.
--
-- == Threads / PIN class (CLAUDE.md PIN TAXONOMY)
--
-- * 'liveScriptTick' is PIN_RENDER: once per frame at the UI-event dispatch point, before
--   runUIEventDispatch. All runner state is render-thread only; it is also the SOLE FORCER of
--   the env read 'lsPath'. Per frame: one clock read, the inbox swap, one gsNextToastId read.
--   The toast list is read only when gsNextToastId changed; the nearby query runs at most once
--   per second, only inside a rez wait (30 s at most).
-- * 'liveScriptOnProps' (recv thread) and the FetchInventory2 worker (forkIO, HTTP + parse only)
--   are FREE: each appends ONE fully forced POD event to the inbox, the render thread drains it
--   (the paletteInvalidQueueRef shape). The worker's inputs are forced on the render thread
--   before the fork, so no thunk is shared.
--
-- [DEVTOOLS] The user flavor compiles the same exports as no-op stubs: the env is never read.
module Viewer.LiveScript
  ( LiveCtx(..)
  , liveScriptTick
  , liveScriptOnProps
  ) where

import           Data.IORef              (IORef)
import qualified Data.Map.Strict         as Map
import           Data.Word               (Word32)
import           LLCommon.UUID           (LLUUID)
import           Viewer.GUI.PanelState   (GUIState, InventoryState)
import           Viewer.UdpCircuit       (UdpConfig)
import           Viewer.UITypes          (UIEvent)

#ifdef BG_DEV_TOOLS
import           Control.Concurrent      (forkIO)
import           Control.Exception       (SomeException, evaluate, try)
import           Control.Monad           (foldM, void, when)
import           Data.Bits               ((.&.), shiftR)
import           Data.IORef              (atomicModifyIORef', atomicWriteIORef, newIORef, readIORef, writeIORef)
import           Data.Int                (Int32)
import qualified Data.ByteString         as BS
import qualified Data.ByteString.Char8   as BS8
import qualified Data.ByteString.Lazy    as LBS
import qualified Data.Set                as Set
import qualified Data.Text               as T
import qualified Data.Text.Encoding      as TE
import qualified Data.Vector             as V
import           Data.Word               (Word8)
import           Foreign.Marshal.Alloc   (allocaBytes)
import           Foreign.Storable        (peekElemOff)
import           GHC.Clock               (getMonotonicTime)
import           GHC.Float               (castFloatToWord32)
import           Numeric                 (showFFloat, showHex)
import           System.Directory        (doesFileExist)
import           System.Environment      (lookupEnv)
import           System.IO               (hFlush, stdout)
import           System.IO.Unsafe        (unsafePerformIO)
import qualified Network.HTTP.Client.TLS as TLS
import qualified Network.HTTP.Types.Status as HT
import qualified Viewer.ReplayHttpClient as HC

import           LLCommon.LLSD           (LLSD(..), asInteger, asString, asUUID)
import           LLCommon.LLSDSerialize  (deserialize)
import           LLCommon.UUID           (LLUUID(..), nullUUID, uuidFromString, uuidToString)
import           LLMessage.ZeroCoding    (setZeroCodingFlag, zeroCodeEncode)
import           Viewer.AutoRun          (startAutoRun, stopAutoRun)
import           Viewer.GUI.PanelState   ( GUIState(..), InventoryState(..), ToastAction(..)
                                         , ToastNotification(..) )
import           Viewer.HttpThrottle     (httpLbsCaptured)
import           Viewer.RLVLocks         (RLVOrigin(..), rlvGateAttach)
import           Viewer.IMDialog         (objectOfferTitle)
import           Viewer.Inventory        (stripXmlDecl)
import           Viewer.InventoryModel   (InvEntry(..))
import           Viewer.SceneFFI         ( cSceneObjectSize, cToSceneObject, sceneFindByUUID
                                         , sceneGetNearbyObjects, sceneGetObject )
import           Viewer.SceneTypes       (SceneObject(..))
import           Viewer.ScriptPermissions (decodeScriptPermPayload, permissionTriggerAnimation)
import           Viewer.UdpCircuit       ( UdpConfig(..), nextSeq, sendRequestObjectProperties
                                         , sendReturnObject, sendRezMultipleAttachments, udpSendSafe )
import           Viewer.UITypes          (UIEvent(..))
#endif

-- | What the runner needs from the frame. Lazy fields: the user flavor never builds it.
data LiveCtx = LiveCtx
  { lcGui     :: GUIState
  , lcInv     :: InventoryState
  , lcUdp     :: UdpConfig
  , lcAgentId :: LLUUID
  , lcCapsRef :: IORef (Map.Map String String)   -- ^ region-current caps (FetchInventory2)
  , lcTouch   :: Word32 -> IO ()                  -- ^ vaTouchObject
  , lcStand   :: IO ()                            -- ^ vaStandUp
  , lcLogout  :: IO ()                            -- ^ vaLogout
  }

#ifndef BG_DEV_TOOLS
{-# INLINE liveScriptTick #-}
liveScriptTick :: LiveCtx -> IO [UIEvent]
liveScriptTick _ = pure []

{-# INLINE liveScriptOnProps #-}
liveScriptOnProps :: Word32 -> LLUUID -> String -> IO ()
liveScriptOnProps _ _ _ = pure ()
#else

data Step
  = SWait !Double | SWear !T.Text | SRez !T.Text !Float !Float !Float | SUnpack !T.Text
  | STouch !T.Text !Bool | SRun !Double | SStand | SReturn !T.Text | SLogout

opName :: Step -> String
opName s = case s of
  SWait _         -> "wait"
  SWear _         -> "wear"
  SRez {}         -> "rez"
  SUnpack _       -> "unpack"
  STouch _ True   -> "touch-start"
  STouch _ False  -> "touch-stop"
  SRun _          -> "run"
  SStand          -> "stand"
  SReturn _       -> "return"
  SLogout         -> "logout"

-- | Left = parse fail; Right Nothing = a blank / comment line.
parseStep :: T.Text -> Either () (Maybe Step)
parseStep raw = case T.words raw of
  []                                -> Right Nothing
  (w : _) | T.isPrefixOf "#" w      -> Right Nothing
  ["wait", s]                       -> secs SWait s
  ["run", s]                        -> secs SRun s
  ["stand"]                         -> Right (Just SStand)
  ["logout"]                        -> Right (Just SLogout)
  ("wear" : n@(_ : _))              -> Right (Just (SWear (T.unwords n)))
  ("unpack" : n@(_ : _))            -> Right (Just (SUnpack (T.unwords n)))
  ("return" : n@(_ : _))            -> Right (Just (SReturn (T.unwords n)))
  ("touch" : rest@(_ : _ : _))      -> case last rest of
    "start" -> Right (Just (STouch (T.unwords (init rest)) True))
    "stop"  -> Right (Just (STouch (T.unwords (init rest)) False))
    _       -> Left ()
  ("rez" : rest)
    | length rest >= 4
    , [Just dx, Just dy, Just dz] <- map num (drop (length rest - 3) rest)
    -> Right (Just (SRez (T.unwords (take (length rest - 3) rest))
                         (realToFrac dx) (realToFrac dy) (realToFrac dz)))
  _                                 -> Left ()
  where
    num :: T.Text -> Maybe Double
    num t = case reads (T.unpack t) of
      [(v, "")] -> Just v
      _         -> Nothing
    secs k s = case num s of
      Just v | v >= 0 -> Right (Just (k v))
      _               -> Left ()

-- | Left k = line k does not parse (1-based).
parseAll :: [T.Text] -> Either Int [Step]
parseAll ls = go (zip [1 ..] ls) []
  where
    go [] acc = Right (reverse acc)
    go ((k, l) : rest) acc = case parseStep l of
      Left ()        -> Left k
      Right Nothing  -> go rest acc
      Right (Just s) -> go rest (s : acc)

-- | One FetchInventory2 item: every RezObject InventoryData field we can fill.
data Item = Item
  { itItem, itFolder, itCreator, itOwner, itGroup :: !LLUUID
  , itBase, itOwnerM, itGroupM, itEvery, itNext   :: !Word32
  , itType, itInvType                             :: !Int32
  , itFlags                                       :: !Word32
  , itSaleType                                    :: !Word8
  , itSalePrice                                   :: !Int32
  , itName, itDesc                                :: !T.Text
  , itCreated                                     :: !Int32
  }

-- | Inbox events (FREE: fully forced POD, appended off-thread, drained on the render thread).
data Ev = EvProps !Word32 !LLUUID !T.Text | EvFetched !(Maybe Item)

data Cur
  = CWait !Double
  | CRun !Double
  | CRezFetch !T.Text !(Float, Float, Float) !Double
  | CRezFind !T.Text !(Float, Float, Float) !Double !Double !(Set.Set Word32) !(Set.Set Word32)
    -- ^ name, RayEnd, sent at, next poll, root lids there before the rez, lids asked
  | CUnpack !T.Text !Double

data RS = RS
  { rsSteps    :: ![(Int, Step)]
  , rsN        :: !Int
  , rsOp       :: !String
  , rsT0       :: !Double
  , rsCur      :: !(Maybe Cur)
  , rsRezzed   :: !(Map.Map T.Text (Word32, LLUUID))
  , rsTouched  :: !(Maybe LLUUID)
  , rsToastGen :: !Word32
  , rsSeen     :: !(Set.Set Word32)
  , rsClicks   :: ![UIEvent]
  , rsDone     :: !Bool
  }

{-# NOINLINE lsPath #-}
lsPath :: Maybe FilePath
lsPath = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_LIVE_SCRIPT"
  pure $ case v of
    Just p | not (null p) -> Just p
    _                     -> Nothing

{-# NOINLINE lsStateRef #-}
lsStateRef :: IORef (Maybe RS)
lsStateRef = unsafePerformIO (newIORef Nothing)

{-# NOINLINE lsInbox #-}
lsInbox :: IORef [Ev]
lsInbox = unsafePerformIO (newIORef [])

-- | True while a script runs: the recv-thread tap enqueues nothing otherwise.
{-# NOINLINE lsArmed #-}
lsArmed :: IORef Bool
lsArmed = unsafePerformIO (newIORef False)

say :: String -> IO ()
say s = putStrLn s >> hFlush stdout

liveScriptOnProps :: Word32 -> LLUUID -> String -> IO ()
liveScriptOnProps lid owner name = do
  armed <- readIORef lsArmed
  when armed $ do
    let !ev = EvProps lid owner (T.pack name)
    atomicModifyIORef' lsInbox (\xs -> (ev : xs, ()))

liveScriptTick :: LiveCtx -> IO [UIEvent]
liveScriptTick ctx = case lsPath of
  Nothing -> pure []
  Just path -> do
    mst <- readIORef lsStateRef
    case mst of
      Nothing -> loadScript path >> pure []
      Just st0
        | rsDone st0 -> pure []
        | otherwise -> do
            now <- getMonotonicTime
            evs <- atomicModifyIORef' lsInbox (\xs -> ([], reverse xs))
            st1 <- toastPass ctx now st0
            st2 <- foldM (onEvent ctx now) st1 evs
            st3 <- if rsDone st2 then pure st2 else advance ctx now st2
            when (rsDone st3) $ atomicWriteIORef lsArmed False
            writeIORef lsStateRef (Just st3 { rsClicks = [] })
            pure (reverse (rsClicks st3))

loadScript :: FilePath -> IO ()
loadScript path = do
  now <- getMonotonicTime
  let base = RS [] 0 "" now Nothing Map.empty Nothing 0 Set.empty [] True
  ok <- doesFileExist path
  r <- if not ok then pure Nothing
       else either (const Nothing) Just <$> (try (BS.readFile path) :: IO (Either SomeException BS.ByteString))
  case r of
    Nothing -> say "[LIVE-SCRIPT] no file" >> writeIORef lsStateRef (Just base)
    Just bytes -> case TE.decodeUtf8' bytes of
      Left _ -> say "[LIVE-SCRIPT] parse fail line=0" >> writeIORef lsStateRef (Just base)
      Right txt -> case parseAll (T.lines (T.dropWhile (== '\xFEFF') txt)) of
        Left k -> say ("[LIVE-SCRIPT] parse fail line=" ++ show k) >> writeIORef lsStateRef (Just base)
        Right steps -> do
          say ("[LIVE-SCRIPT] start steps=" ++ show (length steps))
          atomicWriteIORef lsArmed True
          writeIORef lsStateRef (Just base { rsSteps = zip [1 ..] steps, rsDone = False })

secsSince :: Double -> RS -> String
secsSince now st = showFFloat (Just 1) (now - rsT0 st) ""

stepLine :: Double -> RS -> String -> IO ()
stepLine now st rc = say $ "[LIVE-STEP] n=" ++ show (rsN st) ++ " op=" ++ rsOp st
                        ++ " rc=" ++ rc ++ " t=" ++ secsSince now st

endLine :: String -> Double -> RS -> IO ()
endLine rc now st = say $ "[LIVE-SCRIPT] end rc=" ++ rc ++ " n=" ++ show (rsN st) ++ " t=" ++ secsSince now st

okStep :: Double -> RS -> IO RS
okStep now st = stepLine now st "ok" >> pure st { rsCur = Nothing }

-- | A fail or a stop ends the script.
endStep :: String -> Double -> RS -> IO RS
endStep rc now st = do
  stepLine now st rc
  endLine rc now st
  pure st { rsCur = Nothing, rsDone = True }

click :: Word32 -> RS -> RS
click bid st = st { rsClicks = ButtonClicked bid : rsClicks st }

acceptId :: ToastNotification -> Maybe Word32
acceptId t = case [ taId a | a <- tnActions t, taId a >= 11600, taId a < 11700 ] of
  (i : _) -> Just i
  []      -> Nothing

isOfferFrom :: T.Text -> ToastNotification -> Bool
isOfferFrom box t = T.unpack (tnTitle t) == objectOfferTitle
                    && T.isPrefixOf (box <> ": ") (tnMessage t)

-- | New toasts only (gsNextToastId moved): the grant rule, and the unpack offer match.
toastPass :: LiveCtx -> Double -> RS -> IO RS
toastPass ctx now st0 = do
  gen <- readIORef (gsNextToastId (lcGui ctx))
  if gen == rsToastGen st0 then pure st0 else do
    toasts <- readIORef (gsToasts (lcGui ctx))
    let fresh = [ t | t <- toasts, not (Set.member (tnId t) (rsSeen st0)) ]
        st1 = st0 { rsToastGen = gen, rsSeen = Set.fromList (map tnId toasts) }
    foldM one st1 fresh
  where
    one st t
      | T.unpack (tnTitle t) == "Script Permission" =
          case decodeScriptPermPayload (tnData t) of
            Nothing -> skip (0 :: Word32) "task" >> pure st
            Just (task, _item, q)
              | fmap uuidBytes (rsTouched st) /= Just (BS.take 16 task) -> skip q "task" >> pure st
              | q /= permissionTriggerAnimation -> skip q "mask" >> pure st
              | otherwise -> pure (maybe st (`click` st) (acceptId t))
      | Just (CUnpack box _) <- rsCur st, isOfferFrom box t, Just i <- acceptId t =
          okStep now (click i st)
      | otherwise = pure st
    skip q why = say $ "[LIVE-GRANT] skip mask=0x" ++ showHex q "" ++ " reason=" ++ why

onEvent :: LiveCtx -> Double -> RS -> Ev -> IO RS
onEvent ctx now st ev = case (ev, rsCur st) of
  (EvFetched Nothing, Just (CRezFetch {})) -> endStep "fail" now st
  (EvFetched (Just it), Just (CRezFetch nm (dx, dy, dz) _)) -> do
    mpos <- selfPos ctx
    case mpos of
      Nothing -> endStep "fail" now st
      Just (px, py, pz) -> do
        let end = (px + dx, py + dy, pz + dz)
        before <- Set.fromList . map soLocalID <$> nearbyRoots end
        -- RayStart = RayEnd = end: the region refused ObjectAdd with RayStart = where we
        -- stand (leg hlself3, 2026-12-07); RezObject takes the same convention.
        sendRezObject (lcUdp ctx) it end end
        pure st { rsCur = Just (CRezFind nm end now (now + 1) before Set.empty) }
  (EvProps lid owner nm', Just (CRezFind nm _ _ _ _ asked))
    | Set.member lid asked, owner == lcAgentId ctx, nm' == nm -> do
        mo <- sceneGetObject lid
        case mo of
          Nothing -> pure st
          Just c -> okStep now st { rsRezzed = Map.insert nm (lid, soFullID (cToSceneObject c)) (rsRezzed st) }
  _ -> pure st

advance :: LiveCtx -> Double -> RS -> IO RS
advance ctx now st = case rsCur st of
  Just c -> stepCur ctx now st c
  Nothing -> case rsSteps st of
    [] -> endLine "ok" now st >> pure st { rsDone = True }
    ((k, s) : rest) -> startStep ctx now st { rsSteps = rest, rsN = k, rsOp = opName s } s

startStep :: LiveCtx -> Double -> RS -> Step -> IO RS
startStep ctx now st s = case s of
  SWait d -> pure st { rsCur = Just (CWait (now + d)) }
  SRun d -> startAutoRun >> pure st { rsCur = Just (CRun (now + d)) }
  SStand -> lcStand ctx >> okStep now st
  SLogout -> do
    st' <- okStep now st
    endLine "ok" now st'
    lcLogout ctx
    pure st' { rsDone = True }
  SWear nm -> do
    mi <- findItem ctx nm
    case mi of
      Nothing -> endStep "fail" now st
      Just iid -> do
        -- RLV B1 (entry point L1, dev flavor): the same lock check as the GUI
        -- wear paths; a refused wear fails the step.
        gate <- readIORef (invRlvGate (lcInv ctx))
        how <- rlvGateAttach gate RLVUser "L1" Nothing False
        case how of
          Nothing -> endStep "fail" now st
          Just _ -> do
            -- Add flag (0x80) on the default point: joins what is there (silentWearAdd's packet).
            sendRezMultipleAttachments (lcUdp ctx) (lcAgentId ctx)
              [(iid, lcAgentId ctx, 0x80, 0, 0, 0, 0, "", "")]
            okStep now st
  SRez nm dx dy dz -> do
    mi <- findItem ctx nm
    caps <- readIORef (lcCapsRef ctx)
    case (mi, Map.lookup "FetchInventory2" caps) of
      (Just iid, Just url) -> do
        _ <- evaluate (length url)          -- forced here: the worker shares no thunk
        let !agent = lcAgentId ctx
        void $ forkIO (fetchWorker url iid agent)
        pure st { rsCur = Just (CRezFetch nm (dx, dy, dz) now) }
      _ -> endStep "fail" now st
  SUnpack box -> case Map.lookup box (rsRezzed st) of
    Nothing -> endStep "fail" now st
    Just (lid, _) -> do
      toasts <- readIORef (gsToasts (lcGui ctx))
      case [ i | t <- toasts, isOfferFrom box t, Just i <- [acceptId t] ] of
        (i : _) -> okStep now (click i st)
        []      -> lcTouch ctx lid >> pure st { rsCur = Just (CUnpack box now) }
  STouch nm _ -> case Map.lookup nm (rsRezzed st) of
    Nothing -> endStep "fail" now st
    Just (lid, fid) -> lcTouch ctx lid >> okStep now st { rsTouched = Just fid }
  SReturn nm -> case Map.lookup nm (rsRezzed st) of
    Nothing -> endStep "fail" now st
    Just (lid, _) -> do
      sendReturnObject (lcUdp ctx) lid
      okStep now st { rsRezzed = Map.delete nm (rsRezzed st) }

stepCur :: LiveCtx -> Double -> RS -> Cur -> IO RS
stepCur ctx now st c = case c of
  CWait t | now >= t -> okStep now st
  CRun t | now >= t -> stopAutoRun >> okStep now st
  CRezFetch _ _ t0 | now - t0 > 35 -> endStep "fail" now st
  CRezFind nm end sent poll before asked
    | now - sent > 30 -> endStep "stop" now st
    | now >= poll -> do
        roots <- nearbyRoots end
        let new = [ o | o <- roots, not (Set.member (soLocalID o) before)
                      , not (Set.member (soLocalID o) asked) ]
        mapM_ (sendRequestObjectProperties (lcUdp ctx) . soFullID) new
        let asked' = foldr (Set.insert . soLocalID) asked new
        pure st { rsCur = Just (CRezFind nm end sent (now + 1) before asked') }
  CUnpack _ t0 | now - t0 > 30 -> endStep "stop" now st
  _ -> pure st

-- | Exactly one inventory item with this name (deduplicated by item id), else Nothing.
findItem :: LiveCtx -> T.Text -> IO (Maybe LLUUID)
findItem ctx nm = do
  nodes <- readIORef (invNodes (lcInv ctx))
  let s = T.unpack nm
      hits = Set.toList (Set.fromList [ ieItemId e | es <- Map.elems nodes, e@InvEntryItem{} <- es
                                                   , ieName e == s ])
  pure $ case hits of
    [iid] -> uuidFromString iid
    _     -> Nothing

-- | Our avatar's region position; Nothing when absent or seated (a seat-relative position).
selfPos :: LiveCtx -> IO (Maybe (Float, Float, Float))
selfPos ctx = do
  lid <- sceneFindByUUID (lcAgentId ctx)
  if lid == 0 then pure Nothing else do
    mo <- sceneGetObject lid
    pure $ case cToSceneObject <$> mo of
      Just o | soParentID o == 0 -> Just (soPosX o, soPosY o, soPosZ o)
      _                          -> Nothing

-- | Root prims within 5 m of a point. The engine query returns the FIRST n in range, not the
-- nearest n (OpenGirl.hs objectsRaw cap note), so the cap is wide: 2048.
nearbyRoots :: (Float, Float, Float) -> IO [SceneObject]
nearbyRoots (x, y, z) = allocaBytes (maxN * cSceneObjectSize) $ \buf -> do
  n <- sceneGetNearbyObjects x y z 5 buf (fromIntegral maxN)
  os <- mapM (fmap cToSceneObject . peekElemOff buf) [0 .. fromIntegral n - 1]
  pure [ o | o <- os, soParentID o == 0, soPCode o == 9 ]
  where maxN = 2048 :: Int

fetchWorker :: String -> LLUUID -> LLUUID -> IO ()
fetchWorker url iid agent = do
  res <- try (fetchItem url iid agent) :: IO (Either SomeException (Maybe Item))
  ev <- case res of
    Right (Just it) -> do
      it' <- evaluate it
      pure $! EvFetched (Just it')
    _ -> pure $! EvFetched Nothing
  atomicModifyIORef' lsInbox (\xs -> (ev : xs, ()))

fetchItem :: String -> LLUUID -> LLUUID -> IO (Maybe Item)
fetchItem url iid agent = do
  mgr <- HC.newManager TLS.tlsManagerSettings
  req0 <- HC.parseRequest url
  let body = BS8.pack $ concat
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<llsd><map><key>items</key><array><map>"
        , "<key>item_id</key><uuid>", uuidToString iid, "</uuid>"
        , "<key>owner_id</key><uuid>", uuidToString agent, "</uuid>"
        , "</map></array></map></llsd>\n" ]
      req = req0 { HC.method = "POST"
                 , HC.requestBody = HC.RequestBodyBS body
                 , HC.requestHeaders = [ ("Content-Type", "application/llsd+xml")
                                       , ("Accept", "application/llsd+xml") ]
                 , HC.responseTimeout = HC.responseTimeoutMicro (30 * 1000000) }
  resp <- httpLbsCaptured req mgr
  let status = HT.statusCode (HC.responseStatus resp)
  if status < 200 || status >= 300 then pure Nothing else
    case deserialize (stripXmlDecl (LBS.toStrict (HC.responseBody resp))) of
      Left _     -> pure Nothing
      Right llsd -> pure (firstItem iid llsd)

firstItem :: LLUUID -> LLSD -> Maybe Item
firstItem iid (LLSDMap m) = case Map.lookup "items" m of
  Just (LLSDArray v) | not (V.null v) -> case toItem (V.head v) of
    Just it | itItem it == iid, itItem it /= nullUUID -> Just it
    _ -> Nothing
  _ -> Nothing
firstItem _ _ = Nothing

toItem :: LLSD -> Maybe Item
toItem (LLSDMap m) = Just Item
  { itItem      = u "item_id" m
  , itFolder    = u "parent_id" m
  , itCreator   = u "creator_id" perms
  , itOwner     = u "owner_id" perms
  , itGroup     = u "group_id" perms
  , itBase      = w "base_mask" perms
  , itOwnerM    = w "owner_mask" perms
  , itGroupM    = w "group_mask" perms
  , itEvery     = w "everyone_mask" perms
  , itNext      = w "next_owner_mask" perms
  , itType      = i "type" m
  , itInvType   = i "inv_type" m
  , itFlags     = w "flags" m
  , itSaleType  = fromIntegral (i "sale_type" sale)
  , itSalePrice = i "sale_price" sale
  , itName      = s "name"
  , itDesc      = s "desc"
  , itCreated   = i "created_at" m
  }
  where
    sub k = case Map.lookup k m of
      Just (LLSDMap x) -> x
      _                -> Map.empty
    perms = sub "permissions"
    sale  = sub "sale_info"
    u k mm = asUUID (Map.findWithDefault LLSDUndefined k mm)
    i k mm = asInteger (Map.findWithDefault (LLSDInteger 0) k mm)
    w k mm = fromIntegral (i k mm) :: Word32
    s k = T.pack (asString (Map.findWithDefault (LLSDString "") k m))
toItem _ = Nothing

-- | RezObject (Low 293, Zerocoded; public message template, sha8 FC165E5C, :6560-6605).
sendRezObject :: UdpConfig -> Item -> (Float, Float, Float) -> (Float, Float, Float) -> IO ()
sendRezObject cfg it start end = do
  sq <- nextSeq cfg
  let ub (LLUUID b) = BS.unpack b
      u32 :: Word32 -> [Word8]
      u32 x = [ fromIntegral (x `shiftR` k) | k <- [0, 8, 16, 24] ]
      u32be :: Word32 -> [Word8]
      u32be x = [ fromIntegral (x `shiftR` k) | k <- [24, 16, 8, 0] ]
      i32 :: Int32 -> [Word8]
      i32 = u32 . fromIntegral
      v3 (a, b, c) = concatMap (u32 . castFloatToWord32) [a, b, c]
      var1 t = let b = BS.unpack (BS.take 254 (TE.encodeUtf8 t)) ++ [0] in fromIntegral (length b) : b
      nul = replicate 16 0 :: [Word8]
      copyable = itOwnerM it .&. 0x8000 /= 0       -- PERM_COPY: a no-copy item leaves inventory
      body = concat
        [ [0xFF, 0xFF, 0x01, 0x25]                                   -- Low 293 RezObject
        , ub (ucAgentId cfg), ub (ucSessionId cfg), nul              -- AgentData (GroupID null)
        , nul, [1], v3 start, v3 end, nul                            -- FromTaskID, BypassRaycast, rays
        , [0], [0], [if copyable then 0 else 1]                      -- EndIsIntersection, Selected, Remove
        , u32 (itFlags it), u32 (itGroupM it), u32 (itEvery it), u32 (itNext it)
        , ub (itItem it), ub (itFolder it), ub (itCreator it), ub (itOwner it), ub (itGroup it)
        , u32 (itBase it), u32 (itOwnerM it), u32 (itGroupM it), u32 (itEvery it), u32 (itNext it)
        , [0], nul                                                   -- GroupOwned, TransactionID
        , [fromIntegral (itType it)], [fromIntegral (itInvType it)]
        , u32 (itFlags it), [itSaleType it], i32 (itSalePrice it)
        , var1 (itName it), var1 (itDesc it), i32 (itCreated it), u32 0 ]   -- CRC 0
      raw = BS.pack ([0x40] ++ u32be sq ++ [0] ++ body)               -- LL_RELIABLE_FLAG
  sock <- readIORef (ucSocketRef cfg)
  _ <- udpSendSafe "liveRez" sock (setZeroCodingFlag (zeroCodeEncode raw))
  pure ()
#endif
