-- | scripttp-selftest (lane-VIDEO, 2026-12-13): the landing proof for llMapDestination (ScriptTeleportRequest,
-- Low 195). Pre-stated in LocalDir\lane-VIDEO.scripttp-paper-1213.md (Envy's revised bar, 12-13: the prompt
-- only, no World Map change).
--
-- INJECTION, not a model: each offer is a whole UDP packet (header + message number + body, built from the public
-- message template's field order) fed to the real 'handlePacket' on a real UdpConfig. Its ScriptTeleport callback is
-- the production 'wireScriptTeleport' on a real GUIState. Clicks go through the production 'processUIEvents' and
-- 'handleUIEvents', the two calls one frame makes. The ViewerActions stub RECORDS every teleport (region, local,
-- home, landmark, offer) and every map-name search; every other action is left undefined, so a click path that asked
-- for anything else would kill this test. That is how "nothing else happened" is checked.
--
-- POS
--   P1 a known region: the prompt holds exactly the offer (object, region, position, look-at, flags), its text says
--      "Test Region (100, 200, 3000)", it offers [Teleport] and [Ignore], the console line names the place, and
--      receiving moved nothing (0 teleports, 0 map searches).
--   P2 an unknown region: the same prompt, 0 teleports, 0 searches until a click.
--   P3 100 frames with no click: still 0 teleports, the prompt still up.
--   P4 [Ignore] and the window X (2113): the prompt is gone, 0 teleports.
--   P5 [Teleport]: known region = exactly one region teleport (grid (1000, 1001), the offered position), the prompt
--      is gone. Unknown region = no teleport yet: one map-name search and the pending teleport hold the offer.
--   P6 300 random usable offers (multi-byte names, any in-range position, 0-3 flags) arrive exactly as sent.
-- NEG (no throw out of handlePacket, no prompt, 0 teleports)
--   N1 every prefix shorter than the Data block. (A body cut inside the Options block keeps the offer with no flags:
--      the flags are only logged. Checked too.)
--   N2 a Variable 1 length past the end. N3 NaN / +Inf / -Inf in each position component.
--   N4 x = -1, x = 256.5, y = 300, z = -5, z = 5000. N5 region "" and "   ".
--   EDGE (POS): (0, 0, 0) and (256, 256, 4096) are usable.
-- NEGCTL (a): a receive path that also teleports at once must FAIL the 0-teleports-on-receive check.
module Main (main) where

import qualified OpenGirl.Env
import Control.Exception (SomeException, bracket, try)
import Control.Monad (forM, forM_, replicateM_, when)
import Data.Bits (shiftL, shiftR, (.|.))
import qualified Data.ByteString as BS
import Data.IORef
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32, Word64)
import GHC.Float (castFloatToWord32)
import qualified Network.Socket as Socket
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive,
                         withCurrentDirectory)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (BufferMode (LineBuffering), hFlush, hSetBuffering, stdout)
import Test.QuickCheck (Gen, arbitrary, choose, elements, generate, listOf, resize, vectorOf)

import LLCommon.UUID (nullUUID)
import Viewer.Terrain (newTerrainState)
import Viewer.UdpCircuit (UdpConfig (..), handlePacket, newUdpConfig)
import qualified Viewer.GUI.EventHandlers as EH
import Viewer.GUI.MessageWiring (wireScriptTeleport)
import Viewer.GUI.Panels (processUIEvents)
import qualified Viewer.GUI.PanelSpec as PanelSpec
import Viewer.GUI.PanelState (GUIState (..), WorldMapState (..), guiAddMapRegions, guiClearScriptTp,
                              mapWishPlace, newGUIStateWith)
import qualified Viewer.GUI.WidgetIds as W
import qualified Viewer.ScriptPrompts as SP
import Viewer.UITypes (UICmd (..), UIEvent (..))

-- ---------------------------------------------------------------------------------------------------------------
-- The packet (public message template order: ObjectName V1, SimName V1, SimPosition, LookAt; Options = a count
-- byte, then that many U32 Flags)

data Offer = Offer
  { oObj   :: T.Text
  , oSim   :: T.Text
  , oPos   :: (Float, Float, Float)
  , oLook  :: (Float, Float, Float)
  , oFlags :: [Word32]
  } deriving Show

-- | Packet header: flags 0 (not reliable, not zero-coded), sequence number big endian, no extra header.
hdr :: Word32 -> BS.ByteString
hdr sq = BS.pack [0, b 24, b 16, b 8, b 0, 0] where b s = fromIntegral (sq `shiftR` s)

-- | Low 195.
lowNum :: BS.ByteString
lowNum = BS.pack [0xFF, 0xFF, 0x00, 0xC3]

-- | Variable 1: one length byte (the closing NUL counted), the UTF-8 bytes, the NUL.
var1 :: T.Text -> BS.ByteString
var1 t = let b = BS.snoc (TE.encodeUtf8 t) 0 in BS.cons (fromIntegral (BS.length b)) b

le32 :: Word32 -> BS.ByteString
le32 w = BS.pack [fromIntegral (w `shiftR` k) | k <- [0, 8, 16, 24]]

v3 :: (Float, Float, Float) -> BS.ByteString
v3 (a, b, c) = BS.concat (map (le32 . castFloatToWord32) [a, b, c])

dataBlock :: Offer -> BS.ByteString
dataBlock o = BS.concat [var1 (oObj o), var1 (oSim o), v3 (oPos o), v3 (oLook o)]

optionsBlock :: Offer -> BS.ByteString
optionsBlock o = BS.cons (fromIntegral (length (oFlags o))) (BS.concat (map le32 (oFlags o)))

-- | The message (number + body) as a sim sends it.
fullMsg :: Offer -> BS.ByteString
fullMsg o = BS.concat [lowNum, dataBlock o, optionsBlock o]

-- | What the viewer should hold for an offer.
expectMsg :: Offer -> SP.ScriptTeleportMsg
expectMsg o = SP.ScriptTeleportMsg
  { SP.stObjectName = oObj o, SP.stSimName = oSim o
  , SP.stPosX = px, SP.stPosY = py, SP.stPosZ = pz
  , SP.stLookX = lx, SP.stLookY = ly, SP.stLookZ = lz
  , SP.stFlags = oFlags o }
  where (px, py, pz) = oPos o
        (lx, ly, lz) = oLook o

peak :: Offer
peak = Offer (T.pack "PEAK board") (T.pack "Test Region") (100.5, 200.25, 3000) (1, 0, 0) [0]

-- | The region handle of grid (1000, 1001), written out: (x metres << 32) | y metres.
peakHandle :: Word64
peakHandle = ((1000 * 256) `shiftL` 32) .|. (1001 * 256)

-- ---------------------------------------------------------------------------------------------------------------
-- The rig: a real GUIState + the production wiring on the shared UdpConfig, and the recording stub

data Rig = Rig
  { rCfg      :: UdpConfig
  , rGs       :: GUIState
  , rVa       :: EH.ViewerActions
  , rMoves    :: IORef [String]   -- ^ every teleport the stub was asked for
  , rSearches :: IORef [String]   -- ^ every map-name search
  , rLog      :: IORef [String]   -- ^ the wiring's console lines
  , rSeq      :: IORef Word32
  }

newRig :: UdpConfig -> IORef Word32 -> IO Rig
newRig cfg sq = do
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  moves <- newIORef []
  searches <- newIORef []
  logs <- newIORef []
  let note s = modifyIORef' moves (++ [s])
      va = EH.ViewerActions
        { EH.vaTeleportToRegion = \h x y z -> note ("region " ++ show h ++ " " ++ show (x, y, z))
        , EH.vaTeleportLocal = \x y z -> note ("local " ++ show (x, y, z))
        , EH.vaTeleportHome = note "home"
        , EH.vaTeleportLandmark = \_ -> note "landmark"
        , EH.vaOfferTeleport = \_ _ -> note "offer"
        , EH.vaSearchMapName = \s -> modifyIORef' searches (++ [s])
        }
  writeIORef (ucOnScriptTeleport cfg) (wireScriptTeleport gs (\l -> modifyIORef' logs (++ [l])))
  pure (Rig cfg gs va moves searches logs sq)

-- | One packet through the real receive handler; Left = it threw.
inject :: Rig -> BS.ByteString -> IO (Either String ())
inject r msg = do
  s <- atomicModifyIORef' (rSeq r) (\n -> (n + 1, n))
  res <- try (handlePacket (rCfg r) (BS.append (hdr s) msg)) :: IO (Either SomeException ())
  pure (either (Left . take 160 . show) Right res)

-- | One frame's event handling, the way the viewer does it.
frame :: Rig -> [UIEvent] -> IO ()
frame r evs = do
  processUIEvents (rGs r) evs
  EH.handleUIEvents (rGs r) (rVa r) "Synthetic" "Tester" evs

prompt :: Rig -> IO (Maybe SP.ScriptTeleportMsg)
prompt r = readIORef (gsScriptTpPrompt (rGs r))

movedNothing :: Rig -> IO Bool
movedNothing r = do
  m <- readIORef (rMoves r)
  s <- readIORef (rSearches r)
  pure (null m && null s)

clickTeleport, clickIgnore, clickX :: UIEvent
clickTeleport = ButtonClicked (fromIntegral W.scriptTpTeleport)
clickIgnore = ButtonClicked (fromIntegral W.scriptTpIgnore)
clickX = ButtonClicked 2113

-- ---------------------------------------------------------------------------------------------------------------
-- Verdicts

data Tally = Tally (IORef Int) (IORef Int)

check :: Tally -> String -> Bool -> IO ()
check (Tally p f) name ok = do
  modifyIORef' (if ok then p else f) (+ 1)
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  hFlush stdout

-- ---------------------------------------------------------------------------------------------------------------
-- POS

posKnown :: Tally -> UdpConfig -> IORef Word32 -> IO ()
posKnown t cfg sq = do
  r <- newRig cfg sq
  guiAddMapRegions (rGs r) [(1000, 1001, "Test Region", 13, 0, 0)]
  e <- inject r (fullMsg peak)
  check t "P1 inject: handlePacket returned" (e == Right ())
  mp <- prompt r
  check t ("P1 prompt holds exactly the offer: " ++ show mp) (mp == Just (expectMsg peak))
  let body = maybe [] SP.scriptTpBody mp
  check t "P1 prompt text says \"Test Region (100, 200, 3000)\""
    (UIText (T.pack "Test Region (100, 200, 3000)") `elem` body)
  check t "P1 prompt offers [Teleport] and [Ignore]"
    (Button (fromIntegral W.scriptTpTeleport) (T.pack "Teleport") `elem` body
     && Button (fromIntegral W.scriptTpIgnore) (T.pack "Ignore") `elem` body)
  logs <- readIORef (rLog r)
  check t ("P1 console line names the place: " ++ show logs)
    (any (T.isInfixOf (T.pack "suggests a teleport to Test Region (100, 200, 3000)") . T.pack) logs)
  ok0 <- movedNothing r
  check t "P1 receiving moved nothing (0 teleports, 0 map searches)" ok0
  replicateM_ 100 (frame r [])
  ok1 <- movedNothing r
  mp1 <- prompt r
  check t "P3 100 frames with no click: 0 teleports, the prompt still up" (ok1 && mp1 == Just (expectMsg peak))
  frame r [clickTeleport]
  moves <- readIORef (rMoves r)
  srch <- readIORef (rSearches r)
  let want = "region " ++ show peakHandle ++ " " ++ show ((100.5, 200.25, 3000) :: (Float, Float, Float))
  check t ("P5 [Teleport] on a known region = exactly one region teleport " ++ show moves)
    (moves == [want] && null srch)
  mp2 <- prompt r
  check t "P5 [Teleport] clears the prompt" (mp2 == Nothing)

posUnknown :: Tally -> UdpConfig -> IORef Word32 -> IO ()
posUnknown t cfg sq = do
  r <- newRig cfg sq
  e <- inject r (fullMsg peak)
  mp <- prompt r
  ok0 <- movedNothing r
  check t "P2 unknown region: the same prompt, 0 teleports, 0 searches"
    (e == Right () && mp == Just (expectMsg peak) && ok0)
  replicateM_ 100 (frame r [])
  ok1 <- movedNothing r
  check t "P3 (unknown region) 100 frames with no click: 0 teleports, 0 searches" ok1
  frame r [clickTeleport]
  moves <- readIORef (rMoves r)
  srch <- readIORef (rSearches r)
  pend <- readIORef (wmsPendingTeleport (gsWorldMap (rGs r)))
  check t ("P5 [Teleport] on an unknown region: no teleport yet, one map search, pending = the offer "
           ++ show (moves, srch, pend))
    (null moves && srch == ["Test Region"] && fmap mapWishPlace pend == Just (T.pack "Test Region", 100.5, 200.25, 3000))

posDismiss :: Tally -> UdpConfig -> IORef Word32 -> IO ()
posDismiss t cfg sq = do
  r <- newRig cfg sq
  guiAddMapRegions (rGs r) [(1000, 1001, "Test Region", 13, 0, 0)]
  _ <- inject r (fullMsg peak)
  frame r [clickIgnore]
  mp <- prompt r
  ok <- movedNothing r
  check t "P4 [Ignore]: the prompt is gone, 0 teleports" (mp == Nothing && ok)
  _ <- inject r (fullMsg peak)
  mpA <- prompt r
  frame r [clickX]
  mpB <- prompt r
  okB <- movedNothing r
  check t "P4 window X (2113): the prompt is gone, 0 teleports" (mpA /= Nothing && mpB == Nothing && okB)

-- | Names of up to 60 characters, some multi-byte (2-, 3- and 4-byte UTF-8), never a NUL.
genName :: Gen T.Text
genName = T.pack <$> resize 60 (listOf (elements (['a' .. 'z'] ++ ['A' .. 'Z'] ++ " -'"
                                                  ++ map toEnum [0xE9, 0x6F22, 0x1F600])))

genUsable :: Gen Offer
genUsable = do
  obj <- genName
  sim <- T.append (T.pack "R") <$> genName
  pos <- (,,) <$> choose (0, 256) <*> choose (0, 256) <*> choose (0, 4096)
  look <- (,,) <$> choose (-1.0e6, 1.0e6) <*> choose (-1.0e6, 1.0e6) <*> choose (-1.0e6, 1.0e6)
  n <- choose (0, 3)
  flags <- vectorOf n arbitrary
  pure (Offer obj sim pos look flags)

posRandom :: Tally -> UdpConfig -> IORef Word32 -> IO ()
posRandom t cfg sq = do
  r <- newRig cfg sq
  offers <- generate (vectorOf 300 genUsable)
  bad <- fmap concat $ forM offers $ \o -> do
    guiClearScriptTp (rGs r)
    e <- inject r (fullMsg o)
    mp <- prompt r
    pure [o | e /= Right () || mp /= Just (expectMsg o)]
  ok <- movedNothing r
  check t ("P6 300 random usable offers arrive exactly as sent (first miss: " ++ show (take 1 bad) ++ ")")
    (null bad && ok)

-- ---------------------------------------------------------------------------------------------------------------
-- NEG

-- | The offer must be logged-and-ignored: the handler returns, no prompt.
ignored :: Rig -> BS.ByteString -> IO Bool
ignored r msg = do
  guiClearScriptTp (rGs r)
  e <- inject r msg
  mp <- prompt r
  pure (e == Right () && mp == Nothing)

shown :: Rig -> Offer -> IO Bool
shown r o = do
  guiClearScriptTp (rGs r)
  e <- inject r (fullMsg o)
  mp <- prompt r
  pure (e == Right () && mp == Just (expectMsg o))

negs :: Tally -> UdpConfig -> IORef Word32 -> IO ()
negs t cfg sq = do
  r <- newRig cfg sq
  let dat = dataBlock peak
      opts = optionsBlock peak
      nd = BS.length dat
  n1 <- forM [0 .. nd - 1] $ \k -> ignored r (BS.append lowNum (BS.take k dat))
  check t ("N1 every prefix shorter than the Data block (0.." ++ show (nd - 1) ++ " bytes): no throw, no prompt")
    (and n1)
  n1b <- forM [0 .. BS.length opts - 1] $ \k -> do
    guiClearScriptTp (rGs r)
    e <- inject r (BS.concat [lowNum, dat, BS.take k opts])
    mp <- prompt r
    pure (e == Right () && mp == Just ((expectMsg peak) { SP.stFlags = [] }))
  check t "N1b a body cut inside the Options block keeps the offer, flags []" (and n1b)
  n2 <- ignored r (BS.concat [lowNum, BS.pack [200], BS.replicate 10 0x41])
  check t "N2 a Variable 1 length past the end (200 announced, 10 present): no throw, no prompt" n2
  let (px, py, pz) = oPos peak
      setPos o p = o { oPos = p }
      bads = [0 / 0, 1 / 0, -1 / 0] :: [Float]
  n3 <- forM [(c, v) | c <- [0 :: Int, 1, 2], v <- bads] $ \(c, v) ->
    ignored r (fullMsg (setPos peak (case c of { 0 -> (v, py, pz); 1 -> (px, v, pz); _ -> (px, py, v) })))
  check t "N3 NaN / +Inf / -Inf in each position component: no prompt" (and n3)
  n4 <- forM [(-1, py, pz), (256.5, py, pz), (px, 300, pz), (px, py, -5), (px, py, 5000)] $ \p ->
    ignored r (fullMsg (setPos peak p))
  check t "N4 x = -1, x = 256.5, y = 300, z = -5, z = 5000: no prompt" (and n4)
  n5 <- forM [T.empty, T.pack "   "] $ \s -> ignored r (fullMsg peak { oSim = s })
  check t "N5 region \"\" and \"   \": no prompt" (and n5)
  edge <- forM [(0, 0, 0), (256, 256, 4096)] $ \p -> shown r (setPos peak p)
  check t "EDGE (0, 0, 0) and (256, 256, 4096) are usable: the prompt shows" (and edge)
  ok <- movedNothing r
  check t "NEG none of the above moved anything (0 teleports, 0 map searches)" ok

-- | NEGCTL (a): a receive path that teleports at once must FAIL the 0-teleports-on-receive check.
negctlTeleportOnReceive :: Tally -> UdpConfig -> IORef Word32 -> IO ()
negctlTeleportOnReceive t cfg sq = do
  r <- newRig cfg sq
  writeIORef (ucOnScriptTeleport cfg) $ \m -> do
    wireScriptTeleport (rGs r) (\_ -> pure ()) m
    EH.vaTeleportToRegion (rVa r) 0 (SP.stPosX m) (SP.stPosY m) (SP.stPosZ m)
  _ <- inject r (fullMsg peak)
  ok <- movedNothing r
  check t "NEGCTL a: a receive path that teleports at once FAILS the 0-teleports check" (not ok)

-- ---------------------------------------------------------------------------------------------------------------

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  hSetBuffering stdout LineBuffering
  tmp <- getTemporaryDirectory
  let scratch = tmp </> "scripttp-selftest-scratch"
  createDirectoryIfMissing True scratch
  passRef <- newIORef (0 :: Int)
  failRef <- newIORef (0 :: Int)
  let t = Tally passRef failRef
  withCurrentDirectory scratch $ do
    terrain <- newTerrainState
    sq <- newIORef (100 :: Word32)
    bracket (Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol) Socket.close $ \receiver ->
      bracket (Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol) Socket.close $ \sock -> do
        Socket.bind receiver (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
        receiverAddress <- Socket.getSocketName receiver
        Socket.connect sock receiverAddress
        cfg <- newUdpConfig sock nullUUID nullUUID 0 terrain
        forM_ [posKnown, posUnknown, posDismiss, posRandom, negs, negctlTeleportOnReceive] $ \c -> c t cfg sq
  removeDirectoryRecursive scratch
  p <- readIORef passRef
  f <- readIORef failRef
  putStrLn ("SCRIPTTP-SELFTEST: " ++ show p ++ " PASS, " ++ show f ++ " FAIL")
  hFlush stdout
  when (f /= 0) exitFailure
