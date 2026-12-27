-- | offline-messages-selftest (lane-NET 2026-12-22, IMC-0): messages written while the account was offline, as real packet
-- bytes through the production reader ('handlePacket'), the block list's exchange over a local socket, and the
-- production GUI wiring. Nobody logs in; no engine, no GPU; about 5 s.
--
-- --neg-live-path   the same messages without the Offline mark, so they take the path every message took before this
--                   change: blocked people get through, times are wrong, old teleport offers can be clicked (exit 1 with
--                   FAIL lines is the expected outcome)
module Main (main) where

import Control.Concurrent (forkIO, newChan, newEmptyMVar, putMVar, readChan, readMVar, threadDelay, writeChan)
import Control.Exception (SomeException, bracket, try)
import Control.Monad (forever, unless, void, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Bits (shiftR)
import Data.Char (intToDigit)
import Data.Foldable (toList)
import Data.IORef
import Data.List (isInfixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromJust)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Time.Clock (getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Word (Word8, Word32)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, getTemporaryDirectory, listDirectory, removeDirectoryRecursive, withCurrentDirectory)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.Timeout (timeout)

import LLCommon.UUID (LLUUID, generateUUID, nullUUID, uuidBytes, uuidFromString, uuidToString)
import qualified Viewer.AccountBlockList as ABL
import Viewer.CrashBundle (scrubLogLines)
import Viewer.GUI.MessageWiring (wireGroupNoticesList, wireInstantMessage, wireStoredMessage)
import qualified Viewer.GUI.EventHandlers as EH
import qualified Viewer.GUI.PanelSpec as PanelSpec
import Viewer.GUI.Panels (renderMuteList)
import Viewer.GUI.PanelState
import Viewer.GUI.StatusBar (statusSLT)
import qualified Viewer.OfflineMessages as OM
import qualified Viewer.SmallFileWriter as SFW
import Viewer.Terrain (newTerrainState)
import Viewer.UITypes (UICmd (Button))
import Viewer.UdpCircuit (UdpConfig (..), blockListTick, handlePacket, newUdpConfig, startBlockList, storedRawAtLogout)

me, ann, bob :: LLUUID
me  = u "11111111-2222-3333-4444-555555555555"
ann = u "aaaaaaaa-0000-0000-0000-000000000001"
bob = u "bbbbbbbb-0000-0000-0000-000000000002"

u :: String -> LLUUID
u = fromJust . uuidFromString

le :: Int -> Int -> BS.ByteString
le n v = BS.pack [fromIntegral (v `shiftR` (8 * k)) | k <- [0 .. n - 1]]

be :: Int -> Int -> BS.ByteString
be n = BS.reverse . le n

low, high :: Int -> [BS.ByteString] -> BS.ByteString
low num parts  = BS.concat ([BS.singleton 0, be 4 1, BS.singleton 0, BS.pack [0xFF, 0xFF], be 2 num] ++ parts)
high num parts = BS.concat ([BS.singleton 0, be 4 1, BS.singleton 0, le 1 num] ++ parts)

-- | ImprovedInstantMessage: offline mark, unix time, sender, dialog, id, text.
im :: Int -> Int -> LLUUID -> String -> Int -> LLUUID -> String -> BS.ByteString
im offline time from name dialog mid text = low 254
  [ uuidBytes from, uuidBytes me, BS.singleton 0, uuidBytes me, le 4 1, BS.replicate 16 0, BS.replicate 12 0
  , le 1 offline, le 1 dialog, uuidBytes mid, le 4 time
  , le 1 (length name + 1), BS8.pack name, BS.singleton 0, le 2 (length text + 1), BS8.pack text, BS.singleton 0, le 2 0 ]

-- | The same packet as a reliable one (0x40; 0x60 = sent again) with this sequence number.
reliable :: Word8 -> Int -> BS.ByteString -> BS.ByteString
reliable flags sq pkt = BS.concat [BS.singleton flags, be 4 sq, BS.drop 5 pkt]

main :: IO ()
main = do
  neg <- elem "--neg-live-path" <$> getArgs
  failed <- newIORef (0 :: Int)
  passed <- newIORef (0 :: Int)
  let check what ok = do
        modifyIORef' (if ok then passed else failed) (+ 1)
        putStrLn ((if ok then "ok   " else "FAIL ") ++ what)
  tmp <- getTemporaryDirectory
  nonce <- generateUUID
  let dir = tmp </> ("offline-messages-" ++ uuidToString nonce)
  bracket (createDirectoryIfMissing True dir) (\_ -> removeDirectoryRecursive dir) $ \_ ->
    withCurrentDirectory dir (run neg check)
  p <- readIORef passed
  f <- readIORef failed
  putStrLn ("[OFFLINE-MESSAGES-SELFTEST] " ++ (if f == 0 then "PASS" else "FAIL") ++ " passed=" ++ show p ++ " failed=" ++ show f)
  unless (f == 0) exitFailure

run :: Bool -> (String -> Bool -> IO ()) -> IO ()
run neg check = do
  terrain <- newTerrainState
  let udp = Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol
      mark = if neg then 0 else 1
      t0 = 1766300000                       -- a day in the past: 2025-12-21 06:53 UTC, still the evening before in SL
      when_ = "2025-12-20 22:53"
      stored = im mark
  bracket udp Socket.close $ \grid -> bracket udp Socket.close $ \sock -> do
    Socket.bind grid (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
    Socket.getSocketName grid >>= Socket.connect sock
    cfg <- newUdpConfig sock me me 0 terrain
    gs <- newGUIStateWith PanelSpec.defaultPanelState
    writeIORef (gsChatLogEnabled gs) False
    -- As CallbackWiring does it.
    writeIORef (ucOnIM cfg) $ \from name message dialog sid ->
      wireInstantMessage gs (const (pure ())) (const (pure ())) (uuidBytes from) (uuidBytes sid) (uuidToString from) name message dialog
    writeIORef (ucOnStoredIM cfg) $ wireStoredMessage gs (const (pure ())) (const (pure ()))
    writeIORef (ucOnBlockList cfg) $ \es ->
      guiAddAccountBlocks gs [ (uuidToString w, T.unpack (ABL.beName e)) | e <- es, Just w <- [ABL.beId e] ]
    -- One reader for the grid's socket. A 'timeout' around recv itself leaves the Windows call running after it gave up,
    -- and that call then takes the next packet (seen 12-22: the request for the list's file was gone).
    sentRef <- newChan
    _ <- forkIO (void (try (forever (SocketBS.recv grid 4096 >>= writeChan sentRef)) :: IO (Either SomeException ())))
    let -- What the grid receives next that starts with these bytes; Nothing after half a second of silence.
        next prefix = timeout 500000 (readChan sentRef) >>= \r -> case r of
          Nothing -> pure Nothing
          Just b | BS.pack prefix `BS.isPrefixOf` BS.drop 6 b -> pure (Just (BS.drop (6 + length prefix) b))
                 | otherwise -> next prefix
        lines_ who = maybe [] (\s -> [(T.unpack (imTime m), T.unpack (imText m)) | m <- toList (isMessages s)])
                       . Map.lookup (uuidBytes who) <$> readIORef (gsIMSessions gs)
        ping = handlePacket cfg (high 1 [le 1 7, le 4 0])
        retrieve = [0xFF, 0xFF, 0x00, 0xFF]
        annHello = stored t0 ann "Ann Resident" 0 ann "hello from yesterday"

    startBlockList cfg
    asked <- next [0xFF, 0xFF, 0x01, 0x06]
    check "01 the login asks for the account's block list" (asked /= Nothing)
    handlePacket cfg annHello
    ping
    early <- lines_ ann
    check "02 a stored message that comes before the block list is not shown yet" (null early)
    blockListTick cfg
    r0 <- next retrieve
    check "03 without the block list the grid is not asked for the messages" (r0 == Nothing)

    handlePacket cfg (low 318 [uuidBytes me, le 1 5, BS8.pack "mute", BS.singleton 0])
    want <- next [0xFF, 0xFF, 0x00, 0x9C]
    let file = BS8.pack ("1 " ++ uuidToString bob ++ " Bob Resident|0\n")
        body = le 4 (BS.length file) <> file
    handlePacket cfg (high 18 [maybe BS.empty (BS.take 8) want, le 4 0x80000000, le 2 (BS.length body), body])
    confirmed <- next [19]
    check ("04 the list's file is fetched and confirmed; got " ++ show (fmap BS.length want, fmap BS.length confirmed))
      (want /= Nothing && confirmed /= Nothing)
    blockListTick cfg
    muted <- readIORef (gsMuted gs)
    r1 <- next retrieve
    check "05 the list counts, then the grid is asked for the messages" (Set.member (uuidToString bob) muted && r1 /= Nothing)
    blockListTick cfg
    r2 <- next retrieve
    check "06 asked once" (r2 == Nothing)

    ping
    held <- lines_ ann
    check ("07 the held message shows, with the time it was written; got " ++ show held) (held == [(when_, "hello from yesterday")])
    handlePacket cfg annHello
    again <- lines_ ann
    check "08 the same message twice shows once" (length again == 1)
    handlePacket cfg (stored (t0 + 60) ann "Ann Resident" 0 ann "hello from yesterday")
    later <- lines_ ann
    check "09 the same words written a minute later show again" (length later == 2)

    handlePacket cfg (stored t0 bob "Bob Resident" 0 bob "you cannot block me")
    handlePacket cfg (stored t0 bob "Bob Resident" 38 bob "be my friend")
    handlePacket cfg (stored t0 bob "Bob Resident" 4 bob "a gift")
    handlePacket cfg (stored t0 bob "Bob Resident" 22 bob "come here")
    fromBob <- lines_ bob
    pend0 <- readIORef (gsPendingNotifs gs)
    toasts0 <- readIORef (gsToasts gs)
    chat0 <- map (T.unpack . cmMessage) . toList <$> readIORef (gsChatMessages gs)
    check "10 a blocked person: no text, friend request, item or teleport offer gets through"
      (null fromBob && null pend0 && null toasts0 && not (any ("Bob" `isInfixOf`) chat0))

    handlePacket cfg (stored t0 ann "Ann Resident" 22 ann "come to my party")
    pend1 <- readIORef (gsPendingNotifs gs)
    chat1 <- map (T.unpack . cmMessage) . toList <$> readIORef (gsChatMessages gs)
    check "11 an old teleport offer is one plain line with its time, nothing to click"
      (null pend1 && length [ () | l <- chat1, when_ `isInfixOf` l, "come to my party" `isInfixOf` l ] == 1)
    toasts1 <- readIORef (gsToasts gs)
    check "12 no toast for each message" (null toasts1)
    guiAwayTick gs
    toasts2 <- readIORef (gsToasts gs)
    threadDelay 3200000
    guiAwayTick gs
    guiAwayTick gs
    toasts3 <- readIORef (gsToasts gs)
    check ("13 one toast for all, once they have stopped coming; got " ++ show [T.unpack (tnMessage t) | t <- toasts3])
      (null toasts2 && [T.unpack (tnMessage t) | t <- toasts3] == ["3 messages"])

    handlePacket cfg (stored t0 ann "Ann Resident" 38 ann "be my friend")
    pend2 <- readIORef (gsPendingNotifs gs)
    check "14 an old friend request can still be answered" (length pend2 == 1)
    handlePacket cfg (im 1 0 ann "Ann Resident" 0 ann "live, but her viewer thought we were away")
    live <- lines_ ann
    check "15 a live message marked Offline, without a time, shows as a live one" (map (length . fst) (drop 2 live) == [5])

    -- [RE-LIVE] "/re" answers who wrote last since the login. The messages from days ago come in after the first live ones
    -- and took their place: the answer for one person went to another. GUI states of their own: nothing below counts these.
    let quiet = const (pure ())
        room = do
          g <- newGUIStateWith PanelSpec.defaultPanelState
          writeIORef (gsChatLogEnabled g) False
          pure g
        writesNow g who name text = wireInstantMessage g quiet quiet (uuidBytes who) (uuidBytes who) (uuidToString who) name text 0
        wroteAway g who name text = void (wireStoredMessage g quiet quiet (OM.StoredIM who name text 0 who (fromIntegral t0) "raw"))
        -- One typed line: what went out and to whom, the lines Chat got, and whether the words go back into their box.
        typeIn g typed = do
          out <- newIORef []
          before <- length <$> readIORef (gsChatMessages g)
          EH.handleChatInput g EH.ViewerActions { EH.vaSendIM = \who _ _ text _ -> modifyIORef' out (++ [(who, text)]) } "Tester" typed
          went <- readIORef out
          answers <- map (T.unpack . cmMessage) . drop before . toList <$> readIORef (gsChatMessages g)
          back <- readIORef (gsChatLineRefused g)
          pure (went, answers, back)
    both1 <- room
    writesNow both1 ann "Ann Resident" "are you there?"
    wroteAway both1 bob "Bob Resident" "see you on Sunday"
    re1 <- typeIn both1 "/re yes, come over"
    check ("41 '/re' answers who wrote last since the login, not a message from days ago that came in after it; got " ++ show re1)
      (re1 == ([(ann, "yes, come over")], [], False))
    writesNow both1 bob "Bob Resident" "here I am"
    re2 <- typeIn both1 "/re hello Bob"
    check ("42 the same person writes now: '/re' goes to them; got " ++ show re2) (re2 == ([(bob, "hello Bob")], [], False))
    away1 <- room
    wroteAway away1 bob "Bob Resident" "see you on Sunday"
    re3 <- mapM (typeIn away1) ["/re yes, come over", "/re"]
    check ("43 '/re' when nobody has written since the login: nothing goes out, one line in Chat says so, the words stay in the box; got "
           ++ show re3) ([ (null went, length answers, back) | (went, answers, back) <- re3 ] == [(True, 1, True), (True, 1, True)])

    toastsA <- length <$> readIORef (gsToasts gs)
    handlePacket cfg (stored t0 ann "Ann Resident" 39 ann "Friendship accepted")
    friends <- readIORef (gsFriends gs)
    chat2 <- map (T.unpack . cmMessage) . toList <$> readIORef (gsChatMessages gs)
    check "24 an old 'friendship accepted' is one plain line; it does not put the friend online"
      (Map.notMember (uuidToString ann) friends
        && length [ () | l <- chat2, when_ `isInfixOf` l, "accepted your friend request" `isInfixOf` l ] == 1)
    handlePacket cfg (stored t0 ann "Ann Resident" 32 (u "99999999-0000-0000-0000-000000000008") "Party|on Friday")
    notices <- map (\n -> (T.unpack (gnTime n), T.unpack (gnSubject n), T.unpack (gnBody n))) . toList <$> readIORef (gsGroupNotices gs)
    toastsB <- length <$> readIORef (gsToasts gs)
    check ("25 an old group notice has the time it was written and no toast of its own; got " ++ show (notices, toastsA, toastsB))
      (notices == [(when_, "Party", "on Friday")] && toastsA == toastsB)
    writeIORef (gsGroupNotices gs) mempty

    bobName <- Map.lookup (uuidToString bob) <$> readIORef (gsNameCache gs)
    check ("26 a name from the account's block list is kept in the short form; got " ++ show bobName) (bobName == Just "Bob")
    let labels = (\cmds -> [ (i, l) | Button i l <- cmds ]) <$> renderMuteList gs
    rows1 <- labels
    guiMuteAvatar gs "00000000-0000-0000-0000-000000000001"     -- sorts above Bob
    rows2 <- labels
    check ("27 a person's Unmute button keeps its label when the list re-sorts; got " ++ show (rows1, rows2))
      (length rows1 == 1 && length rows2 == 2 && all (`elem` rows2) rows1 && length (Set.fromList (map snd rows2)) == 2)

    -- [SL-TIME] One clock on every line, the top bar's; the log files keep UTC.
    let slt = T.dropEnd 4 . statusSLT       -- without " SLT"
        eve = u "eeeeeeee-0000-0000-0000-000000000005"
        grp = u "99999999-0000-0000-0000-000000000009"
    writeIORef (gsChatLogEnabled gs) True
    before <- getCurrentTime
    guiAddChat gs "Eve Resident" "clock line" 1
    guiAddIMMessage gs (uuidBytes eve) (T.pack "Eve Resident") (T.pack "clock line") False
    guiAddGroupIMMessage gs (uuidBytes grp) (T.pack "Eve Resident") (T.pack "clock line") False
    _ <- guiAddToast gs (T.pack "clock toast") (T.pack "clock line") [] BS.empty 1
    guiAddTeleportHistory gs (T.pack "Clock Region") 1 2 3
    guiAddGroupNotice gs (uuidBytes grp) (T.pack "Clock Group") (T.pack "Eve Resident") (T.pack "clock line") T.empty
    after <- getCurrentTime
    chatT <- map cmTime . filter ((== T.pack "clock line") . cmMessage) . toList <$> readIORef (gsChatMessages gs)
    imT <- map (T.pack . fst) <$> lines_ eve
    grpT <- map (T.pack . fst) <$> lines_ grp
    sessionsNow <- readIORef (gsIMSessions gs)
    check ("16 live chat, IM and group lines show the top bar's Second Life time; got " ++ show (chatT, imT, grpT))
      (map length [chatT, imT, grpT] == [1, 1, 1] && all (`elem` [slt before, slt after]) (chatT ++ imT ++ grpT))
    toastT <- map (\(t, _, _) -> t) . filter (\(_, title, _) -> title == T.pack "clock toast") . toList <$> readIORef (gsNotifyHistory gs)
    tpT <- map teTime . toList <$> readIORef (gsTeleportHistory gs)
    noticeT <- map gnTime . toList <$> readIORef (gsGroupNotices gs)
    check ("21 notifications, teleport history and group notices show it too; got " ++ show (toastT, tpT, noticeT))
      (map length [toastT, tpT, noticeT] == [1, 1, 1] && all (`elem` [slt before, slt after]) (toastT ++ tpT ++ noticeT))
    listed <- wireGroupNoticesList gs grp
      [ (ann, fromIntegral t0, "Ann Resident", "dated", False, 0), (bob, 0, "Bob Resident", "no date", False, 0)
      , (nullUUID, 0, "", "", False, 0) ]
    listT <- map (\n -> (T.unpack (gnSubject n), T.unpack (gnTime n))) . drop 1 . toList <$> readIORef (gsGroupNotices gs)
    check ("23 a group's notice list: date and time, no time where there is none, an entry without an id left out; got " ++ show listT)
      (listed == 2 && listT == [("dated", when_), ("no date", "")])
    -- Files of an older build: bare times, which were UTC.
    writeFile "old_im.txt" ("IMHIST\t2\nSESSION\t" ++ concatMap hexByte (BS.unpack (uuidBytes eve)) ++ "\tEve Resident\t0\t0\nMSG\tEve Resident\told line\t14:05\t0\n")
    writeFile "old_tp.txt" "Old Region|1.0|2.0|3.0|14:05\n"
    oldIm <- loadIMHistory "old_im.txt"
    oldTp <- loadTeleportHistory "old_tp.txt" >>= readIORef
    let withNew = Map.map (\s -> s { isMessages = isMessages s <> foldMap isMessages (Map.lookup (uuidBytes eve) newIm) }) oldIm
        newIm = Map.fromList [ (uuidBytes eve, s) | Just s <- [Map.lookup (uuidBytes eve) sessionsNow] ]
    saveIMHistory withNew "both_im.txt"
    saveTeleportHistory "both_tp.txt" (toList oldTp ++ [ TeleportEntry (T.pack "New Region") 1 2 3 (T.pack "06:05") ])
    let sltCases =
          [ (1772963940, "2026-03-08 01:59"), (1772964000, "2026-03-08 03:00")     -- the clocks go forward
          , (1793523540, "2026-11-01 01:59"), (1793523600, "2026-11-01 01:00")     -- and back
          , (1767254340, "2025-12-31 23:59"), (1767254400, "2026-01-01 00:00")     -- midnight in winter
          , (1782889140, "2026-06-30 23:59"), (1782889200, "2026-07-01 00:00") ]   -- midnight in summer
        sltGot = [ storedTimeText (posixSecondsToUTCTime (fromInteger s)) | (s, _) <- sltCases ]
    check ("17 a stored line's date and time over both clock changes and midnight; got " ++ show sltGot) (sltGot == map snd sltCases)
    _ <- guiAddIMMessageAt gs (Just (posixSecondsToUTCTime (fromIntegral t0))) (uuidBytes ann) (T.pack "Ann Resident") (T.pack "log line") False

    _ <- SFW.swDrainFinalR 5000 "offline-messages-selftest"
    bothIm <- loadIMHistory "both_im.txt"
    bothTp <- loadTeleportHistory "both_tp.txt" >>= readIORef
    let imTimes = map imTime . concatMap (toList . isMessages) . Map.elems
        utc = T.pack "14:05 UTC"
    check ("22 restored lines of an older build say UTC, ours stay plain, after a second save too; got "
           ++ show (imTimes bothIm, map teTime (toList bothTp)))
      (imTimes oldIm == [utc] && imTimes bothIm == utc : imT && map teTime (toList bothTp) == [utc, T.pack "06:05"])
    let day t = formatTime defaultTimeLocale "%Y-%m-%d" t
        hm t = formatTime defaultTimeLocale "%H:%M" t
        logHas pre t l = (BS8.pack ("[" ++ hm t ++ "] " ++ l) `BS.isInfixOf`) <$> readRaw (pre ++ day t ++ ".log")
    chatLog <- mapM (\t -> logHas "chat_" t "Eve Resident: clock line") [before, after]
    imLog <- mapM (\t -> logHas "im_Eve Resident_" t "Eve Resident: clock line") [before, after]
    annLog <- readRaw "im_Ann Resident_2025-12-21.log"
    check "18 the log files keep the UTC clock they always had, stored messages too"
      (or chatLog && or imLog && BS8.pack "[2025-12-21 06:53] Ann Resident: log line" `BS.isInfixOf` annLog)
    kept <- rawFiles
    check ("19 each stored packet is in a file of its own, a double one once, a blocked person's in none; files=" ++ show (length kept))
      (length kept == 6)

    writeIORef (gsChatLogEnabled gs) False
    t1 <- getCurrentTime
    EH.handleChatInput gs (error "/time asked for a network action") "Tester" "/time"
    t2 <- getCurrentTime
    said <- map (T.take 9 . cmMessage) . filter ((== T.pack "[Time]") . cmFrom) . toList <$> readIORef (gsChatMessages gs)
    check ("20 /time says the top bar's Second Life time (it was an hour off all winter); got " ++ show said)
      (length said == 1 && all (`elem` [statusSLT t1, statusSLT t2]) said)

    -- The raw copy and the acknowledge. The writer above was sealed; each part from here has its own. 'gate' holds every
    -- write of a raw copy, 'broken' fails the writes of the files whose name has these letters in it.
    broken <- newIORef ""
    let writer = do
          gate <- newEmptyMVar
          SFW.newWriterWith True (\p act -> do
            when ("offline_messages_raw" `isInfixOf` p) (readMVar gate)
            b <- readIORef broken
            when (not (null b) && b `isInfixOf` p) (ioError (userError "planted"))
            act) >>= SFW.installWriter
          pure (putMVar gate ())
        carl = u "cccccccc-0000-0000-0000-000000000003"
        dora = u "dddddddd-0000-0000-0000-000000000004"
        msg who name text = stored t0 who name 0 who text
        -- What was acknowledged. A number left in 'ucPendingAcks' counts as a wrong acknowledge: the receive loop's flush,
        -- which does not run here, would send it without waiting for any file.
        ackNow = do
          sent <- next [0xFF, 0xFF, 0xFF, 0xFB]
          left <- readIORef (ucPendingAcks cfg)
          pure (if null left then sent else Just (BS8.pack ("left to the flush: " ++ show left)))
        acks sq = Just (le 1 (1 :: Int) <> le 4 sq)
        texts who = map snd <$> lines_ who
        settled = do                          -- every queued job, and the thread that waits for its answer
          t <- SFW.swSaveLinesTold "settled.txt" SFW.EncUtf8 SFW.NoMkDir ($ "x") >>= timeout 5000000
          threadDelay 200000
          unless (t == Just SFW.SavedOk) (putStrLn "     (the writer did not come to rest)")
    writeIORef (ucPendingAcks cfg) []
    old <- rawFiles
    open1 <- writer
    handlePacket cfg (reliable 0x40 501 (msg carl "Carl Resident" "keep me"))
    shown1 <- texts carl
    owed1 <- readIORef (ucPendingAcks cfg)
    ack1 <- ackNow
    check ("28 while its raw copy is not on the disk a message shows, nobody waits, and nothing is acknowledged; got "
           ++ show (shown1, owed1, fmap BS.unpack ack1))
      (shown1 == ["keep me"] && notElem (501 :: Word32) owed1 && ack1 == Nothing)
    handlePacket cfg (reliable 0x60 501 (msg carl "Carl Resident" "keep me"))
    shown2 <- texts carl
    ack2 <- ackNow
    check "29 the grid sends it again meanwhile: shown once, still not acknowledged" (shown2 == ["keep me"] && ack2 == Nothing)
    open1
    ack3 <- ackNow
    new3 <- filter (`notElem` old) <$> rawFiles
    body3 <- mapM (BS.readFile . (rawDir </>)) new3
    let wire = BS8.pack (concatMap hexByte (BS.unpack (BS.drop 10 (msg carl "Carl Resident" "keep me"))))
    check ("30 the acknowledge goes out when the file is there, with the whole packet in it; got " ++ show (fmap BS.unpack ack3, length new3))
      (ack3 == acks 501 && map (BS8.filter (`notElem` "\r\n")) body3 == [wire])
    _ <- ackNow                               -- the second copy's, if it was counted by itself
    handlePacket cfg (reliable 0x60 502 (msg carl "Carl Resident" "keep me"))
    ack4 <- ackNow
    shown4 <- texts carl
    new4 <- filter (`notElem` old) <$> rawFiles
    check "31 a copy that comes after that is acknowledged at once: no second file, not shown again"
      (ack4 == acks 502 && shown4 == ["keep me"] && new4 == new3)

    writeIORef broken "offline_messages_raw"
    handlePacket cfg (reliable 0x40 503 (msg carl "Carl Resident" "disk full"))
    ack5 <- ackNow
    writeIORef broken ""
    handlePacket cfg (reliable 0x60 503 (msg carl "Carl Resident" "disk full"))
    ack6 <- ackNow
    shown6 <- texts carl
    check "32 a raw copy that can't be written is not acknowledged; the next copy tries again, shown once"
      (ack5 == Nothing && ack6 == acks 503 && shown6 == ["keep me", "disk full"])

    handlePacket cfg (reliable 0x40 504 (msg bob "Bob Resident" "blocked text"))
    ack7 <- ackNow
    settled
    left7 <- filter (`notElem` old) <$> rawFiles
    bob7 <- texts bob
    check ("33 a blocked person's message is acknowledged and its file goes at once; files=" ++ show (length left7))
      (ack7 == acks 504 && null bob7 && length left7 == 2)

    writeIORef (gsChatLogEnabled gs) True
    handlePacket cfg (reliable 0x40 505 (msg dora "Dora Resident" "for the log"))
    settled
    settled
    left8 <- filter (`notElem` old) <$> rawFiles
    log8 <- readRaw "im_Dora Resident_2025-12-21.log"
    writeIORef broken "im_Dora"
    handlePacket cfg (reliable 0x40 506 (msg dora "Dora Resident" "log is broken"))
    settled
    settled
    left9 <- filter (`notElem` old) <$> rawFiles
    writeIORef broken ""
    writeIORef (gsChatLogEnabled gs) False
    check ("34 with the log on the file goes once its line is in the log, and stays when that fails; files=" ++ show (length left8, length left9))
      (left8 == left7 && BS8.pack "for the log" `BS.isInfixOf` log8 && length left9 == length left7 + 1)

    -- Logout. One more message is held: its block list never loads.
    let logout = do
          go <- storedRawAtLogout cfg
          chats <- readIORef (gsChatMessages gs)
          ims <- readIORef (gsIMSessions gs)
          saveHistoriesTold chats "out_chat.txt" ims "out_im.txt" >>= go
    writeIORef (ucInbox cfg) OM.inboxClosed
    handlePacket cfg (reliable 0x40 507 (msg carl "Carl Resident" "nobody saw me"))
    settled
    all10 <- rawFiles
    writeIORef broken "out_im"
    logout
    settled
    failed10 <- rawFiles
    writeIORef broken ""
    logout
    settled
    after10 <- rawFiles
    body10 <- mapM (BS.readFile . (rawDir </>)) after10
    hist10 <- readRaw "out_im.txt"
    let hexOf s = BS8.pack (concatMap hexByte (BS.unpack (BS8.pack s)))
    check ("35 a logout that can't write the history keeps the files; got " ++ show (length all10, length failed10)) (all10 == failed10 && length all10 == length left9 + 7)
    check ("36 a clean logout leaves only the message nobody has seen; files=" ++ show (length after10))
      (map (hexOf "nobody saw me" `BS.isInfixOf`) body10 == [True] && BS8.pack "log is broken" `BS.isInfixOf` hist10)

    -- Copies of the message that is still held: one whose packet has another byte (the estate number, which nothing
    -- reads), one the same.
    let nobody = msg carl "Carl Resident" "nobody saw me"
        (front, rest) = BS.splitAt (10 + 49) nobody
    handlePacket cfg (reliable 0x40 509 (BS.concat [front, le 4 2, BS.drop 4 rest]))
    handlePacket cfg (reliable 0x40 510 nobody)
    settled
    both <- rawFiles
    logout
    settled
    afterBoth <- rawFiles
    acksBoth <- mapM (const ackNow) [505 .. 510 :: Int]
    check ("39 the same message in other bytes: its file goes at the logout, the unseen one's stays; files="
           ++ show (length both, length afterBoth))
      (length both == length after10 + 1 && afterBoth == after10)
    check ("40 each of these messages was acknowledged once; got " ++ show (map (fmap BS.unpack) acksBoth))
      (sort acksBoth == sort (Nothing : map acks [505, 506, 507, 509, 510]))

    -- The program ends while the raw copy still waits for the disk.
    writeIORef (ucInbox cfg) (OM.inboxOpen OM.inboxClosed)
    open2 <- writer
    SFW.swReplace "offline_messages_raw_blocker.txt" SFW.EncUtf8 SFW.NoMkDir (T.pack "x")
    handlePacket cfg (reliable 0x40 508 (msg carl "Carl Resident" "cut off"))
    owed11 <- readIORef (ucPendingAcks cfg)
    _ <- SFW.swDrainFinalR 200 "offline-messages-selftest: killed"
    open2
    ack11 <- ackNow
    after11 <- rawFiles
    check ("37 the program ends between receive and write: no acknowledge was sent; got " ++ show (fmap BS.unpack ack11))
      (ack11 == Nothing && notElem (508 :: Word32) owed11 && after11 == after10)

    -- Other people's private text: a crash report has none of these log lines, and takes no other file
    -- (a recording: netcap-privacy-selftest, IM-in).
    let crashLines = scrubLogLines 10 [ "[OFFLINE-IM] type=0 StoredText", "[IM] (2025-12-20 22:53) Carl Resident: private words"
                                      , "[SFW] WRITE FAILED offline_messages_raw/x/1_y.txt :: private words" ]
    check ("38 a crash report has no line about these messages; got " ++ show crashLines) (null crashLines)

    -- [KEEP-STORED] muted_avatars.txt holds for every account on this PC: it has Bob and Finn. This account's own list has
    -- Bob, and Eve was blocked a minute ago.
    open3 <- writer
    open3
    let finn = u "ffffffff-0000-0000-0000-000000000006"
        rawNew = filter (`notElem` after11) <$> rawFiles
    writeFile "muted_avatars.txt" (unlines (map uuidToString [bob, finn]))
    pc <- newGUIStateWith PanelSpec.defaultPanelState
    writeIORef (gsChatLogEnabled pc) False
    guiAddAccountBlocks pc [(uuidToString bob, "Bob Resident")]
    guiMuteAvatar pc (uuidToString eve)
    writeIORef (ucOnStoredIM cfg) $ wireStoredMessage pc (const (pure ())) (const (pure ()))
    let saidTo who = maybe [] (map (T.unpack . imText) . toList . isMessages) . Map.lookup (uuidBytes who) <$> readIORef (gsIMSessions pc)
    handlePacket cfg (reliable 0x40 511 (msg finn "Finn Resident" "only the PC blocks me"))
    handlePacket cfg (reliable 0x40 512 (msg bob "Bob Resident" "the account blocks me"))
    handlePacket cfg (reliable 0x40 513 (msg eve "Eve Resident" "blocked just now"))
    settled
    kept12 <- rawNew
    body12 <- mapM (BS.readFile . (rawDir </>)) kept12
    said12 <- mapM saidTo [finn, bob, eve]
    check ("41 whom only this PC's file blocks: not shown, but the raw copy stays; whom the account blocks: gone at once; files="
           ++ show (length kept12) ++ " shown=" ++ show said12)
      (all null said12 && map (hexOf "only the PC blocks me" `BS.isInfixOf`) body12 == [True])
    logout
    settled
    after12 <- rawNew
    guiUnmuteAvatar pc (uuidToString finn)
    handlePacket cfg (reliable 0x40 514 (msg finn "Finn Resident" "free again"))
    said13 <- saidTo finn
    check ("42 that copy is still there after a clean logout; once unblocked, the next message shows; got " ++ show (length after12, said13))
      (not (null after12) && after12 == kept12 && said13 == ["free again"])
  where
    rawDir = "offline_messages_raw" </> uuidToString me
    rawFiles = doesDirectoryExist rawDir >>= \there -> if there then sort <$> listDirectory rawDir else pure []

hexByte :: Word8 -> String
hexByte b = [intToDigit (fromIntegral b `div` 16), intToDigit (fromIntegral b `mod` 16)]

readRaw :: FilePath -> IO BS.ByteString
readRaw f = SFW.swReadBytes f >>= pure . maybe BS.empty id
