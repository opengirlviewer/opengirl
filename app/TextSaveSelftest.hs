-- | text-save-selftest (lane-HUNTH, 2026-12-21, DSK-1): the chat exports hold what was said, and "Saved" is true.
-- DSK-5: the notes on people and the favorites hold what was typed, and an old file loses nothing.
--
-- What was wrong: a conversation's Save button, /savechat and /saveims wrote in the console's code page and said
-- "Saved N messages" before the writer thread had tried. One curly quote, dash, heart or emoji -- or a '*' in the
-- person's name, for the Save button -- and there was NO file, with the "Saved" line on the screen. Notes and
-- favorites had the same writer: one such letter stopped the whole file, every later save too, and nobody was told.
--
-- The production handlers ('EH.handleUIEvents', 'EH.handleChatInput') run on a real GUIState, each check in a new
-- empty directory with its own writer; everything once under the CP437 console code page and once under UTF-8.
-- POS
--   B1 Save button: a name and a text with letters CP437 lacks: the file the "Saved" line names is there at that
--      moment and holds exactly those letters, in UTF-8. The line (and B4's line and toast) names the folder.
--   B2 Save button, names: "*Shop* ...", "A:B" (was a hidden stream of an empty file), "CON", none, 300 letters.
--      Two Saves of one conversation, a second apart: two files, the first unchanged.
--   B3 while the writer is held: the handler returns, no "Saved" line, no file; then the file, then the line.
--   B4 refused saves (a folder has that name; the disk is full): no "Saved" line, one error line, ONE toast, both
--      with the file name and the reason in words.
--   B5 /savechat; /saveims with two names that clean up to one file name (two files) and an empty conversation (no
--      file, not counted); /saveims with one of three refused ("Saved 2", the third by name); /saveims with nothing
--      to save; /exportnearby.
--   N1 a note and a favorite with any letter are there after a restart; nothing is said about it.
--   N2 0.7.3's files (code page 437, one line of them UTF-8): no entry is lost, and the next save makes them UTF-8.
--   N3 a login while the disk holds the save up reads what was saved.
--   N4 a refused save (the disk is full): the old file is as it was, one error line, ONE toast, for each of the two.
--   N5 a file that can't be read at the start is not written over with the one new entry; the toast says why.
--   L1 the log line of a failed save, and L2 every path the log prints, carry no resident's name.
--   W1..W5 the writer's answer: written; replaced by a newer save; after the seal; still queued at the seal; inline.
-- NEG: the old Save button (its lines, copied) through the same checks must FAIL B1 under CP437, and B2 "*Shop*" and
--   B3 under both. The old saver loses a note with a curly quote (CP437), the old loader every note there is, for one
--   old accented letter (UTF-8).
module Main (main) where

import qualified OpenGirl.Env
import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import Control.Exception (SomeException, toException, try)
import Control.Monad (forM_, join, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Foldable (toList)
import Data.IORef
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.IO.Encoding (setLocaleEncoding)
import Data.Time (addUTCTime, defaultTimeLocale, formatTime, getCurrentTime)
import System.Directory (createDirectory, createDirectoryIfMissing, doesFileExist, getCurrentDirectory, getTemporaryDirectory,
                         listDirectory, removeDirectory, removePathForcibly, withCurrentDirectory)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (BufferMode (LineBuffering), IOMode (ReadMode), hFlush, hGetContents', hSetBuffering, hSetEncoding, mkTextEncoding,
                  stdout, utf8, withFile)
import System.IO.Error (fullErrorType, mkIOError)
import System.Timeout (timeout)

import qualified Viewer.GUI.WidgetIds as W
import qualified Viewer.GUI.EventHandlers as EH
import qualified Viewer.GUI.PanelSpec as PanelSpec
import Viewer.GUI.PanelState
import qualified Viewer.SafeFile as SF
import qualified Viewer.SmallFileWriter as SFW
import Viewer.UITypes (UIEvent (..))

-- ---------------------------------------------------------------------------------------------------------------
-- The rig

data Rig = Rig { rRoot :: FilePath, rDirs :: IORef Int, rPass :: IORef Int, rFail :: IORef Int }

check :: Rig -> String -> Bool -> IO ()
check r name ok = do
  modifyIORef' (if ok then rPass r else rFail r) (+ 1)
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  hFlush stdout

-- | Run @act@ in a new empty directory with a writer of its own. Paths are relative, so the writer is drained before
-- the directory is left.
inFresh :: Rig -> SFW.WriteHook -> IO a -> IO a
inFresh r hook act = do
  n <- atomicModifyIORef' (rDirs r) (\k -> (k + 1, k))
  let d = rRoot r </> ("c" ++ show n)
  createDirectoryIfMissing True d
  withCurrentDirectory d $ do
    SFW.newWriterWith True hook >>= SFW.installWriter
    x <- act
    _ <- SFW.swDrainFinalR 5000 "text-save-selftest"
    pure x

newGs :: IO GUIState
newGs = do
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsChatLogEnabled gs) False   -- the dated logs are not the subject
  pure gs

noActions :: EH.ViewerActions
noActions = error "text-save-selftest: an export asked for a network action"

consoleLines :: GUIState -> IO [String]
consoleLines gs = map (T.unpack . leMessage) . toList <$> readIORef (gsConsoleLog gs)

-- | The first console line that starts with one of these (waits at most 5 s).
waitLine :: GUIState -> [String] -> IO (Maybe String)
waitLine gs starts = go (1000 :: Int)
  where
    go 0 = pure Nothing
    go n = do
      ls <- consoleLines gs
      case [ l | l <- ls, any (`isPrefixOf` l) starts ] of
        l : _ -> pure (Just l)
        []    -> threadDelay 5000 >> go (n - 1)

-- | Everything a failed save shows: the console's error lines and the toasts (title, text), once a toast is there.
failuresOf :: GUIState -> IO ([String], [(String, String)])
failuresOf gs = go (1000 :: Int)
  where
    go n = do
      ts <- readIORef (gsToasts gs)
      ls <- consoleLines gs
      if null ts && n > 0 then threadDelay 5000 >> go (n - 1)
        else pure ( filter ("Could not save " `isPrefixOf`) ls
                  , [ (T.unpack (tnTitle t), T.unpack (tnMessage t)) | t <- ts ] )

-- | The files here whose name starts with this (a new GUIState may leave files of its own).
filesLike :: String -> IO [FilePath]
filesLike start = filter (start `isPrefixOf`) <$> listDirectory "."

oddName, oddText :: String
oddName = "Zo\xEB O\x2019\&Brien"
oddText = "\x201C" ++ "hi\x201D \x2026 \x2014 \x2665 \x1F600 caf\xE9 \x65E5\x672C"

personKey :: Int -> BS.ByteString
personKey k = BS.replicate 16 (fromIntegral k)

heard :: GUIState -> Int -> String -> String -> IO ()
heard gs k name said = guiAddIMMessage gs (personKey k) (T.pack name) (T.pack said) False

-- ---------------------------------------------------------------------------------------------------------------
-- The Save button: today's and the old one

type Save = GUIState -> IO ()

saveButton :: Save
saveButton gs = do
  _ <- guiIMSlots gs . Map.keys =<< readIORef (gsIMSessions gs)   -- given when the window is drawn; the first one = 0
  EH.handleUIEvents gs noActions "Synthetic" "Tester" [ButtonClicked (fromIntegral (W.imButton 0 W.IMSave))]

-- | The Save button's lines before [EXPORT-TRUE].
oldSaveButton :: Save
oldSaveButton gs = do
  sessions <- readIORef (gsIMSessions gs)
  forM_ (take 1 (Map.elems sessions)) $ \sess -> do
    let safeName = map (\c -> if c == ' ' || c == '/' || c == '\\' then '_' else c) (T.unpack (isPartnerName sess))
        filename = "chat_" ++ safeName ++ ".txt"
        msgs = toList (isMessages sess)
    SFW.swSaveLines filename SFW.EncLocale SFW.NoMkDir $ \putL -> forM_ msgs $ \m ->
      putL ("[" ++ T.unpack (imTime m) ++ "] " ++ T.unpack (imFrom m) ++ ": " ++ T.unpack (imText m))
    guiLogInfo gs $ "[IM] Saved " ++ show (length msgs) ++ " messages to " ++ filename

-- | B1 / B2: the file the "Saved" line names is in the directory when the line is, with exactly what was said.
savedRight :: Save -> String -> String -> IO Bool
savedRight save name said = do
  gs <- newGs
  heard gs 7 name said
  times <- map imTime . concatMap (toList . isMessages) . Map.elems <$> readIORef (gsIMSessions gs)
  save gs
  ml <- waitLine gs ["[IM] Saved ", "Could not save "]
  end <- (" in " ++) <$> getCurrentDirectory
  case ml of
    Just l | start `isPrefixOf` l, end `isSuffixOf` l -> do
      let f = take (length l - length start - length end) (drop (length start) l)
      there <- (f `elem`) <$> listDirectory "."
      got <- if there then BS.readFile f else pure BS.empty
      pure (there && [got] == [ utf8Line ("[" ++ T.unpack t ++ "] " ++ name ++ ": " ++ said) | t <- times ])
    _ -> pure False
  where start = "[IM] Saved 1 messages to "

utf8Line :: String -> BS.ByteString
utf8Line s = TE.encodeUtf8 (T.pack (s ++ "\r\n"))

-- | B3: with the writer held the handler returns and nothing says "Saved"; then the file and the line come.
savedOnlyAfter :: Rig -> Save -> IO Bool
savedOnlyAfter r save = do
  gate <- newEmptyMVar
  inFresh r (\_ act -> readMVar gate >> act) $ do
    gs <- newGs
    heard gs 7 "Held Person" "hello"
    back <- timeout 2000000 (save gs)
    threadDelay 200000
    early <- any ("[IM] Saved" `isPrefixOf`) <$> consoleLines gs
    fileEarly <- not . null <$> filesLike "chat_Held_Person"
    putMVar gate ()
    l <- waitLine gs ["[IM] Saved "]
    files <- filesLike "chat_Held_Person"
    dir <- getCurrentDirectory
    pure (back == Just () && not early && not fileEarly && length files == 1
          && l == Just ("[IM] Saved 1 messages to " ++ concat files ++ " in " ++ dir))

-- | A second Save, a second later: its own file, and the first is as it was.
savedTwice :: IO Bool
savedTwice = do
  gs <- newGs
  heard gs 7 "Same Person" "first"
  saveButton gs
  _ <- waitLine gs ["[IM] Saved 1 "]
  one <- filesLike "chat_Same_Person"
  before <- mapM BS.readFile one
  threadDelay 1100000
  heard gs 7 "Same Person" "second"
  saveButton gs
  _ <- waitLine gs ["[IM] Saved 2 "]
  both <- filesLike "chat_Same_Person"
  after <- mapM BS.readFile one
  pure (length one == 1 && length both == 2 && before == after)

-- | NEG: the old Save button says "Saved", and once everything is written that will be, there is no file.
oldWritesNothing :: String -> String -> IO Bool
oldWritesNothing name said = do
  gs <- newGs
  heard gs 7 name said
  oldSaveButton gs
  ls <- consoleLines gs
  _ <- SFW.swDrainFinalR 5000 "NEG"
  files <- filesLike "chat_"
  pure (any ("[IM] Saved 1 messages" `isPrefixOf`) ls && null files)

-- | Folders with the names a Save in the next 10 s would use.
foldersInTheWay :: IO ()
foldersInTheWay = do
  now <- getCurrentTime
  forM_ [0 .. 10 :: Int] $ \s -> createDirectory
    ("chat_Folder_Person_" ++ formatTime defaultTimeLocale "%Y%m%d_%H%M%S" (addUTCTime (fromIntegral s) now) ++ ".txt")

-- | B4: a save the disk refuses.
refusedSave :: String -> IO Bool
refusedSave why = do
  gs <- newGs
  heard gs 7 "Folder Person" "hello"
  saveButton gs
  (errs, toasts) <- failuresOf gs
  dir <- getCurrentDirectory
  saidSaved <- any ("[IM] Saved" `isPrefixOf`) <$> consoleLines gs
  pure (not saidSaved
        && map (fits "Could not save chat_Folder_Person_" (".txt in " ++ dir ++ ": " ++ why)) errs == [True]
        && [ t == "Chat not saved" && fits "chat_Folder_Person_" (".txt could not be written: " ++ why ++ ". Folder: " ++ dir) m
           | (t, m) <- toasts ] == [True])
  where fits start end s = start `isPrefixOf` s && end `isSuffixOf` s

diskFull :: (FilePath -> Bool) -> SFW.WriteHook
diskFull hit p act = if hit p then ioError (mkIOError fullErrorType "WriteFile" Nothing (Just p)) else act

-- ---------------------------------------------------------------------------------------------------------------
-- The typed commands

typed :: GUIState -> String -> IO ()
typed gs = EH.handleChatInput gs noActions "Tester"

saveChatCommand :: IO Bool
saveChatCommand = do
  gs <- newGs
  guiAddChat gs oddName oddText 1
  times <- map cmTime . toList <$> readIORef (gsChatMessages gs)
  typed gs "/savechat"
  ml <- waitLine gs ["[Chat] Saved ", "Could not save "]
  files <- filesLike "chatlog_"
  dir <- getCurrentDirectory
  got <- mapM BS.readFile files
  pure ([ ml ] == [ Just ("[Chat] Saved 1 messages to " ++ f ++ " in " ++ dir) | f <- files ]
        && got == [ utf8Line ("[" ++ T.unpack t ++ "] " ++ oddName ++ ": " ++ oddText) | t <- times ])

-- | "A*B" and "a?b" clean up to one file name (Windows ignores letter case); the third conversation is empty.
saveImsCommand :: IO Bool
saveImsCommand = do
  gs <- newGs
  heard gs 1 "A*B" oddText
  heard gs 2 "a?b" "second text"
  modifyIORef' (gsIMSessions gs) $ \m ->
    Map.union m (Map.fromList [ (personKey 3, s { isMessages = mempty }) | s <- take 1 (Map.elems m) ])
  typed gs "/saveims"
  ml <- waitLine gs ["[IM] Saved ", "Could not save "]
  files <- filesLike "im_"
  one <- textOf [ f | f <- files, "im_A_B_" `isPrefixOf` f ]
  two <- textOf [ f | f <- files, "im_a_b_2_" `isPrefixOf` f ]
  dir <- getCurrentDirectory
  pure (ml == Just ("[IM] Saved 2 conversations in " ++ dir) && length files == 2
        && holds one ["IM conversation with A*B\r\n", "A*B: " ++ oddText ++ "\r\n"]
        && holds two ["IM conversation with a?b\r\n", "a?b: second text\r\n"])
  where
    textOf fs = T.unpack . T.concat <$> mapM (fmap TE.decodeUtf8 . BS.readFile) fs
    holds t = all (`isInfixOf` t)

saveImsOneRefused :: IO Bool
saveImsOneRefused = do
  gs <- newGs
  forM_ (zip [1 ..] ["First", "Second", "Third"]) $ \(k, name) -> heard gs k name "hello"
  typed gs "/saveims"
  (errs, toasts) <- failuresOf gs
  ls <- consoleLines gs
  files <- filesLike "im_"
  dir <- getCurrentDirectory
  pure (("[IM] Saved 2 conversations in " ++ dir) `elem` ls && length files == 2
        && [ () | e <- errs, "Could not save im_Second_" `isPrefixOf` e, (".txt in " ++ dir ++ ": the disk is full") `isSuffixOf` e ] == [()]
        && [ () | (t, m) <- toasts, t == "Conversation not saved", "im_Second_" `isPrefixOf` m ] == [()]
        && length toasts == 1)

saveImsNothing :: IO Bool
saveImsNothing = do
  gs <- newGs
  typed gs "/saveims"
  l <- waitLine gs ["[IM] "]
  files <- filesLike "im_"
  pure (l == Just "[IM] No conversation has messages to save" && null files)

exportNearby :: IO Bool
exportNearby = do
  gs <- newGs
  typed gs "/exportnearby"
  ml <- waitLine gs ["[Export] Saved ", "Could not save "]
  files <- filesLike "nearby_"
  dir <- getCurrentDirectory
  got <- mapM BS.readFile files
  pure ([ ml ] == [ Just ("[Export] Saved 0 avatars to " ++ f ++ " in " ++ dir) | f <- files ]
        && all (BS.isInfixOf (utf8Line "Total: 0")) got)

-- ---------------------------------------------------------------------------------------------------------------
-- Notes and favorites

noteA, noteB, noteC :: String
noteA = "0a000000-0000-4000-8000-000000000001"
noteB = "0b000000-0000-4000-8000-000000000002"
noteC = "0c000000-0000-4000-8000-000000000003"

-- | A note on this person (the call /note makes), and a favorite of this name (/fav itself).
noteOn :: String -> String -> GUIState -> IO ()
noteOn key said gs = guiSetFriendNote gs key (T.pack said)

favHere :: String -> GUIState -> IO ()
favHere name gs = writeIORef (gsRegionNameCache gs) (T.pack "Ahern") >> typed gs ("/fav " ++ name)

-- | The viewer closed and started again: what was queued is written; a new writer, a new GUIState from the disk.
restarted :: IO GUIState
restarted = do
  _ <- SFW.swDrainFinalR 5000 "restart"
  SFW.newWriterWith True SFW.defaultHook >>= SFW.installWriter
  newGs

-- | What it knows: the notes by person, the favorites (name, region) in bar order.
known :: GUIState -> IO ([(String, String)], [(String, String)])
known gs = do
  ns <- Map.toList <$> readIORef (gsFriendNotes gs)
  fs <- readIORef (gsFavorites gs)
  pure ([ (k, T.unpack v) | (k, v) <- ns ], [ (T.unpack (lmName f), T.unpack (lmRegion f)) | f <- fs ])

wordsKept :: IO Bool
wordsKept = do
  gs <- newGs
  noteOn noteA "plain note" gs
  favHere "Plain Place" gs
  noteOn noteB oddText gs
  favHere oddName gs
  now <- known =<< restarted
  notes <- BS.readFile "friend_notes.txt"
  toasts <- readIORef (gsToasts gs)
  pure (now == ([(noteA, "plain note"), (noteB, oddText)], [("Plain Place", "Ahern"), (oddName, "Ahern")])
        && notes == utf8Line (noteA ++ "|plain note") <> utf8Line (noteB ++ "|" ++ oddText) && null toasts)

-- | @e@ = how the old file's accented letter reads here: right under 437; under UTF-8 wrong, but nothing is missing.
oldFilesLoad :: Char -> IO Bool
oldFilesLoad e = do
  BS.writeFile "friend_notes.txt" (oldNotes <> utf8Line (noteC ++ "|" ++ oddText))
  BS.writeFile "favorites.txt" (BS8.pack "Caf\x82 Noir\tAhern\t128.0\t64.5\t25.0\r\nPlain\tDa Boom\t1.0\t2.0\t3.0\r\n")
  gs <- newGs
  first <- known gs
  noteOn noteB "changed" gs
  favHere oddName gs
  second <- known =<< restarted
  files <- mapM BS.readFile ["friend_notes.txt", "favorites.txt"]
  pure (first == ([(noteA, "caf" ++ [e]), (noteB, "plain"), (noteC, oddText)], favs)
        && second == ([(noteA, "caf" ++ [e]), (noteB, "changed"), (noteC, oddText)], favs ++ [(oddName, "Ahern")])
        && all (either (const False) (const True) . TE.decodeUtf8') files)
  where favs = [("Caf" ++ [e] ++ " Noir", "Ahern"), ("Plain", "Da Boom")]

-- | Two notes as 0.7.3 wrote them in code page 437.
oldNotes :: BS.ByteString
oldNotes = BS8.pack (noteA ++ "|caf\x82\r\n" ++ noteB ++ "|plain\r\n")

queuedRead :: Rig -> IO Bool
queuedRead r = heldAtGate r $ \open -> do
  gs <- newGs
  noteOn noteA oddText gs
  favHere oddName gs
  now <- known =<< newGs
  open
  pure (now == ([(noteA, oddText)], [(oddName, "Ahern")]))

keptFile :: BS.ByteString
keptFile = utf8Line "everything from before"

refusedWords :: String -> FilePath -> (GUIState -> IO ()) -> IO Bool
refusedWords title f change = do
  BS.writeFile f keptFile
  gs <- newGs
  change gs
  toldNotSaved gs title f "the disk is full"

-- | A folder of that name can't be read as a file; it is gone, and the file back, before the save.
unreadKept :: String -> FilePath -> (GUIState -> IO ()) -> IO Bool
unreadKept title f change = do
  createDirectory f
  gs <- newGs
  removeDirectory f
  BS.writeFile f keptFile
  change gs
  toldNotSaved gs title f
    "the viewer could not read it when it started, so it was left as it is; restart the viewer and try again"

toldNotSaved :: GUIState -> String -> FilePath -> String -> IO Bool
toldNotSaved gs title f why = do
  (errs, toasts) <- failuresOf gs
  dir <- getCurrentDirectory
  _ <- SFW.swDrainFinalR 5000 "text-save-selftest"
  now <- BS.readFile f
  pure (now == keptFile && errs == ["Could not save " ++ f ++ " in " ++ dir ++ ": " ++ why]
        && toasts == [(title, f ++ " could not be written: " ++ why ++ ". Folder: " ++ dir)])

-- | NEG: the old saver, under 437: the file stays as it was before the note with the curly quote.
oldSaverLoses :: IO Bool
oldSaverLoses = do
  oldSave [(noteA, "plain note")]
  _ <- restarted
  oldSave [(noteA, "plain note"), (noteB, oddText)]
  (notes, _) <- known =<< restarted
  pure (notes == [(noteA, "plain note")])
  where oldSave ns = SFW.swSaveLines "friend_notes.txt" SFW.EncLocale SFW.NoMkDir $ \putL ->
          mapM_ (\(k, v) -> putL (k ++ "|" ++ v)) ns

-- | NEG: the old loader's read, under UTF-8: it throws, and the old loader took that for "no notes".
oldLoaderLoses :: IO Bool
oldLoaderLoses = do
  BS.writeFile "friend_notes.txt" oldNotes
  got <- try (withFile "friend_notes.txt" ReadMode hGetContents') :: IO (Either SomeException String)
  pure (either (const True) (const False) got)

-- ---------------------------------------------------------------------------------------------------------------
-- The writer's answer

-- | Save one line; the action returned waits (at most 5 s) for the answer.
told :: FilePath -> String -> IO (IO (Maybe SFW.Saved))
told f s = timeout 5000000 <$> SFW.swSaveLinesTold f SFW.EncUtf8 SFW.NoMkDir (\putL -> putL s)

-- | A writer that holds on @gate.txt@ until @open@ is called.
heldAtGate :: Rig -> (IO () -> IO a) -> IO a
heldAtGate r body = do
  gate <- newEmptyMVar
  inFresh r (\p act -> when (p == "gate.txt") (readMVar gate) >> act) $ do
    _ <- told "gate.txt" "held"
    body (putMVar gate ())

notWritten :: Maybe SFW.Saved
notWritten = Just (SFW.SavedNot "the viewer was closing")

writerAnswers :: Rig -> IO ()
writerAnswers r = do
  w1 <- inFresh r SFW.defaultHook $ do
    end <- join (told "w1.txt" "one")
    got <- BS.readFile "w1.txt"
    pure (end == Just SFW.SavedOk && got == utf8Line "one")
  check r "W1 written: the answer comes with the file" w1
  w2 <- heldAtGate r $ \open -> do
    a <- told "w2.txt" "old"
    b <- told "w2.txt" "new"
    open
    ends <- (,) <$> a <*> b
    got <- BS.readFile "w2.txt"
    pure (ends == (Just SFW.SavedNewer, Just SFW.SavedOk) && got == utf8Line "new")
  check r "W2 replaced by a newer save: the old one says so, the new one is written" w2
  w3 <- inFresh r SFW.defaultHook $ do
    _ <- SFW.swDrainFinalR 5000 "W3"
    end <- join (told "w3.txt" "late")
    there <- doesFileExist "w3.txt"
    pure (end == notWritten && not there)
  check r "W3 after the seal: not written, and the answer says so" w3
  w4 <- heldAtGate r $ \open -> do
    a <- told "w4.txt" "queued"
    rep <- SFW.swDrainFinalR 100 "W4"
    open
    end <- a
    there <- doesFileExist "w4.txt"
    pure (SFW.drTimedOut rep && end == notWritten && not there)
  check r "W4 still queued at the seal: not written, and the answer says so" w4
  w5 <- inFresh r SFW.defaultHook $ do
    SFW.newWriterWith False SFW.defaultHook >>= SFW.installWriter
    createDirectory "folder.txt"
    a <- join (told "w5.txt" "inline")
    b <- join (told "folder.txt" "inline")
    got <- BS.readFile "w5.txt"
    pure (a == Just SFW.SavedOk && got == utf8Line "inline" && b == Just (SFW.SavedNot noAccess))
  check r "W5 inline writer: the same answers" w5

-- | L1, L2: the log file goes to us; the names of the people someone talks to stay out of it.
logHasNoNames :: Rig -> IO ()
logHasNoNames r = do
  let f = "chat_Jane_Doe_20261221_210000.txt"
      err = toException (mkIOError fullErrorType "WriteFile" Nothing (Just f))
      line = SFW.failLine f err
  check r ("L1 failed save, log line: " ++ line) $
    "Jane" `isInfixOf` show err && not ("Jane" `isInfixOf` line) && "chat_(name).txt" `isInfixOf` line
  check r "L2 only a chat file named after someone is changed" $
    map SF.logPath [ "im_Jane Doe_2026-12-21.log", "logs\\chat_Dr. No.txt", "chat_2026-12-21.log", "chat_history.txt"
                   , "im_history.txt", "friend_notes.txt", "hudcache\\a1.bin" ]
      == [ "im_(name).log", "logs\\chat_(name).txt", "chat_2026-12-21.log", "chat_history.txt"
         , "im_history.txt", "friend_notes.txt", "hudcache\\a1.bin" ]

noAccess :: String
noAccess = "Windows does not allow writing there, or another program has the file open"

-- ---------------------------------------------------------------------------------------------------------------

exportsUnder :: Rig -> String -> IO ()
exportsUnder r cp = do
  mkTextEncoding cp >>= setLocaleEncoding
  let chk name act = act >>= check r ("[" ++ cp ++ "] " ++ name)
      plain = inFresh r SFW.defaultHook
      shop = "*Shop* <a|b> \"x\" /\\?"
  chk "B1 Save button: curly quotes, dash, heart, emoji, accents arrive whole" $ plain (savedRight saveButton oddName oddText)
  forM_ [("*Shop* ...", shop), ("A:B", "A:B"), ("CON", "CON"), ("no name", ""), ("300 letters", replicate 300 'N')] $
    \(what, name) -> chk ("B2 Save button, name = " ++ what) $ plain (savedRight saveButton name "hello")
  chk "B2 a second Save keeps the first file" $ plain savedTwice
  chk "B3 \"Saved\" only when the file is there" $ savedOnlyAfter r saveButton
  chk "B4 a folder has the file's name: said in words, no \"Saved\"" $
    plain (foldersInTheWay >> refusedSave noAccess)
  chk "B4 the disk is full: said in words, no \"Saved\"" $
    inFresh r (diskFull ("chat_" `isPrefixOf`)) (refusedSave "the disk is full")
  chk "B5 /savechat" $ plain saveChatCommand
  chk "B5 /saveims: two names, one clean name, two files; the empty one is not counted" $ plain saveImsCommand
  chk "B5 /saveims: one of three refused" $ inFresh r (diskFull ("im_Second_" `isPrefixOf`)) saveImsOneRefused
  chk "B5 /saveims with nothing to save" $ plain saveImsNothing
  chk "B5 /exportnearby" $ plain exportNearby
  chk "N1 a note and a favorite with any letter are there after a restart" $ plain wordsKept
  chk "N2 0.7.3's notes and favorites load, none is lost, and the next save is UTF-8" $
    plain (oldFilesLoad (if cp == "CP437" then '\xE9' else '\x82'))
  chk "N3 a login while the disk holds the save up reads what was saved" $ queuedRead r
  forM_ [ ("Note not saved", "friend_notes.txt", noteOn noteB oddText)
        , ("Favorites not saved", "favorites.txt", favHere oddName) ] $ \(title, f, change) -> do
    chk ("N4 the disk is full: " ++ f ++ " is as it was, one toast") $
      inFresh r (diskFull (== f)) (refusedWords title f change)
    chk ("N5 not readable at the start: " ++ f ++ " is left alone, one toast") $ plain (unreadKept title f change)
  -- NEG: the old button must fail these
  when (cp == "CP437") $
    chk "NEG the old Save button fails B1" $ plain (oldWritesNothing oddName oddText)
  when (cp == "CP437") $ chk "NEG the old saver loses the note" $ plain oldSaverLoses
  when (cp == "UTF-8") $ chk "NEG the old loader loses every note" $ plain oldLoaderLoses
  chk "NEG the old Save button fails B2 *Shop*" $ plain (oldWritesNothing shop "hello")
  chk "NEG the old Save button fails B3" $ not <$> savedOnlyAfter r oldSaveButton

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv
  hSetBuffering stdout LineBuffering
  hSetEncoding stdout utf8
  tmp <- getTemporaryDirectory
  let root = tmp </> "og_text_save_selftest"
  removePathForcibly root
  createDirectoryIfMissing True root
  r <- Rig root <$> newIORef 0 <*> newIORef 0 <*> newIORef 0
  forM_ ["CP437", "UTF-8"] (exportsUnder r)
  logHasNoNames r
  writerAnswers r
  removePathForcibly root
  p <- readIORef (rPass r)
  f <- readIORef (rFail r)
  putStrLn ("TEXT-SAVE-SELFTEST: " ++ show p ++ " PASS, " ++ show f ++ " FAIL")
  hFlush stdout
  when (f > 0) exitFailure
