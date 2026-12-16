{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | First-launch "bring over from another viewer" window (lane-IMPORT 2026-11-13; scope
-- LocalDir/import/IMPORT_SCOPE_2026-11-13.md, Envy READ OK with 4 changes).
--
-- Declarative: 'renderImportDialog' is a pure function from plain values to a @[UICmd]@ list. The
-- only state is a few IORefs of plain values (phase, ticks); no widget is retained.
--
-- It is drawn over the login chooser, before any login. It shows by itself ONCE, on the first start
-- that finds another viewer's data folder; Import and Skip both write the "seen" marker. Esc closes
-- it as "not now" (no marker). A scan that failed writes no marker either. Default ON;
-- @OPENGIRL_IMPORT=0@ (blanks around the value are dropped) turns the first-launch offer off.
--
-- THREADS (Envy change C2). The scan and the import each run on a worker thread ('forkIO'). A worker
-- FULLY FORCES its result ('force' + 'evaluate') and then does exactly ONE 'writeIORef' to publish
-- it ('idScan' / 'idSummary'). The render thread ('importDialogFrame') only reads finished values;
-- it never forces work a worker left behind. Sole forcer = the worker; nothing published is a thunk.
module Viewer.GUI.ImportDialog
  ( ImportDialog
  , ImportPhase(..)
  , newImportDialog
  , openImportDialogFirstLaunch
  , openImportDialogWith
  , importOptedOut
  , importDialogModal
  , importDialogPhase
  , importDialogFrame
  , importDialogEvent
  , importDialogEscape
  , renderImportDialog
  , importDialogIdMin
  , importDialogIdMax
  , sampleImportScan
  ) where

import Control.Concurrent (forkIO)
import Control.DeepSeq (force)
import Control.Exception (SomeException, catch, evaluate)
import Control.Monad (join, unless, void, when)
import Data.IORef
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)

import Viewer.ImportApply
import Viewer.ImportScan
import Viewer.UITypes (UICmd(..), UIEvent(..))

data ImportPhase
  = ImportHidden
  | ImportScanning    -- ^ first launch: nothing is drawn until the scan says there is something
  | ImportChoose
  | ImportRunning
  | ImportDone
  deriving (Eq, Show)

data ImportDialog = ImportDialog
  { idPhase   :: !(IORef ImportPhase)
    -- idScan is published by the scan worker: what was found, free bytes on our drive, and whether
    -- our own preferences file already exists (then the settings row starts unticked).
    -- Nothing = the worker has not finished; Just Nothing = the scan itself FAILED (it threw);
    -- Just (Just ..) = a scan that ran, whatever it found.
  , idScan    :: !(IORef (Maybe (Maybe (ScanResult, Maybe Integer, Bool))))
  , idSummary :: !(IORef (Maybe ImportSummary))                -- ^ published by the import worker
  , idTicks   :: !(IORef (Set.Set Tick))
  , idShowWhy :: !(IORef Bool)
  }

importDialogIdMin, importDialogIdMax :: Word32
importDialogIdMin = 61000
importDialogIdMax = 61999

importButtonId, skipButtonId, closeButtonId, whyButtonId, tickIdBase :: Word32
importButtonId = 61001
skipButtonId = 61002
closeButtonId = 61003
whyButtonId = 61004
tickIdBase = 61100

-- 8 ids per account; 'maxAccounts' (100, in Viewer.ImportApply) accounts are drawn at most (the ids
-- end at 61999). An account past that is neither drawn nor ticked.

tickId :: Int -> Kind -> Word32
tickId account kind = tickIdBase + fromIntegral (account * 8 + fromEnum kind)

tickOfId :: Word32 -> Maybe Tick
tickOfId wid
  | wid < tickIdBase || wid >= tickIdBase + fromIntegral (maxAccounts * 8) = Nothing
  | otherwise =
      let n = fromIntegral (wid - tickIdBase) :: Int
          k = n `mod` 8
      in if k <= fromEnum (maxBound :: Kind) then Just (Tick (n `div` 8) (toEnum k)) else Nothing

{-# INLINE newImportDialog #-}
newImportDialog :: IO ImportDialog
newImportDialog =
  ImportDialog <$> newIORef ImportHidden <*> newIORef Nothing <*> newIORef Nothing
               <*> newIORef Set.empty <*> newIORef False

-- | Start of the login chooser: if the import was never offered here (no marker) and it is not
-- turned off, look for other viewers on a worker thread. The window appears only if one is found.
{-# INLINE openImportDialogFirstLaunch #-}
openImportDialogFirstLaunch :: ImportDialog -> IO ()
openImportDialogFirstLaunch = openImportDialogWith (do
  root <- importSourceRoot
  scan <- maybe (pure emptyScan) scanOtherViewers root
  free <- driveFreeBytes "."
  ownPrefs <- ownPreferencesExist "."
  pure (scan, free, ownPrefs))

-- | The first-launch switch (Envy 11-14, C1): the offer is OFF when the value is "0" once the blanks
-- around it are dropped ("0 " from a .bat @set@ line switches it off too). Anything else = on.
{-# INLINE importOptedOut #-}
importOptedOut :: Maybe String -> Bool
importOptedOut value = fmap (T.unpack . T.strip . T.pack) value == Just "0"

-- | 'openImportDialogFirstLaunch' with the scan passed in (the selftest passes one that throws).
-- Envy 11-14, C2: a scan that THREW is published as "failed" (Just Nothing), never as an empty
-- scan: an empty scan writes the "seen" marker for good, a failed one must not.
{-# INLINE openImportDialogWith #-}
openImportDialogWith :: IO (ScanResult, Maybe Integer, Bool) -> ImportDialog -> IO ()
openImportDialogWith scanAction dlg = do
  off <- importOptedOut <$> lookupEnv "OPENGIRL_IMPORT"
  seen <- importSeen "."
  unless (off || seen) $ do
    writeIORef (idPhase dlg) ImportScanning
    void (forkIO (do
      found <- (Just <$> (scanAction >>= evaluate . force))
        `catch` \(_ :: SomeException) -> pure Nothing
      -- the one publishing write; 'found' is fully forced above (Nothing is a plain constructor)
      writeIORef (idScan dlg) (Just found)))

-- | One "[IMPORT]" line on stdout. Envy 11-14, C3: a print that throws (a closed or broken stdout)
-- must never leave the window in a state with no button. Every state write therefore comes BEFORE
-- its print, and the print is wrapped.
logLine :: String -> IO ()
logLine s = (putStrLn s >> hFlush stdout) `catch` \(_ :: SomeException) -> pure ()

-- | The phase, for the selftest (the render path does not need it).
{-# INLINE importDialogPhase #-}
importDialogPhase :: ImportDialog -> IO ImportPhase
importDialogPhase = readIORef . idPhase

-- | True while the window is up: the login chooser behind it takes no clicks.
{-# INLINE importDialogModal #-}
importDialogModal :: ImportDialog -> IO Bool
importDialogModal dlg = (`elem` [ImportChoose, ImportRunning, ImportDone]) <$> readIORef (idPhase dlg)

-- | Once per frame on the render thread: take a finished worker result, then the window's commands.
-- The first two arguments are the chooser's client height in pixels and the UI scale (D1: the
-- window sizes itself from them so that its buttons are in view when it opens).
{-# INLINE importDialogFrame #-}
importDialogFrame :: Float -> Float -> ImportDialog -> IO [UICmd]
importDialogFrame viewHeight uiScale dlg = do
  phase <- readIORef (idPhase dlg)
  published <- readIORef (idScan dlg)
  summary <- readIORef (idSummary dlg)
  case (phase, published, summary) of
    (ImportScanning, Just Nothing, _) -> do
      -- C2: the scan itself failed. Hidden for this start and NO marker: offered again next start.
      writeIORef (idPhase dlg) ImportHidden
      logLine "[IMPORT] first launch: the scan failed; not offered this start, no marker written"
    (ImportScanning, Just (Just (found, free, ownPrefs)), _)
      | null (allAccounts found) -> do
          -- the scan ran and there is nothing to offer on this PC: never ask again
          stamp <- ieStamp <$> liveImportEnv
          markImportSeen "." stamp
          writeIORef (idPhase dlg) ImportHidden
          logLine "[IMPORT] first launch: no other viewer's data found; not offered"
      | otherwise -> do
          writeIORef (idTicks dlg) (defaultTicks ownPrefs found free)
          writeIORef (idPhase dlg) ImportChoose
          logLine ("[IMPORT] first launch: offering " ++ show (length (allAccounts found))
                   ++ " account(s) from " ++ show (length (scViewers found)) ++ " viewer(s)")
    (ImportRunning, _, Just _) -> writeIORef (idPhase dlg) ImportDone
    _ -> pure ()
  phase' <- readIORef (idPhase dlg)
  ticks <- readIORef (idTicks dlg)
  showWhy <- readIORef (idShowWhy dlg)
  pure (renderImportDialog viewHeight uiScale phase' (join published) ticks showWhy summary)

-- | Esc on the login chooser (Envy 11-14, C7). True = the import window is up and the key was its
-- own: the caller must NOT end the viewer. While choosing, the window closes as "not now": NO
-- marker, so the offer returns at the next start. On the Done page it is the Close button. While
-- the import runs nothing happens (a key never cuts the copy short). False = no window is up
-- (hidden, or still scanning): Esc means what it meant before.
{-# INLINE importDialogEscape #-}
importDialogEscape :: ImportDialog -> IO Bool
importDialogEscape dlg = do
  phase <- readIORef (idPhase dlg)
  case phase of
    ImportChoose -> do
      writeIORef (idPhase dlg) ImportHidden
      logLine "[IMPORT] closed by Esc: not now; no marker, offered again at the next start"
      pure True
    ImportDone -> writeIORef (idPhase dlg) ImportHidden >> pure True
    ImportRunning -> pure True
    _ -> pure False

-- | One UI event. Returns True when it was this window's.
{-# INLINE importDialogEvent #-}
importDialogEvent :: ImportDialog -> UIEvent -> IO Bool
importDialogEvent dlg event = case event of
  CheckboxToggled wid _ | Just tick <- tickOfId wid -> do
    phase <- readIORef (idPhase dlg)
    when (phase == ImportChoose) $ do
      scan <- join <$> readIORef (idScan dlg)
      modifyIORef' (idTicks dlg) $ \ticks ->
        let flipped = if Set.member tick ticks then Set.delete tick ticks else Set.insert tick ticks
        in case (tick, scan) of
             -- C4: logs that do not fit stay unticked (the row says why)
             (Tick _ KLogs, Just (found, free, _))
               | not (logsFit (logsNeedBytes found flipped) free) -> ticks
             _ -> flipped
    pure True
  ButtonClicked wid
    | wid == whyButtonId -> modifyIORef' (idShowWhy dlg) not >> pure True
    | wid == skipButtonId -> do
        phase <- readIORef (idPhase dlg)
        when (phase == ImportChoose) $ do
          stamp <- ieStamp <$> liveImportEnv
          markImportSeen "." stamp
          writeIORef (idPhase dlg) ImportHidden
          logLine "[IMPORT] skipped by the person; marker written"
        pure True
    | wid == closeButtonId -> do
        phase <- readIORef (idPhase dlg)
        when (phase == ImportDone) (writeIORef (idPhase dlg) ImportHidden)
        pure True
    | wid == importButtonId -> do
        phase <- readIORef (idPhase dlg)
        scan <- join <$> readIORef (idScan dlg)
        case (phase, scan) of
          (ImportChoose, Just (found, _, _)) -> do
            ticks <- readIORef (idTicks dlg)
            writeIORef (idPhase dlg) ImportRunning
            void (forkIO (do
              -- C2 on the failure path too: the summary that reports a stop is forced here, and if
              -- forcing the exception's own text fails, a fixed line is forced instead.
              let stopped msg = ImportSummary [msg] (T.pack importLogFile)
              result <- (do
                env <- liveImportEnv
                summary <- applyImport env found ticks
                evaluate (force summary))
                `catch` \(e :: SomeException) ->
                  evaluate (force (stopped ("The import stopped: " <> T.pack (show e))))
                    `catch` \(_ :: SomeException) -> evaluate (force (stopped "The import stopped."))
              -- the one publishing write, BEFORE the print (C3); 'result' is fully forced above
              writeIORef (idSummary dlg) (Just result)
              logLine ("[IMPORT] done: " ++ show (length (isLines result)) ++ " line(s); log import_log.txt")))
          _ -> pure ()
        pure True
  _ -> pure False

-- ---------------------------------------------------------------------------
-- Pure render

grey :: Text -> UICmd
grey t = ColorText t 0.6 0.6 0.6

-- D1 (Envy 11-14): Import / Skip / Close sit in a FOOTER THAT STAYS PUT; only the list above them
-- scrolls. The list is a child region with a NEGATIVE height ("all but that many pixels", the S3
-- footer pattern of Panels.scaleDeclaredSizes), so no new UICmd and no engine change is needed. A
-- negative reserve only works in a window that has a height of its own, so the window no longer
-- fits itself to its content: its height when it opens = what the page needs, capped to the
-- chooser's height less a margin. The numbers are pixels at UI scale 1 and are multiplied by the
-- scale where they are used (the theme is ScaleAllSizes(1.5 s) on a 20 s font:
-- engine/overlay_system.cpp:664, :781-783).
textRow, frameRow, separatorRow, footerReserve, chromeHeight, viewMargin, minWindowHeight :: Float
textRow = 26          -- a text line 20 + item spacing 6
frameRow = 34         -- a button or a tick row 28 + item spacing 6
separatorRow = 7      -- the line 1 + item spacing 6
footerReserve = 70    -- spacing under the list 6 + separator 7 + one text line 26 + the button row 28, 3 spare
chromeHeight = 52     -- title bar 28 + window padding 12 above and 12 below
viewMargin = 100      -- the chooser's height that stays free around the window
minWindowHeight = 240

-- | Characters taken as one line of wrapped text in the 640-wide window. On the low side on
-- purpose: one line too many guessed leaves a little empty space under a short list, one too few
-- gives a short list a scrollbar.
wrapColumns :: Int
wrapColumns = 54

-- | The height a column of rows takes at UI scale 1 (an estimate: it only sets the height the
-- window opens with; a wrong guess never hides a button, the footer is outside the list).
rowsHeight :: [UICmd] -> Float
rowsHeight = sum . map rowHeight
  where
    rowHeight (UIText t) = textRow * wrappedLines t
    rowHeight (ColorText t _ _ _) = textRow * wrappedLines t
    rowHeight (Checkbox _ _ _) = frameRow
    rowHeight (Button _ _) = frameRow
    rowHeight Separator = separatorRow
    rowHeight _ = 0
    wrappedLines t = fromIntegral (max 1 ((T.length t + wrapColumns - 1) `div` wrapColumns))

-- | The first two arguments: the chooser's client height in pixels, the UI scale.
{-# INLINE renderImportDialog #-}
renderImportDialog
  :: Float -> Float -> ImportPhase -> Maybe (ScanResult, Maybe Integer, Bool) -> Set.Set Tick -> Bool
  -> Maybe ImportSummary -> [UICmd]
renderImportDialog viewHeight uiScale phase scan ticks showWhy summary = case (phase, scan) of
  (ImportChoose, Just (found, free, ownPrefs)) ->
    page "##imp_list"
      [ UIText "Found on this PC. Tick what you want to bring over:" ]
      (chooseList found free ownPrefs ticks showWhy)
      [ Separator, grey "Nothing is changed or deleted in the other viewer."
      , Button importButtonId "Import", SameLine, Button skipButtonId "Skip" ]
  (ImportRunning, _) ->
    window (chromeHeight + 2 * textRow)
      [ UIText "Bringing your things over...", grey "The other viewer's files are only read." ]
  (ImportDone, _) ->
    page "##imp_done"
      [ UIText "Done." ]
      (map UIText (maybe [] isLines summary))
      [ Separator
      , grey ("Every step is written down in " <> maybe "import_log.txt" isLogFile summary
              <> ", beside OpenGirl.")
      , Button closeButtonId "Close" ]
  _ -> []
  where
    -- a page = lines that stay, a list that scrolls, a footer that stays (one text line + one
    -- button row under a separator: 'footerReserve')
    page listLabel header list footer =
      window (chromeHeight + rowsHeight (header ++ list) + footerReserve)
        (header ++ [ BeginChild listLabel 0 (negate (footerReserve * uiScale)) False ]
         ++ list ++ [ EndChild ] ++ footer)
    window needed body =
      [ CenterWindowOnAppearance
      , SetWindowSizeOnAppearance (640 * uiScale)
          (max (minWindowHeight * uiScale) (min (viewHeight - viewMargin * uiScale) (needed * uiScale)))
      , BeginWindow "Bring your things over from another viewer##hs_import" ]
      ++ body ++ [ EndWindow ]

-- | The list that scrolls on the choose page: the accounts, then what is not brought over.
chooseList :: ScanResult -> Maybe Integer -> Bool -> Set.Set Tick -> Bool -> [UICmd]
chooseList found free ownPrefs ticks showWhy =
  concat [ accountRows i v a | (i, (v, a)) <- take maxAccounts (zip [0 ..] (allAccounts found)) ]
  ++ [ grey (T.pack (show notDrawn) <> " more " <> (if notDrawn == 1 then "account is" else "accounts are")
             <> " not shown and not brought over.")
     | notDrawn > 0 ]
  ++ [ Separator
     , Button whyButtonId (if showWhy then "Hide what is not brought over" else "What is not brought over, and why")
     ]
  ++ (if showWhy then map grey whyLines else [])
  where
    notDrawn :: Int
    notDrawn = length (allAccounts found) - maxAccounts

    accountRows :: Int -> FoundViewer -> FoundAccount -> [UICmd]
    accountRows i v a =
      let on k = Set.member (Tick i k) ticks
          tag = "##imp" <> T.pack (show i)
          box k label = Checkbox (tickId i k) (label <> tag) (on k)
          logsNeed = logsNeedBytes found (Set.insert (Tick i KLogs) ticks)
          logsRow
            | null (faLogs a) = []
            | not (on KLogs) && not (logsFit logsNeed free) =
                [ box KLogs ("Chat and IM logs   " <> counted (length (faLogs a)) "file" <> ", " <> showBytes (faLogBytes a))
                , grey ("      Not enough free space: needs " <> showBytes logsNeed <> " plus 500 MB spare, "
                        <> maybe "unknown" showBytes free <> " free.") ]
            | otherwise =
                [ box KLogs ("Chat and IM logs   " <> counted (length (faLogs a)) "file" <> ", " <> showBytes (faLogBytes a)) ]
          tpRow
            | null (faTp a) = []
            | otherwise =
                [ box KTp ("Teleport history   " <> T.pack (show (min 50 (length (faTp a)))) <> " of "
                           <> counted (length (faTp a)) "place") ]
          favRow
            | null (faFavs a) = []
            | otherwise = [ box KFavs ("Favorites bar   " <> counted (length (faFavs a)) "place") ]
          loginRow
            | T.null (faLoginName a) = []
            | otherwise = [ box KLogin ("Login name   " <> faLoginName a <> " (name only, never a password)") ]
          setRow
            | null (faSettings a) = []
            | otherwise =
                -- D4: a tick's label is one line and was cut at the window's edge. The label is now
                -- short; the settings themselves are a text line under it, and text wraps.
                [ box KSettings ("Settings that match   " <> counted (length (faSettings a)) "setting")
                , Indent
                , grey (T.intercalate ", " [ stOurKey s <> " = " <> stValue s | s <- faSettings a ])
                , Unindent ]
                ++ [ grey "      Not ticked: you already have your own settings here. Tick it to replace them."
                   | ownPrefs && not (on KSettings) ]
      in [ Separator
         , UIText (fvLabel v <> "   account: " <> faLoginName a
                   <> (if T.null (faGrid a) then "" else "   (grid: " <> faGrid a <> ")"))
         , Indent ]
         ++ logsRow ++ tpRow ++ favRow ++ loginRow ++ setRow
         ++ map (\n -> grey n) (faNotes a)
         ++ [ Unindent ]

    counted :: Int -> Text -> Text
    counted n noun = T.pack (show n) <> " " <> noun <> (if n == 1 then "" else "s")

whyLines :: [Text]
whyLines =
  [ "Landmarks, inventory, friends, groups, your profile and the block list live on the server."
  , "   They are already yours here the moment you log in."
  , "Passwords and login tokens are never kept, copied or logged. You type your password once."
  , "Caches are rebuilt by themselves."
  , "Graphics, window and key settings mean different things here, so ours stay."
  , "Your old logs are copied as they are into the folder imported_logs."
  ]

-- | Synthetic contents for the offline screenshot (no file is read, nothing is written).
{-# INLINE sampleImportScan #-}
sampleImportScan :: (ScanResult, Maybe Integer, Bool)
sampleImportScan =
  ( ScanResult
      [ FoundViewer "Firestorm" "C:\\Users\\sample\\AppData\\Roaming\\Firestorm_x64"
          [ FoundAccount
              { faFolder = "sample_tester"
              , faLoginName = "Sample Tester"
              , faGrid = ""
              , faLogs = [ LogFile "x" (T.pack ("log" ++ show n ++ ".txt")) 160000 | n <- [1 .. 212 :: Int] ]
              , faLogBytes = 212 * 160000
              , faTp = [ TpRow "Sample Region" 128 128 30 "2026-11-01T20:15:00.00Z" False | _ <- [1 .. 316 :: Int] ]
              , faTpBad = 0
              , faFavs = [ FavRow (T.pack ("Place " ++ show n)) "Sample Region" 10 20 30 | n <- [1 .. 12 :: Int] ]
              , faSettings = [ SettingRow "RenderFarClip" "DrawDistance" "192.0"
                             , SettingRow "DoNotDisturbModeResponse" "BusyMessage" "Busy right now." ]
              , faNotes = []
              }
          , FoundAccount
              { faFolder = "other_resident"
              , faLoginName = "Other Resident"
              , faGrid = ""
              , faLogs = [ LogFile "x" "Friend One.txt" 4096 ]
              , faLogBytes = 4096
              , faTp = [ TpRow "Second Place" 10 250 2001 "2026-10-01T10:00:00.00Z" True ]
              , faTpBad = 0
              , faFavs = []
              , faSettings = []
              , faNotes = []
              }
          ]
      ]
  , Just (200 * 1024 * 1024 * 1024)
  , False
  )
