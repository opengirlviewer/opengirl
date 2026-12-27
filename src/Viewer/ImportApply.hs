{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | First-launch "bring over from another viewer": the WRITE side (lane-IMPORT 2026-11-13; scope
-- LocalDir/import/IMPORT_SCOPE_2026-11-13.md, Envy READ OK with 4 changes).
--
-- Everything is written into OUR folder (the exe directory); the other viewer's files are only read.
--
--   * chat / IM logs: copied AS THEY ARE into @imported_logs\/\<viewer\>\/\<account\>\/@ (no merge);
--   * teleport history: the newest places, in front of ours, in @tp_history.txt@ (our 50-row cap);
--   * favorites bar: appended to @favorites.txt@ in bar order, in UTF-8 as our own saves are;
--   * matching settings: upserted into @preferences.txt@;
--   * login NAME: written to 'importPrefillPath' so the login screen's "add account" starts with it.
--     Never a password.
--
-- Every step is recorded in @import_log.txt@. A re-run never duplicates (same-size log = already
-- there; history and favorites are de-duplicated; settings are replaced).
--
-- DISK (Envy change C4): before any log is copied the free space of our drive is checked (the logs'
-- total + 500 MB); too little = NO log is copied and the reason is reported. One file is copied to a
-- @.part@ name and renamed, so a copy that stops half way leaves no half file under its real name.
--
-- THREADS (Envy change C2): 'applyImport' runs on a worker thread. 'ImportSummary' has strict fields
-- and an 'NFData' instance; the worker forces it fully before the one write that publishes it.
module Viewer.ImportApply
  ( Kind(..)
  , Tick(..)
  , ImportEnv(..)
  , ImportSummary(..)
  , liveImportEnv
  , applyImport
  , defaultTicks
  , maxAccounts
  , ownPreferencesExist
  , ownPreferencesExistWith
  , logsNeedBytes
  , logsFit
  , logReserveBytes
  , importSeenFile
  , importLogFile
  , importPrefillFile
  , importSeen
  , markImportSeen
  , clearImportSeen
  , readImportPrefill
  , driveFreeBytes
  , showBytes
  ) where

import Control.DeepSeq (NFData)
import Control.Exception (SomeException, catch, try)
import Control.Monad (forM, forM_, unless, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.IORef
import Data.Char (toLower)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import qualified GHC.Foreign as GHCF
import GHC.Generics (Generic)
import System.Directory
  ( copyFile, createDirectoryIfMissing, doesFileExist, getFileSize, renameFile )
import System.FilePath ((</>))
import System.IO (localeEncoding, mkTextEncoding)
import Text.Read (readMaybe)

import Viewer.SafeFile (driveFreeBytes)   -- the project's one GetDiskFreeSpaceExW import lives there
import qualified Viewer.SmallFileWriter as SFW

import Viewer.ImportScan

-- | What can be ticked for one account.
data Kind = KLogs | KTp | KFavs | KLogin | KSettings
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Account index (position in 'allAccounts') + kind.
data Tick = Tick !Int !Kind
  deriving (Eq, Ord, Show)

data ImportEnv = ImportEnv
  { ieDir       :: FilePath              -- ^ OUR folder (the exe directory)
  , ieFreeBytes :: IO (Maybe Integer)    -- ^ free bytes on our drive; Nothing = unknown (copy goes on)
  , ieStamp     :: Text                  -- ^ time text for the log
  }

data ImportSummary = ImportSummary
  { isLines   :: ![Text]   -- ^ what happened, for the dialog
  , isLogFile :: !Text
  } deriving (Eq, Show, Generic)
instance NFData ImportSummary

importSeenFile, importLogFile, importPrefillFile :: FilePath
importSeenFile = "import_seen.txt"
importLogFile = "import_log.txt"
importPrefillFile = "import_login_name.txt"

-- | Free space kept beyond the logs' own size.
logReserveBytes :: Integer
logReserveBytes = 500 * 1024 * 1024

{-# INLINE liveImportEnv #-}
liveImportEnv :: IO ImportEnv
liveImportEnv = do
  now <- getCurrentTime
  pure ImportEnv
    { ieDir = "."
    , ieFreeBytes = driveFreeBytes "."
    , ieStamp = T.pack (formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S UTC" now)
    }

{-# INLINE importSeen #-}
importSeen :: FilePath -> IO Bool
importSeen dir = doesFileExist (dir </> importSeenFile)
  `catch` \(_ :: SomeException) -> pure True

-- | The first-launch dialog never comes back by itself after this.
{-# INLINE markImportSeen #-}
markImportSeen :: FilePath -> Text -> IO ()
markImportSeen dir stamp =
  BS.writeFile (dir </> importSeenFile) (TE.encodeUtf8 (stamp <> "\r\n"))
    `catch` \(_ :: SomeException) -> pure ()

-- | Offer the import again at the next start (the Preferences button).
{-# INLINE clearImportSeen #-}
clearImportSeen :: FilePath -> IO ()
-- [FZ-R1 F2] The delete goes to the SmallFileWriter thread (hs-render calls this from Prefs > Privacy). A missing file is not
-- an error there (the old removeFile threw, and the catch below swallowed it: same end state). The reader (importSeen) runs
-- in the login chooser, a separate process, after this one's final drain.
clearImportSeen dir = SFW.swDelete (dir </> importSeenFile)
  `catch` \(_ :: SomeException) -> pure ()

-- | The login name an import left for the "add account" form ("" = none). Name only.
{-# INLINE readImportPrefill #-}
readImportPrefill :: FilePath -> IO String
readImportPrefill dir = (do
  exists <- doesFileExist (dir </> importPrefillFile)
  if not exists then pure "" else do
    bytes <- BS.readFile (dir </> importPrefillFile)
    pure (T.unpack (T.strip (T.takeWhile (/= '\n') (TE.decodeUtf8With TEE.lenientDecode bytes)))))
  `catch` \(_ :: SomeException) -> pure ""

{-# INLINE showBytes #-}
showBytes :: Integer -> Text
showBytes n
  | n >= 1024 * 1024 * 1024 = fixed1 (fromIntegral n / (1024 * 1024 * 1024)) <> " GB"
  | n >= 1024 * 1024 = T.pack (show (n `div` (1024 * 1024))) <> " MB"
  | n >= 1024 = T.pack (show (n `div` 1024)) <> " KB"
  | otherwise = T.pack (show n) <> " bytes"
  where
    fixed1 :: Double -> Text
    fixed1 v = let tenths = round (v * 10) :: Integer
               in T.pack (show (tenths `div` 10) ++ "." ++ show (tenths `mod` 10))

-- | Bytes of every ticked account's logs.
{-# INLINE logsNeedBytes #-}
logsNeedBytes :: ScanResult -> Set.Set Tick -> Integer
logsNeedBytes scan ticks =
  sum [ faLogBytes a | (i, (_, a)) <- zip [0 ..] (allAccounts scan), Set.member (Tick i KLogs) ticks ]

-- | Is there room for the ticked logs (their total + the reserve)? Unknown free space = yes.
{-# INLINE logsFit #-}
logsFit :: Integer -> Maybe Integer -> Bool
logsFit _ Nothing = True
logsFit need (Just free) = need == 0 || free >= need + logReserveBytes

-- | The dialog draws this many accounts at most. An account past it gets no tick, ever: nothing is
-- brought over that the person did not see.
maxAccounts :: Int
maxAccounts = 100

-- | Does this install already have its own preferences file? Then the person chose those values.
{-# INLINE ownPreferencesExist #-}
ownPreferencesExist :: FilePath -> IO Bool
ownPreferencesExist = ownPreferencesExistWith doesFileExist

-- | The same with the file probe passed in (the selftest passes one that throws). Envy 11-14, C4: an
-- error while looking answers True = the settings row starts NOT ticked, the safe side (a tick
-- replaces settings; no tick replaces nothing).
{-# INLINE ownPreferencesExistWith #-}
ownPreferencesExistWith :: (FilePath -> IO Bool) -> FilePath -> IO Bool
ownPreferencesExistWith probe dir =
  probe (dir </> "preferences.txt") `catch` \(_ :: SomeException) -> pure True

-- | What the dialog starts with: everything that has content, for the accounts that are drawn
-- (the first 'maxAccounts'). The login name and the settings are ticked for the FIRST account that
-- has them only (one name is pre-filled; a later account's settings would win over an earlier
-- one's). The settings start ticked only on a fresh install: when our own preferences already
-- exist ('ownPrefs'), the row is shown unticked. Logs start unticked when they do not fit.
{-# INLINE defaultTicks #-}
defaultTicks :: Bool -> ScanResult -> Maybe Integer -> Set.Set Tick
defaultTicks ownPrefs scan free =
  let accts = take maxAccounts (zip [0 ..] (map snd (allAccounts scan)))
      logs = Set.fromList [ Tick i KLogs | (i, a) <- accts, not (null (faLogs a)) ]
      logs' = if logsFit (logsNeedBytes scan logs) free then logs else Set.empty
      firstOf k p = Set.fromList (take 1 [ Tick i k | (i, a) <- accts, p a ])
  in Set.unions
       [ logs'
       , Set.fromList [ Tick i KTp | (i, a) <- accts, not (null (faTp a)) ]
       , Set.fromList [ Tick i KFavs | (i, a) <- accts, not (null (faFavs a)) ]
       , firstOf KLogin (not . T.null . faLoginName)
       , if ownPrefs then Set.empty else firstOf KSettings (not . null . faSettings)
       ]

-- ---------------------------------------------------------------------------
-- Our line files, kept byte for byte

readLineFile :: FilePath -> IO (BS.ByteString, [BS.ByteString])
readLineFile path = do
  exists <- doesFileExist path
  if not exists then pure ("\r\n", []) else do
    bytes <- BS.readFile path
    let stripCr l = if not (BS.null l) && BS8.last l == '\r' then BS.init l else l
        ls = filter (not . BS.null) (map stripCr (BS8.split '\n' bytes))
        eol = if "\r\n" `BS.isInfixOf` bytes || BS.null bytes then "\r\n" else "\n"
    pure (eol, ls)

writeLineFile :: FilePath -> BS.ByteString -> [BS.ByteString] -> IO ()
writeLineFile path eol ls = do
  let tmp = path ++ ".import_tmp"
  BS.writeFile tmp (BS.concat (map (<> eol) ls))
  renameFile tmp path

-- | Text in the system code page (what our own writers of these files use); a character the code
-- page lacks is replaced, never an error.
encodeLocale :: String -> IO BS.ByteString
encodeLocale s = do
  enc <- mkTextEncoding (show localeEncoding ++ "//TRANSLIT")
           `catch` \(_ :: SomeException) -> pure localeEncoding
  r <- try (GHCF.withCStringLen enc s BS.packCStringLen)
  pure (case r of
    Right b -> b
    Left (_ :: SomeException) -> BS8.pack (map (\c -> if c < '\x80' then c else '?') s))

showF :: Double -> String
showF d = show (realToFrac d :: Float)

cleanField :: Text -> String
cleanField = T.unpack . T.strip . T.map (\c -> if c `elem` ("|\t\r\n" :: String) then ' ' else c)

safeName :: Text -> FilePath
safeName = map (\c -> if c `elem` ("/\\:*?\"<>|" :: String) then '_' else c) . T.unpack

tshow :: Show a => a -> Text
tshow = T.pack . show

-- The history's de-duplication keys are compared as the BYTES that are in our file (the system code
-- page), never as decoded text: a name with a non-ASCII letter must match its own line on a second run
-- whatever the code page is. Only ASCII letters are case-folded.
lowerB :: BS.ByteString -> BS.ByteString
lowerB = BS8.map toLower

type PlaceKey = (BS.ByteString, Int, Int, Int)

placeKey :: BS.ByteString -> Double -> Double -> Double -> PlaceKey
placeKey region x y z = (lowerB region, round x, round y, round z)

-- ---------------------------------------------------------------------------

-- | Do the ticked work. Never throws: a step that fails is reported and the others still run.
{-# INLINE applyImport #-}
applyImport :: ImportEnv -> ScanResult -> Set.Set Tick -> IO ImportSummary
applyImport env scan ticks = do
  logRef <- newIORef ([] :: [Text])
  shownRef <- newIORef ([] :: [Text])
  let dir = ieDir env
      say t = modifyIORef' logRef (t :)
      tell t = modifyIORef' shownRef (t :) >> say t
      accts = zip [0 :: Int ..] (allAccounts scan)
      ticked k = [ va | (i, va) <- accts, Set.member (Tick i k) ticks ]
      step name action = action `catch` \(e :: SomeException) ->
        tell (name <> ": FAILED (" <> tshow e <> ")")
  say ("=== import " <> ieStamp env <> " ===")
  forM_ (scViewers scan) $ \v ->
    say ("source: " <> fvLabel v <> " at " <> fvRoot v <> " (read only)")

  -- chat / IM logs
  step "Chat and IM logs" $ do
    let sel = ticked KLogs
        need = sum [ faLogBytes a | (_, a) <- sel ]
    unless (null sel) $ do
      free <- ieFreeBytes env
      if not (logsFit need free)
        then tell ("Chat and IM logs: NOT copied. They need " <> showBytes need
                   <> " plus 500 MB spare; this drive has "
                   <> maybe "an unknown amount" showBytes free <> " free.")
        else do
          results <- forM sel $ \(v, a) -> do
            let dest = dir </> "imported_logs" </> safeName (fvLabel v) </> safeName (faFolder a)
            createDirectoryIfMissing True dest
            forM (faLogs a) $ \lf -> do
              let src = T.unpack (lfPath lf)
                  target = dest </> safeName (lfName lf)
                  part = target ++ ".part"
              r <- try (do
                exists <- doesFileExist target
                same <- if exists then (== lfBytes lf) <$> getFileSize target else pure False
                if deniedFile src then pure (2 :: Int)
                  else if same then pure 1
                  else copyFile src part >> renameFile part target >> pure 0)
              case r of
                Right 0 -> say ("  copied " <> T.pack target) >> pure (0 :: Int)
                Right 1 -> say ("  already there " <> T.pack target) >> pure 1
                Right _ -> say ("  skipped " <> lfName lf) >> pure 2
                Left (e :: SomeException) ->
                  say ("  FAILED " <> lfName lf <> ": " <> tshow e) >> pure 2
          let flat = concat results
              count n = length (filter (== n) flat)
          tell ("Chat and IM logs: " <> tshow (count 0) <> " copied, " <> tshow (count 1)
                <> " already there, " <> tshow (count 2) <> " not copied. Folder: imported_logs")

  -- teleport history
  step "Teleport history" $ do
    let sel = ticked KTp
        rows = sortOn tpDate (concatMap (faTp . snd) sel)
        path = dir </> "tp_history.txt"
    unless (null sel) $ do
      (eol, existing) <- readLineFile path
      keyedNewestFirst <- forM (reverse rows) $ \r -> do
        reg <- encodeLocale (cleanField (tpRegion r))
        pure (placeKey reg (tpX r) (tpY r) (tpZ r), r)
      let ourKey l = case BS8.split '|' l of
            [reg, sx, sy, sz, _] -> do
              x <- readMaybe (BS8.unpack sx)
              y <- readMaybe (BS8.unpack sy)
              z <- readMaybe (BS8.unpack sz)
              Just (placeKey reg x y z)
            _ -> Nothing
          seen0 = Set.fromList (mapMaybe ourKey existing)
          pick (acc, seen) (k, r) =
            if Set.member k seen then (acc, seen) else (r : acc, Set.insert k seen)
          -- newest first through 'pick' keeps the latest visit of a place; acc ends oldest first
          (keptAsc, _) = foldl' pick ([], seen0) keyedNewestFirst
          room = max 0 (50 - length existing)
          chosen = drop (length keptAsc - room) keptAsc
          hhmm r = let t = T.take 5 (T.drop 11 (tpDate r))
                   in if T.length t == 5 && T.index t 2 == ':' then T.unpack t else "00:00"
          line r = cleanField (tpRegion r) ++ "|" ++ showF (tpX r) ++ "|" ++ showF (tpY r) ++ "|"
                   ++ showF (tpZ r) ++ "|" ++ hhmm r
      newLines <- mapM (encodeLocale . line) chosen
      unless (null chosen) (writeLineFile path eol (newLines ++ existing))
      forM_ chosen $ \r -> say ("  place " <> tpRegion r <> " " <> T.pack (showF (tpX r)) <> "/"
        <> T.pack (showF (tpY r)) <> "/" <> T.pack (showF (tpZ r))
        <> (if tpApprox r then "  (approximate: the source row had no location link)" else ""))
      let approx = length (filter tpApprox chosen)
          bad = sum (map (faTpBad . snd) sel)
      tell ("Teleport history: " <> tshow (length chosen) <> " of " <> tshow (length rows)
            <> " places added"
            <> (if approx > 0 then " (" <> tshow approx <> " with an approximate position)" else "")
            <> (if bad > 0 then "; " <> tshow bad <> " unreadable lines skipped" else "")
            <> ". Our list keeps 50.")

  -- favorites bar
  step "Favorites" $ do
    let sel = ticked KFavs
        rows = concatMap (faFavs . snd) sel
        path = dir </> "favorites.txt"
    unless (null sel) $ do
      (eol, existing) <- readLineFile path
      ours <- mapM SFW.swOwnLine existing   -- as the viewer reads them; the lines themselves stay as they are
      let key n reg = (T.toLower n, T.toLower reg)
          ourKey l = case T.splitOn "\t" l of
            (n : reg : _) -> Just (key n reg)
            _ -> Nothing
          clean = T.pack . cleanField
          keyed = [ (key (clean (frName r)) (clean (frRegion r)), r) | r <- rows ]
          pick (acc, seen) (k, r) =
            if Set.member k seen then (acc, seen) else (r : acc, Set.insert k seen)
          (keptRev, _) = foldl' pick ([], Set.fromList (mapMaybe ourKey ours)) keyed
          chosen = reverse keptRev
          line r = cleanField (frName r) ++ "\t" ++ cleanField (frRegion r) ++ "\t" ++ showF (frX r)
                   ++ "\t" ++ showF (frY r) ++ "\t" ++ showF (frZ r)
      unless (null chosen) (writeLineFile path eol (existing ++ map (TE.encodeUtf8 . T.pack . line) chosen))
      forM_ chosen $ \r -> say ("  favorite " <> frName r <> " (" <> frRegion r <> ")")
      tell ("Favorites: " <> tshow (length chosen) <> " of " <> tshow (length rows) <> " added, bar order kept.")

  -- settings that match
  step "Settings" $ do
    let sel = ticked KSettings
        wanted = Map.toList (Map.fromList
          [ (stOurKey s, s) | (_, a) <- sel, s <- faSettings a ])
        path = dir </> "preferences.txt"
    unless (null sel) $ do
      (eol, existing) <- readLineFile path
      changed <- newIORef existing
      forM_ wanted $ \(ourKey, s) -> do
        ls <- readIORef changed
        value <- encodeLocale (cleanField (stValue s))
        let prefix = BS8.pack (T.unpack ourKey ++ "=")
            old = [ BS.drop (BS.length prefix) l | l <- ls, prefix `BS.isPrefixOf` l ]
            newLine = prefix <> value
            ls' = if null old then ls ++ [newLine]
                  else map (\l -> if prefix `BS.isPrefixOf` l then newLine else l) ls
        writeIORef changed ls'
        say ("  setting " <> ourKey <> ": "
             <> (case old of
                   (o : _) -> T.pack (BS8.unpack o)
                   [] -> "(our default)")
             <> " -> " <> T.pack (cleanField (stValue s)) <> "  (from " <> stTheirKey s <> ")")
      final <- readIORef changed
      unless (null wanted) (writeLineFile path eol final)
      tell ("Settings: " <> tshow (length wanted) <> " brought over"
            <> (if null wanted then "" else " (" <> T.intercalate ", " (map fst wanted) <> ")") <> ".")

  -- login name (never a password)
  step "Login name" $ do
    let names = [ faLoginName a | (_, a) <- ticked KLogin, not (T.null (faLoginName a)) ]
    case names of
      [] -> pure ()
      (n : _) -> do
        BS.writeFile (dir </> importPrefillFile) (TE.encodeUtf8 (n <> "\r\n"))
        forM_ (ticked KLogin) $ \(_, a) ->
          say ("  login name " <> faLoginName a
               <> (if T.null (faGrid a) then "" else "  (grid: " <> faGrid a <> ")"))
        tell ("Login name: \"" <> n <> "\" is filled in when you add an account. No password was kept, copied or logged.")

  forM_ (allAccounts scan) $ \(_, a) -> forM_ (faNotes a) $ \n -> say ("  note: " <> n)
  shown0 <- readIORef shownRef
  when (null shown0) (tell "Nothing was ticked; nothing was changed.")
  say "Not brought over: passwords and login tokens (never kept, copied or logged), caches, graphics and window settings."
  say "Landmarks, inventory, friends, groups and the block list live on the server and arrive at login."
  logLines <- reverse <$> readIORef logRef
  BS.appendFile (dir </> importLogFile) (TE.encodeUtf8 (T.concat (map (<> "\r\n") logLines)))
    `catch` \(_ :: SomeException) -> pure ()
  markImportSeen dir (ieStamp env)
  shown <- reverse <$> readIORef shownRef
  pure (ImportSummary shown (T.pack importLogFile))

