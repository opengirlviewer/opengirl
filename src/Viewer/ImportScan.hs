{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | First-launch "bring over from another viewer": the READ side (lane-IMPORT 2026-11-13, owner ask
-- 2026-11-04; scope LocalDir/import/IMPORT_SCOPE_2026-11-13.md, Envy READ OK with 4 changes).
--
-- It looks only at another viewer's USER DATA files under the roaming profile (folder names, chat / IM
-- log files, the teleport-history file, the favorites-bar file, two settings files). The file shapes
-- were learned from data files on disk. Nothing of the other viewer is ever written.
--
-- CREDENTIALS (Envy change C3). No stored password or token is read:
--
--   * 'deniedFile': no @*.dat@ file is ever opened (every read goes through 'readDataFile');
--   * 'credentialKey': the settings reader DROPS, at parse time, every key named like a credential
--     (the login-info key, and any name containing password / token / credential / cookie / auth), so
--     such a value never reaches a result, a log line or a setting of ours. One exception, by
--     position and not by name: the TOP keys of the favorites file are account names and are kept
--     ('parseOwnerMapXml'); only "name" and "slurl" of a bar entry are read from under them;
--   * a login NAME comes from the account FOLDER name alone;
--   * a folder is an account only if it holds a per-account file ('accountMarkerFiles'): nothing in
--     any other folder of the viewer's data root is listed, read or copied.
--
-- THREADS (Envy change C2). 'scanOtherViewers' runs on a worker thread. Every result type here has
-- strict fields and an 'NFData' instance; the worker fully forces the 'ScanResult' ('force') before
-- the one write that publishes it, so the render thread only ever reads finished values. Sole forcer
-- = the worker; nothing it publishes is a thunk.
module Viewer.ImportScan
  ( ViewerKind(..)
  , knownViewers
  , TpRow(..)
  , FavRow(..)
  , LogFile(..)
  , SettingRow(..)
  , FoundAccount(..)
  , FoundViewer(..)
  , ScanResult(..)
  , Xml(..)
  , emptyScan
  , scanOtherViewers
  , importSourceRoot
  , allAccounts
  , credentialKey
  , credentialNamedFile
  , deniedFile
  , readDataFile
  , parseLlsdXml
  , parseTpLine
  , parseSlurl
  , accountLoginName
  , settingValue
  ) where

import Control.DeepSeq (NFData)
import Control.Exception (SomeException, try)
import Control.Monad (filterM, forM)
import qualified Data.ByteString as BS
import Data.Char (digitToInt, isAlpha, isAlphaNum, isDigit, isHexDigit, isLower, isSpace, isUpper, toLower, toUpper)
import Data.List (isInfixOf, sortOn)
import Data.Maybe (catMaybes, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import GHC.Generics (Generic)
import System.Directory (doesDirectoryExist, doesFileExist, getFileSize, listDirectory)
import System.Environment (lookupEnv)
import System.FilePath (takeExtension, (</>))
import Text.Read (readMaybe)

-- | One row of the detector table: the data folder's name under the roaming profile, and the label
-- shown to the person. A viewer gets a row only after its files were SEEN (never from docs alone).
data ViewerKind = ViewerKind
  { vkDir   :: !FilePath
  , vkLabel :: !Text
  } deriving (Eq, Show)

knownViewers :: [ViewerKind]
knownViewers =
  [ ViewerKind "Firestorm_x64" "Firestorm"
  ]

-- | One teleport-history place. 'tpApprox' = the row had no location link, so x / y came from the
-- global position modulo 256 (wrong on regions larger than 256 m; logged as approximate).
data TpRow = TpRow
  { tpRegion :: !Text
  , tpX      :: !Double
  , tpY      :: !Double
  , tpZ      :: !Double
  , tpDate   :: !Text     -- ^ ISO-8601 UTC as written in the file
  , tpApprox :: !Bool
  } deriving (Eq, Show, Generic)
instance NFData TpRow

data FavRow = FavRow
  { frName   :: !Text
  , frRegion :: !Text
  , frX      :: !Double
  , frY      :: !Double
  , frZ      :: !Double
  } deriving (Eq, Show, Generic)
instance NFData FavRow

data LogFile = LogFile
  { lfPath  :: !Text      -- ^ full source path
  , lfName  :: !Text      -- ^ file name
  , lfBytes :: !Integer
  } deriving (Eq, Show, Generic)
instance NFData LogFile

-- | A setting of theirs that has an equal of ours (same meaning, same unit).
data SettingRow = SettingRow
  { stTheirKey :: !Text
  , stOurKey   :: !Text
  , stValue    :: !Text   -- ^ already in OUR preferences.txt form
  } deriving (Eq, Show, Generic)
instance NFData SettingRow

data FoundAccount = FoundAccount
  { faFolder    :: !Text         -- ^ the account folder's name
  , faLoginName :: !Text         -- ^ "First Last", from the folder name only
  , faGrid      :: !Text         -- ^ "" = the viewer's default grid
  , faLogs      :: ![LogFile]
  , faLogBytes  :: !Integer
  , faTp        :: ![TpRow]      -- ^ oldest first
  , faTpBad     :: !Int          -- ^ lines that did not parse
  , faFavs      :: ![FavRow]     -- ^ bar order
  , faSettings  :: ![SettingRow] -- ^ shared + per-account, the later row wins
  , faNotes     :: ![Text]
  } deriving (Eq, Show, Generic)
instance NFData FoundAccount

data FoundViewer = FoundViewer
  { fvLabel    :: !Text
  , fvRoot     :: !Text
  , fvAccounts :: ![FoundAccount]
  } deriving (Eq, Show, Generic)
instance NFData FoundViewer

newtype ScanResult = ScanResult
  { scViewers :: [FoundViewer]
  } deriving (Eq, Show, Generic)
instance NFData ScanResult

{-# INLINE emptyScan #-}
emptyScan :: ScanResult
emptyScan = ScanResult []

-- | Every found account with its viewer, in display order. The position in this list is the
-- account's index for the dialog's tick ids.
{-# INLINE allAccounts #-}
allAccounts :: ScanResult -> [(FoundViewer, FoundAccount)]
allAccounts scan = [ (v, a) | v <- scViewers scan, a <- fvAccounts v ]

-- ---------------------------------------------------------------------------
-- Credential guards (C3)

-- | True for a settings key that must never be read.
{-# INLINE credentialKey #-}
credentialKey :: Text -> Bool
credentialKey key =
  let k = T.toLower key
  in any (`T.isInfixOf` k)
       ["userlogininfo", "password", "token", "credential", "cookie", "auth"]

-- | True for a file that must never be opened.
{-# INLINE deniedFile #-}
deniedFile :: FilePath -> Bool
deniedFile path = map toLower (takeExtension path) == ".dat"

-- | The only file read of this module: refuses 'deniedFile', refuses anything above 16 MB, and
-- returns Nothing on any error. UTF-8, lenient.
{-# INLINE readDataFile #-}
readDataFile :: FilePath -> IO (Maybe Text)
readDataFile path
  | deniedFile path = pure Nothing
  | otherwise = do
      r <- try (do
        exists <- doesFileExist path
        if not exists then pure Nothing else do
          size <- getFileSize path
          if size > 16 * 1024 * 1024 then pure Nothing else
            Just . TE.decodeUtf8With TEE.lenientDecode <$> BS.readFile path)
      pure (either (\e -> const Nothing (e :: SomeException)) id r)

-- ---------------------------------------------------------------------------
-- The settings / favorites file shape: an XML tree of map / array / scalar

data Xml
  = XMap ![(Text, Xml)]
  | XArr ![Xml]
  | XVal !Text !Text      -- ^ tag, text
  deriving (Eq, Show)

data Tok = TOpen !Text | TClose !Text | TEmpty !Text | TText !Text

tokenize :: Text -> [Tok]
tokenize t
  | T.null t = []
  | T.head t == '<' =
      let (inside, rest) = T.breakOn ">" (T.tail t)
          rest' = T.drop 1 rest
          name = T.takeWhile (\c -> not (isSpace c) && c /= '/') (T.dropWhile (== '/') inside)
      in case T.uncons inside of
           Just ('?', _) -> tokenize rest'
           Just ('!', _) -> tokenize rest'
           Just ('/', _) -> TClose name : tokenize rest'
           _ | "/" `T.isSuffixOf` inside -> TEmpty name : tokenize rest'
             | otherwise -> TOpen name : tokenize rest'
  | otherwise =
      let (txt, rest) = T.breakOn "<" t
      in TText txt : tokenize rest

unescapeXml :: Text -> Text
unescapeXml = T.replace "&amp;" "&" . T.replace "&lt;" "<" . T.replace "&gt;" ">"
            . T.replace "&quot;" "\"" . T.replace "&apos;" "'"

dropWs :: [Tok] -> [Tok]
dropWs (TText t : r) | T.all isSpace t = dropWs r
dropWs r = r

-- The Bool: True = the keys of a map opened HERE are names, not settings, and are all kept (only
-- the TOP map of the favorites file, see 'parseOwnerMapXml'). Every map below it drops again.
pValue :: Bool -> [Tok] -> Maybe (Xml, [Tok])
pValue namesHere toks = case dropWs toks of
  TOpen "map" : r -> pMap namesHere [] r
  TOpen "array" : r -> pArr [] r
  TEmpty "map" : r -> Just (XMap [], r)
  TEmpty "array" : r -> Just (XArr [], r)
  TEmpty n : r -> Just (XVal n "", r)
  TOpen n : TText t : TClose n' : r | n == n' -> Just (XVal n (unescapeXml t), r)
  TOpen n : TClose n' : r | n == n' -> Just (XVal n "", r)
  _ -> Nothing

-- A credential-like key's value is parsed (to step over it) and DROPPED here: it is in no result.
pMap :: Bool -> [(Text, Xml)] -> [Tok] -> Maybe (Xml, [Tok])
pMap namesHere acc toks = case dropWs toks of
  TClose "map" : r -> Just (XMap (reverse acc), r)
  TOpen "key" : TText k : TClose "key" : r -> entry (unescapeXml k) r
  TOpen "key" : TClose "key" : r -> entry "" r
  TEmpty "key" : r -> entry "" r
  _ -> Nothing
  where
    entry k r = do
      (v, r') <- pValue False r
      if not namesHere && credentialKey k then pMap namesHere acc r' else pMap namesHere ((k, v) : acc) r'

pArr :: [Xml] -> [Tok] -> Maybe (Xml, [Tok])
pArr acc toks = case dropWs toks of
  TClose "array" : r -> Just (XArr (reverse acc), r)
  r -> do
    (v, r') <- pValue False r
    pArr (v : acc) r'

-- | Parse one settings-shaped file. Credential-like keys are not in the result, at any depth.
{-# INLINE parseLlsdXml #-}
parseLlsdXml :: Text -> Maybe Xml
parseLlsdXml t = case dropWs (tokenize t) of
  TOpen "llsd" : r -> fst <$> pValue False r
  _ -> Nothing

-- The favorites file: its TOP keys are account names ("Name @ Grid"), not settings. A name that
-- happens to contain a credential-like word (Cookie..., Author..., ...token) must not lose its bar,
-- so the top keys alone are kept as they are. Every key BELOW the top is still dropped by
-- 'credentialKey', and 'favoritesByOwner' reads only "name" and "slurl" of each bar entry.
parseOwnerMapXml :: Text -> Maybe Xml
parseOwnerMapXml t = case dropWs (tokenize t) of
  TOpen "llsd" : r -> fst <$> pValue True r
  _ -> Nothing

xmlLookup :: Text -> Xml -> Maybe Xml
xmlLookup k (XMap kvs) = lookup k kvs
xmlLookup _ _ = Nothing

-- | The value text of one setting: top map -> key -> map -> "Value".
{-# INLINE settingValue #-}
settingValue :: Text -> Xml -> Maybe Text
settingValue key top = do
  entry <- xmlLookup key top
  v <- xmlLookup "Value" entry
  case v of
    XVal _ txt -> Just txt
    _ -> Nothing

-- ---------------------------------------------------------------------------
-- Teleport history + location links

-- | Region, x, y, z from a location link: the last four path segments, the region percent-decoded.
{-# INLINE parseSlurl #-}
parseSlurl :: Text -> Maybe (Text, Double, Double, Double)
parseSlurl slurl =
  let segs = filter (not . T.null) (T.splitOn "/" (T.takeWhile (/= '?') slurl))
  in case reverse segs of
       (zs : ys : xs : reg : _ : _) -> do
         x <- readNum xs
         y <- readNum ys
         z <- readNum zs
         let region = percentDecode reg
         if T.null (T.strip region) then Nothing else Just (T.strip region, x, y, z)
       _ -> Nothing

readNum :: Text -> Maybe Double
readNum t =
  let s = T.unpack (T.strip t)
      s' = case s of
             ('-' : '.' : r) -> "-0." ++ r
             ('.' : r) -> "0." ++ r
             _ -> s
      s'' = if not (null s') && last s' == '.' then s' ++ "0" else s'
  in readMaybe s''

percentDecode :: Text -> Text
percentDecode = TE.decodeUtf8With TEE.lenientDecode . BS.pack . go . T.unpack . T.replace "+" " "
  where
    go ('%' : a : b : r)
      | isHexDigit a && isHexDigit b = fromIntegral (digitToInt a * 16 + digitToInt b) : go r
    go (c : r) = BS.unpack (TE.encodeUtf8 (T.singleton c)) ++ go r
    go [] = []

-- | A quoted string field @'name':'...'@ of a history line; @\\'@ and @\\\\@ unescaped.
quotedField :: Text -> Text -> Maybe Text
quotedField name line =
  let (_, rest) = T.breakOn ("'" <> name <> "':'") line
  in if T.null rest then Nothing
     else Just (T.pack (unq (T.unpack (T.drop (T.length name + 4) rest))))
  where
    unq ('\\' : c : r) = c : unq r
    unq ('\'' : _) = []
    unq (c : r) = c : unq r
    unq [] = []

-- | One line of the other viewer's teleport-history file.
{-# INLINE parseTpLine #-}
parseTpLine :: Text -> Maybe TpRow
parseTpLine line = do
  title <- quotedField "title" line
  let slurl = maybe "" id (quotedField "slurl" line)
      date = let (_, r) = T.breakOn "'date':d\"" line
             in T.takeWhile (/= '"') (T.drop 9 r)
      titleRegion = let (before, after) = T.breakOnEnd ", " title
                    in if T.null before then T.strip title else T.strip after
  case parseSlurl slurl of
    Just (region, x, y, z) -> Just (TpRow region x y z date False)
    Nothing -> do
      let (_, r) = T.breakOn "'global_pos':[" line
          nums = map (readNum . T.dropWhile (== 'r') . T.strip)
                     (T.splitOn "," (T.takeWhile (/= ']') (T.drop 14 r)))
      case nums of
        [Just gx, Just gy, Just gz] | not (T.null titleRegion) ->
          Just (TpRow titleRegion (mod256 gx) (mod256 gy) gz date True)
        _ -> Nothing
  where
    mod256 v = v - 256 * fromIntegral (floor (v / 256) :: Integer)

-- ---------------------------------------------------------------------------
-- Accounts

-- | "first_last" or "first_last.grid" -> ("First Last", grid). From the folder name only.
{-# INLINE accountLoginName #-}
accountLoginName :: Text -> (Text, Text)
accountLoginName folder =
  let (base, gridPart) = T.breakOn "." folder
      cap w = case T.uncons w of
        Just (c, r) -> T.cons (toUpper c) r
        Nothing -> w
      name = T.unwords (map cap (filter (not . T.null) (T.splitOn "_" base)))
  in (name, T.drop 1 gridPart)

-- | Lower case, spaces as underscores, a trailing "_resident" removed: for matching a favorites-bar
-- owner ("Name @ Grid") to an account folder.
normName :: Text -> Text
normName n =
  let k = T.intercalate "_" (T.words (T.toLower (T.map (\c -> if c == '_' then ' ' else c) n)))
  in maybe k id (T.stripSuffix "_resident" k)

sharedSettingRows :: Xml -> [SettingRow]
sharedSettingRows top = catMaybes
  [ do v <- settingValue "RenderFarClip" top
       d <- readNum v
       -- 512 = the top of OUR draw-distance slider (GUI/Panels.hs, SliderFloat 6001); a larger
       -- value of theirs would sit above anything our own Preferences can set.
       let clamped = max 32 (min 512 d) :: Double
       Just (SettingRow "RenderFarClip" "DrawDistance" (T.pack (show (realToFrac clamped :: Float))))
  ]

accountSettingRows :: Xml -> [SettingRow]
accountSettingRows top = catMaybes
  [ do v <- settingValue "DoNotDisturbModeResponse" top
       let oneLine = T.strip (T.map (\c -> if c == '\n' || c == '\r' then ' ' else c) v)
       if T.null oneLine then Nothing
         else Just (SettingRow "DoNotDisturbModeResponse" "BusyMessage" oneLine)
  ]

favoritesByOwner :: Xml -> [(Text, [FavRow])]
favoritesByOwner (XMap owners) =
  [ (normName (fst (T.breakOn " @ " owner)), mapMaybe fav items)
  | (owner, XArr items) <- owners ]
  where
    fav item = do
      XVal _ name <- xmlLookup "name" item
      XVal _ slurl <- xmlLookup "slurl" item
      (region, x, y, z) <- parseSlurl slurl
      if T.null (T.strip name) then Nothing else Just (FavRow (T.strip name) region x y z)
favoritesByOwner _ = []

notLogFile :: FilePath -> Bool
notLogFile name = map toLower name `elem` ["teleport_history.txt", "typed_locations.txt"]

-- | Envy 11-14, C5: a file whose NAME says login data is never listed or copied as a log, whatever
-- its extension says (the window promises that login data is never kept, copied or logged).
-- The file NAME only, never its folder, case-blind. Envy 11-14, D2: the long words (password,
-- passwd, credential) match anywhere in the name; the short ones match as WHOLE WORDS only. The
-- lower-cased name is split on anything that is not a letter or a digit, and a piece matches when
-- it IS key, token, session, login, secret or cookie, or one of those + "s". So "API KEY.txt" and
-- "auth_token.txt" are held back; "Mikey.txt", "monkey business.txt" and "Tokenizer.txt" are not.
-- The cost that is left: a chat log named "Sessions with Bob.txt" is held back ("sessions" is a
-- whole word); the account's note line counts those files, so nothing is dropped without a word.
-- Envy 11-14, D5: before the lower-casing a word also ends at a lower->Upper change and at a
-- letter<->digit change, so "SessionCookie.txt", "key2.txt" and "myLogin2.txt" are held back too
-- (a rule that exists to hold login files back must not miss them by a spelling habit). A run of
-- capitals stays one word: "KEYS.txt" is held, "KEYNOTE.txt" is one piece and is not.
-- Envy 11-14, D6: a word also ends between two capitals when the second capital is followed by a
-- lower-case letter, so "APIKey.txt" (API + Key), "OAuthToken.txt" (O + Auth + Token) and
-- "MyAPIKeys.txt" are held back. The pieces of the D5 split still count beside the pieces of the
-- D6 split: D6 alone would cut "KEYs.txt" into KE + Ys and let it through, and no name that D5
-- held may stop being held.
{-# INLINE credentialNamedFile #-}
credentialNamedFile :: FilePath -> Bool
credentialNamedFile name =
  let n = map toLower name
      pieces = concatMap (\d6 -> words (map toLower (wordBreaks d6 name))) [False, True]
      -- a blank for every character that is not a letter or a digit, a blank at each D5 change,
      -- and (only when d6 is set) a blank at each D6 change
      wordBreaks d6 (c : d : rest)
        | not (isAlphaNum c) = ' ' : wordBreaks d6 (d : rest)
        | (isLower c && isUpper d) || (isAlpha c && isDigit d) || (isDigit c && isAlpha d)
            || (d6 && isUpper c && isUpper d && any isLower (take 1 rest)) =
            c : ' ' : wordBreaks d6 (d : rest)
        | otherwise = c : wordBreaks d6 (d : rest)
      wordBreaks _ [c] = [if isAlphaNum c then c else ' ']
      wordBreaks _ [] = []
      shortWords = ["key", "token", "session", "login", "secret", "cookie"]
  in any (`isInfixOf` n) ["password", "passwd", "credential"]
     || any (\p -> p `elem` shortWords || p `elem` map (++ "s") shortWords) pieces

-- | The per-account files SEEN in an account folder. A folder under a viewer's data root counts as
-- an account only if it holds at least one of them. Any other folder there (whatever a viewer keeps
-- beside its accounts) is not offered as an account, gets no login name, and none of its files is
-- listed, read or copied.
accountMarkerFiles :: [FilePath]
accountMarkerFiles =
  ["settings_per_account.xml", "teleport_history.txt", "typed_locations.txt", "conversation.log"]

scanAccount :: [SettingRow] -> [(Text, [FavRow])] -> FilePath -> FilePath -> IO (Maybe FoundAccount)
scanAccount shared favs root folder = do
  let dir = root </> folder
      (loginName, grid) = accountLoginName (T.pack folder)
  names <- either (\e -> const [] (e :: SomeException)) id <$> try (listDirectory dir)
  files <- filterM (\n -> doesFileExist (dir </> n)) names
  if not (any ((`elem` accountMarkerFiles) . map toLower) files) then pure Nothing else do
    let logShaped n = not (deniedFile n) && not (notLogFile n)
                      && (map toLower (takeExtension n) == ".txt" || map toLower n == "conversation.log")
        isLog n = logShaped n && not (credentialNamedFile n)
        heldBack = length (filter (\n -> logShaped n && credentialNamedFile n) files)
    logs <- forM (sortOn (map toLower) (filter isLog files)) $ \n -> do
      size <- either (\e -> const 0 (e :: SomeException)) id <$> try (getFileSize (dir </> n))
      pure (LogFile (T.pack (dir </> n)) (T.pack n) size)
    tpText <- readDataFile (dir </> "teleport_history.txt")
    let tpLines = maybe [] (filter (not . T.null . T.strip) . T.lines) tpText
        tpParsed = map parseTpLine tpLines
        tpRows = catMaybes tpParsed
    perAccount <- readDataFile (dir </> "settings_per_account.xml")
    let perXml = perAccount >>= parseLlsdXml
        acctRows = maybe [] accountSettingRows perXml
        customLogs = perXml >>= settingValue "InstantMessageLogPath"
        notes = [ "This account keeps its logs in a folder it chose itself (" <> p
                  <> "). Only the standard folder was looked at."
                | Just p <- [customLogs], not (T.null (T.strip p)) ]
                ++ [ T.pack (show heldBack) <> (if heldBack == 1 then " file is" else " files are")
                     <> " not brought over: the name looks like login data."
                   | heldBack > 0 ]
        myFavs = concat [ rows | (owner, rows) <- favs, owner == normName (fst (T.breakOn "." (T.pack folder))) ]
    pure (Just FoundAccount
      { faFolder = T.pack folder
      , faLoginName = loginName
      , faGrid = grid
      , faLogs = logs
      , faLogBytes = sum (map lfBytes logs)
      , faTp = tpRows
      , faTpBad = length tpParsed - length tpRows
      , faFavs = myFavs
      , faSettings = shared ++ acctRows
      , faNotes = notes
      })

scanViewer :: FilePath -> ViewerKind -> IO (Maybe FoundViewer)
scanViewer base kind = do
  let root = base </> vkDir kind
  present <- doesDirectoryExist root
  if not present then pure Nothing else do
    names <- either (\e -> const [] (e :: SomeException)) id <$> try (listDirectory root)
    dirs <- filterM (\n -> doesDirectoryExist (root </> n)) names
    let accountDirs = sortOn (map toLower)
          [ n | n <- dirs, map toLower n `notElem` ["logs", "user_settings"] ]
    sharedText <- readDataFile (root </> "user_settings" </> "settings.xml")
    favText <- readDataFile (root </> "user_settings" </> "stored_favorites.xml")
    let shared = maybe [] sharedSettingRows (sharedText >>= parseLlsdXml)
        favs = maybe [] favoritesByOwner (favText >>= parseOwnerMapXml)
    accounts <- catMaybes <$> mapM (scanAccount shared favs root) accountDirs
    pure $ if null accounts then Nothing
           else Just (FoundViewer (vkLabel kind) (T.pack root) accounts)

-- | Where other viewers keep their data: the roaming profile. @OPENGIRL_IMPORT_ROOT@ points the scan
-- at another folder instead (the selftest and the fleet test use a synthetic tree).
{-# INLINE importSourceRoot #-}
importSourceRoot :: IO (Maybe FilePath)
importSourceRoot = do
  override <- lookupEnv "OPENGIRL_IMPORT_ROOT"
  case override of
    Just p | not (null p) -> pure (Just p)
    _ -> do
      appData <- lookupEnv "APPDATA"
      pure (case appData of
        Just p | not (null p) -> Just p
        _ -> Nothing)

-- | Look for every known viewer's data folder under @base@. Read-only. Never throws.
{-# INLINE scanOtherViewers #-}
scanOtherViewers :: FilePath -> IO ScanResult
scanOtherViewers base = do
  r <- try (catMaybes <$> mapM (scanViewer base) knownViewers)
  pure (ScanResult (either (\e -> const [] (e :: SomeException)) id r))
