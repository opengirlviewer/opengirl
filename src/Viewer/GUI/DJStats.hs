{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}

-- | DJ-panel stream-stats poller.
--
-- Derives Shoutcast/Icecast stats endpoints from the parcel Music URL and
-- polls them asynchronously, updating the 'DJState' IORefs that the DJ dock
-- panel renders. Zero-config: everything is derived from the parcel's current
-- Music URL (host:port), no extra setup required.
--
-- Probe order (fall-through on failure):
--   1. http://host:port/status-json.xsl   (Icecast 2 — JSON)
--   2. http://host:port/7.html            (Shoutcast v1/v2 — CSV in HTML)
--   3. http://host:port/currentsong       (Shoutcast — plain-text title only)
--
-- HTTP is fully async: 'httpGet' forks internally and invokes our handler when
-- the response lands (during the host's @httpUpdate@ pump). We never fork here,
-- and the fall-through chain is implemented by each handler firing the next
-- probe on failure. Parsing is total and exception-guarded so a malformed body
-- can never crash the handler thread.
module Viewer.GUI.DJStats (pollDJStats, maybePollDJStats) where

import Data.IORef
import Data.Char (isDigit, isSpace)
import Data.Text (Text)
import qualified Data.Text as T
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map.Strict as Map
import Text.Read (readMaybe)
import Control.Monad (when, unless)
import Control.Exception (SomeException, try, evaluate)

import System.IO.Unsafe (unsafePerformIO)
import LLCoreHttp.Request (HttpContext, newHttpContext, httpGet, HttpResponse(..))
import LLCoreHttp.Types (hsStatus)
import LLCoreHttp.Options (defaultHttpOptions, HttpOptions(..))
import LLCoreHttp.Headers (emptyHeaders)
import LLCoreHttp.BufferArray (bufferToByteString)

import Viewer.GUI.PanelState
  ( GUIState(..), DJState(..) )
import Viewer.ReplayEgressPolicy (ReplayEgressMode(..), replayEgressMode)

-- | Process-wide HTTP context for DJ stat polls. A TLS manager is expensive to
-- create (connection pools), so we make ONE lazily on first poll and reuse it,
-- rather than threading a context through the main frame loop. (dj-panel 2026-06-21)
{-# NOINLINE djHttpCtx #-}
djHttpCtx :: HttpContext
djHttpCtx = unsafePerformIO newHttpContext

-- | Poll-throttle interval in frames (~15s at 60fps).
pollIntervalFrames :: Int
pollIntervalFrames = 900

-- | Per-probe request timeout in seconds.
djHttpOptions :: HttpOptions
djHttpOptions = defaultHttpOptions { optTimeout = 8 }

-- ============================================================
-- Public entry points
-- ============================================================

-- | Throttled, panel-aware dispatch wrapper. Call once per frame.
--
-- Does nothing unless DJ mode is on (the @"DJ"@ panel-open flag is True).
-- When the parcel Music URL changes, stats are reset and a poll is forced
-- immediately; otherwise polls are throttled to 'pollIntervalFrames' and
-- skipped while a poll is already in flight.
maybePollDJStats :: GUIState -> Int -> IO ()
maybePollDJStats gs frameNum = do
  panels <- readIORef (gsPanelOpen gs)
  case Map.lookup "DJ" panels of
    Just True -> do
      let dj = gsDJ gs
      curUrl  <- statsAddress gs
      lastUrl <- readIORef (djLastUrl dj)
      if curUrl /= lastUrl
        then do
          -- URL changed: reset stats and force an immediate poll.
          atomicWriteIORef (djStatsOk dj) False
          atomicWriteIORef (djListeners dj) (-1)
          atomicWriteIORef (djPeak dj) (-1)
          atomicWriteIORef (djBitrate dj) (-1)
          atomicWriteIORef (djNowPlaying dj) T.empty
          atomicWriteIORef (djLastUrl dj) curUrl
          atomicWriteIORef (djLastPoll dj) frameNum
          pollDJStats gs
        else do
          lastPoll <- readIORef (djLastPoll dj)
          polling  <- readIORef (djPolling dj)
          if not polling && (frameNum - lastPoll) >= pollIntervalFrames
            then do
              atomicWriteIORef (djLastPoll dj) frameNum
              pollDJStats gs
            else pure ()
    _ -> pure ()  -- DJ mode off: do not poll.

-- | The address of the land's station, or "" while music is switched off: off means that the viewer doesn't contact the
-- station, and the numbers come from there too. Music on with volume 0 still shows them.
statsAddress :: GUIState -> IO Text
statsAddress gs = do
  off <- readIORef (gsParcelMusicMuted gs)
  if off then pure T.empty else readIORef (gsParcelMusicURL gs)

-- | Fire the stat-endpoint probes now.
--
-- Reads the parcel Music URL, derives the stats host:port, and starts the
-- Icecast probe. On failure each handler chains to the next probe; the terminal
-- outcome (success or all-failed) always clears 'djPolling'.
-- A replay denies non-local egress: a probe there trips the egress guard and
-- VOIDs the leg (lane-DJ capture 1019_1459), so replay treats stats as unavailable.
pollDJStats :: GUIState -> IO ()
pollDJStats gs = do
  let dj = gsDJ gs
  mode <- replayEgressMode
  urlT <- statsAddress gs
  case if mode == LiveUnrestricted then parseHostPort urlT else Nothing of
    Nothing -> do
      -- Empty or non-http URL: stats unavailable.
      atomicWriteIORef (djStatsOk dj) False
      atomicWriteIORef (djNowPlaying dj) T.empty
      atomicWriteIORef (djListeners dj) (-1)
      atomicWriteIORef (djPeak dj) (-1)
      atomicWriteIORef (djBitrate dj) (-1)
      atomicWriteIORef (djPolling dj) False
    Just base -> do
      atomicWriteIORef (djPolling dj) True
      probeIcecast dj djHttpCtx base

-- ============================================================
-- Probe chain (Icecast -> Shoutcast 7.html -> currentsong)
-- ============================================================

-- | Probe Icecast 2 @/status-json.xsl@. On success commit stats; otherwise
-- fall through to the Shoutcast @7.html@ probe.
probeIcecast :: DJState -> HttpContext -> String -> IO ()
probeIcecast dj ctx base = do
  let url = base ++ "/status-json.xsl"
  fireGet ctx url $ \resp -> do
    mBody <- okBody resp
    parsed <- case mBody of
      Nothing  -> pure Nothing
      Just bs  -> safeParse (parseIcecastJson bs)
    case parsed of
      Just s  -> commitStats dj (T.pack url) s
      Nothing -> probeShoutcast7 dj ctx base

-- | Probe Shoutcast @/7.html@ (CSV in HTML). On success commit stats;
-- otherwise fall through to the @currentsong@ title-only probe.
probeShoutcast7 :: DJState -> HttpContext -> String -> IO ()
probeShoutcast7 dj ctx base = do
  let url = base ++ "/7.html"
  fireGet ctx url $ \resp -> do
    mBody <- okBody resp
    parsed <- case mBody of
      Nothing  -> pure Nothing
      Just bs  -> safeParse (parseShoutcast7 bs)
    case parsed of
      Just s  -> commitStats dj (T.pack url) s
      Nothing -> probeCurrentSong dj ctx base

-- | Probe Shoutcast @/currentsong@ (title only). Terminal probe: on a
-- non-empty title commit a title-only result (counts stay unknown); on any
-- failure mark stats unavailable. Either way clear the in-flight guard.
probeCurrentSong :: DJState -> HttpContext -> String -> IO ()
probeCurrentSong dj ctx base = do
  let url = base ++ "/currentsong"
  fireGet ctx url $ \resp -> do
    mBody <- okBody resp
    title <- case mBody of
      Nothing -> pure T.empty
      Just bs -> safeText (cleanTitle (decodeBody bs))
    if not (T.null title)
      then commitStats dj (T.pack url) (emptyStats { stTitle = title })
      else do
        -- All probes exhausted.
        atomicWriteIORef (djStatsOk dj) False
        atomicWriteIORef (djPolling dj) False

-- | Issue an async GET with our standard options and a body-only handler.
fireGet :: HttpContext -> String -> (HttpResponse -> IO ()) -> IO ()
fireGet ctx url k = do
  _ <- httpGet ctx 0 url djHttpOptions emptyHeaders (\_h resp -> k resp)
  pure ()

-- | Extract the body bytes only if the response is HTTP 200 with a body.
okBody :: HttpResponse -> IO (Maybe ByteString)
okBody resp =
  if hsStatus (hrStatus resp) == 200
    then case hrBody resp of
           Just buf -> Just <$> bufferToByteString buf
           Nothing  -> pure Nothing
    else pure Nothing

-- ============================================================
-- Stats commit
-- ============================================================

-- | Parsed stream stats. Unknown numeric fields are -1; unknown title is "".
data StreamStats = StreamStats
  { stListeners :: !Int
  , stPeak      :: !Int
  , stBitrate   :: !Int
  , stTitle     :: !Text
  }

emptyStats :: StreamStats
emptyStats = StreamStats (-1) (-1) (-1) T.empty

-- | Write a successful poll result into the DJ state and clear the guard.
--
-- The listener counts are this poller's alone — ICY does not carry them — but
-- the TITLE and BITRATE now have a better source when the stream itself is
-- sending in-band metadata: that arrives the instant the track changes,
-- whereas this poll is 15 s behind at best and stale at worst. So when
-- 'djIcyOk' is set, leave those two alone and contribute only the counts.
commitStats :: DJState -> Text -> StreamStats -> IO ()
commitStats dj statsUrl s = do
  icyOk <- readIORef (djIcyOk dj)
  -- Track history (newest first, capped): append when the title actually changes.
  let newTitle = stTitle s
  oldTitle <- readIORef (djNowPlaying dj)
  when (not icyOk && not (T.null newTitle) && newTitle /= oldTitle) $
    modifyIORef' (djTrackHistory dj) (\h -> take 12 (newTitle : h))
  atomicWriteIORef (djListeners dj)  (stListeners s)
  atomicWriteIORef (djPeak dj)       (stPeak s)
  unless icyOk $ do
    atomicWriteIORef (djBitrate dj)    (stBitrate s)
    atomicWriteIORef (djNowPlaying dj) (stTitle s)
  atomicWriteIORef (djStatsOk dj)    True
  atomicWriteIORef (djStatsUrl dj)   statsUrl
  atomicWriteIORef (djPolling dj)    False

-- ============================================================
-- URL parsing: extract scheme://host:port (http only)
-- ============================================================

-- | Parse a parcel Music URL into a normalized @http://host:port@ base
-- (path stripped). Returns 'Nothing' for empty or non-http URLs. Defaults to
-- port 80 when no port is present.
parseHostPort :: Text -> Maybe String
parseHostPort urlT
  | T.null trimmed = Nothing
  | otherwise =
      let lower = T.toLower trimmed
      in if "http://" `T.isPrefixOf` lower
           then buildBase (T.drop 7 trimmed)  -- drop the "http://" prefix
           else Nothing
  where
    trimmed = T.strip urlT

    -- From "host[:port][/path...]" produce "http://host:port".
    buildBase rest =
      let authority = T.takeWhile (\c -> c /= '/' && c /= '?' && c /= '#') rest
          -- Strip any userinfo ("user:pass@host" -> "host").
          hostPort  = case T.breakOnEnd "@" authority of
                        (pre, post) -> if T.null pre then authority else post
          (host, portPart) = T.break (== ':') hostPort
          host' = T.strip host
      in if T.null host'
           then Nothing
           else
             let port = case T.uncons portPart of
                          Just (':', ps) ->
                            let ds = T.takeWhile isDigit ps
                            in if T.null ds then "80" else T.unpack ds
                          _ -> "80"
             in Just ("http://" ++ T.unpack host' ++ ":" ++ port)

-- ============================================================
-- Body parsing
-- ============================================================

-- | Decode a response body to Text (latin1/ASCII-safe; never throws).
decodeBody :: ByteString -> Text
decodeBody = T.pack . BS8.unpack

-- Icecast 2 /status-json.xsl --------------------------------------------------

-- | Hand-rolled extraction from the Icecast @status-json.xsl@ JSON body.
--
-- The top-level shape is @{"icestats":{"source":{...}}}@ where @source@ is
-- either a single object or an array of objects. We scan for the first source
-- object that carries a @listeners@ field and read its numeric/title fields by
-- locating the relevant keys within that object's span. This avoids a hard
-- dependency on a JSON decoder while staying robust to extra/missing fields.
--
-- Succeeds only when a listeners count is found (per spec).
parseIcecastJson :: ByteString -> Maybe StreamStats
parseIcecastJson bs =
  let txt = decodeBody bs
      -- Restrict the scan to the first "source" object's body if we can find
      -- one; otherwise scan the whole document (handles single-object form and
      -- arrays equally — we take the first listeners-bearing region).
      scope = sourceScope txt
  in do
       lis <- jsonInt "listeners" scope
       let pk    = maybe (-1) id (jsonInt "listener_peak" scope)
           br    = maybe (-1) id (jsonInt "bitrate" scope)
           title = firstNonEmpty
                     [ jsonStr "title" scope
                     , jsonStr "yp_currently_playing" scope
                     , jsonStr "server_name" scope ]
       Just (StreamStats lis pk br title)

-- | Narrow a JSON document to the region starting at the first @"source"@ key,
-- so per-source field scans don't accidentally read a sibling/global field. If
-- @source@ is an array, the first element's fields are the earliest matches, so
-- a forward scan from here naturally picks the first source.
sourceScope :: Text -> Text
sourceScope txt =
  case T.breakOn "\"source\"" txt of
    (_, rest) | not (T.null rest) -> rest
    _                             -> txt

-- | Find @"key":<int>@ within a JSON-ish blob and read the integer.
jsonInt :: Text -> Text -> Maybe Int
jsonInt key txt =
  case T.breakOn (keyPat key) txt of
    (_, rest) | not (T.null rest) ->
      let afterKey = T.drop (T.length (keyPat key)) rest
          afterColon = T.dropWhile (\c -> isSpace c || c == ':') afterKey
          -- Value may be a bare number or a quoted number ("128").
          numTxt = T.takeWhile (\c -> isDigit c || c == '-')
                     (T.dropWhile (== '"') afterColon)
      in if T.null numTxt then Nothing else readMaybe (T.unpack numTxt)
    _ -> Nothing

-- | Find @"key":"value"@ within a JSON-ish blob and read the (unescaped)
-- string value. Handles backslash escapes minimally.
jsonStr :: Text -> Text -> Maybe Text
jsonStr key txt =
  case T.breakOn (keyPat key) txt of
    (_, rest) | not (T.null rest) ->
      let afterKey = T.drop (T.length (keyPat key)) rest
          afterColon = T.dropWhile (\c -> isSpace c || c == ':') afterKey
      in case T.uncons afterColon of
           Just ('"', body) -> Just (T.strip (takeJsonString body))
           _                -> Nothing
    _ -> Nothing

-- | The literal @"key"@ pattern for a forward search.
keyPat :: Text -> Text
keyPat key = T.concat ["\"", key, "\""]

-- | Read a JSON string value up to the closing unescaped quote, collapsing
-- common backslash escapes. Operates on the text just past the opening quote.
takeJsonString :: Text -> Text
takeJsonString = go T.empty
  where
    go acc t = case T.uncons t of
      Nothing -> acc
      Just ('"', _)  -> acc                       -- closing quote
      Just ('\\', r) -> case T.uncons r of
        Just (e, r') -> go (T.snoc acc (unesc e)) r'
        Nothing      -> acc
      Just (c, r)    -> go (T.snoc acc c) r

    unesc 'n' = '\n'
    unesc 't' = '\t'
    unesc 'r' = '\r'
    unesc c   = c   -- \" \\ \/ and anything else: keep the literal char

-- Shoutcast /7.html -----------------------------------------------------------

-- | Parse the Shoutcast @7.html@ CSV line.
--
-- Body is HTML wrapping one CSV line, e.g.
-- @\<HTML>\<BODY>12,1,19,500,10,128,Artist - Title\</BODY>\</HTML>@.
-- Fields (0-based): 0=currentlisteners 1=streamstatus 2=peaklisteners
-- 3=maxlisteners 4=uniquelisteners 5=bitrate 6+=songtitle (may contain commas).
-- We strip tags, split into at most 7 fields, and require at least 6 commas
-- (so the listener/bitrate columns exist) for a valid parse.
parseShoutcast7 :: ByteString -> Maybe StreamStats
parseShoutcast7 bs =
  let raw   = T.strip (stripTags (decodeBody bs))
      -- Split on the first 6 commas only; the remainder is the title.
      parts  = splitAtMost 6 ',' raw
  in if length parts < 7
       then Nothing
       else
         let f i = if i < length parts then parts !! i else T.empty
             lis = maybe (-1) id (readIntT (f 0))
             pk  = maybe (-1) id (readIntT (f 2))
             br  = maybe (-1) id (readIntT (f 5))
             title = T.strip (f 6)
         in if lis < 0 && br < 0 && T.null title
              then Nothing   -- nothing usable; let the chain fall through
              else Just (StreamStats lis pk br title)

-- ============================================================
-- Small text helpers
-- ============================================================

-- | Read an integer from trimmed Text (handles leading/trailing spaces).
readIntT :: Text -> Maybe Int
readIntT = readMaybe . T.unpack . T.strip

-- | Strip @\<...\>@ HTML/XML tags from text.
stripTags :: Text -> Text
stripTags = go T.empty
  where
    go acc t = case T.uncons t of
      Nothing -> acc
      Just ('<', r) ->
        let r' = T.drop 1 (T.dropWhile (/= '>') r)  -- skip up to and incl '>'
        in go acc r'
      Just (c, r) -> go (T.snoc acc c) r

-- | Split text on a delimiter into at most @n+1@ fields: the first @n@ splits
-- happen on the delimiter, and the entire remainder (which may itself contain
-- the delimiter) becomes the final field.
splitAtMost :: Int -> Char -> Text -> [Text]
splitAtMost n d = go n
  where
    go k t
      | k <= 0    = [t]
      | otherwise = case T.break (== d) t of
          (before, rest) -> case T.uncons rest of
            Just (_, after) -> before : go (k - 1) after
            Nothing         -> [before]

-- | Clean a plain-text title: strip tags, trim, collapse to single line.
cleanTitle :: Text -> Text
cleanTitle = T.strip . firstLine . stripTags
  where
    firstLine t = T.takeWhile (\c -> c /= '\n' && c /= '\r') t

-- | The first non-empty Text from a list of @Maybe Text@ candidates.
firstNonEmpty :: [Maybe Text] -> Text
firstNonEmpty []           = T.empty
firstNonEmpty (Just t : xs) | not (T.null (T.strip t)) = T.strip t
                            | otherwise                = firstNonEmpty xs
firstNonEmpty (Nothing : xs) = firstNonEmpty xs

-- ============================================================
-- Exception guards (a handler must never crash the thread)
-- ============================================================

-- | Force a pure parse to WHNF inside a try, swallowing any exception.
safeParse :: Maybe StreamStats -> IO (Maybe StreamStats)
safeParse m = do
  r <- try (evaluate (forceStats m)) :: IO (Either SomeException (Maybe StreamStats))
  pure (either (const Nothing) id r)

-- | Force a Text result inside a try, swallowing any exception.
safeText :: Text -> IO Text
safeText t = do
  r <- try (evaluate (forceText t)) :: IO (Either SomeException Text)
  pure (either (const T.empty) id r)

-- | Force the fields of a 'Maybe StreamStats' so lazy parse thunks evaluate
-- now (inside the guard) rather than later at use sites.
forceStats :: Maybe StreamStats -> Maybe StreamStats
forceStats Nothing  = Nothing
forceStats (Just s) =
  stListeners s `seq` stPeak s `seq` stBitrate s `seq`
  forceText (stTitle s) `seq` Just s

-- | Force a Text to WHNF (enough to surface a parse exception).
forceText :: Text -> Text
forceText t = T.length t `seq` t
