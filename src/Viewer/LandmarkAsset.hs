{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Viewer.LandmarkAsset: which region a landmark of the account points at
-- (Landmarks P4, lane-GUI 2026-12-17).
--
-- A landmark inventory item names an ASSET. The asset is a short text record read over
-- the region's ViewerAsset capability (@?landmark_id=@). It names the region one of two
-- ways: a @region_handle@ line (the region's global position, which MapItemRequest takes),
-- or, as every landmark on the live grid does (r2, 12-17 look lmB: 6 of 6), only
-- @region_id@ + @local_pos@. A region id becomes a handle over UDP (RegionHandleRequest,
-- Viewer.UdpCircuit) in the population loop, once per region per session.
--
-- Asset ids never change, so what a record names is kept on disk (one line per asset,
-- @\<asset uuid\> \<region handle | region uuid\>@, in the per-user folder): an account's
-- landmarks are each read once, ever, not once per session.
--
-- Threads: only the landmark population loop (Viewer.CallbackWiring) calls the IO here.
-- The parse and cache-format functions are pure and total.
module Viewer.LandmarkAsset
  ( -- * Pure
    LandmarkRegion(..)
  , parseLandmarkRegion
  , gridOfRegionHandle
  , landmarkGridKey
  , validAssetId
  , cacheLine
  , parseCacheText
    -- * Disk cache
  , landmarkRegionCachePath
  , loadLandmarkRegionCache
  , appendLandmarkRegionCache
    -- * Fetch
  , FetchOutcome(..)
  , FetchDetail(..)
  , fetchOutcomeRetries
  , fetchLandmarkRegion
  , transportDetail
  , describeFetchDetail
  , bodyHeadForLog
    -- * Region id -> handle waves
  , regionWaveRetrySecs
  , resolveInWaves
  ) where

import Control.Exception (try, fromException, SomeException)
import Control.Monad (unless, when)
import Data.Bits (shiftR, (.&.))
import Data.Char (isHexDigit, isSpace)
import Data.Maybe (fromMaybe)
import Data.Word (Word16, Word64)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Network.HTTP.Types.Status as HT
import Network.HTTP.Types.Header (hContentType)
import qualified Viewer.ReplayHttpClient as HC
import Viewer.HttpThrottle (httpLbsCaptured)
import Viewer.DevRoot (userBaseFile)
import qualified Viewer.SafeFile as SF

-- | The region a landmark asset names.
data LandmarkRegion
  = LmRegionHandle !Word64  -- ^ A @region_handle@ line: the handle itself.
  | LmRegionId !T.Text      -- ^ Only a @region_id@ line: the region's id, lower case, never the null id.
  deriving (Eq, Ord, Show)

-- | The region of a landmark asset body: its @region_handle@ when it has one (no UDP needed),
-- else its @region_id@. Lines are @key value...@ (the first line with the key counts); CR line
-- ends are tolerated. A handle of 0 is not a position; a null, short or non-hex id is not a region.
parseLandmarkRegion :: BS.ByteString -> Maybe LandmarkRegion
parseLandmarkRegion body =
  case (field "region_handle" >>= readHandle, field "region_id" >>= readId) of
    (Just h, _) -> Just (LmRegionHandle h)
    (_, Just r) -> Just (LmRegionId r)
    _           -> Nothing
  where
    field k = case [ rest | l <- BSC.lines body
                          , (key : rest) <- [BSC.words (BSC.filter (/= '\r') l)]
                          , key == k ] of
      ((v : _) : _) -> Just v
      _             -> Nothing
    readId v = let t = T.toLower (T.pack (BSC.unpack v)) in if validAssetId t then Just t else Nothing

-- | A decimal region handle: digits only, above 0, fits 64 bits.
readHandle :: BS.ByteString -> Maybe Word64
readHandle v = case BSC.readInteger v of
  Just (n, trailing)
    | BS.null trailing, n > 0, n < 18446744073709551616 -> Just (fromInteger n)
  _ -> Nothing

-- | Map grid position (region index, 256 m per step) of a region handle.
gridOfRegionHandle :: Word64 -> (Word16, Word16)
gridOfRegionHandle h =
  ( fromIntegral ((h `shiftR` 32) `div` 256)
  , fromIntegral ((h .&. 0xFFFFFFFF) `div` 256) )

-- | The population loop's in-flight key for one grid position.
landmarkGridKey :: (Word16, Word16) -> T.Text
landmarkGridKey (gx, gy) = T.pack (show gx ++ "," ++ show gy)

-- | A UUID-shaped, non-null asset id (it goes into a URL and the cache file). A region id
-- read from a record must pass the same rule.
validAssetId :: T.Text -> Bool
validAssetId t =
  T.length t == 36
    && and [ if i `elem` [8, 13, 18, 23] then c == '-' else isHexDigit c
           | (i, c) <- zip [0 :: Int ..] (T.unpack t) ]
    && T.any (\c -> c /= '0' && c /= '-') t

-- | One cache line (newline included): the asset id, then the handle in decimal or the region id.
cacheLine :: T.Text -> LandmarkRegion -> T.Text
cacheLine assetId r = T.toLower assetId <> " " <> value <> "\n"
  where
    value = case r of
      LmRegionHandle h -> T.pack (show h)
      LmRegionId rid   -> T.toLower rid

-- | The cache file's lines; a malformed line is skipped, a later line wins. An r1 file (handles
-- only) reads unchanged.
parseCacheText :: BS.ByteString -> Map.Map T.Text LandmarkRegion
parseCacheText body = Map.fromList
  [ (T.toLower aid, r)
  | l <- BSC.lines body
  , [a, v] <- [BSC.words (BSC.filter (/= '\r') l)]
  , let aid = T.pack (BSC.unpack a)
        vt = T.toLower (T.pack (BSC.unpack v))
  , validAssetId aid
  , Just r <- [ if validAssetId vt then Just (LmRegionId vt) else LmRegionHandle <$> readHandle v ] ]

-- | @%LOCALAPPDATA%\\OpenGirl\\landmark_regions.txt@ (see "Viewer.DevRoot").
landmarkRegionCachePath :: FilePath
landmarkRegionCachePath = userBaseFile "landmark_regions.txt"

-- | The cached regions; an absent or unreadable file is an empty cache.
loadLandmarkRegionCache :: IO (Map.Map T.Text LandmarkRegion)
loadLandmarkRegionCache = do
  let path = landmarkRegionCachePath
  exists <- SF.doesFileExist path
  if not exists
    then pure Map.empty
    else do
      body <- SF.missOnIOError "LandmarkAsset.load" path BS.empty (BS.readFile path)
      let !m = parseCacheText body
      pure m

-- | Append newly read regions (one write per pass; a failed write costs a re-read next session).
appendLandmarkRegionCache :: [(T.Text, LandmarkRegion)] -> IO ()
appendLandmarkRegionCache [] = pure ()
appendLandmarkRegionCache rows = do
  r <- try (SF.appendText "LandmarkAsset.append" Nothing landmarkRegionCachePath
              (T.concat [ cacheLine a h | (a, h) <- rows ]))
  case r of
    Left (_ :: SomeException) -> pure ()
    Right () -> pure ()

-- | What one asset read came to.
data FetchOutcome
  = LmRegion !LandmarkRegion  -- ^ The record's region (a handle, or an id to resolve over UDP).
  | LmNoRegion                -- ^ 200, but the record has neither a region_handle nor a usable region_id line.
  | LmHttp !Int        -- ^ Any other HTTP status.
  | LmTransport        -- ^ No answer (DNS, connect, timeout). The URL is a capability: never logged.
  deriving (Eq, Show)

-- | Worth asking again on a later pass (server busy / no answer); the rest stay unread this session.
fetchOutcomeRetries :: FetchOutcome -> Bool
fetchOutcomeRetries o = case o of
  LmTransport -> True
  LmHttp st   -> st == 429 || st >= 500
  _           -> False

-- | What the wire said for one read. The loop logs it for the first two reads of a session
-- (the 12-17 lmA look drew no population and its log gave no reason). Never the URL (a capability).
data FetchDetail = FetchDetail
  { fdStatus      :: !Int            -- ^ HTTP status; 0 = no answer
  , fdContentType :: !BS.ByteString  -- ^ Content-Type ("" when absent)
  , fdBytes       :: !Int            -- ^ Body length
  , fdHead        :: !BS.ByteString  -- ^ 'bodyHeadForLog' of the body; with no answer, the error's kind
  } deriving (Eq, Show)

-- | A read that got no answer: only the exception's KIND (its text carries the URL).
transportDetail :: SomeException -> FetchDetail
transportDetail e = FetchDetail 0 BS.empty 0 (BSC.pack kind)
  where
    kind = case fromException e of
      Just (HC.HttpExceptionRequest _ content) -> takeWhile (/= ' ') (show content)
      Just (HC.InvalidUrlException _ _)        -> "InvalidUrl"
      Nothing                                  -> "other"

-- | One log line's worth, e.g. @status=200 type=text/plain bytes=166 head="..."@.
describeFetchDetail :: FetchDetail -> String
describeFetchDetail d
  | fdStatus d == 0 = "no answer (" ++ BSC.unpack (fdHead d) ++ ")"
  | otherwise =
      "status=" ++ show (fdStatus d)
      ++ " type=" ++ (if BS.null (fdContentType d) then "-" else BSC.unpack (bodyHeadForLog (fdContentType d)))
      ++ " bytes=" ++ show (fdBytes d)
      ++ " head=\"" ++ BSC.unpack (fdHead d) ++ "\""

-- | The first 120 characters of a body for a log line: a UUID-shaped run becomes @<uuid>@ (the
-- body's ids stay out of the log), CR / LF / TAB are escaped, any other non-printable is '.'.
bodyHeadForLog :: BS.ByteString -> BS.ByteString
bodyHeadForLog body = BSC.pack (take 120 (escape (maskUuids (BSC.unpack (BS.take 4096 body)))))
  where
    maskUuids s = case splitAt 36 s of
      (a, rest) | length a == 36, uuidShaped a -> "<uuid>" ++ maskUuids rest
      _ -> case s of
             []       -> []
             (c : cs) -> c : maskUuids cs
    uuidShaped a = and [ if i `elem` [8, 13, 18, 23] then c == '-' else isHexDigit c
                       | (i, c) <- zip [0 :: Int ..] a ]
    escape = concatMap $ \c -> case c of
      '\n' -> "\\n"
      '\r' -> "\\r"
      '\t' -> "\\t"
      _ | c >= ' ' && c <= '~' -> [c]
        | otherwise            -> "."

-- | Read one landmark asset over the ViewerAsset capability and take its region.
fetchLandmarkRegion :: HC.Manager -> String -> T.Text -> IO (FetchOutcome, FetchDetail)
fetchLandmarkRegion mgr capUrl assetId = do
  let base = reverse (dropWhile (== '/') (reverse (dropWhile isSpace capUrl)))
  result <- try $ do
    req0 <- HC.parseRequest (base ++ "/?landmark_id=" ++ T.unpack (T.toLower assetId))
    let req = req0
          { HC.method = "GET"
          , HC.responseTimeout = HC.responseTimeoutMicro (15 * 1000000)
          }
    httpLbsCaptured req mgr
  case result of
    Left (e :: SomeException) -> pure (LmTransport, transportDetail e)
    Right resp -> do
      let st = HT.statusCode (HC.responseStatus resp)
          body = LBS.toStrict (HC.responseBody resp)
          !detail = FetchDetail st (fromMaybe BS.empty (lookup hContentType (HC.responseHeaders resp)))
                                (BS.length body) (bodyHeadForLog body)
          outcome | st /= 200 = LmHttp st
                  | otherwise = maybe LmNoRegion LmRegion (parseLandmarkRegion body)
      pure (outcome, detail)

-- | r3: how long to wait before asking a wave of region ids again when NOT ONE of them was
-- answered (seconds, one entry per re-ask): 15 s, then 30 s = at most 3 tries per wave. The 12-17
-- look lmC: the first wave on the login sim (~8 s after the world loaded) got 0 of 4 answers, so
-- the first counts waited for the next pass, 5 minutes later (where all 4 were answered). A wave
-- with any answer is not asked again: its missing ids wait for the next pass, as before.
regionWaveRetrySecs :: [Int]
regionWaveRetrySecs = [15, 30]

-- | Resolve region ids (lower-case UUID text) in waves of at most 4 (at most 4 outstanding): send a
-- wave, wait up to 5 s for its answers, ask a wave with no answer at all again after the
-- 'regionWaveRetrySecs' delays, then the next wave. Stops before each try, and within a delay,
-- once the panel closes. The effects come in as arguments, so the gate drives this loop itself:
--
-- * @send@ sends one request; False = the id was not sent (not a UUID, or the null id).
-- * @sleepMs@ waits that many milliseconds.
-- * @stillOpen@ is the Landmarks panel's open state.
-- * @answers@ reads the answers so far (the reply callback fills them in).
--
-- Returns (requests sent, waves asked again).
resolveInWaves
  :: (T.Text -> IO Bool) -> (Int -> IO ()) -> IO Bool -> IO (Map.Map T.Text Word64)
  -> [T.Text] -> IO (Int, Int)
resolveInWaves send sleepMs stillOpen answers = go 0 0
  where
    go !sent !again [] = pure (sent, again)
    go !sent !again ids = do
      let (wave, rest) = splitAt 4 ids
      r <- tryWave sent again False wave regionWaveRetrySecs
      case r of
        Left done      -> pure done
        Right (s', a') -> go s' a' rest
    tryWave !sent !again retry wave delays = do
      open <- stillOpen
      if not open
        then pure (Left (sent, again))
        else do
          oks <- mapM send wave
          let !sent'  = sent + length (filter id oks)
              !again' = if retry then again + 1 else again
          awaitWave wave (50 :: Int)
          m <- answers
          case delays of
            (d : ds) | or oks && not (any (`Map.member` m) wave) -> do
              waitOpen (d * 1000)
              tryWave sent' again' True wave ds
            _ -> pure (Right (sent', again'))
    awaitWave wave n = do
      m <- answers
      unless (all (`Map.member` m) wave || n <= 0) $
        sleepMs 100 >> awaitWave wave (n - 1)
    waitOpen ms = when (ms > 0) $ do
      open <- stillOpen
      when open $ sleepMs (min 1000 ms) >> waitOpen (ms - 1000)
