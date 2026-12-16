{-# LANGUAGE BangPatterns        #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Viewer.ReplayAssets — hermetic replay bundles: the per-capture asset store,
-- the replay-mode consult order, and the loud-miss witness.
--
-- == The failure this exists to kill
--
-- A replay that cannot serve an asset locally has, until now, fallen through to
-- one of two places, both silent:
--
--   1. a LIVE HTTP fetch — which in replay mode is intercepted and turned into a
--      synthetic 404, so the asset simply never arrives; or
--   2. the on-disk asset cache (@cache\/textures@, @cache\/meshes@) — which
--      "works" right up until "Viewer.DiskCacheCap" 's 35 GB LRU evicts the very
--      bytes the capture depends on, at which point the same replay of the same
--      file starts rendering a different scene.
--
-- Both present as an unfixed VISUAL BUG. A missing mesh looks exactly like a
-- decode regression; a missing texture looks exactly like a residency bug. The
-- whole point of a deterministic replay is that a difference between two runs is
-- attributable to the code change under test — a silent asset hole destroys that
-- property while looking like evidence FOR a regression. Hence: every asset a
-- replay cannot serve locally prints a witness line, and the witness is not
-- rate-limited into invisibility.
--
-- == Consult order (replay mode)
--
-- @capture's canned HTTP response → bundle dir → disk cache → LOUD MISS@
--
-- Disk is LAST deliberately. It is the mortal tier: serving from it hides a hole
-- in the bundle until the day the LRU reclaims the file. The bundle
-- (@\<capture\>.assets\/@) is pinned by construction — "Viewer.DiskCacheCap"
-- walks only the cache root it is handed (@cache@), and the bundle lives beside
-- the capture, so nothing in the eviction policy can reach it.
--
-- == What is NOT captured, and why the bundle is needed at all
--
-- Two classes of asset are absent from a @.nrpcap@ by construction:
--
--   * anything the session already had on disk when it was captured — the cache
--     hit short-circuits before the HTTP tee ever runs; and
--   * anything the mesh-worker process fetched — a SEPARATE process whose
--     fetches are deliberately outside the capture hooks.
--
-- The vacuum ("Viewer.AssetVacuum") fills both gaps into the bundle.
module Viewer.ReplayAssets
  ( -- * Asset classes
    AssetClass(..)
  , assetClassTag
  , assetClassExt
    -- * URL classification (pure)
  , classifyAssetUrl
    -- * Bundle store
  , getBundleDir
  , bundlePathFor
  , manifestSuffix
  , getManifestPath
  , lookupBundleAsset
  , bundleHas
  , storeBundleAsset
    -- * Replay consult order
  , resolveCapturedAsset
    -- * Loud-miss witness
  , noteReplayMiss
  , replayMissTotal
  , bundleServeCount
  ) where

import Viewer.LaunchManifest (redactCapUrl)
import           Control.Exception       (SomeException, evaluate, try)
import           Control.Monad           (when)
import           Data.Char               (isHexDigit)
import           Data.IORef
import           Data.List               (isPrefixOf)
import qualified Data.ByteString         as BS
import           Foreign                 (Ptr, mallocBytes, castPtr)
import           Data.Word               (Word8)
import qualified Data.ByteString.Internal as BSI
import           System.Environment      (lookupEnv)
import           System.FilePath         ((</>), (<.>))
import           System.IO               ( IOMode(ReadMode), withBinaryFile, hFileSize
                                         , hGetBuf, hFlush, stdout )
import           System.IO.Unsafe        (unsafePerformIO)

import           LLCommon.OffHeapGauge   (trackOffHeapSite, OffHeapSite(..))
import qualified LLCommon.UUID           as U   -- [M6k-W2b] capture-limited asset note
import qualified Viewer.NetworkReplay    as NetReplay
import qualified Viewer.SafeFile         as SF   -- [SAFEFILE] storeBundleAsset off unsafe calls

-- ---------------------------------------------------------------------------
-- asset classes
-- ---------------------------------------------------------------------------

-- | The asset classes a replay can be asked to serve. The class determines the
-- bundle filename extension and appears in the witness line, so a @[REPLAY-MISS]@
-- sweep can be bucketed without re-parsing URLs.
--
-- 'ACSculpt' and 'ACBake' both ride the GetTexture\/bake-texture endpoints and
-- their bytes are J2C exactly like 'ACTex' — they are separate classes because
-- the CONSUMER differs, and knowing which consumer starved is the diagnostic.
data AssetClass
  = ACTex        -- ^ GetTexture @?texture_id=@ — J2C
  | ACMesh       -- ^ GetMesh2 @?mesh_id=@
  | ACSculpt     -- ^ sculpt map: a J2C fetched through GetTexture by "Viewer.SculptCache"
  | ACAnim       -- ^ ViewerAsset @?animatn_id=@
  | ACBake       -- ^ bake-texture @\/texture\/\<agent\>\/\<slot\>\/\<uuid\>@ — J2C
  | ACHttp       -- ^ anything else routed through the capture wrapper
  deriving (Eq, Ord, Show)

{-# INLINE assetClassTag #-}
assetClassTag :: AssetClass -> String
assetClassTag c = case c of
  ACTex    -> "tex"
  ACMesh   -> "mesh"
  ACSculpt -> "sculpt"
  ACAnim   -> "anim"
  ACBake   -> "bake"
  ACHttp   -> "http"

-- | Bundle filename extension for a class (no leading dot).
{-# INLINE assetClassExt #-}
assetClassExt :: AssetClass -> String
assetClassExt c = case c of
  ACTex    -> "j2c"
  ACMesh   -> "mesh"
  ACSculpt -> "sculpt"
  ACAnim   -> "anim"
  ACBake   -> "bake.j2c"
  ACHttp   -> "http"

-- | Extensions to try, in order, when READING a class from the bundle.
--
-- A sculpt map and a texture are the same bytes fetched from the same endpoint;
-- whichever consumer vacuumed it first names the file. Reading accepts both so a
-- bundle built from a texture-side enumeration still serves the sculpt path (and
-- vice versa) instead of reporting a hole that is not one.
--
-- @bake.j2c@ is accepted for 'ACTex' for the same reason, one step removed: an
-- avatar's baked TE uuids are admitted into the ordinary scene-reference texture
-- set by the collect fold, so the SAME uuid can be asked for as a plain texture
-- by one consumer and as a bake by another. Only the bake endpoint can actually
-- serve those bytes (the query form 403s — MEASURED 2026-08-02), so the file on
-- disk is always the @.bake.j2c@ one; without this line the texture-side consumer
-- would report a bundle hole while the bytes sat right next to it under the other
-- extension.
{-# INLINE readExts #-}
readExts :: AssetClass -> [String]
readExts ACSculpt = ["sculpt", "j2c"]
readExts ACTex    = ["j2c", "sculpt", "bake.j2c"]
readExts ACBake   = ["bake.j2c", "j2c"]
readExts c        = [assetClassExt c]

-- ---------------------------------------------------------------------------
-- URL classification (pure — the unit-testable core)
-- ---------------------------------------------------------------------------

-- | Classify an asset-fetch URL into @(class, uuid)@.
--
-- Two URL shapes exist on Agni and both are handled:
--
--   * query form — @\<capBase\>\/?texture_id=\<uuid\>@, likewise @mesh_id@,
--     @animatn_id@. This is what "Viewer.TextureCache", "Viewer.MeshCache",
--     "Viewer.SculptCache" and "Viewer.AnimationCache" construct.
--   * bake path form — @\<host\>\/texture\/\<agentUuid\>\/\<slot\>\/\<uuid\>@,
--     issued by the baked-avatar-texture path. The asset id is the LAST segment;
--     the first is the AGENT, and keying on it would collide every slot of one
--     avatar onto a single bundle entry.
--
-- 'Nothing' for anything else (seed-cap POSTs, inventory, EQG long-poll) — those
-- are 'ACHttp' at the call site and are served from the canned capture only.
--
-- Total and pure: this is the function the property test pins.
{-# INLINE classifyAssetUrl #-}
classifyAssetUrl :: String -> Maybe (AssetClass, String)
classifyAssetUrl url = case queryForm markers of
    Just r  -> Just r
    Nothing -> bakeForm
  where
    markers =
      [ ("?texture_id=", ACTex)
      , ("?mesh_id=",    ACMesh)
      , ("?animatn_id=", ACAnim)
      ]

    queryForm [] = Nothing
    queryForm ((m, cls) : rest) = case breakOn m url of
      Just after ->
        let uuid = takeWhile (/= '&') after
        in if looksLikeUuid uuid then Just (cls, uuid) else Nothing
      Nothing -> queryForm rest

    -- @/texture/<agent>/<slot>/<uuid>@ — take the last segment, and only when the
    -- path actually has the 3 segments after "/texture/" (a 2-segment variant
    -- would put the AGENT id in the last slot and silently mis-key the bundle).
    bakeForm = case breakOn "/texture/" url of
      Nothing -> Nothing
      Just after ->
        let segs = splitOn '/' (takeWhile (/= '?') after)
        in case segs of
             [_agent, _slot, assetId] | looksLikeUuid assetId -> Just (ACBake, assetId)
             _ -> Nothing

-- | Substring search returning the remainder AFTER the first match.
{-# INLINE breakOn #-}
breakOn :: String -> String -> Maybe String
breakOn pat = go
  where
    go [] = Nothing
    go s@(_ : rest)
      | pat `isPrefixOf` s = Just (drop (length pat) s)
      | otherwise          = go rest

{-# INLINE splitOn #-}
splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
  (a, [])       -> [a]
  (a, _ : rest) -> a : splitOn c rest

-- | Canonical SL UUID text form: 8-4-4-4-12 hex with dashes.
--
-- Checked rather than assumed because the uuid becomes a FILENAME. A malformed
-- id must not be able to write outside the bundle directory.
{-# INLINE looksLikeUuid #-}
looksLikeUuid :: String -> Bool
looksLikeUuid s =
  length s == 36
  && all okAt (zip [0 :: Int ..] s)
  where
    okAt (i, ch)
      | i == 8 || i == 13 || i == 18 || i == 23 = ch == '-'
      | otherwise                               = isHexDigit ch

-- ---------------------------------------------------------------------------
-- bundle directory
-- ---------------------------------------------------------------------------

-- | Resolved once. 'Nothing' means "no bundle for this process" — replay serves
-- canned-only and the vacuum has nowhere to write.
{-# NOINLINE bundleDirRef #-}
bundleDirRef :: IORef (Maybe (Maybe FilePath))
bundleDirRef = unsafePerformIO (newIORef Nothing)

-- | The bundle directory for this process: @\<capturePath\>.assets@.
--
-- Resolution order — replay capture, then the capture being WRITTEN (so a
-- capture session can vacuum straight into the bundle its own replay will read),
-- then an explicit override. All three name a directory OUTSIDE @cache\/@, which
-- is what makes the bundle un-evictable: 'Viewer.DiskCacheCap.walkCache' only
-- ever descends the cache root it was handed.
getBundleDir :: IO (Maybe FilePath)
getBundleDir = do
  cached <- readIORef bundleDirRef
  case cached of
    Just v  -> pure v
    Nothing -> do
      mCap <- NetReplay.getReplayCapturePath
      mNet <- lookupEnv "OPENGIRL_NETCAPTURE_PATH"
      mDir <- lookupEnv "OPENGIRL_VACUUM_DIR"
      let v = case (mDir, mCap, mNet) of
                (Just d, _, _)       -> Just d
                (_, Just p, _)       -> Just (p ++ ".assets")
                (_, _, Just p)       -> Just (p ++ ".assets")
                _                    -> Nothing
      -- Fully forced BEFORE publish: readers on other threads (fetchers, the
      -- off-render meshLodWorker in replay) only ever see an evaluated path, never
      -- a shared thunk. Same value as before; only when it is evaluated moves.
      _ <- evaluate (maybe () (foldr seq ()) v)
      writeIORef bundleDirRef (Just v)
      pure v

{-# INLINE bundlePathFor #-}
bundlePathFor :: FilePath -> AssetClass -> String -> FilePath
bundlePathFor dir cls uuid = dir </> uuid <.> assetClassExt cls

-- | @\<capture\>.assets.manifest@ — the sibling of the bundle directory, not a
-- file INSIDE it, so a @rm -r *.assets@ that reclaims bundle bytes still leaves
-- the record of what the session referenced.
getManifestPath :: IO (Maybe FilePath)
getManifestPath = do
  mCap <- NetReplay.getReplayCapturePath
  mNet <- lookupEnv "OPENGIRL_NETCAPTURE_PATH"
  case (mCap, mNet) of
    (Just p, _) -> pure (Just (p ++ manifestSuffix))
    (_, Just p) -> pure (Just (p ++ manifestSuffix))
    _ -> do
      mDir <- getBundleDir
      pure (fmap (</> "manifest.txt") mDir)

-- | Read an asset from the bundle. Off-heap like every other asset read on this
-- path, so bundle hits do not move the GHC-heap pressure a disk hit would not.
lookupBundleAsset :: AssetClass -> String -> IO (Maybe BS.ByteString)
lookupBundleAsset cls uuid
  | not (looksLikeUuid uuid) = pure Nothing
  | otherwise = do
      mDir <- getBundleDir
      case mDir of
        Nothing  -> pure Nothing
        Just dir -> tryExts dir (readExts cls)
  where
    tryExts _ [] = pure Nothing
    tryExts dir (e : rest) = do
      let p = dir </> uuid <.> e
      -- [FRZFIX R1] SF.doesFileExist: a SAFE GetFileAttributesW. directory's doesFileExist is an unsafe
      -- CreateFileW that held a GC sync for seconds on the fetch threads (FRZ40 ADDENDUM 2, 2026-11-11).
      ok <- SF.doesFileExist p
      if not ok
        then tryExts dir rest
        else do
          r <- try (readFileOffHeapLocal p) :: IO (Either SomeException BS.ByteString)
          case r of
            Right b | BS.length b > 0 -> do
              _ <- atomicModifyIORef' bundleServeRef (\x -> (x + 1, ()))
              pure (Just b)
            _ -> tryExts dir rest

-- | Presence check only — no read. The vacuum asks this for every enumerated
-- asset before fetching, and reading each one to answer it would pull the whole
-- multi-GB bundle through memory just to compute a skip list.
bundleHas :: AssetClass -> String -> IO Bool
bundleHas cls uuid
  | not (looksLikeUuid uuid) = pure False
  | otherwise = do
      mDir <- getBundleDir
      case mDir of
        Nothing  -> pure False
        Just dir -> anyExists [ dir </> uuid <.> e | e <- readExts cls ]
  where
    anyExists []       = pure False
    anyExists (p : ps) = do
      ok <- SF.doesFileExist p   -- [FRZFIX R1] safe, as in lookupBundleAsset
      if ok then pure True else anyExists ps

-- | Write an asset into the bundle. Returns False when there is no bundle dir or
-- the write failed; the caller decides whether that is fatal (for the vacuum it
-- is a per-asset failure, never a session abort).
storeBundleAsset :: AssetClass -> String -> BS.ByteString -> IO Bool
storeBundleAsset cls uuid bytes
  | not (looksLikeUuid uuid) = pure False
  | BS.null bytes            = pure False
  | otherwise = do
      mDir <- getBundleDir
      case mDir of
        Nothing  -> pure False
        Just dir -> do
          _ <- try (SF.createDirectoryIfMissing dir) :: IO (Either SomeException ())
          r <- try (SF.writeStrict "ReplayAssets.storeBundleAsset" (bundlePathFor dir cls uuid) bytes)
                 :: IO (Either SomeException ())
          pure (either (const False) (const True) r)

-- | Whole-file read into C-malloced memory, charged to the disk-read gauge site.
--
-- Local rather than 'Viewer.HttpThrottle.readFileOffHeap' because HttpThrottle
-- imports THIS module for the replay consult order; taking the dependency the
-- other way would close a cycle.
readFileOffHeapLocal :: FilePath -> IO BS.ByteString
readFileOffHeapLocal path = withBinaryFile path ReadMode $ \h -> do
  size <- hFileSize h
  let n = fromIntegral size
  if n <= 0
    then pure BS.empty
    else do
      buf <- mallocBytes n :: IO (Ptr Word8)
      actual <- hGetBuf h buf n
      fp <- trackOffHeapSite SiteDiskRead n n buf
      pure $! BSI.fromForeignPtr fp 0 actual

-- ---------------------------------------------------------------------------
-- consult order
-- ---------------------------------------------------------------------------

-- | Tiers 1-2 of the replay consult order: the capture's canned HTTP response,
-- then the bundle. SILENT — it reports absence by returning 'Nothing' and never
-- prints, because the caller may still have a disk tier to try. Emitting the
-- witness here would make every disk-served asset look like a hole.
--
-- A canned NON-2xx response falls through rather than being replayed as the
-- failure it was. Two reasons, and only the first is speculative: a 403 may have
-- been the CDN rate limiter (the class named in "Viewer.HttpThrottle"), in which
-- case the vacuum will since have fetched the asset into the bundle and the right
-- answer is the bytes; and even when it was permanent, falling through costs one
-- map lookup and produces a witness line, whereas replaying the 403 produces a
-- silent absence. MEASURED on the 2026-08-01 london capture: of its 42 non-2xx
-- responses (6 distinct texture uuids) all 6 still 403 to a fresh capless GET, so
-- for THAT capture the fall-through ends in an honest @[REPLAY-MISS]@ — which is
-- the correct outcome, and is exactly what replaying the 403 would have hidden.
resolveCapturedAsset :: AssetClass -> String -> String -> IO (Maybe BS.ByteString)
resolveCapturedAsset cls uuid url = do
  mCanned <- NetReplay.lookupReplayHttpResponse url
  case mCanned of
    Just (status, _ctype, body)
      | status >= 200 && status < 300 && not (BS.null body) -> pure (Just body)
    _ -> lookupBundleAsset cls uuid

-- ---------------------------------------------------------------------------
-- loud-miss witness
-- ---------------------------------------------------------------------------

{-# NOINLINE replayMissRef #-}
replayMissRef :: IORef Int
replayMissRef = unsafePerformIO (newIORef 0)

{-# NOINLINE bundleServeRef #-}
bundleServeRef :: IORef Int
bundleServeRef = unsafePerformIO (newIORef 0)

-- | Print the witness for one asset the replay could not serve locally.
--
-- Unthrottled for the first 'missVerboseLimit' lines, then one summary line every
-- 'missSummaryEvery'. Deliberately NOT a "log once per uuid" scheme: the count is
-- the signal. A replay with three missing meshes is a fixable bundle gap; a replay
-- with nine thousand is a broken cap harvest, and only the total tells them apart.
noteReplayMiss :: AssetClass -> String -> String -> IO ()
noteReplayMiss cls uuid url = do
  n <- atomicModifyIORef' replayMissRef (\x -> (x + 1, x + 1))
  -- [M6k-W2b lane M 10-02] CAPTURE-LIMITED asset (Envy 22:5x): tell the engine census this asset is absent from the
  -- capture, so the pressure loadgate excludes it (asset level; the avatar's other assets still count in full).
  case U.uuidFromString uuid of
    Just (U.LLUUID bs) | BS.length bs == 16, BS.any (/= 0) bs ->
      BS.useAsCStringLen bs $ \(p, _) -> c_engine_capture_miss_note (castPtr p) (captureMissKind cls)
    _ -> pure ()
  if n <= missVerboseLimit
    then do
      putStrLn $ "[REPLAY-MISS] class=" ++ assetClassTag cls
              ++ " uuid=" ++ (if null uuid then "?" else uuid)
              ++ " url=" ++ redactCapUrl url
      hFlush stdout
    else when (n `mod` missSummaryEvery == 0) $ do
      putStrLn $ "[REPLAY-MISS] " ++ show n
              ++ " assets could not be served locally so far "
              ++ "(per-asset lines suppressed past " ++ show missVerboseLimit
              ++ "; run with OPENGIRL_VACUUM=1 (dev build) to fill the bundle)"
      hFlush stdout

-- | [M6k-W2b] kind byte for the engine's capture-limited registry: 1 mesh, 2 texture (incl. sculpt), 3 bake, 4 other.
captureMissKind :: AssetClass -> Word8
captureMissKind c = case c of
  ACMesh   -> 1
  ACTex    -> 2
  ACSculpt -> 2
  ACBake   -> 3
  _        -> 4

foreign import ccall unsafe "engine_capture_miss_note"
  c_engine_capture_miss_note :: Ptr Word8 -> Word8 -> IO ()

missVerboseLimit :: Int
missVerboseLimit = 100

missSummaryEvery :: Int
missSummaryEvery = 100

-- | Total misses witnessed this process.
{-# INLINE replayMissTotal #-}
replayMissTotal :: IO Int
replayMissTotal = readIORef replayMissRef

-- | Assets served from the bundle this process. Paired with 'replayMissTotal' in
-- the end-of-replay readout: bundle-served > 0 with misses = 0 is the hermetic
-- state this whole module exists to reach.
{-# INLINE bundleServeCount #-}
bundleServeCount :: IO Int
bundleServeCount = readIORef bundleServeRef

-- | Sibling-path suffix for the manifest ("Viewer.AssetVacuum" writes it, replay
-- tooling reads it). Defined here so both ends agree on one spelling.
{-# INLINE manifestSuffix #-}
manifestSuffix :: String
manifestSuffix = ".assets.manifest"
