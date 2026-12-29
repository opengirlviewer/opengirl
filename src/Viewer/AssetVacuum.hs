{-# LANGUAGE BangPatterns        #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Viewer.AssetVacuum — fill a capture's bundle so its replay is HERMETIC.
--
-- == What it does
--
-- Enumerates every asset the replayed (or live) session referenced, writes the
-- list to @\<capture\>.assets.manifest@, and bulk-fetches everything not already
-- in @\<capture\>.assets\/@. After a successful vacuum a replay of that capture
-- can serve every asset from the capture itself or the bundle, and the
-- @[REPLAY-MISS]@ witness in "Viewer.ReplayAssets" stays silent.
--
-- == Why the bundle is not redundant with the capture
--
-- A @.nrpcap@ contains only what the capture session actually pulled over HTTP.
-- Two whole classes are missing by construction:
--
--   * assets already on disk when the capture started — the cache hit
--     short-circuits before the HTTP tee runs, so the bytes are never tee'd; and
--   * assets fetched by the mesh-worker, a SEPARATE PROCESS whose fetches are
--     deliberately outside the capture hooks.
--
-- The 2026-08-01 london capture is the worked example: 601 distinct @mesh_id@
-- fetches recorded against a scene that referenced far more, because the rest
-- were disk hits.
--
-- == Capless CDN — MEASURED, not assumed (2026-08-01, BoxName)
--
-- Agni's GetTexture\/GetMesh2 caps in that capture are bare CDN hostnames with
-- the asset id in the query string and NO session token anywhere in the URL:
--
-- > http://asset-cdn.glb.agni.lindenlab.com/?mesh_id=5d1ec39d-...
--
-- A plain GET from a fresh process with no login, no cookie and no cap token
-- returns @200@ with the right content-type for texture, mesh, animation and
-- bake-texture, and the mesh body is BYTE-IDENTICAL to the one in the capture
-- (@sha256 19D07812…F92865@, 68735 bytes, both sides). So the vacuum needs no
-- live session: it runs as a post-EOF phase of a replay, on a banned account's
-- capture, forever. The live-session path below exists to vacuum the CURRENT
-- scene, not because a session is required.
--
-- == Activation
--
-- The explicit live/replay tool mode remains default-OFF because it can spend
-- minutes and thousands of CDN requests: @OPENGIRL_VACUUM=1@ opts in. A
-- NETCAPTURE recording is different: making the newly written capture hermetic
-- is part of ending that recording, so its shutdown vacuum is default-ON and
-- @OPENGIRL_AUTOVACUUM=0@ is the opt-out.
module Viewer.AssetVacuum
  ( vacuumEnabled
  , autoVacuumEnabled
  , VacuumInputs(..)
  , emptyVacuumInputs
  , runAssetVacuum
  ) where

-- [DEVTOOLS] The vacuum (manifest + bulk fetch + store) exists only in the capture + dev flavors
-- (cabal -f +capture or -f +dev-tools -> BG_CAPTURE). The user flavor keeps the same exports: both
-- switches are constant False and runAssetVacuum is a no-op, which is exactly the
-- ordinary-session answer of the dev build (no OPENGIRL_VACUUM, no capture active).

#ifdef BG_CAPTURE
import           Control.Concurrent      (forkIO, threadDelay)
import           Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import           Control.Exception       (SomeException, try)
import           Control.Monad           (unless, when)
import           Data.IORef
import           Data.List               (sort)
import           Data.Maybe              (isJust)
import           Data.Word               (Word16)
import qualified Data.ByteString         as BS
import qualified Data.ByteString.Lazy    as LBS
import qualified Data.Map.Strict         as Map
import qualified Data.Set                as Set
import           System.Directory        (createDirectoryIfMissing)
#ifdef BG_DEV_TOOLS
import           System.Environment      (lookupEnv)
#endif
import           System.IO               (hFlush, stdout)
import           System.IO.Unsafe        (unsafePerformIO)
import qualified Viewer.ReplayHttpClient     as HC
import qualified Network.HTTP.Client.TLS as TLS
import qualified Network.HTTP.Types.Status as HT

import           Viewer.ReplayAssets     ( AssetClass(..), assetClassTag
                                         , classifyAssetUrl, getBundleDir
                                         , getManifestPath, bundleHas
                                         , storeBundleAsset )
import qualified Viewer.NetworkCapture   as NetCap
import qualified Viewer.NetworkReplay    as NetReplay
#endif

-- ---------------------------------------------------------------------------
-- activation
-- ---------------------------------------------------------------------------

#ifndef BG_CAPTURE
{-# INLINE vacuumEnabled #-}
vacuumEnabled :: Bool
vacuumEnabled = False

{-# INLINE autoVacuumEnabled #-}
autoVacuumEnabled :: Bool
autoVacuumEnabled = False
#elif !defined(BG_DEV_TOOLS)
-- [CAPTURE] capture-only build (OpenSuite, Envy 2026-12-13): no env is read. The live/replay
-- tool mode (OPENGIRL_VACUUM) stays dev-only; the recording-end phase always runs.
-- [SEAL] SEAL_SPEC r2 section 7 (owner 2026-12-13 14:47, SEALED RECORDINGS, superseding the 14:43
-- manifest-only rule): the bundle DOES get the asset bytes, but every entry is SEALED to this
-- Windows user ('ReplayAssets.storeBundleAsset' writes <uuid>.<ext>.bgs and never a clear name in
-- this build; with no seal key it writes nothing).
{-# INLINE vacuumEnabled #-}
vacuumEnabled :: Bool
vacuumEnabled = False

{-# INLINE autoVacuumEnabled #-}
autoVacuumEnabled :: Bool
autoVacuumEnabled = True

-- | The one switch for the capture-only build's recording end: True = sealed bytes into the bundle.
{-# INLINE vacuumFetchesBytes #-}
vacuumFetchesBytes :: Bool
vacuumFetchesBytes = True

{-# INLINE vacuumLanes #-}
vacuumLanes :: Int
vacuumLanes = 8
#else
-- | Dev flavor: the vacuum fetches into the bundle, byte-for-byte as before the capture flag.
{-# INLINE vacuumFetchesBytes #-}
vacuumFetchesBytes :: Bool
vacuumFetchesBytes = True

-- | @OPENGIRL_VACUUM=1@. Tool mode — see the module header for why this one is
-- allowed to default off.
{-# NOINLINE vacuumEnabled #-}
vacuumEnabled :: Bool
vacuumEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_VACUUM"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | Recording-end policy. This flag is consulted only when a NETCAPTURE handle
-- was active at shutdown; ordinary live and replay sessions never enter the
-- auto-vacuum phase.
{-# NOINLINE autoVacuumEnabled #-}
autoVacuumEnabled :: Bool
autoVacuumEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_AUTOVACUUM"
  pure (v /= Just "0")

-- | Concurrent fetches. 8 matches the immovable Linden per-host concurrency the
-- rest of the viewer is built around; going wider earns 403s, not throughput.
{-# NOINLINE vacuumLanes #-}
vacuumLanes :: Int
vacuumLanes = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_VACUUM_LANES"
  pure $! case v >>= readMaybeInt of
    Just n | n > 0 && n <= 32 -> n
    _                         -> 8
  where
    readMaybeInt s = case reads s of { [(n, "")] -> Just (n :: Int); _ -> Nothing }
#endif

-- ---------------------------------------------------------------------------
-- inputs
-- ---------------------------------------------------------------------------

-- | Runtime asset references, as UUID strings, gathered from the live caches at
-- the moment the vacuum fires. These cover what the capture's own HTTP records do
-- NOT: disk-cache hits and mesh-worker fetches.
data VacuumInputs = VacuumInputs
  { viTextures   :: ![String]
  , viMeshes     :: ![String]
  , viSculpts    :: ![String]
  , viAnims      :: ![String]
  , viBakes      :: ![(String, String, String)]
    -- ^ @(agentUuid, slot, textureUuid)@ per baked avatar texture.
    --
    -- All three parts are required and none is derivable from the others: the
    -- bake endpoint is a PATH form, @\/texture\/\<agent\>\/\<slot\>\/\<uuid\>@,
    -- and MEASURED 2026-08-02 the agent segment is authoritative — the same
    -- texture uuid under a different agent returns 404, and the plain
    -- @?texture_id=@ CDN form returns 403 for every bake uuid tried. So a bake
    -- cannot be vacuumed from a uuid list the way every other class can; the
    -- triple has to be carried from the scene.
  , viLooks      :: ![String]   -- ^ every picture that was on an avatar in this session: named by its stand-in
  , viGetTexCap  :: !String   -- ^ GetTexture cap base (no trailing @\/@)
  , viGetMeshCap :: !String   -- ^ GetMesh2 cap base
  , viAssetCap   :: !String   -- ^ ViewerAsset cap base (animations)
  , viAppearanceUrl :: !String
    -- ^ Appearance-service base, no trailing @\/@. Live this is the login
    -- response's @agent_appearance_service@; in replay it is harvested from the
    -- capture ("Viewer.NetworkReplay.bakeBaseOfUrl").
  } deriving (Show)

emptyVacuumInputs :: VacuumInputs
emptyVacuumInputs = VacuumInputs [] [] [] [] [] [] "" "" "" ""

#ifndef BG_CAPTURE
{-# INLINE runAssetVacuum #-}
runAssetVacuum :: VacuumInputs -> IO ()
runAssetVacuum _ = pure ()
#else
-- | One thing to fetch: class, uuid, and the URL to fetch it from.
--
-- The URL is carried rather than derived because 'ACBake' cannot be
-- reconstructed from a uuid — its path form is
-- @\/texture\/\<agent\>\/\<slot\>\/\<uuid\>@ and the agent is not recoverable
-- from the asset id.
data WorkItem = WorkItem
  { wiClass :: !AssetClass
  , wiUuid  :: !String
  , wiUrl   :: !String
  , wiCapStatus :: !(Maybe Word16)
    -- ^ status the CAPTURE recorded for this URL, when it recorded one. Carried
    -- so a fetch failure can say whether the grid also refused it during the
    -- capture — @403 then, 403 now@ is an unobtainable asset, not a bundle gap,
    -- and the two must not read the same in the log.
  }

-- ---------------------------------------------------------------------------
-- driver
-- ---------------------------------------------------------------------------

-- | Enumerate → manifest → bulk-fetch → summarise. Never throws: a vacuum that
-- dies halfway must still leave the manifest and everything it already fetched.
runAssetVacuum :: VacuumInputs -> IO ()
runAssetVacuum inputs = do
  r <- try (runAssetVacuumBody inputs) :: IO (Either SomeException ())
  case r of
    Right () -> pure ()
    Left e -> do
      -- The vacuum fires from inside the frame loop's EOF block. A throw from a
      -- TOOL mode must not take the viewer's shutdown path with it.
      putStrLn $ "[VACUUM] ABORTED by exception: " ++ take 400 (show e)
      hFlush stdout

runAssetVacuumBody :: VacuumInputs -> IO ()
runAssetVacuumBody inputs = do
  putStrLn "[VACUUM] starting asset vacuum"
  hFlush stdout
  mDir <- getBundleDir
  case mDir of
    Nothing -> do
      putStrLn $ "[VACUUM] ABORT: no bundle directory. Set OPENGIRL_VACUUM_DIR, or run "
              ++ "under --replay-capture / OPENGIRL_NETCAPTURE_PATH so the bundle can be "
              ++ "sited beside its capture."
      hFlush stdout
    Just dir -> do
      -- A zero-asset capture still gets an explicit bundle directory; its
      -- presence plus the adjacent manifest is the recording-end contract.
      createDirectoryIfMissing True dir
      capUrls <- NetReplay.replayCapturedUrlStatuses
      let capItems  = capturedItems capUrls
          caps      = resolveCaps inputs capUrls
          liveItems = runtimeItems caps inputs
          items0    = dedupe (dropBakeShadows (capItems ++ liveItems))
      -- From here on 'wiUuid' is the name in the list and in the bundle; 'wiUrl' keeps the address for the fetch.
      nameOf <- NetCap.captureAssetNames (viLooks inputs ++ [ wiUuid w | w <- items0, wiClass w == ACBake ])
      let items = [ w { wiUuid = nameOf (wiUuid w) } | w <- items0 ]
      putStrLn $ "[VACUUM] bundle=" ++ dir
      putStrLn $ "[VACUUM] enumerated " ++ show (length items) ++ " assets ("
              ++ show (length capItems) ++ " from capture HTTP records, "
              ++ show (length liveItems) ++ " from live caches; "
              ++ classBreakdown items ++ ")"
      hFlush stdout
      writeManifest items
      -- [CAPTURE] + [SEAL] a capture-only build fetches the bytes and seals every bundle entry to
      -- this Windows user (SEAL_SPEC r2 section 7): creators' assets never sit in a bundle in the clear.
      if vacuumFetchesBytes
        then fetchMissing items
        else do
          putStrLn "[VACUUM] manifest only: this build fetches no asset bytes (replay pre-fetches from the manifest)"
          hFlush stdout

-- | The fetch phase: skip what the bundle already holds, bulk-fetch the rest, summarise.
fetchMissing :: [WorkItem] -> IO ()
fetchMissing items = do
  -- Skip what the bundle already holds so a re-run is cheap and resumable.
  -- Presence check only ('bundleHas'), never a read: reading each entry to
  -- decide whether to skip it would pull the entire bundle through memory.
  present <- mapM (\w -> do
                      ok <- bundleHas (wiClass w) (wiUuid w)
                      pure (if ok then Left () else Right w)) items
  let todo = [ w | Right w <- present ]
      have = length items - length todo
  putStrLn $ "[VACUUM] " ++ show have ++ " already in bundle, "
          ++ show (length todo) ++ " to fetch"
  hFlush stdout
  unless (null todo) $ fetchAll todo
  okN     <- readIORef vacOkRef
  failN   <- readIORef vacFailRef
  byteN   <- readIORef vacBytesRef
  unobtN  <- readIORef vacUnobtainableRef
  putStrLn $ "[VACUUM] done: fetched=" ++ show okN
          ++ " failed=" ++ show failN
          ++ " grid-unobtainable=" ++ show unobtN
          ++ " bytes=" ++ show byteN
          ++ " already-present=" ++ show have
  when (failN > 0) $
    putStrLn $ "[VACUUM] " ++ show (failN - unobtN)
            ++ " assets are a genuine bundle shortfall and "
            ++ show unobtN ++ " were already refused during the capture "
            ++ "(grid-side unobtainable — their [REPLAY-MISS] lines are expected "
            ++ "and cannot be closed from this end). All are listed above."
  hFlush stdout

-- | Work items derived from the capture's own recorded HTTP requests.
--
-- Non-2xx entries are INCLUDED, deliberately — but not because they are expected
-- to succeed. MEASURED on the 2026-08-01 london capture: 42 of the 2191 recorded
-- responses are 403, spanning 6 distinct texture uuids, and all 6 still return 403
-- to a fresh capless GET. They are grid-side unobtainable, not a transient rate
-- limit. Attempting them is still right: it is the only way to establish that,
-- and the resulting @[VACUUM-FAIL] captured=403@ line is the evidence that the
-- matching @[REPLAY-MISS]@ lines are a property of the GRID and not of the bundle.
capturedItems :: [(String, Word16)] -> [WorkItem]
capturedItems urls =
  [ WorkItem cls uuid url (Just status)
  | (url, status) <- urls
  , Just (cls, uuid) <- [classifyAssetUrl url]
  ]

-- | Work items derived from the LIVE caches — the assets the capture's HTTP
-- records cannot know about (disk hits + mesh-worker fetches).
runtimeItems :: ResolvedCaps -> VacuumInputs -> [WorkItem]
runtimeItems caps inputs = concat
  [ [ WorkItem ACBake u (bakeCap ++ "/texture/" ++ agent ++ "/" ++ slot ++ "/" ++ u) Nothing
    | not (null bakeCap), (agent, slot, u) <- viBakes inputs ]
  , [ WorkItem ACTex u (texCap ++ "/?texture_id=" ++ u) Nothing
    | not (null texCap), u <- viTextures inputs ]
  , [ WorkItem ACSculpt u (texCap ++ "/?texture_id=" ++ u) Nothing
    | not (null texCap), u <- viSculpts inputs ]
  , [ WorkItem ACMesh u (meshCap ++ "/?mesh_id=" ++ u) Nothing
    | not (null meshCap), u <- viMeshes inputs ]
  , [ WorkItem ACAnim u (animCap ++ "/?animatn_id=" ++ u) Nothing
    | not (null animCap), u <- viAnims inputs ]
  ]
  where
    texCap  = rcTex caps
    meshCap = rcMesh caps
    animCap = rcAnim caps
    bakeCap = rcBake caps

data ResolvedCaps = ResolvedCaps
  { rcTex  :: !String
  , rcMesh :: !String
  , rcAnim :: !String
  , rcBake :: !String
  }

-- | Cap bases for URL construction, preferring the caller's live refs and falling
-- back to the bases embedded in the capture's own URLs.
--
-- The fallback is load-bearing, not defensive: a replay whose cap harvest came up
-- empty would otherwise vacuum ZERO runtime-set assets and report success, which
-- is the silent-hole failure mode this arc exists to remove.
resolveCaps :: VacuumInputs -> [(String, Word16)] -> ResolvedCaps
resolveCaps inputs urls = ResolvedCaps
  { rcTex  = pick (viGetTexCap inputs)  "/?texture_id="
  , rcMesh = pick (viGetMeshCap inputs) "/?mesh_id="
  , rcAnim = pick (viAssetCap inputs)   "/?animatn_id="
  -- The bake base cannot be recovered by the marker-strip 'pick' — it is a path
  -- form, not a query form — so it gets the shape-checked parser instead.
  , rcBake = case viAppearanceUrl inputs of
      live | not (null live) -> live
      _ -> case [ b | (u, _) <- urls, Just b <- [NetReplay.bakeBaseOfUrl u] ] of
             (b : _) -> b
             []      -> NetReplay.replayBakeBaseFallback
  }
  where
    pick live marker
      | not (null live) = live
      | otherwise       = case [ base | (u, _) <- urls
                               , Just base <- [stripAt marker u] ] of
                            (b : _) -> b
                            []      -> ""
    stripAt marker u = go "" u
      where
        go _   [] = Nothing
        go acc s@(c : rest)
          | marker `isPrefixOfStr` s = Just (reverse acc)
          | otherwise                = go (c : acc) rest
    isPrefixOfStr p s = take (length p) s == p

-- | One entry per (byte-class, uuid). The capture-derived items come first, so
-- when a uuid appears in both sources the capture's REAL url wins over a
-- constructed one.
--
-- Keyed by BYTE class, not asset class: a sculpt map and a texture are the same
-- J2C from the same endpoint, and 'Viewer.ReplayAssets.readExts' already reads
-- either filename for either consumer. Keying them separately would download and
-- store the same bytes twice for every prim that uses one map both ways.
-- | Drop query-form texture\/sculpt items for uuids that are ALSO known bakes.
--
-- A baked composite is not an addressable CDN asset. MEASURED 2026-08-02: every
-- bake uuid tried against @\<cdn\>\/?texture_id=\<uuid\>@ returned 403, while the
-- path form @\<bakeHost\>\/texture\/\<agent\>\/\<slot\>\/\<uuid\>@ returned 200 with
-- real J2C — and swapping in a DIFFERENT agent's uuid turned that 200 into a 404,
-- so the agent segment is authoritative and the query form has no way to express it.
--
-- The overlap is large and structural, not incidental: the collect fold admits an
-- avatar's TextureEntry uuids into the ordinary scene-reference texture set, so on
-- the 2026-08-01 bluemoon capture 109 of 129 bake uuids were ALSO enumerated as
-- @tex@. Every one was a request that could only 403. They were being counted as
-- grid-side unobtainable — i.e. the summary line was blaming Linden for a
-- wrong-endpoint bug on this side.
--
-- Order-independent by construction (a filter against the whole bake set, not a
-- reliance on 'dedupe' seeing the bake first), because capture-derived and
-- runtime-derived items interleave and the ordering guarantee would be subtle.
dropBakeShadows :: [WorkItem] -> [WorkItem]
dropBakeShadows items
  | Set.null bakeUuids = items
  | otherwise = [ w | w <- items, keep w ]
  where
    bakeUuids = Set.fromList [ wiUuid w | w <- items, wiClass w == ACBake ]
    keep w = case wiClass w of
      ACTex    -> not (Set.member (wiUuid w) bakeUuids)
      ACSculpt -> not (Set.member (wiUuid w) bakeUuids)
      _        -> True

dedupe :: [WorkItem] -> [WorkItem]
dedupe = go Set.empty
  where
    go _ [] = []
    go seen (w : rest)
      | k `Set.member` seen = go seen rest
      | otherwise           = w : go (Set.insert k seen) rest
      where k = (byteClass (wiClass w), wiUuid w)
    byteClass ACSculpt = "tex"
    byteClass c        = assetClassTag c

classBreakdown :: [WorkItem] -> String
classBreakdown items =
  let m = Map.fromListWith (+) [ (assetClassTag (wiClass w), 1 :: Int) | w <- items ]
  in unwords [ k ++ "=" ++ show v | (k, v) <- Map.toList m ]

-- ---------------------------------------------------------------------------
-- manifest
-- ---------------------------------------------------------------------------

-- | @\<uuid\> \<class\>@ per line, sorted, with a @#@-prefixed provenance header.
--
-- Written BEFORE fetching so it exists even if the fetch phase is interrupted:
-- the manifest is the record of what the session referenced, which is useful on
-- its own (it is the input to any later bundle audit), and it must not be
-- contingent on the network.
writeManifest :: [WorkItem] -> IO ()
writeManifest items = do
  mPath <- getManifestPath
  case mPath of
    Nothing -> putStrLn "[VACUUM] no manifest path; skipping manifest"
    Just p  -> do
      let body = unlines $
            [ "# opengirl asset manifest v1"
            , "# one line per referenced asset: <uuid> <class>"
            , "# classes: tex mesh sculpt anim bake"
            , "# total " ++ show (length items)
            ]
            ++ sort [ wiUuid w ++ " " ++ assetClassTag (wiClass w) | w <- items ]
      r <- try (writeFile p body) :: IO (Either SomeException ())
      case r of
        Left e  -> putStrLn $ "[VACUUM] manifest write FAILED (" ++ show e ++ "): " ++ p
        Right _ -> putStrLn $ "[VACUUM] manifest: " ++ p
      hFlush stdout

-- ---------------------------------------------------------------------------
-- fetch
-- ---------------------------------------------------------------------------

{-# NOINLINE vacOkRef #-}
vacOkRef :: IORef Int
vacOkRef = unsafePerformIO (newIORef 0)

{-# NOINLINE vacFailRef #-}
vacFailRef :: IORef Int
vacFailRef = unsafePerformIO (newIORef 0)

{-# NOINLINE vacBytesRef #-}
vacBytesRef :: IORef Integer
vacBytesRef = unsafePerformIO (newIORef 0)

-- | Failures where the CAPTURE also recorded a non-2xx. Counted separately so the
-- summary can say how much of the shortfall is the grid's and how much is ours.
{-# NOINLINE vacUnobtainableRef #-}
vacUnobtainableRef :: IORef Int
vacUnobtainableRef = unsafePerformIO (newIORef 0)

-- | Fetch every item across 'vacuumLanes' lanes and block until all are done.
--
-- Work is split round-robin by index rather than by contiguous block so one slow
-- class (meshes are ~10x a texture) cannot leave seven lanes idle.
fetchAll :: [WorkItem] -> IO ()
fetchAll items = do
  -- A dedicated manager: the vacuum must NOT ride the replay-intercepted
  -- wrappers (they would hand it back the same 404 the replay just got) and must
  -- not consume the viewer's per-host slots either.
  mgr <- HC.newManager (TLS.tlsManagerSettings
    { HC.managerConnCount       = vacuumLanes
    , HC.managerResponseTimeout = HC.responseTimeoutMicro (60 * 1000000)
    })
  let lanes = [ [ w | (i, w) <- zip [0 :: Int ..] items, i `mod` vacuumLanes == l ]
              | l <- [0 .. vacuumLanes - 1] ]
  dones <- mapM (\lane -> do
                    mv <- newEmptyMVar
                    _  <- forkIO $ do
                            r <- try (mapM_ (fetchOne mgr (length items)) lane)
                                   :: IO (Either SomeException ())
                            case r of
                              Left e -> putStrLn $ "[VACUUM] lane died: " ++ show e
                              Right _ -> pure ()
                            putMVar mv ()
                    pure mv) lanes
  mapM_ takeMVar dones

-- | One asset: fetch, store, count. Two attempts — the 403 class in this
-- capture is the CDN's rate limiter, and a short backoff clears it.
fetchOne :: HC.Manager -> Int -> WorkItem -> IO ()
fetchOne mgr total w = attempt (2 :: Int)
  where
    attempt 0 = failOut "retries exhausted"
    attempt k = do
      r <- try (fetchBytes mgr w) :: IO (Either SomeException (Int, BS.ByteString))
      case r of
        Left e ->
          if k > 1 then threadDelay 750000 >> attempt (k - 1)
                   else failOut (take 160 (show e))
        Right (status, body)
          | status >= 200 && status < 300 && not (BS.null body) -> do
              ok <- storeBundleAsset (wiClass w) (wiUuid w) body
              if ok
                then do
                  n <- atomicModifyIORef' vacOkRef (\x -> (x + 1, x + 1))
                  _ <- atomicModifyIORef' vacBytesRef
                         (\x -> (x + fromIntegral (BS.length body), ()))
                  when (n `mod` 100 == 0) $ do
                    putStrLn $ "[VACUUM] " ++ show n ++ "/" ++ show total ++ " fetched"
                    hFlush stdout
                else failOut "bundle write failed"
          | k > 1 -> threadDelay 750000 >> attempt (k - 1)
          | otherwise -> failOut ("HTTP " ++ show status)

    failOut why = do
      _ <- atomicModifyIORef' vacFailRef (\x -> (x + 1, ()))
      -- @captured=403 reason=HTTP 403@ reads as "the grid refused this during the
      -- capture and refuses it now" — unobtainable, and NOT a bundle defect.
      -- @captured=200 reason=HTTP 403@ is the opposite and is worth chasing.
      when (isJust (wiCapStatus w) && wiCapStatus w /= Just 200) $
        atomicModifyIORef' vacUnobtainableRef (\x -> (x + 1, ()))
      putStrLn $ "[VACUUM-FAIL] class=" ++ assetClassTag (wiClass w)
              ++ " uuid=" ++ wiUuid w ++ " reason=" ++ why
              ++ " captured=" ++ maybe "n/a" show (wiCapStatus w)
              ++ " url=" ++ wiUrl w
      hFlush stdout

-- | Raw HTTP. Deliberately 'HC.httpLbs' and NOT
-- 'Viewer.HttpThrottle.httpLbsCaptured': the vacuum's entire job is to reach the
-- network that the replay intercept exists to prevent reaching.
fetchBytes :: HC.Manager -> WorkItem -> IO (Int, BS.ByteString)
fetchBytes mgr w = do
  req0 <- HC.parseRequest (wiUrl w)
  let req = req0 { HC.requestHeaders = [("Accept", acceptFor (wiClass w))] }
  resp <- HC.httpLbs req mgr
  pure ( HT.statusCode (HC.responseStatus resp)
       , LBS.toStrict (HC.responseBody resp) )

acceptFor :: AssetClass -> BS.ByteString
acceptFor c = case c of
  ACMesh -> "application/vnd.ll.mesh"
  ACAnim -> "application/vnd.ll.animation"
  _      -> "image/x-j2c"
#endif
