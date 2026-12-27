{-# LANGUAGE BangPatterns #-}
-- | Cache for animation assets fetched via ViewerAsset capability.
-- Follows the same pattern as GLTFMaterialCache: TVar map, forkIO fetch,
-- max concurrent downloads, decode on arrival.
-- Built-in animations (stand, walk, etc.) are loaded from static_assets/
-- on disk since the asset server returns 403 for them.
module Viewer.AnimationCache
  ( AnimCache
  , newAnimCache
    -- [ANIM-LIMIT] for the Gate (suite anim_limit): both limits as arguments, what a finished download does, the books checked
  , newAnimCacheWith
  , markReady
  , animCacheBooks
  , requestAnimation
  , lookupAnimation
  , animCacheStats
    -- RETAINER-CENSUS (2026-07-28): payload-aware gauges. 'animCacheStats' is
    -- three cumulative COUNTERS and says nothing about what is resident; these
    -- two say what the map is HOLDING, which is the number the ratchet hunt
    -- needed and never had (walker-hunt v2 §1d: this container has never
    -- appeared in any census line the project has ever printed).
  , animCacheCensus
  , animCachePinned
  , retireAnimCacheAssets
    -- S1c: engine anim-asset registry feed (render-thread drained)
  , animRegistryEnabled
  , drainAnimRegisterQueue
  , animRegLastPrintRef
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM
import Control.Exception (SomeException, try, finally, evaluate)
import Control.Monad (when)
import Data.IORef
import Data.List (sortOn, foldl')
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Viewer.ReplayHttpClient as HC
import qualified Network.HTTP.Client.TLS as TLS
import qualified Network.HTTP.Types.Status as HT
import System.IO (hFlush, stdout)
import GHC.Clock (getMonotonicTimeNSec)
import System.IO.Unsafe (unsafePerformIO)
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)

import Data.ByteString (ByteString)
import LLCommon.UUID (LLUUID, uuidToString, isNull)
import Viewer.AnimDecode (AnimAsset(..), JointAnim(..), decodeAnim)
import Viewer.Skinning.AnimBlob (serializeAnimAsset)
import Viewer.HttpThrottle (HttpThrottle, withHttpSlot, httpLbsCaptured)

-- | Cache entry. Ready entries carry a monotonic insertion-sequence number
-- (the eviction key for capping); in-flight/failed entries are NOT evictable.
-- NOTE: this is INSERTION-ORDER (FIFO), an approximation of LRU — the seq is
-- bumped on Ready-insert (markReady) and, near a limit, when the animation is
-- asked for again (touchReady), NOT refreshed on lookupAnimation.
-- So the eviction victim is the oldest-INSERTED Ready entry, not the
-- least-recently-USED. A read-side touch would put an STM write on the
-- per-frame lookup path; the cheap cold-miss re-fetch makes that not worth it.
-- RETAINER-CENSUS (2026-07-28): Ready entries also carry their KEYFRAME COUNT.
-- The point is that the census must never walk this map to learn its payload.
-- 'Map.size' is O(1) but payload-blind, and the whole walker-hunt-v2 §0b lesson
-- is that "counted" is not "bounded" — one entry here is ~2 500-8 000 small
-- heap objects (a RotKey costs 7 objects / ~168 B; a PosKey 6 / ~128 B), so a
-- size row and a bytes row differ by three orders of magnitude. Stashing the
-- count AT INSERT, where the asset has just been decoded and is already being
-- traversed, makes the running total in 'acKeyTotal' exact for O(1) reads and
-- costs one extra pass over an asset we are holding anyway. Recomputing it from
-- the map instead would be an O(all resident keyframes) walk per census window.
data CacheEntry
  = ACEDownloading
  | ACEReady !Int !Int !AnimAsset  -- ^ (insertion seq, total keyframes, decoded asset)
  | ACEFailed !String
  deriving (Show)

-- | Total rotation+position keyframes across every joint of one asset. Called
-- ONCE per admission, on the forkIO fetch worker, over an asset the decoder has
-- just built — never from the census read path.
animAssetKeyCount :: AnimAsset -> Int
animAssetKeyCount a =
  foldl' (\ !n j -> n + length (jaRotKeys j) + length (jaPosKeys j)) 0 (aaJoints a)

-- | LRU count cap for the animation cache. AnimDecode RotKey/PosKey keyframe
-- arrays are the BULK of the per-teleport Haskell heap runaway (measured
-- ARR_WORDS +306MB / RotKey +13 / Quaternion +22 / F# +37 over a multi-TP TestVenue
-- circuit) — the TVar was never TP-cleared and unbounded, so every distinct
-- animation across every visited region stayed resident for the whole session.
-- 512 comfortably holds a dense region's animation set plus several recently
-- crossed neighbours; an evicted anim re-arrives via the normal cold-miss fetch
-- (same HTTP) the next time it is requested. Eviction is insertion-order
-- (FIFO), masked by the cap sizing exceeding a single region's working set, so
-- stale cross-region entries (lower seq) are evicted first. Opt-OUT via OPENGIRL_ANIM_CACHE_CAP
-- (default-ON per FEATURES-SHIP-DEFAULT-ON); erring high is safe.
animCacheCap :: Int
animCacheCap = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_ANIM_CACHE_CAP"
  pure $! case mv >>= readMaybe of
    Just k | k > 0 -> k
    -- 2026-06-19: raised 512 -> 8192. 512 THRASHED at a busy TestVenue (live: 365
    -- cap-evictions in one cold-load => the region's distinct-anim working set
    -- far exceeds 512 => evict-then-re-decode storms = a real fps regression).
    -- This cap bounds CROSS-REGION session accumulation (the attachment cache,
    -- 256-capped, is the PRIMARY 20GB bound); 8192 sits well above any single
    -- region's anim set (no within-region thrash) while still bounding a long
    -- multi-region session. Erring high is safe.
    _              -> 8192
{-# NOINLINE animCacheCap #-}

-- | S1c engine anim-asset registry. Default-ON opt-out (OPENGIRL_ANIM_REGISTRY=0
-- disables the enqueue in markReady AND the render-thread drain entirely — the
-- boot round-trip oracle is self-contained and always runs regardless). Per
-- FEATURES-SHIP-DEFAULT-ON: a working feature ships on. When enabled, markReady
-- serializes the decoded asset (pure ByteString build — safe on the forkIO
-- worker) and appends (uuid, blob) to acRegisterQueue; the render thread drains
-- it once per frame and calls the register FFI (only the FFI crosses on the
-- render thread — never the forkIO thread).
animRegistryEnabled :: Bool
animRegistryEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_ANIM_REGISTRY"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }
{-# NOINLINE animRegistryEnabled #-}

-- | [ANIM-LIMIT] The second limit: the keys of all resident animations together. The limit above counts pieces only, and
-- 8,192 of them are about 7 GB: a key takes ~186 bytes of heap (a full club with 90 avatars, 2026-12-20: 1.4 -> 5.2 million
-- keys and 642 -> 1,354 MB in 11.5 minutes, still growing), and only a teleport empties this cache. 8 million keys are
-- ~1.5 GB, more than twice what those 90 avatars played at once. OPENGIRL_ANIM_KEY_CAP=0 switches this limit off, another
-- number replaces it.
animKeyCap :: Int
animKeyCap = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_ANIM_KEY_CAP"
  pure $! case mv >>= readMaybe of
    Just k | k > 0 -> k
    Just _         -> maxBound
    Nothing        -> 8000000
{-# NOINLINE animKeyCap #-}

data AnimCache = AnimCache
  { acEntries  :: !(TVar (Map.Map LLUUID CacheEntry))
  , acManager  :: !HC.Manager
  , acDecoded  :: !(IORef Int)
  , acFailed   :: !(IORef Int)
  , acActive   :: !(TVar Int)
  , acThrottle :: !HttpThrottle   -- ^ Global HTTP connection limiter
  , acAttempts   :: !(TVar (Map.Map LLUUID Int))  -- ^ Per-UUID retry attempt count
  , acInsertSeq  :: !(TVar Int)   -- ^ Monotonic insertion clock (bumped per Ready insert; FIFO eviction key)
    -- RETAINER-CENSUS running gauges. Both are maintained incrementally at every
    -- insert / replace / evict / clear so a reader is O(1); NOTHING may walk
    -- 'acEntries' to derive them. 'acReadyN' additionally makes the cap check
    -- itself O(1) — see the note in 'markReady'.
  , acReadyN     :: !(TVar Int)   -- ^ # ACEReady entries resident
  , acKeyTotal   :: !(TVar Int)   -- ^ Σ keyframes over all resident ACEReady entries
    -- S1c engine anim-asset registry feed. markReady (forkIO worker) appends the
    -- serialized (uuid, blob); the render thread drains it once per frame (mirror
    -- the paletteInvalidQueueRef pattern — off-thread producer, render-thread FFI).
  , acRegisterQueue :: !(IORef [(LLUUID, ByteString)])
    -- Last engine-registered count printed by the [ANIMREG] runtime counter (so
    -- it self-silences unless a register happened since the previous print).
  , acRegLastPrint  :: !(IORef Int)
    -- [ANIM-LIMIT] The resident animations in the order in which they go: 'ACEReady' seq -> id, the oldest first. Exactly one
    -- entry per 'ACEReady' entry of 'acEntries', changed in the same transaction. So nothing is searched or sorted here.
  , acOrder      :: !(TVar (IntMap.IntMap LLUUID))
  , acCountCap   :: !Int
  , acKeyCap     :: !Int
  , acThrownOut  :: !(TVar Int)   -- ^ how many were thrown out so far
  }

newAnimCache :: HttpThrottle -> IO AnimCache
newAnimCache = newAnimCacheWith animCacheCap animKeyCap

newAnimCacheWith :: Int -> Int -> HttpThrottle -> IO AnimCache
newAnimCacheWith countCap keyCap throttle = do
  mgr <- HC.newManager (TLS.tlsManagerSettings { HC.managerConnCount = 8 })
  AnimCache
    <$> newTVarIO Map.empty
    <*> pure mgr
    <*> newIORef 0
    <*> newIORef 0
    <*> newTVarIO 0
    <*> pure throttle
    <*> newTVarIO Map.empty
    <*> newTVarIO 0
    <*> newTVarIO 0
    <*> newTVarIO 0
    <*> newIORef []
    <*> newIORef 0
    <*> newTVarIO IntMap.empty
    <*> pure countCap
    <*> pure keyCap
    <*> newTVarIO 0

-- | Request an animation by asset UUID. Returns True if a new fetch started.
-- Enforces max 16 concurrent network fetches. Retries failed anims up to 3 times.
requestAnimation :: AnimCache -> String -> LLUUID -> IO Bool
requestAnimation ac capUrl uuid
  | isNull uuid = pure False
  | otherwise = do
      (entries, active, attemptCounts) <- atomically $ do
        touchReady ac uuid
        e <- readTVar (acEntries ac)
        a <- readTVar (acActive ac)
        att <- readTVar (acAttempts ac)
        pure (e, a, att)
      let maxRetries = 3 :: Int
          isRetryable = case Map.lookup uuid entries of
            Just (ACEFailed _) -> Map.findWithDefault 0 uuid attemptCounts < maxRetries
            _                  -> False
      case Map.lookup uuid entries of
        Just _ | not isRetryable -> pure False
        _ -> do
          -- Enforce concurrency cap for network fetches
          if active >= 16 then pure False
          else do
            atomically $ modifyTVar' (acEntries ac) $ Map.insert uuid ACEDownloading
            -- Try local static_assets first (built-in anims), then network
            _ <- forkIO $ do
              let uuidStr = uuidToString uuid
                  -- M20: relative to the launch cwd (the repo root, where the
                  -- viewer is started via run.bat / cabal exec). Was hardcoded
                  -- "LocalDir/...", which broke the built-in-anim local
                  -- lookup on the D: drive (BoxName) and any non-C: install.
                  localPath = "static_assets/" ++ uuidStr ++ ".animatn"
              localExists <- doesFileExist localPath
              if localExists
                then do
                  bs <- BS.readFile localPath
                  case decodeAnim bs of
                    Left err -> markFailed ac uuid ("local decode: " ++ err)
                    Right asset -> do
                      markReady ac uuid asset
                      putStrLn $ "[ANIM] Loaded built-in " ++ take 8 uuidStr
                               ++ " (" ++ show (length (aaJoints asset)) ++ " joints, "
                               ++ show (aaDuration asset) ++ "s)"
                      hFlush stdout
                else if null capUrl
                  then markFailed ac uuid "no cap URL and not built-in"
                  else do
                    -- H11: gate-and-acquire a network-fetch slot in ONE STM tx (the
                    -- old top-of-function read + later modifyTVar' (+1) could let >16
                    -- fetches through), and release it with `finally` so an exception
                    -- in fetchAndDecode can't leak the slot — a leaked slot permanently
                    -- lowers the effective cap and eventually wedges all anim fetches.
                    acquired <- atomically $ do
                      a <- readTVar (acActive ac)
                      if a >= 16
                        then pure False
                        else writeTVar (acActive ac) (a + 1) >> pure True
                    if not acquired
                      -- Lost the race for the last slot: un-mark so it retries when a
                      -- slot frees (no attempt consumed — a cap miss is not a failure).
                      then atomically $ modifyTVar' (acEntries ac) (Map.delete uuid)
                      else (do
                              attempts <- atomically $ Map.findWithDefault 0 uuid <$> readTVar (acAttempts ac)
                              when (attempts > 0) $ do
                                let delaySec = if attempts == 1 then 5 else 15 :: Int
                                threadDelay (delaySec * 1000000)
                              fetchAndDecode ac capUrl uuid)
                            `finally` atomically (modifyTVar' (acActive ac) (subtract 1))
            pure True

-- | Look up a decoded animation asset.
lookupAnimation :: AnimCache -> LLUUID -> IO (Maybe AnimAsset)
lookupAnimation ac uuid = do
  entries <- atomically $ readTVar (acEntries ac)
  case Map.lookup uuid entries of
    Just (ACEReady _ _ a) -> pure (Just a)
    _                     -> pure Nothing

-- | Get cache statistics: (decoded, failed, active).
animCacheStats :: AnimCache -> IO (Int, Int, Int)
animCacheStats ac = do
  d <- readIORef (acDecoded ac)
  f <- readIORef (acFailed ac)
  a <- atomically (readTVar (acActive ac))
  pure (d, f, a)

-- | [RETAINER-CENSUS] rows for the animation cache.
--
--  * @animEntries@ — 'Map.size' of 'acEntries' (Ready + in-flight + failed).
--  * @animReady@   — resident decoded assets. THIS is the row the cap bounds.
--  * @animKeysK@   — Σ keyframes over all resident assets, in THOUSANDS.
--    ~150 B/keyframe-object-group, so @animKeysK × 150@ ≈ live KB held by this
--    container. If that tracks the @ghcLiveMB@ slope in the same line, the
--    animation cache IS the ratchet; if it is flat while @ghcLiveMB@ climbs, it
--    is not, and this container is acquitted rather than merely un-measured.
--
-- All three are O(1) reads of running gauges — no traversal, no allocation, and
-- forcing nothing (the map is already strict in its entries, so unlike a lazy
-- nest there is no "measuring it destroys the evidence" hazard here).
animCacheCensus :: AnimCache -> IO [(String, Int)]
animCacheCensus ac = do
  (n, r, k) <- atomically $ do
    m <- readTVar (acEntries ac)
    r <- readTVar (acReadyN ac)
    k <- readTVar (acKeyTotal ac)
    pure (Map.size m, r, k)
  pure [ ("animEntries", n), ("animReady", r), ("animKeysK", k `div` 1000) ]

-- | Count how many of @uus@ are NOT resident as decoded assets — the
-- DUPLICATE-PIN witness for walker-hunt v2 §2.
--
-- Callers pass the asset UUIDs currently pinned by @asPlaying@ across all
-- avatars. Each such UUID holds a whole 'AnimAsset' in 'AnimPlayback' by a
-- STRICT field, independently of this cache. A UUID that is pinned but absent
-- here is an asset this cache has already dropped (evicted, or TP-cleared)
-- while a playback entry still roots it: the next avatar to play the same
-- animation cold-misses and decodes a SECOND live copy of identical content.
-- A nonzero, climbing @animPinned@ therefore means the cap is bounding the
-- CACHE and not the HEAP — the mechanism that removes the cap's ceiling.
--
-- O(#pinned) map lookups against one snapshot, run once per census window.
animCachePinned :: AnimCache -> [LLUUID] -> IO Int
animCachePinned ac uus = do
  m <- readTVarIO (acEntries ac)
  let notResident u = case Map.lookup u m of
        Just (ACEReady _ _ _) -> False
        _                     -> True
  pure $! length (filter notResident uus)

-- | Drop every resident DECODED asset, keeping the in-flight and retry
-- bookkeeping. Returns the pre-retire @(entries, ready, keyframes)@ for logging.
-- Called from the teleport handler's Phase-2 cache clear; see the call site for
-- the repopulation-cost argument. Summary of why this is safe:
--
--  * ONLY 'ACEReady' entries go. 'ACEDownloading' markers must survive or a
--    concurrent 'requestAnimation' for the same UUID would start a SECOND fetch
--    for an asset already in flight, and the in-flight worker's 'markReady'
--    would then land in a map that no longer expects it. 'ACEFailed' entries
--    must survive or the 3-attempt retry budget resets and a permanently-404
--    animation is re-attempted from scratch at every hop.
--  * Nothing is freed. These are ordinary GC-managed Haskell values, so a
--    dropped map entry is a dropped REFERENCE, not a deallocation: any asset
--    still reachable from a live avatar's @asPlaying@ stays alive and keeps
--    animating correctly. There is no aliasing hazard and no refcount to keep —
--    the collector is the refcount. (Contrast the off-heap @Ptr Float@ palettes
--    cleared a few lines away in TeleportHandler, where a wrong drop IS a
--    use-after-free and the code has to reason about ownership.)
--  * Repopulation is the cold-miss fetch this module was already designed
--    around — the exact path the FIFO cap's eviction has always relied on.
retireAnimCacheAssets :: AnimCache -> IO (Int, Int, Int)
retireAnimCacheAssets ac = atomically $ do
  m <- readTVar (acEntries ac)
  r <- readTVar (acReadyN ac)
  k <- readTVar (acKeyTotal ac)
  let keep e = case e of { ACEReady{} -> False; _ -> True }
  writeTVar (acEntries ac) $! Map.filter keep m
  writeTVar (acReadyN ac) 0
  writeTVar (acKeyTotal ac) 0
  writeTVar (acOrder ac) IntMap.empty
  pure (Map.size m, r, k)

fetchAndDecode :: AnimCache -> String -> LLUUID -> IO ()
fetchAndDecode ac capUrl uuid = do
  let url = capUrl ++ "/?animatn_id=" ++ uuidToString uuid
  result <- try' $ do
    req <- HC.parseRequest url
    withHttpSlot (acThrottle ac) httpLbsCaptured req (acManager ac)
  case result of
    Left e -> markFailed ac uuid ("fetch: " ++ take 200 (show e))
    Right resp -> do
      let status = HT.statusCode (HC.responseStatus resp)
          body = LBS.toStrict (HC.responseBody resp)
      if status < 200 || status >= 300
        then markFailed ac uuid ("HTTP " ++ show status)
        else do
          -- [ANIM-COUNTS]: decode under `try`. The `try` above only
          -- covered the HTTP fetch, so a decoder throw killed this forked thread
          -- and left the entry ACEDownloading forever (never retried).
          decoded <- try' (evaluate (decodeAnim body))
          case decoded of
            Left e -> markFailed ac uuid ("decode threw: " ++ take 200 (show e))
            Right (Left err) -> markFailed ac uuid ("decode: " ++ err)
            Right (Right asset) -> markReady ac uuid asset
  where
    try' :: IO a -> IO (Either SomeException a)
    try' = try

-- | [ANIM-LIMIT] An animation that is asked for again becomes the newest: every message about an avatar's animations asks for
-- all of them, so what avatars use now goes last. Only above three quarters of a limit; an ordinary session never gets
-- there, and its requests write nothing here.
touchReady :: AnimCache -> LLUUID -> STM ()
touchReady ac uuid = do
  n <- readTVar (acReadyN ac)
  k <- readTVar (acKeyTotal ac)
  let near have cap = have > cap - cap `div` 4
  when (near n (acCountCap ac) || near k (acKeyCap ac)) $ do
    m <- readTVar (acEntries ac)
    newest <- readTVar (acInsertSeq ac)
    case Map.lookup uuid m of
      Just (ACEReady s ks asset) | s /= newest -> do
        let !s' = newest + 1
        writeTVar (acInsertSeq ac) s'
        writeTVar (acEntries ac) $! Map.insert uuid (ACEReady s' ks asset) m
        modifyTVar' (acOrder ac) (IntMap.insert s' uuid . IntMap.delete s)
      _ -> pure ()

-- | [ANIM-LIMIT] For the Gate: pieces, keys and order as they are kept, and as they come out of the entries. Walks everything.
animCacheBooks :: AnimCache -> IO ((Int, Int, [(Int, LLUUID)]), (Int, Int, [(Int, LLUUID)]))
animCacheBooks ac = atomically $ do
  m <- readTVar (acEntries ac)
  n <- readTVar (acReadyN ac)
  k <- readTVar (acKeyTotal ac)
  order <- readTVar (acOrder ac)
  let ready = [ (s, u, animAssetKeyCount a) | (u, ACEReady s _ a) <- Map.toList m ]
  pure ( (n, k, IntMap.toAscList order)
       , (length ready, sum [ ks | (_, _, ks) <- ready ], sortOn fst [ (s, u) | (s, u, _) <- ready ]) )

markReady :: AnimCache -> LLUUID -> AnimAsset -> IO ()
markReady ac uuid asset = do
  -- Payload gauge, computed OUTSIDE the transaction: one pass over the asset we
  -- were just handed. Doing it inside would re-run it on every STM retry.
  let !nKeys = animAssetKeyCount asset
  t0 <- getMonotonicTimeNSec
  -- Insert as Ready AND hold both limits in ONE STM transaction, so nobody ever sees the cache over its limits. The forkIO
  -- worker calls this; concurrent workers serialize on the acEntries TVar, each sees the inserts before it.
  (evicted, nReady, keysNow, thrownOut) <- atomically $ do
    seqNo <- readTVar (acInsertSeq ac)
    let !seqNo' = seqNo + 1
    writeTVar (acInsertSeq ac) seqNo'
    m0 <- readTVar (acEntries ac)
    -- Re-admitting a UUID that is ALREADY Ready replaces the value, so the
    -- outgoing payload must be subtracted or both gauges drift up forever and
    -- animKeysK stops being a live-bytes proxy. (Reachable: a cap-evicted or
    -- TP-cleared anim that is requested again re-decodes into this same slot.)
    let (!dReady, !dKeys, oldSeq) = case Map.lookup uuid m0 of
          Just (ACEReady s0 k0 _) -> (0 :: Int, nKeys - k0, Just s0)
          _                       -> (1,        nKeys,      Nothing)
    writeTVar (acEntries ac) $! Map.insert uuid (ACEReady seqNo' nKeys asset) m0
    modifyTVar' (acOrder ac)    (IntMap.insert seqNo' uuid . maybe id IntMap.delete oldSeq)
    modifyTVar' (acReadyN ac)   (+ dReady)
    modifyTVar' (acKeyTotal ac) (+ dKeys)
    -- [ANIM-LIMIT] Over a limit: the oldest goes, one step after the other, until both limits hold. 'acOrder' names it, so an
    -- insert never walks or sorts the entries. Never the one just put in (the last of the order): a single animation larger
    -- than the limit must still be able to play.
    -- Only Ready entries are in the order (NEVER an in-flight ACEDownloading or a retry-pending ACEFailed: dropping those
    -- strands the worker's pending insert and/or loses the retry budget). The retry count of what goes is forgotten with it.
    -- A playback holds its asset itself ('apAsset'): an avatar in the middle of a thrown-out animation dances on.
    let throwOut gone = do
          n <- readTVar (acReadyN ac)
          k <- readTVar (acKeyTotal ac)
          order <- readTVar (acOrder ac)
          case IntMap.minViewWithKey order of
            Just ((s, u), rest) | (n > acCountCap ac || k > acKeyCap ac) && s /= seqNo' -> do
              m <- readTVar (acEntries ac)
              let !lost = case Map.lookup u m of
                    Just (ACEReady _ ku _) -> ku
                    _                      -> 0
              writeTVar (acEntries ac) $! Map.delete u m
              writeTVar (acOrder ac) rest
              modifyTVar' (acAttempts ac) (Map.delete u)
              writeTVar (acReadyN ac) $! n - 1
              writeTVar (acKeyTotal ac) $! k - lost
              throwOut (u : gone)
            _ -> pure (reverse gone)
    victims <- throwOut []
    modifyTVar' (acThrownOut ac) (+ length victims)
    (,,,) victims <$> readTVar (acReadyN ac) <*> readTVar (acKeyTotal ac) <*> readTVar (acThrownOut ac)
  t1 <- getMonotonicTimeNSec
  -- From the first throw-out on every arrival has its line: who came, who went, what is resident, how long it took.
  -- In 2026 no captured log had ever reached the count limit; the key limit is reached after ~20 minutes in a full club.
  when (thrownOut > 0) $ do
    let id8 = take 8 . uuidToString
    putStrLn $ "[ANIM-LIMIT] in=" ++ id8 uuid ++ " keys=" ++ show nKeys ++ " out=" ++ unwords (map id8 evicted)
             ++ " | pieces=" ++ show nReady ++ " keysK=" ++ show (keysNow `div` 1000) ++ " outTotal=" ++ show thrownOut
             ++ " us=" ++ show ((t1 - t0) `div` 1000)
    hFlush stdout
  -- S1c: queue the serialized keyframe blob for the render-thread register drain.
  -- Serialization is a pure ByteString build (no engine call) so it is safe here
  -- on the forkIO fetch worker; ONLY the FFI register crosses on the render thread.
  -- The blob is forced to WHNF into the queue so the strict cons keeps no thunk
  -- referencing the (about-to-be-dropped-under-GC-relief) decoded asset spine.
  when animRegistryEnabled $ do
    let !blob = serializeAnimAsset asset
    atomicModifyIORef' (acRegisterQueue ac) (\q -> ((uuid, blob) : q, ()))
  n <- atomicModifyIORef' (acDecoded ac) (\x -> (x + 1, x + 1))
  when (n <= 10) $ do
    putStrLn $ "[ANIM] Fetched " ++ take 8 (uuidToString uuid)
             ++ " (" ++ show (length (aaJoints asset)) ++ " joints, "
             ++ show (aaDuration asset) ++ "s duration, pri="
             ++ show (aaPriority asset) ++ ")"
    hFlush stdout

markFailed :: AnimCache -> LLUUID -> String -> IO ()
markFailed ac uuid reason = do
  atomically $ do
    m0 <- readTVar (acEntries ac)
    -- Defensive gauge upkeep: overwriting a Ready entry with Failed is not
    -- reachable on today's paths (only ACEFailed is retryable, so a Ready entry
    -- is never re-fetched), but if it ever becomes reachable the running
    -- counters must not be left over-counting a payload that is now gone.
    case Map.lookup uuid m0 of
      Just (ACEReady s0 k0 _) -> do
        modifyTVar' (acOrder ac)    (IntMap.delete s0)
        modifyTVar' (acReadyN ac)   (subtract 1)
        modifyTVar' (acKeyTotal ac) (subtract k0)
      _ -> pure ()
    writeTVar (acEntries ac) $! Map.insert uuid (ACEFailed reason) m0
    modifyTVar' (acAttempts ac) $ Map.insertWith (+) uuid 1
  n <- atomicModifyIORef' (acFailed ac) (\x -> (x + 1, x + 1))
  when (n <= 5) $ do
    putStrLn $ "[ANIM FAIL] " ++ take 8 (uuidToString uuid) ++ ": " ++ reason
    hFlush stdout

-- | Drain up to @maxN@ pending (uuid, blob) register entries from the S1c queue.
-- Called ONCE per frame on the render thread; the returned batch is registered
-- via the engine FFI by the caller. Bounded so a decode burst can't stall a
-- single frame with hundreds of FFI calls (the queue drains over a few frames;
-- register rate is capped by the 16-concurrent fetch limit anyway).
drainAnimRegisterQueue :: AnimCache -> Int -> IO [(LLUUID, ByteString)]
drainAnimRegisterQueue ac maxN =
  atomicModifyIORef' (acRegisterQueue ac) $ \q ->
    let (batch, rest) = splitAt maxN q
    in (rest, batch)

-- | The [ANIMREG] runtime-counter's last-printed engine-registered count, so the
-- render loop can self-silence the line unless a register happened since.
animRegLastPrintRef :: AnimCache -> IORef Int
animRegLastPrintRef = acRegLastPrint
