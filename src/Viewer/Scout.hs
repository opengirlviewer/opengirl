{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | VENUE SCOUT — rank grid regions by live avatar count.
--
-- WHY: every perf/crowd measurement this project has taken was pinned to one
-- venue. That is a single point of failure both technically (one region's
-- content mix is not the grid's) and socially (one landowner's ban button
-- ended TestVenue access on 2026-07-31). The scout produces a ranked, dated list
-- of populated regions plus their region HANDLES, which is simultaneously:
--   * the venue-selection input for A/B testing, and
--   * the teleport-target database the tour automation was missing (we could
--     previously only auto-TP to handles we had already visited by hand).
--
-- MODE SELECTOR, NOT A FEATURE GATE
-- ---------------------------------
-- CLAUDE.md's rule is that features ship default-ON and flags are opt-OUT.
-- OPENGIRL_SCOUT is deliberately default-OFF and that is NOT a violation:
-- it is a *mode selector*, the same class of thing as the existing
-- @--audio-worker@ / @--texture-worker@ / @--smoke-test@ argv subcommands.
-- The rule exists to stop working features rotting behind forgotten
-- opt-in flags. A mode selector cannot rot that way — it has no "off"
-- behaviour to forget, because when it is unset the viewer simply does the
-- other thing (plays normally). Turning scout mode "on by default" would
-- mean the viewer refuses to run as a viewer, which is incoherent. The
-- protocol work this module depends on (MapItemRequest/Reply, below) IS
-- shipped unconditionally: the Low #411 dispatch fires in every session.
-- No GUI consumer subscribes to it yet, so the World Map panel still shows
-- the legacy MapBlockReply byte -- that is a filed follow-up, not a claim.
--
-- WHAT WAS ACTUALLY MISSING IN THE PROTOCOL LAYER
-- ----------------------------------------------
-- Already wired before this change: MapBlockRequest (Low #407),
-- MapNameRequest (Low #408), MapBlockReply (Low #409, parsed including its
-- @Agents@ byte). Present in @_message_template.msg@ but never implemented:
-- MapItemRequest (Low #410) and MapItemReply (Low #411). That gap matters,
-- because MapBlockReply's @Agents@ byte is legacy — LL's own viewer reads it
-- and discards it, and the avatar counts the SL world map really draws come
-- from MapItemReply with ItemType = MAP_ITEM_AGENT_LOCATIONS. So the scout
-- collects BOTH and reports BOTH columns rather than assuming which is live.
--
-- [DEVTOOLS] DEV FLAVOR ONLY (TPV-FIX item 1, 2026-12-07)
-- ---------------------------------------------------
-- The scout is a fleet tool, not a viewer feature, so only the dev flavor (cabal
-- -f +dev-tools -> BG_DEV_TOOLS) compiles it. The user flavor keeps the same exports
-- as stubs: 'scoutEnabled' answers False (the dev build's answer with OPENGIRL_SCOUT
-- unset) and 'runScout' does nothing, so a user build never reads a OPENGIRL_SCOUT*
-- name, never sends a map query on its own and never writes a scout report.
module Viewer.Scout
  ( scoutEnabled
  , runScout
  ) where

#ifndef BG_DEV_TOOLS
import Viewer.UdpCircuit (UdpConfig)

{-# INLINE scoutEnabled #-}
scoutEnabled :: IO Bool
scoutEnabled = pure False

{-# INLINE runScout #-}
runScout :: UdpConfig -> IO () -> IO ()
runScout _ _ = pure ()
#else
import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (when, unless, forM_)
import Data.IORef
import Data.Int (Int32)
import Data.List (sortBy, intercalate, isPrefixOf)
import Data.Ord (comparing, Down(..))
import Data.Time.Clock (getCurrentTime)
import Data.Word (Word8, Word16, Word32, Word64)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import qualified Data.Map.Strict as Map

import LLCommon.UUID (uuidToString)
import Viewer.UdpCircuit
  ( UdpConfig(..)
  , sendMapBlockRequest
  , sendMapNameRequest
  , sendMapItemRequest
  , sendLogoutRequest
  , mapItemAgentLocations
  , regionHandleFromGrid
  )

#if defined(mingw32_HOST_OS)
import Foreign.Ptr (Ptr)
#endif

-- ============================================================
-- Configuration
-- ============================================================

-- | Scout mode is requested with @OPENGIRL_SCOUT=1@.
scoutEnabled :: IO Bool
scoutEnabled = do
  v <- lookupEnv "OPENGIRL_SCOUT"
  pure $ case v of
    Just s | s `elem` ["1", "true", "TRUE", "yes", "on"] -> True
    _ -> False

data ScoutCfg = ScoutCfg
  { scCenterX   :: !Int      -- ^ sweep window centre, grid X
  , scCenterY   :: !Int      -- ^ sweep window centre, grid Y
  , scRadius    :: !Int      -- ^ half-width of the sweep window, in regions
  , scTileW     :: !Int      -- ^ regions per MapBlockRequest, X
  , scTileH     :: !Int      -- ^ regions per MapBlockRequest, Y
  , scSweepMs   :: !Int      -- ^ pacing between MapBlockRequests
  , scNameMs    :: !Int      -- ^ pacing between MapNameRequests
  , scItemMs    :: !Int      -- ^ pacing between MapItemRequests
  , scMaxItemQ  :: !Int      -- ^ cap on MAP_ITEM_AGENT_LOCATIONS queries
  , scSettleSec :: !Int      -- ^ seconds to wait for straggler replies
  , scWarmupSec :: !Int      -- ^ seconds to let login settle before querying
  , scOutPath   :: !FilePath
  , scNamesFile :: !(Maybe FilePath)
  , scNoExit    :: !Bool
  } deriving (Show)

readCfg :: IO ScoutCfg
readCfg = do
  let envInt k d = do
        v <- lookupEnv k
        pure $ case v >>= readMaybeInt of
          Just n  -> n
          Nothing -> d
  cx <- envInt "OPENGIRL_SCOUT_X" 1000
  cy <- envInt "OPENGIRL_SCOUT_Y" 1000
  r  <- envInt "OPENGIRL_SCOUT_RADIUS" 96
  tw <- envInt "OPENGIRL_SCOUT_TILEW" 32
  th <- envInt "OPENGIRL_SCOUT_TILEH" 8
  sm <- envInt "OPENGIRL_SCOUT_SWEEP_MS" 200
  nm <- envInt "OPENGIRL_SCOUT_NAME_MS" 300
  im <- envInt "OPENGIRL_SCOUT_ITEM_MS" 60
  mq <- envInt "OPENGIRL_SCOUT_MAXQ" 2000
  st <- envInt "OPENGIRL_SCOUT_SETTLE" 25
  wu <- envInt "OPENGIRL_SCOUT_WARMUP" 20
  outP <- maybe "C:/babygirl_arm4/_scout_report.txt" id <$> lookupEnv "OPENGIRL_SCOUT_OUT"
  nf <- lookupEnv "OPENGIRL_SCOUT_NAMES"
  nx <- lookupEnv "OPENGIRL_SCOUT_NOEXIT"
  pure ScoutCfg
    { scCenterX = cx, scCenterY = cy, scRadius = r
    , scTileW = max 1 tw, scTileH = max 1 th
    , scSweepMs = max 0 sm, scNameMs = max 0 nm, scItemMs = max 0 im
    , scMaxItemQ = max 0 mq, scSettleSec = max 0 st, scWarmupSec = max 0 wu
    , scOutPath = outP, scNamesFile = nf
    , scNoExit = maybe False (`elem` ["1","true","yes","on"]) nx
    }

readMaybeInt :: String -> Maybe Int
readMaybeInt s = case reads s of
  [(n, rest)] | all (`elem` (" \t\r\n" :: String)) rest -> Just n
  _ -> Nothing

-- | Curated fallback seeds: welcome areas, infohubs and long-lived public
-- venues that may sit OUTSIDE the default sweep window. Resolved by
-- MapNameRequest, whose answer arrives as MapBlockReply — so seeds land in
-- the same accumulator as the sweep and get agent-queried identically.
-- Override with a newline-delimited file via @OPENGIRL_SCOUT_NAMES@.
--
-- CAVEAT: seeds are a BONUS, not the backbone. OpenGirl.hs prefers the
-- UntrustedSimulatorMessage capability for MapNameRequest and only falls back
-- to UDP when that cap is absent, which suggests UDP name lookup may be
-- deprecated on Agni. The scout uses the UDP path (it has no caps map), so
-- seeds may silently resolve nothing. The grid sweep does NOT share this
-- doubt: MapBlockRequest is the same UDP call the working World Map panel
-- uses. If a seed venue is missing from the report, widen the sweep window
-- (OPENGIRL_SCOUT_RADIUS) rather than trusting the seed list to cover it.
defaultSeeds :: [String]
defaultSeeds =
  [ "Ahern", "Morris", "Dore", "Bonifacio"          -- Welcome Area quad
  , "Waterhead", "Violet", "Hyles", "Lumpy"          -- classic infohubs
  , "Smith", "Cowell", "Denby", "Bridport"
  , "Fogbound"
  , "Help Island Public"
  , "Social Island 1", "Social Island 2", "Social Island 3"
  , "Social Island 4", "Social Island 5", "Social Island 6"
  , "Social Island 7", "Social Island 8", "Social Island 9"
  , "Social Island 10"
  , "London City", "London City Soho", "London City Hyde Park"
  , "London City Chelsea", "London City Camden"
  , "Bay City - Harkness", "Bay City - Bayside"
  , "Da Boom", "Luskwood", "Zindra"
  , "Mauve", "Nova Albion", "Kissa", "Perry"
  ]

-- ============================================================
-- Driver
-- ============================================================

-- | Run the scout. Intended to be 'forkIO'd right after the UDP circuit is
-- up. Blocks for the duration of the sweep, writes the report, then ends the
-- process (unless @OPENGIRL_SCOUT_NOEXIT=1@).
--
-- The @preExit@ action is supplied by the caller so this module stays
-- decoupled from the viewer's PID-file bookkeeping.
runScout :: UdpConfig -> IO () -> IO ()
runScout cfg preExit = do
  sc <- readCfg
  say "==================== VENUE SCOUT ===================="
  say $ "config: " ++ show sc
  -- Floor the warmup: it doubles as the guard that lets wireCallbacks run
  -- before we chain onto ucOnMapBlockReply (see below). A user-supplied 0
  -- would reintroduce that race, so it is clamped rather than trusted.
  let warmup = max 10 (scWarmupSec sc)

  -- Accumulators. Populated from the UDP receive thread via the circuit
  -- callbacks, drained here on the scout thread.
  regionsRef <- newIORef (Map.empty :: Map.Map (Word16, Word16) RegionRow)
  itemAgentsRef <- newIORef (Map.empty :: Map.Map (Word16, Word16) Int)
  itemBlocksRef <- newIORef (0 :: Int)
  itemRepliesRef <- newIORef (0 :: Int)

  -- ORDER MATTERS. This thread is forked right after CompleteAgentMovement,
  -- but OpenGirl.hs does not call wireCallbacks until several hundred lines
  -- (and a moment) later. Installing our callbacks immediately would get them
  -- silently OVERWRITTEN by CallbackWiring's World Map handler, and the scout
  -- would then sweep the whole grid and report zero regions. So we take the
  -- warmup sleep FIRST and only then install — by which time wireCallbacks has
  -- long since run and there is something real to chain onto.
  say $ "warmup " ++ show warmup ++ "s (idle — no movement; also lets wireCallbacks land)..."
  sleepSec warmup

  -- CHAIN, don't clobber: CallbackWiring has by now installed the World Map
  -- panel's MapBlockReply handler. Overwriting it would silently break the
  -- in-viewer map; wrapping preserves it.
  prevBlockCb <- readIORef (ucOnMapBlockReply cfg)
  writeIORef (ucOnMapBlockReply cfg) $ \results -> do
    prevBlockCb results
    modifyIORef' regionsRef $ \m0 ->
      foldl (\m (gx, gy, nm, acc, flg, ag) ->
               Map.insertWith mergeRow (gx, gy)
                 (RegionRow nm acc flg (fromIntegral ag)) m)
            m0 results

  prevItemCb <- readIORef (ucOnMapItemReply cfg)
  writeIORef (ucOnMapItemReply cfg) $ \itemType blocks -> do
    prevItemCb itemType blocks
    when (itemType == mapItemAgentLocations) $ do
      modifyIORef' itemRepliesRef (+1)
      modifyIORef' itemBlocksRef (+ length blocks)
      -- MapItemReply carries NO region handle — only global metre coords per
      -- agent cluster. Attribute each cluster to a region by integer-dividing
      -- by the 256m region size. This is order-independent, so out-of-order
      -- or duplicated replies need no request/response correlation.
      -- Count only STRICTLY POSITIVE Extra. LL's own processMapItemReply
      -- guards agent-location inserts with `if (extra > 0)`, because sims
      -- also emit zero/sentinel blocks for this item type. Summing `max 1
      -- extra` instead would silently inflate every region that sent one.
      modifyIORef' itemAgentsRef $ \m0 ->
        foldl (\m (gxm, gym, _iid, extra, _e2, _nm) ->
                 let key = ( fromIntegral (gxm `div` 256) :: Word16
                           , fromIntegral (gym `div` 256) :: Word16 )
                     n = fromIntegral extra :: Int
                 in if n > 0 then Map.insertWith (+) key n m else m)
              m0 blocks

  -- ---- Phase 0: self-test -------------------------------------------------
  -- RegionHandle 0 means "the sim fills in my current region". If this never
  -- produces a MapItemReply, item queries are unavailable on this grid/build
  -- and the ranking must fall back to MapBlockReply's legacy Agents byte —
  -- so we check it explicitly rather than silently reporting zeros.
  say "phase 0: MapItemRequest self-test (handle=0 = current region)"
  sendMapItemRequest cfg mapItemAgentLocations 0
  sleepSec 5
  selfTestReplies <- readIORef itemRepliesRef
  let itemsLive = selfTestReplies > 0
  say $ "phase 0: item replies=" ++ show selfTestReplies
     ++ (if itemsLive
           then "  => MAP_ITEM_AGENT_LOCATIONS is LIVE"
           else "  => no reply yet (not fatal; re-checked after the sweep)")

  -- ---- Phase 1a: seed names ----------------------------------------------
  seeds <- loadSeeds sc
  say $ "phase 1a: resolving " ++ show (length seeds) ++ " seed names"
  forM_ seeds $ \nm -> do
    _ <- try (sendMapNameRequest cfg nm) :: IO (Either SomeException ())
    sleepMs (scNameMs sc)

  -- ---- Phase 1b: grid sweep ----------------------------------------------
  let x0 = max 0 (scCenterX sc - scRadius sc)
      x1 = min 65535 (scCenterX sc + scRadius sc)
      y0 = max 0 (scCenterY sc - scRadius sc)
      y1 = min 65535 (scCenterY sc + scRadius sc)
      tiles = [ (tx, min x1 (tx + scTileW sc - 1), ty, min y1 (ty + scTileH sc - 1))
              | ty <- [y0, y0 + scTileH sc .. y1]
              , tx <- [x0, x0 + scTileW sc .. x1] ]
  say $ "phase 1b: grid sweep x=[" ++ show x0 ++ ".." ++ show x1 ++ "] y=["
     ++ show y0 ++ ".." ++ show y1 ++ "] in " ++ show (length tiles)
     ++ " tiles of " ++ show (scTileW sc) ++ "x" ++ show (scTileH sc)
     ++ " @" ++ show (scSweepMs sc) ++ "ms"
  forM_ (zip [1 :: Int ..] tiles) $ \(i, (ax, bx, ay, by)) -> do
    _ <- try (sendMapBlockRequest cfg (fromIntegral ax) (fromIntegral bx)
                                      (fromIntegral ay) (fromIntegral by))
           :: IO (Either SomeException ())
    when (i `mod` 25 == 0) $ do
      found <- Map.size <$> readIORef regionsRef
      say $ "  sweep " ++ show i ++ "/" ++ show (length tiles)
         ++ "  regions so far=" ++ show found
    sleepMs (scSweepMs sc)

  say $ "phase 1 settle " ++ show (scSettleSec sc) ++ "s..."
  sleepSec (scSettleSec sc)
  regions0 <- readIORef regionsRef
  say $ "phase 1 done: " ++ show (Map.size regions0) ++ " regions discovered"

  -- ---- Phase 2: per-region agent-location queries ------------------------
  -- Ordered so that if the cap bites, we still cover the regions nearest the
  -- sweep centre (which is where the mainland hubs are) rather than an
  -- arbitrary corner.
  let byCentre (gx, gy) =
        let dx = fromIntegral gx - scCenterX sc
            dy = fromIntegral gy - scCenterY sc
        in dx * dx + dy * dy
      targets = take (scMaxItemQ sc)
              $ sortBy (comparing byCentre)
              $ Map.keys regions0
  say $ "phase 2: MAP_ITEM_AGENT_LOCATIONS for " ++ show (length targets)
     ++ " regions (cap=" ++ show (scMaxItemQ sc) ++ ") @"
     ++ show (scItemMs sc) ++ "ms"
  forM_ (zip [1 :: Int ..] targets) $ \(i, (gx, gy)) -> do
    _ <- try (sendMapItemRequest cfg mapItemAgentLocations (regionHandleFromGrid gx gy))
           :: IO (Either SomeException ())
    when (i `mod` 100 == 0) $ do
      nb <- readIORef itemBlocksRef
      say $ "  items " ++ show i ++ "/" ++ show (length targets)
         ++ "  blocks so far=" ++ show nb
    sleepMs (scItemMs sc)

  say $ "phase 2 settle " ++ show (scSettleSec sc) ++ "s..."
  sleepSec (scSettleSec sc)

  -- ---- Report -------------------------------------------------------------
  regions <- readIORef regionsRef
  items <- readIORef itemAgentsRef
  nBlocks <- readIORef itemBlocksRef
  nReplies <- readIORef itemRepliesRef
  now <- getCurrentTime
  regionName <- readIORef (ucRegionName cfg)

  let rows = [ ScoutRow
                 { srGrid = k
                 , srName = rrName v
                 , srHandle = regionHandleFromGrid (fst k) (snd k)
                 , srItemAgents = Map.findWithDefault 0 k items
                 , srBlockAgents = rrAgents v
                 , srAccess = rrAccess v
                 }
             | (k, v) <- Map.toList regions ]
      -- Rank by the live source (item queries). Fall back to the legacy
      -- MapBlockReply byte only if item queries produced nothing at all,
      -- and say so loudly in the report rather than pretending.
      itemsUsable = nReplies > 0 && any ((> 0) . srItemAgents) rows
      rankKey r = if itemsUsable then srItemAgents r else srBlockAgents r
      ranked = filter ((> 0) . rankKey)
             $ sortBy (comparing (Down . rankKey)) rows
      allSorted = sortBy (comparing srName) rows

  say ""
  say $ "SOURCE: " ++ (if itemsUsable
                        then "MapItemReply/AGENT_LOCATIONS (live)"
                        else "MapBlockReply.Agents byte (LEGACY FALLBACK — item queries returned nothing)")
  say $ "regions=" ++ show (length rows) ++ "  populated=" ++ show (length ranked)
     ++ "  itemReplies=" ++ show nReplies ++ "  itemBlocks=" ++ show nBlocks
  say ""
  forM_ (zip [1 :: Int ..] (take 60 ranked)) $ \(i, r) ->
    say $ "rank=" ++ show i
       ++ " region=" ++ srName r
       ++ " handle=" ++ show (srHandle r)
       ++ " agents=" ++ show (rankKey r)

  let hdr =
        [ "# opengirlH VENUE SCOUT"
        , "# generated       : " ++ show now
        , "# agent           : " ++ uuidToString (ucAgentId cfg)
        , "# login region    : " ++ regionName
        , "# sweep window    : x=[" ++ show x0 ++ ".." ++ show x1 ++ "] y=[" ++ show y0 ++ ".." ++ show y1 ++ "]"
        , "# sweep tiles     : " ++ show (length tiles) ++ " of " ++ show (scTileW sc) ++ "x" ++ show (scTileH sc)
                                 ++ " @" ++ show (scSweepMs sc) ++ "ms"
        , "# seed names      : " ++ show (length seeds) ++ " @" ++ show (scNameMs sc) ++ "ms"
        , "# item queries    : " ++ show (length targets) ++ " @" ++ show (scItemMs sc) ++ "ms (cap " ++ show (scMaxItemQ sc) ++ ")"
        , "# item replies    : " ++ show nReplies ++ " replies / " ++ show nBlocks ++ " blocks"
        , "# regions found   : " ++ show (length rows)
        , "# populated       : " ++ show (length ranked)
        , "# RANKING SOURCE  : " ++ (if itemsUsable
                                      then "MapItemReply ItemType=6 MAP_ITEM_AGENT_LOCATIONS (sum of Extra per region)"
                                      else "MapBlockReply.Agents U8 -- LEGACY FALLBACK, item queries returned nothing")
        , "#"
        , "# agents_item  = sum of MapItemReply(AGENT_LOCATIONS).Extra, attributed to a"
        , "#                region by integer-dividing the reply's global metre coords by 256."
        , "#                This is what the SL world map itself displays."
        , "# agents_block = MapBlockReply's Agents byte. LL's own viewer parses and then"
        , "#                DISCARDS this field, so treat a zero here as uninformative."
        , "# handle       = region handle, directly usable as a teleport target"
        , "#                (sendTeleportToRegion) -- this file IS the tour/TP database."
        , "#"
        , "RANK\tAGENTS_ITEM\tAGENTS_BLOCK\tGRIDX\tGRIDY\tHANDLE\tACCESS\tREGION"
        ]
      rankLines =
        [ intercalate "\t"
            [ show i, show (srItemAgents r), show (srBlockAgents r)
            , show (fst (srGrid r)), show (snd (srGrid r))
            , show (srHandle r), show (srAccess r), srName r ]
        | (i, r) <- zip [1 :: Int ..] ranked ]
      dbLines =
        [ "" , "## TOUR DATABASE -- every region discovered this sweep"
        , "## NAME\tHANDLE\tGRIDX\tGRIDY\tAGENTS_ITEM" ] ++
        [ intercalate "\t"
            [ srName r, show (srHandle r)
            , show (fst (srGrid r)), show (snd (srGrid r))
            , show (srItemAgents r) ]
        | r <- allSorted ]
      body = unlines (hdr ++ rankLines ++ dbLines)

  w <- try (writeFile (scOutPath sc) body) :: IO (Either SomeException ())
  case w of
    Right () -> say $ "report written: " ++ scOutPath sc
    Left e   -> say $ "REPORT WRITE FAILED (" ++ scOutPath sc ++ "): " ++ show e
  say "===================================================="
  hFlush stdout

  -- ---- Clean exit ---------------------------------------------------------
  unless (scNoExit sc) $ do
    say "logging out..."
    _ <- try (sendLogoutRequest cfg) :: IO (Either SomeException ())
    sleepSec 2
    _ <- try preExit :: IO (Either SomeException ())
    hFlush stdout
    -- Deliberately abrupt. SessionCleanup.hs documents that this codebase must
    -- NOT run rendererShutdown ("touches corrupted heap and AVs") and relies on
    -- the OS to reclaim GPU/window resources at process death. The report file
    -- is already closed by writeFile and stdout is flushed, so terminating
    -- without DLL detach / atexit handlers is the safe shape here.
    hardExit

data RegionRow = RegionRow
  { rrName   :: !String
  , rrAccess :: !Word8
  , _rrFlags :: !Word32
  , rrAgents :: !Int
  }

-- | Later replies win on name/access, but keep the largest agent byte seen.
mergeRow :: RegionRow -> RegionRow -> RegionRow
mergeRow new old = new { rrAgents = max (rrAgents new) (rrAgents old) }

data ScoutRow = ScoutRow
  { srGrid        :: !(Word16, Word16)
  , srName        :: !String
  , srHandle      :: !Word64
  , srItemAgents  :: !Int
  , srBlockAgents :: !Int
  , srAccess      :: !Word8
  }

loadSeeds :: ScoutCfg -> IO [String]
loadSeeds sc = case scNamesFile sc of
  Nothing -> pure defaultSeeds
  Just fp -> do
    r <- try (readFile fp) :: IO (Either SomeException String)
    case r of
      Left e -> do
        say $ "seed file unreadable (" ++ fp ++ "): " ++ show e ++ " — using defaults"
        pure defaultSeeds
      Right s -> do
        let ns = [ t | l <- lines s
                     , let t = trim l
                     , not (null t), not ("#" `isPrefixOf` t) ]
        say $ "seed file " ++ fp ++ ": " ++ show (length ns) ++ " names"
        pure ns

trim :: String -> String
trim = f . f where f = reverse . dropWhile (`elem` (" \t\r\n" :: String))

say :: String -> IO ()
say m = putStrLn ("[SCOUT] " ++ m) >> hFlush stdout

sleepSec :: Int -> IO ()
sleepSec n = sleepMs (n * 1000)

-- | threadDelay in ms, chunked so a long settle can never overflow Int on a
-- 32-bit build and stays interruptible.
sleepMs :: Int -> IO ()
sleepMs n
  | n <= 0 = pure ()
  | n > 1000 = threadDelay 1000000 >> sleepMs (n - 1000)
  | otherwise = threadDelay (n * 1000)

#if defined(mingw32_HOST_OS)
foreign import ccall unsafe "windows.h GetCurrentProcess"
  c_GetCurrentProcess :: IO (Ptr ())
foreign import ccall unsafe "windows.h TerminateProcess"
  c_TerminateProcess :: Ptr () -> Word32 -> IO Int32

hardExit :: IO ()
hardExit = do
  h <- c_GetCurrentProcess
  _ <- c_TerminateProcess h 0
  pure ()
#else
hardExit :: IO ()
hardExit = pure ()   -- Windows-only project; nothing sane to do elsewhere.
#endif
#endif
