{-# LANGUAGE BangPatterns #-}

-- | AVATAR RENDER BUDGET (2026-07-11) — the "jelly-doll / max-avatars" lever every
-- shipping viewer pulls, made better. Rank the visible avatars by camera distance;
-- the nearest N (env 'OPENGIRL_AV_BUDGET'; DEFAULT = UNLIMITED = budget off, see
-- 'avBudgetNRef'; env 0 also = unlimited; internal N 0 = all cheap) keep the FULL
-- pipeline, and the OVER-BUDGET remainder render CHEAP. Cheap REMOVES NO DRAWS:
--
--   * ENGINE (draw_builder.cpp; the caller pushes the cheap avatar-LID set via
--     'FFI.engineAvBudgetSetCheap' before each build, see @engine_avbudget_set_cheap@):
--     occlusion filter skipped, and a LOD pick of selectLowestLOD, which falls back to
--     the ACTIVE slot (HIGH) under CREATOR LODS OUT. Since 11-18 [LOD-CHEAP-MED]
--     (draw_builder.cpp:20128-20134; opt-out OPENGIRL_LOD_CHEAP_MEDIUM=0) a mesh drops
--     to creator MEDIUM only when EVERY wearer of it in the build is cheap.
--   * HASKELL (this module drives the set): the palette / anim SOLVE + push is SKIPPED
--     for cheap avatars in the Phase-C skin loop, so their palette SSBO slot statues on
--     its last pose (frozen). No per-frame CPU.
--
-- The SAME cheap 'Set' gates both sides in the SAME frame (Haskell is the single rank
-- authority; the engine consumes the pushed LIDs) — zero cross-side skew.
--
-- HYSTERESIS: the budget edge must not flicker as avatars orbit across rank N. A cheap
-- avatar stays cheap until its rank climbs strictly inside @N-hyst@; a full avatar stays
-- full until its rank falls strictly outside @N+hyst@ (env 'OPENGIRL_AV_BUDGET_HYST',
-- default 4). The dead-band @[N-hyst, N+hyst)@ is the FRUSTGRACE-style boundary debounce.
--
-- BREATHING (v2, 2026-07-11): a frozen far avatar "breaks the club". Instead of statue-
-- freezing forever, a cheap avatar runs the FULL pose feed once every 'avBudgetCadence'
-- frames (env 'OPENGIRL_AV_BUDGET_CADENCE', default 6), STAGGERED per avatar by its UUID
-- hash so the cheap set's updates spread across frames rather than clustering on one
-- (the jerkiness lesson: reduce cadence, don't batch a spike). @OPENGIRL_AV_BUDGET_CADENCE=0@
-- restores the v1 statue behavior. This module only owns the flag + the @breathing@ funnel
-- counter; the per-avatar gate lives in the skin loop (OpenGirl.hs), which reuses the anim-
-- throttle 'animPhaseOf' UUID-hash phase as the stagger.
module Viewer.Frame.AvatarBudget
  ( readAvBudgetN
  , setAvBudgetN
  , setAvBudgetNUser
  , readAvBudgetUserN
  , setAvBudgetNFromSaved
  , announceAvBudgetEffective
  , avBudgetUnlimitedN
  , avBudgetAbabStep
  , clearAvBudgetState
  , avBudgetHyst
  , avBudgetCadence
  , computeAvatarBudget
  , readAvBudgetCheap
  , readAvBudgetForceFeed
  , noteAvBudgetFed
  , recordAvBudgetBreathing
  ) where

import           Control.Monad        (when)
import           Data.IORef
import           Data.List            (sortBy)
import qualified Data.Map.Strict      as Map
import           Data.Map.Strict      (Map)
import           Data.Ord             (comparing)
import qualified Data.Set             as Set
import           Data.Set             (Set)
import           GHC.Clock            (getMonotonicTime)
import           System.Environment   (lookupEnv)
import           System.IO            (hFlush, stdout)
import           System.IO.Unsafe     (unsafePerformIO)
import           Text.Read            (readMaybe)

import           LLCommon.UUID        (LLUUID)

-- | UNLIMITED sentinel (yeuph slider-UX spec 2026-07-25): internal N >= this means the
-- budget is OFF — every avatar gets the full pipeline. The historical env contract
-- 'OPENGIRL_AV_BUDGET=0' still means unlimited (mapped to the sentinel at seed time);
-- internally N=0 now means ALL-CHEAP (nobody full), so the SLIDER scale is monotonic:
-- 0 = everyone cheap .. N = nearest N full .. top = unlimited.
avBudgetUnlimitedN :: Int
avBudgetUnlimitedN = 1000

-- | The budget size N: the nearest N avatars keep the full pipeline. Lives in a ref so
-- the graphics-panel slider can change it LIVE (2026-07-25, yeuph). Seeded from env
-- 'OPENGIRL_AV_BUDGET' (env 0 = unlimited per the historical contract, stored as
-- 'avBudgetUnlimitedN'). DEFAULT = UNLIMITED (yeuph 2026-07-25, after the live-traced
-- budget-management-tax finding: with GPU decode restored, cheap-empty ran ~54.6ms vs
-- ~64ms managed at a settled ~70av venue — the boundary churn cost more than it saved.
-- Caveat: limited testing (one venue, no cross-TP rigor); the 0-wedge livelock was only
-- ever observed on CPU-decode builds. If heavy scenes need complexity lowering, the
-- intended design is a PRESSURE-GATED budget engaging in the background, not a lower
-- static default.) Consumers read per frame.
{-# NOINLINE avBudgetNRef #-}
avBudgetNRef :: IORef Int
avBudgetNRef = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_AV_BUDGET"
  newIORef $! case mv >>= readMaybe of
    Just v | v == 0    -> avBudgetUnlimitedN
           | v > 0     -> v
    _                  -> avBudgetUnlimitedN

-- | Current budget N. 0 = ALL cheap; >= 'avBudgetUnlimitedN' = unlimited (budget off).
{-# INLINE readAvBudgetN #-}
readAvBudgetN :: IO Int
readAvBudgetN = readIORef avBudgetNRef

-- | Set the budget N (graphics-panel slider). Clamped >= 0. Prints every effective
-- change so the run log records config transitions (the silent-default lesson).
{-# INLINE setAvBudgetN #-}
setAvBudgetN :: Int -> IO ()
setAvBudgetN v0 = do
  let !v = max 0 v0
  old <- readIORef avBudgetNRef
  when (v /= old) $ do
    writeIORef avBudgetNRef v
    let showN x = if x >= avBudgetUnlimitedN then "unlimited" else show x
    putStrLn $ "[AVBUDGET] N " ++ showN old ++ " -> " ++ showN v ++ " (slider)"
    hFlush stdout

-- | The USER's own budget setting: the value preferences.txt saves (key AvatarBudget).
-- Only the user's actions write it (the graphics-panel slider, Reset-to-Defaults, the saved
-- value restored at load); an env override (OPENGIRL_AV_BUDGET) or the ABAB diagnostic
-- changes only the EFFECTIVE N in 'avBudgetNRef', never this. Envy ruling 11-04: an env
-- override is never saved as the user's slider (a OPENGIRL_AV_BUDGET=1 leg had written N=1
-- into its kit's preferences.txt, and every later leg on that kit ran at N=1). Default =
-- UNLIMITED, the product default.
{-# NOINLINE avBudgetUserRef #-}
avBudgetUserRef :: IORef Int
avBudgetUserRef = unsafePerformIO (newIORef avBudgetUnlimitedN)

-- | The user's own setting, for the preferences save.
{-# INLINE readAvBudgetUserN #-}
readAvBudgetUserN :: IO Int
readAvBudgetUserN = readIORef avBudgetUserRef

-- | A USER change (slider, Reset-to-Defaults): sets the effective N and records it as the
-- user's own setting.
{-# INLINE setAvBudgetNUser #-}
setAvBudgetNUser :: Int -> IO ()
setAvBudgetNUser v0 = do
  writeIORef avBudgetUserRef (max 0 v0)
  setAvBudgetN v0

-- | Apply the SAVED budget (preferences.txt, key AvatarBudget, INTERNAL value — the
-- sentinel persists as itself). Precedence: an EXPLICIT OPENGIRL_AV_BUDGET env for this
-- run wins over the saved value (measurement arms stay deterministic); otherwise the
-- user's last slider position survives a clean exit (yeuph 2026-07-25). Either way the
-- saved value is kept as the user's own setting, so the next save writes it back unchanged.
{-# INLINE setAvBudgetNFromSaved #-}
setAvBudgetNFromSaved :: Int -> IO ()
setAvBudgetNFromSaved n = do
  writeIORef avBudgetUserRef (max 0 n)
  envOverride <- lookupEnv "OPENGIRL_AV_BUDGET"
  case envOverride of
    Just _  -> pure ()
    Nothing -> do
      writeIORef avBudgetNRef (max 0 n)
      let showN x = if x >= avBudgetUnlimitedN then "unlimited" else show x
      putStrLn $ "[AVBUDGET] N = " ++ showN (max 0 n) ++ " (restored from preferences)"
      hFlush stdout

-- | Announce the EFFECTIVE budget and the source that set it, once at startup, ALWAYS
-- (2026-07-26 yeuph: "it is supposed to start at a hundred, forever after"). The default
-- is unlimited; a launch that is NOT unlimited got there from exactly one of two places,
-- and this line names which:
--
--   * env      — an explicit OPENGIRL_AV_BUDGET for this run (measurement arms)
--   * saved    — the slider position restored from preferences.txt
--   * default  — neither ⇒ UNLIMITED
--
-- Called from 'loadPreferences' after the restore, outside its file-exists guard, so the
-- no-preferences-file case (which previously printed nothing at all) still reports.
{-# INLINE announceAvBudgetEffective #-}
announceAvBudgetEffective :: IO ()
announceAvBudgetEffective = do
  n <- readIORef avBudgetNRef
  mEnv <- lookupEnv "OPENGIRL_AV_BUDGET"
  let src = case mEnv of
              Just v  -> "env OPENGIRL_AV_BUDGET=" ++ v
              Nothing | n >= avBudgetUnlimitedN -> "default (unlimited) or saved-unlimited"
                      | otherwise               -> "saved slider position (preferences.txt)"
      showN x = if x >= avBudgetUnlimitedN then "unlimited (slider 100)" else show x
  putStrLn $ "[AVBUDGET] effective N = " ++ showN n ++ " <- " ++ src
  hFlush stdout

-- | Within-session budget ABAB (opt-in DIAGNOSTIC, default-off, deletable —
-- 2026-07-25, born from the sweep verdict: between-session budget comparisons are
-- noise-dominated; yeuph's same-crowd-same-viewpoint toggle is the right instrument).
-- Env @OPENGIRL_AV_BUDGET_ABAB=a,b,seconds@ (e.g. @30,1000,120@): alternate the budget
-- between a and b every s seconds. Each flip goes through 'setAvBudgetN', so the
-- @[AVBUDGET] N x -> y (slider)@ log line segments the trace for free.
{-# NOINLINE avBudgetAbabCfg #-}
avBudgetAbabCfg :: Maybe (Int, Int, Double)
avBudgetAbabCfg = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_AV_BUDGET_ABAB"
  pure $ case mv of
    Nothing -> Nothing
    Just s  -> case Prelude.break (== ',') s of
      (a, ',':rest) -> case Prelude.break (== ',') rest of
        (b, ',':per) -> case (readMaybe a, readMaybe b, readMaybe per) of
          (Just av, Just bv, Just pv) | av >= 0 && bv >= 0 && pv > 0 -> Just (av, bv, pv)
          _ -> error "OPENGIRL_AV_BUDGET_ABAB must be a,b,seconds (e.g. 30,1000,120)"
        _ -> error "OPENGIRL_AV_BUDGET_ABAB must be a,b,seconds"
      _ -> error "OPENGIRL_AV_BUDGET_ABAB must be a,b,seconds"

{-# NOINLINE avBudgetAbabStateRef #-}
avBudgetAbabStateRef :: IORef (Maybe (Double, Bool))  -- (phase start, currently on a)
avBudgetAbabStateRef = unsafePerformIO (newIORef Nothing)

-- | Advance the ABAB toggle (call once per frame, BEFORE reading the budget; no-op
-- unless the env is armed). First call seeds phase a.
{-# INLINE avBudgetAbabStep #-}
avBudgetAbabStep :: IO ()
avBudgetAbabStep = case avBudgetAbabCfg of
  Nothing -> pure ()
  Just (a, b, per) -> do
    now <- getMonotonicTime
    st <- readIORef avBudgetAbabStateRef
    case st of
      Nothing -> do
        writeIORef avBudgetAbabStateRef (Just (now, True))
        setAvBudgetN a
      Just (t0, onA)
        | now - t0 >= per -> do
            writeIORef avBudgetAbabStateRef (Just (now, not onA))
            setAvBudgetN (if onA then b else a)
        | otherwise -> pure ()

-- | Clear ALL budget state. Called on the n==0 frame path so a live slide to 0 leaves
-- no stale cheap set for the engine push or the hysteresis to resurrect (the engine
-- receives the resulting EMPTY set = force-high, and re-enabling starts fresh).
{-# INLINE clearAvBudgetState #-}
clearAvBudgetState :: IO ()
clearAvBudgetState = do
  writeIORef avBudgetCheapPrevRef   Set.empty
  writeIORef avBudgetCheapCurRef    Set.empty
  writeIORef avBudgetForceFeedRef   Set.empty
  writeIORef avBudgetLastFedPosRef  Map.empty
  writeIORef avBudgetLastBreatheRef Map.empty

-- | Boundary dead-band half-width in RANKS. Env 'OPENGIRL_AV_BUDGET_HYST' (default 4).
-- Clamped >= 0. A larger band trades a slightly stale budget edge for fewer promote/
-- demote flips as the crowd shuffles.
{-# NOINLINE avBudgetHyst #-}
avBudgetHyst :: Int
avBudgetHyst = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_AV_BUDGET_HYST"
  pure $! case mv >>= readMaybe of { Just v | v >= 0 -> v; _ -> 4 }

-- | Cheap-tier BREATHING cadence in FRAMES (v2). A cheap (over-budget) avatar runs the
-- FULL pose feed once every 'avBudgetCadence' frames — staggered per avatar by its UUID
-- hash (see the skin-loop gate) so cheap-avatar updates SPREAD across frames instead of
-- clustering on one (which would re-introduce the very jerk the throttle avoids). Env
-- 'OPENGIRL_AV_BUDGET_CADENCE' (default 6). Clamped >= 0. @0@ => v1 statue behavior
-- (cheap avatars freeze on their last pose forever — never fed).
{-# NOINLINE avBudgetCadence #-}
avBudgetCadence :: Int
avBudgetCadence = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_AV_BUDGET_CADENCE"
  pure $! case mv >>= readMaybe of { Just v | v >= 0 -> v; _ -> 6 }

-- | Persistent cheap-set from the previous frame (the hysteresis anchor). Top-level so
-- the per-frame 'computeAvatarBudget' can debounce the boundary without threading state
-- through the render loop.
{-# NOINLINE avBudgetCheapPrevRef #-}
avBudgetCheapPrevRef :: IORef (Set LLUUID)
avBudgetCheapPrevRef = unsafePerformIO (newIORef Set.empty)

-- | The cheap set computed THIS frame (written by 'computeAvatarBudget'). Lets a later
-- render stage in a disjoint do-scope (the engine skinned-build feed) read the same set
-- 'computeAvatarBudget' returned, without threading it through the frame loop.
{-# NOINLINE avBudgetCheapCurRef #-}
avBudgetCheapCurRef :: IORef (Set LLUUID)
avBudgetCheapCurRef = unsafePerformIO (newIORef Set.empty)

-- | Read this frame's over-budget (cheap-tier) avatar set — the value the most recent
-- 'computeAvatarBudget' produced. Used at the engine-build feed to translate cheap
-- avatar UUIDs to LocalIDs for 'FFI.engineAvBudgetSetCheap'.
{-# INLINE readAvBudgetCheap #-}
readAvBudgetCheap :: IO (Set LLUUID)
readAvBudgetCheap = readIORef avBudgetCheapCurRef

-- | Count of cheap avatars that actually BREATHED (were fed the full pose path) on the
-- most recent frame — set by the skin loop via 'recordAvBudgetBreathing', read by the
-- '[AVBUDGET]' funnel. The funnel prints at frame-start (before this frame's skin loop),
-- so the reported count lags by at most one frame — immaterial for telemetry.
{-# NOINLINE avBudgetBreathingRef #-}
avBudgetBreathingRef :: IORef Int
avBudgetBreathingRef = unsafePerformIO (newIORef 0)

-- | Record how many cheap avatars breathed (were fed the full path) this frame. Called
-- once, post-loop, from the skin loop; read by the '[AVBUDGET]' funnel.
{-# INLINE recordAvBudgetBreathing #-}
recordAvBudgetBreathing :: Int -> IO ()
recordAvBudgetBreathing = writeIORef avBudgetBreathingRef

-- v2.1 MOVEMENT OVERRIDE (2026-07-11 ~05:12Z, yeuph live: "smeared over a meter"):
-- palette joints are WORLD-space, baked at feed time, while the root transform pokes
-- every frame — a WALKING cheap avatar therefore stretches between its stale palette
-- position and its fresh root, smeared across exactly the distance moved since its
-- last feed. Dancing-in-place avatars merely stiffen; movers smear meters. FIX: a
-- cheap avatar that MOVED > ~15cm since its last feed is FORCE-FED this frame,
-- cadence notwithstanding (works in statue mode too — the smear is worse there).
-- Position at last feed is tracked here; the skin loop marks feeds via 'noteAvBudgetFed'
-- and the mark is consumed (position re-anchored) on the next 'computeAvatarBudget'.

-- | Position (world) at each cheap avatar's LAST pose feed.
{-# NOINLINE avBudgetLastFedPosRef #-}
avBudgetLastFedPosRef :: IORef (Map LLUUID (Float, Float, Float))
avBudgetLastFedPosRef = unsafePerformIO (newIORef Map.empty)

-- | Avatars the skin loop fed THIS frame (consumed next 'computeAvatarBudget' to
-- re-anchor their last-fed position at the then-current coordinates).
{-# NOINLINE avBudgetFedMarksRef #-}
avBudgetFedMarksRef :: IORef (Set LLUUID)
avBudgetFedMarksRef = unsafePerformIO (newIORef Set.empty)

-- | This frame's force-feed set: cheap avatars whose position drifted past the
-- smear epsilon since their last feed (or that were never fed while cheap).
{-# NOINLINE avBudgetForceFeedRef #-}
avBudgetForceFeedRef :: IORef (Set LLUUID)
avBudgetForceFeedRef = unsafePerformIO (newIORef Set.empty)

-- | Read this frame's movement-forced feed set (written by 'computeAvatarBudget').
{-# INLINE readAvBudgetForceFeed #-}
readAvBudgetForceFeed :: IO (Set LLUUID)
readAvBudgetForceFeed = readIORef avBudgetForceFeedRef

-- | [BREATHE-FIF] oracle (task #25): last frame each cheap avatar breathed (was pose-fed).
-- The v2.3 FIF-convergence fix routes a cheap breathe avatar through the LEGACY CPU both-FIF-
-- dirty push (it is denied the ES.3c engine arm; see 'engineArm && not avCheap' in the skin
-- loop), which — being never s2gFed — leaves its full-159 both-FIF dirty intact through
-- vk_engine Move C, so BOTH frames-in-flight converge within one frame of each feed (the
-- throttle's proven, blob-INDEPENDENT mechanism). The Haskell-observable proxy for "both fifs
-- written within one cadence period" is therefore "every cheap avatar breathes within its
-- cadence": a cheap avatar whose gap-since-last-breathe exceeds the cadence would leave one
-- fif stale = the alternate-frame body tear. Heartbeat + violation count every 120f.
{-# NOINLINE avBudgetLastBreatheRef #-}
avBudgetLastBreatheRef :: IORef (Map LLUUID Int)
avBudgetLastBreatheRef = unsafePerformIO (newIORef Map.empty)

-- | Mark a cheap avatar as fed this frame (called from the skin-loop breathe branch).
{-# INLINE noteAvBudgetFed #-}
noteAvBudgetFed :: LLUUID -> IO ()
noteAvBudgetFed u = modifyIORef' avBudgetFedMarksRef (Set.insert u)

-- | Given @(avatarUUID, squaredCameraDistance)@ for every visible avatar this frame,
-- return the OVER-BUDGET (cheap-tier) set, applying rank-dead-band hysteresis against
-- the previous frame. Also emits the @[AVBUDGET]@ funnel every 120 frames.
--
-- Ranking is ascending by squared distance (nearest = rank 0). Only avatars supplied in
-- the input list can be ranked; anything omitted (e.g. attachment-only-visible avatars
-- with no known center) is never cheap — a conservative, safe default.
{-# INLINE computeAvatarBudget #-}
computeAvatarBudget :: Int -> [(LLUUID, Float, (Float, Float, Float))] -> IO (Set LLUUID)
computeAvatarBudget frameCount dists = do
  prev <- readIORef avBudgetCheapPrevRef
  !n <- readAvBudgetN
  -- n == 0 (slider ALL-CHEAP): hysteresis off, so the dead-band cannot keep the
  -- nearest few avatars full — "zero means zero avatars full" (yeuph UX spec).
  let !hyst = if n <= 0 then 0 else avBudgetHyst
      -- ascending by squared distance (nearest first); stable => ties keep input order.
      ranked = zip [0 :: Int ..] (sortBy (comparing (\(_, d2, _) -> d2)) dists)
      -- Dead-band decision: sticky to the previous state inside [N-hyst, N+hyst).
      decide rank u
        | Set.member u prev = rank >= n - hyst   -- was cheap: stay cheap unless clearly inside
        | otherwise         = rank >= n + hyst   -- was full:  stay full  unless clearly outside
      cheap = Set.fromList [ u | (rank, (u, _, _)) <- ranked, decide rank u ]
      -- Funnel counters (instantaneous snapshot).
      promotions   = length [ () | (rank, (u, _, _)) <- ranked, Set.member u prev,       not (decide rank u) ]
      demotions    = length [ () | (rank, (u, _, _)) <- ranked, not (Set.member u prev),      decide rank u  ]
      flickerGuard = length [ () | (rank, (u, _, _)) <- ranked,      decide rank u /= (rank >= n)             ]
      !cheapN = Set.size cheap
      !fullN  = length ranked - cheapN
      posMap  = Map.fromList [ (u, p) | (_, (u, _, p)) <- ranked ]
  writeIORef avBudgetCheapPrevRef cheap
  writeIORef avBudgetCheapCurRef  cheap
  -- v2.1 MOVEMENT OVERRIDE: (1) consume last frame's feed marks — re-anchor each fed
  -- avatar's last-fed position at its CURRENT coordinates (one-frame skew, absorbed by
  -- the epsilon); (2) force-feed any cheap avatar that moved > ~15cm since its last
  -- feed (or was never fed while cheap); (3) prune the anchor map to the cheap set
  -- (full avatars feed on the normal path — no anchor needed).
  do marks   <- readIORef avBudgetFedMarksRef
     writeIORef avBudgetFedMarksRef Set.empty
     lastPos <- readIORef avBudgetLastFedPosRef
     let anchored = Map.union
                      (Map.fromList [ (u, p) | u <- Set.toList marks
                                             , Just p <- [Map.lookup u posMap] ])
                      lastPos
         eps2 = 0.0225 :: Float   -- (0.15 m)^2
         movedEnough u = case (Map.lookup u anchored, Map.lookup u posMap) of
           (Just (lx, ly, lz), Just (cx, cy, cz)) ->
             let dx = cx - lx; dy = cy - ly; dz = cz - lz
             in dx*dx + dy*dy + dz*dz > eps2
           (Nothing, Just _) -> True    -- cheap but never fed => seed a feed now
           _                 -> False
         forceFeed = Set.filter movedEnough cheap
         pruned    = Map.restrictKeys anchored cheap
     writeIORef avBudgetLastFedPosRef pruned
     writeIORef avBudgetForceFeedRef forceFeed
     -- [BREATHE-FIF] oracle: record this-frame breathers (marks = avatars fed last frame,
     -- +-1f skew immaterial) and keep only current-cheap entries. 'marks' covers BOTH the
     -- cadence breathers and the movement force-feeds (noteAvBudgetFed fires on either).
     lastBr0 <- readIORef avBudgetLastBreatheRef
     let !lastBr = Map.restrictKeys
                     (Map.union (Map.fromSet (const frameCount) marks) lastBr0) cheap
     writeIORef avBudgetLastBreatheRef lastBr
     when (frameCount `mod` 120 == 0) $ do
       breathing <- readIORef avBudgetBreathingRef
       putStrLn $ "[AVBUDGET] full=" ++ show fullN ++ " cheap=" ++ show cheapN
                ++ " breathing=" ++ show breathing ++ " cadence=" ++ show avBudgetCadence
                ++ " moved=" ++ show (Set.size forceFeed)
                ++ " promotions=" ++ show promotions ++ " demotions=" ++ show demotions
                ++ " flickerGuard=" ++ show flickerGuard
       -- [BREATHE-FIF] convergence heartbeat: gap since each cheap avatar last breathed.
       -- A VIOLATION = a cheap avatar (cadence>0) not fed within cadence+2 frames => its
       -- other FIF drains a stale pose = the FIF-parity tear the v2.3 fix closes. In a
       -- healthy crowd violations MUST be 0 and maxBreatheGap <= cadence(+movement early
       -- feeds pull it lower). cadence=0 (statue mode) => staleness is intended => no check.
       let gaps = [ frameCount - f | f <- Map.elems lastBr ]
           maxG = if null gaps then 0 else maximum gaps
           viol = if avBudgetCadence <= 0 then 0
                  else length (filter (> avBudgetCadence + 2) gaps)
       putStrLn $ "[BREATHE-FIF] tracked=" ++ show (Map.size lastBr)
                ++ " maxBreatheGap=" ++ show maxG ++ " cadence=" ++ show avBudgetCadence
                ++ " violations=" ++ show viol
                ++ " (each cheap avatar must breathe within cadence => both fifs converge;"
                ++ " violations MUST be 0)"
       hFlush stdout
  pure cheap
