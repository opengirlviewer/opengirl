{-# LANGUAGE BangPatterns #-}
-- | Animation playback state management and animated bone matrix computation.
-- Tracks which animations are playing per avatar, advances time, evaluates
-- keyframes, resolves joint priorities, and produces world matrices.
module Viewer.AnimationState
  ( AnimPlayback(..)
  , AvatarAnimState(..)
  , JointPose(..)
  , emptyAnimState
  , updateSignaledAnims
  , startAnimation
  , tickAnimations
  , StandUpFinish(..)
  , StandUpAction(..)
  , standUpAnimKey
  , standUpPlayLen
  , standUpFlagAfter
  , standUpFinishStep
  , AutoFinish(..)
  , autoFinishStart
  , autoFinishAnims
  , autoFinishAgain
  , autoFinishStep
  , autoFinishLine
  , OwnAnim(..)
  , ownAnimsStep
  , TpHover(..)
  , tpHoverKey
  , tpHoverStart
  , tpHoverListed
  , tpHoverStep
  , resolveJointPoses
  , resolveJointPosesRef
  , resolveJointPosesFast
  , animPoseDrift
  , animPoseFastEnabled
  , animPoseOracleEnabled
  , resolveJointPosesTPose
  , defaultJointPose
  , computeAnimatedWorldMatrices
  , quatToM44
  ) where

import Data.Word (Word64)
import Data.Bits (xor)
import Data.Int (Int32)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Vector (Vector)
import qualified Data.Vector as V
import qualified Data.Vector.Mutable as VM
import Data.List (foldl')
import System.IO.Unsafe (unsafePerformIO)
import System.Environment (lookupEnv)
import Linear (V3(..), V4(..), M44, Quaternion(..), (!*!))

import Viewer.AnimDecode (AnimAsset(..), JointAnim(..), evalRotation, evalPosition)
import Viewer.Skeleton (JointDef(..), defaultSkeleton, lookupJointIndex, skeletonBoneCount)
import Viewer.VisualParams (AvatarDistortions(..), emptyDistortions)
-- B2 / ANIMFEED-UUID: the (hi,lo) derivation, imported rather than re-implemented so
-- the stored field and buildAnimFeed can never disagree about what the pair means.
import LLCommon.UUID (LLUUID, uuidFromString, nullUUID)
import Viewer.Skinning.AnimBlob (uuidToWord64Pair)

-- | Active playback state for one animation.
data AnimPlayback = AnimPlayback
  { apAnimID   :: !Int       -- ^ Sequence ID from sim
  , apAsset    :: !AnimAsset -- ^ Decoded animation data
  , apLocalTime :: !Float    -- ^ Current playback time
  , apGlobalTime :: !Float   -- ^ Total time since this animation started (for ease-in)
  , apStopping :: !Bool      -- ^ True when animation is easing out
  , apStopTime :: !Float     -- ^ Global time when stop was requested
    -- B2 / ANIMFEED-UUID (rung B2, 2026-08-12): the anim UUID as an @(hi, lo)@ pair,
    -- computed ONCE here at insert from the very String this playback is keyed under.
    --
    -- 'Viewer.Skinning.AnimUnitShadow.buildAnimFeed' re-parsed that 36-char hex key on
    -- EVERY playing anim of EVERY fed avatar EVERY frame (~450 parses/frame) to recover
    -- a pair that was already known right here.
    --
    -- ⛔ THE MAP KEY STAYS A 'String'. These fields are additive. 'asPlaying' is NOT
    -- re-keyed by 'LLUUID' — @Map.toAscList@ over the String key is pinned as exactly
    -- 'resolveJointPosesFast''s first-writer-wins tie-break order, and re-keying would
    -- change it unless @Ord LLUUID@ agrees with @Ord String@ on canonical lowercase hex.
    -- That is plausible and it is NOT assumed.
  , apUuidHi   :: !Word64    -- ^ anim UUID high 64 bits (stored at insert)
  , apUuidLo   :: !Word64    -- ^ anim UUID low 64 bits (stored at insert)
  } deriving (Show)

-- | B2 NEGCTL (@OPENGIRL_ANIMFEED_NEGCTL=1@, default-OFF): corrupt the STORED uuid pair
-- at the insert site so @[ANIMFEED-ORACLE]@ has something to catch. Proves the oracle
-- discriminates rather than merely being wired — an armed-and-silent oracle is a FAILED
-- leg, not a clean one. Never an arm of a timing A/B.
{-# NOINLINE animFeedNegctlEnabled #-}
animFeedNegctlEnabled :: Bool
animFeedNegctlEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_ANIMFEED_NEGCTL"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | Per-avatar animation state.
data AvatarAnimState = AvatarAnimState
  { asSignaled :: !(Map.Map String Int32)
    -- ^ AnimID (as string) → seqID from latest AvatarAnimation message
  , asPlaying  :: !(Map.Map String AnimPlayback)
    -- ^ AnimID (as string) → active playback (only for fetched assets)
  } deriving (Show)

-- | Per-joint resolved pose from animation evaluation.
data JointPose = JointPose
  { jpRotation :: !(Quaternion Float)
  , jpPosition :: !(Maybe (V3 Float))
  , jpPriority :: !Int32
  , jpWeight   :: !Float  -- ^ Ease weight [0..1], used for same-priority tiebreaking
  } deriving (Show)

emptyAnimState :: AvatarAnimState
emptyAnimState = AvatarAnimState Map.empty Map.empty

-- | Update the signaled animation set from a new AvatarAnimation message.
-- Returns (newState, newIDs, stoppedIDs).
-- Stopped animations begin ease-out rather than being immediately removed.
--
-- T-POSE LATCH FIX (2026-08-06). Marking an animation @apStopping@ was a
-- one-way door: nothing ever cleared the flag. A stop followed by a re-signal
-- INSIDE the ease-out window — walk backward, then immediately forward again —
-- left the animation both signaled and dying. That combination defeats every
-- guard downstream:
--
--   * @promoteOne@ (OpenGirl.hs) skips it, because it is still a member of
--     'asPlaying' — "already playing";
--   * the frame loop's freeze guard does not fire, because @hasPending@ asks
--     only whether a signaled animation is ABSENT from 'asPlaying', and this
--     one is present;
--   * so it eases to zero weight, 'tickAnimations' expires it, and 'asPlaying'
--     goes EMPTY. Empty 'asPlaying' means @hasAnims'@ is False at the skinning
--     site, which solves a REST-kind palette — the T-pose.
--
-- Recovery then depends on the animation asset still being resident, because
-- the restart runs through the next frame's asset pre-fetch; if that lookup
-- misses, the avatar stays in the T-pose for as long as the sim keeps
-- signaling the same animation, which is the LATCH the owner sees.
--
-- Re-signaling now cancels the ease-out and restores full weight, so the
-- animation is never torn down and rebuilt at all. This is a level check
-- (is it signaled now?) replacing an edge check (was it stopped once?).
updateSignaledAnims :: AvatarAnimState -> [(String, Int32)] -> (AvatarAnimState, [String], [String])
updateSignaledAnims st newSignals =
  let newMap = Map.fromList newSignals
      starts = filter (\k -> not (Map.member k (asSignaled st))) (map fst newSignals)
      stops  = filter (\k -> not (Map.member k newMap)) (Map.keys (asSignaled st))
      -- Mark stopped animations for ease-out instead of immediate removal
      playing' = foldl (\m k -> Map.adjust markStopping k m) (asPlaying st) stops
      -- ...and un-mark any that are signaled again while still easing out.
      playing'' = foldl (\m k -> Map.adjust unmarkStopping k m) playing' (Map.keys newMap)
  in (st { asSignaled = newMap, asPlaying = playing'' }, starts, stops)
  where
    markStopping pb
      | apStopping pb = pb  -- already stopping
      | otherwise     = pb { apStopping = True, apStopTime = apGlobalTime pb }
    -- Cancel a pending ease-out. apStopTime is left where it was: 'easeWeight'
    -- and 'isExpired' both read it only under @apStopping@, so a stale value is
    -- unreachable, and markStopping rewrites it on the next genuine stop.
    unmarkStopping pb
      | apStopping pb = pb { apStopping = False }
      | otherwise     = pb

-- | Start playing an animation (asset has been fetched).
startAnimation :: AvatarAnimState -> String -> AnimAsset -> Int32 -> AvatarAnimState
startAnimation st animId asset seqId =
  let -- B2 / ANIMFEED-UUID: derive the (hi,lo) pair ONCE, here, from the SAME String the
      -- playback is about to be keyed under. The expression is character-for-character
      -- the one buildAnimFeed used per-frame, so the malformed-key path is preserved
      -- EXACTLY: an unparseable key still yields nullUUID => hi = lo = 0. No behaviour
      -- change on that path, and none is claimed.
      (uHi0, uLo0) = uuidToWord64Pair (maybe nullUUID id (uuidFromString animId))
      -- NEGCTL: corrupt the STORED side only, so [ANIMFEED-ORACLE]'s cross-source
      -- compare against a fresh parse of the live key has something to catch.
      uHi = if animFeedNegctlEnabled then uHi0 `xor` 1 else uHi0
      pb = AnimPlayback
        { apAnimID    = fromIntegral seqId
        , apAsset     = asset
        , apLocalTime = 0.0
        , apGlobalTime = 0.0
        , apStopping  = False
        , apStopTime  = 0.0
        , apUuidHi    = uHi
        , apUuidLo    = uLo0
        }
  in st { asPlaying = Map.insert animId pb (asPlaying st) }

-- | Advance all playing animations by dt seconds. Handle looping and ease-out expiry.
tickAnimations :: Float -> AvatarAnimState -> AvatarAnimState
tickAnimations !dt st = st { asPlaying = Map.filter (not . isExpired) $ Map.map tickOne (asPlaying st) }
  where
    tickOne pb =
      let asset = apAsset pb
          t' = apLocalTime pb + dt
          gt' = apGlobalTime pb + dt
          loopIn  = aaLoopIn asset
          loopOut = aaLoopOut asset
          dur     = aaDuration asset
          -- Use loopOut for wrap point; if loopOut <= loopIn, use duration
          wrapPoint = if loopOut > loopIn then loopOut else dur
          wrapped = if aaLoop asset && wrapPoint > loopIn && t' > wrapPoint
                    then let range = wrapPoint - loopIn
                         in loopIn + fmod (t' - wrapPoint) range
                    else t'
      in pb { apLocalTime = wrapped, apGlobalTime = gt' }
    -- Animation is expired when ease-out period has elapsed
    isExpired pb
      | not (apStopping pb) = False
      | otherwise = let elapsed = apGlobalTime pb - apStopTime pb
                        easeOut = max 0.01 (aaEaseOut (apAsset pb))  -- minimum 10ms
                    in elapsed >= easeOut

-- ================================================================
-- CROUCH-ON-GROUND (2026-12-09): finish the sim's stand-up animation
-- ================================================================
-- After a hard landing the sim signals its built-in "standup" animation for our own
-- avatar. The public SL animation list (wiki Internal_Animations, oldid 1212074) marks it
-- "Stopped automatically by viewer", and "Looped animations are those that need to be
-- explicitly stopped". We never stopped it: leg dfxk5 (12-09, BoxName) shows the sim holding it
-- in every self AvatarAnimation for the rest of the session (364 of 364), and while it was
-- held the down flag gave no crouch. Bug file: keys/CROUCH_ON_GROUND_BUG_r2.md.
--
-- The ladder, ONCE per signalled span (a span = the sim lists it, until it stops listing it):
--   1. our playback of it has run its length -> send ONE AgentAnimation stop for it;
--   2. the sim still lists it 'standUpFlagAfter' s after that stop -> send ONE
--      AGENT_CONTROL_FINISH_ANIM (0x00008000, wiki AgentUpdate oldid 1209173) one-shot.
-- Nothing happens while flying. PIN_RENDER: stepped from the frame loop, beside [FLYSYNC].

-- | The sim's stand-up animation (wiki Internal_Animations: "standup").
standUpAnimKey :: String
standUpAnimKey = "3da1d753-028a-5446-24f3-9c9b856d9422"

-- | Where one stand-up span is.
data StandUpFinish
  = SUFIdle            -- ^ the sim does not list it
  | SUFPlaying !Float  -- ^ listed; seconds since we first saw it
  | SUFStopped !Float  -- ^ our stop went out; seconds since
  | SUFDone !Float     -- ^ both rungs used (nothing more this span); seconds since the flag
  deriving (Eq, Show)

-- | What the frame loop sends this frame.
data StandUpAction = SUANone | SUAStop | SUAFinishFlag
  deriving (Eq, Show)

-- | Seconds to wait after our stop before the 0x00008000 fallback.
standUpFlagAfter :: Float
standUpFlagAfter = 3.0

-- | How long our playback of it runs: the decoded asset's duration, capped at 5 s so a bad
-- header cannot pin the avatar; 2 s when the asset is not (yet) playing.
{-# INLINE standUpPlayLen #-}
standUpPlayLen :: AvatarAnimState -> Float
standUpPlayLen st = case Map.lookup standUpAnimKey (asPlaying st) of
  Just pb | aaDuration (apAsset pb) > 0 -> min 5.0 (aaDuration (apAsset pb))
  _ -> 2.0

-- | One frame of the ladder. @signalled@ = the sim lists it for us now; @playLen@ =
-- 'standUpPlayLen'; @dt@ = this frame's seconds.
{-# INLINE standUpFinishStep #-}
standUpFinishStep :: Bool -> Bool -> Float -> Float -> StandUpFinish -> (StandUpFinish, StandUpAction)
standUpFinishStep signalled flying playLen dt st
  | not signalled = (SUFIdle, SUANone)
  | flying        = (st, SUANone)
  | otherwise = case st of
      SUFIdle -> (SUFPlaying (max 0 dt), SUANone)
      SUFPlaying t ->
        let t' = t + max 0 dt
        in if t' >= playLen then (SUFStopped 0, SUAStop) else (SUFPlaying t', SUANone)
      SUFStopped t ->
        let t' = t + max 0 dt
        in if t' >= standUpFlagAfter then (SUFDone 0, SUAFinishFlag) else (SUFStopped t', SUANone)
      SUFDone t -> (SUFDone (t + max 0 dt), SUANone)

-- ================================================================
-- JUMP + LANDING (2026-12-22): tell the sim that the animation is over
-- ================================================================
-- The sim keeps our avatar in its pre-jump and in its two landing animations until the viewer says that the
-- animation has run out. We never said it: one press of Space, or a fall of a few meters, and she could neither walk
-- nor jump until Fly or a teleport (login of 2026-12-22, BoxName: 280 s without one position update).
--
-- The rule is the Second Life viewer's (https://github.com/secondlife/viewer, commit 6ecec6386d17; LGPL-2.1, Copyright
-- Linden Research, Inc.), written anew here:
--   * indra/newview/llagent.cpp:2669-2723 (requestStopMotion, onAnimStop): when one of the three has run out, an
--     AgentAnimation stop for it, and AGENT_CONTROL_FINISH_ANIM in the next AgentUpdate, once. No flag for a landing
--     within 1 s of the last jump input: there it cuts the next pre-jump short. For the pre-jump it always goes out, also
--     with the key still down: the test for the key in onAnimStop finds flags that were cleared a moment before
--     (llappviewer.cpp:5488, then :5642).
--   * indra/llcharacter/llmotioncontroller.cpp:698-752, 965-979: it has run out at duration - ease-out; the pre-jump
--     is still easing in at that time, so for it the end of the duration counts.
-- Two things are ours, because she must never stay stuck:
--   * the clock starts when the sim lists the animation, with the lengths of the three built-in assets (read from their
--     headers), so an asset that is late or missing here changes nothing;
--   * as long as the sim still lists it, the stop and the flag go out again every second.
-- PIN_RENDER: stepped from the frame loop, beside [STANDUP].

-- | The three: key, name, seconds until they are over.
autoFinishAnims :: [(String, String, Float)]
autoFinishAnims =
  [ ("7a4e87fe-de39-6fcb-6223-024b00893244", "prejump",   0.3333)  -- 0.333 s, ease-in 0.3, ease-out 0.2
  , ("7a17b059-12b2-41b1-570a-186368b6aa6f", "land",      0.4)     -- 0.9 s, ease-in 0.2, ease-out 0.5
  , ("f4f00d6e-b9fe-9292-f4cb-0ae06ea58d57", "soft_land", 1.1143)  -- 1.314 s, ease-in 0.2, ease-out 0.2
  ]

-- | Seconds until we say it again when the sim still lists the animation.
autoFinishAgain :: Float
autoFinishAgain = 1.0

data AutoFinish = AutoFinish
  { afName      :: !String  -- ^ the one the sim lists ("" = none)
  , afClock     :: !Float   -- ^ seconds since it was listed, or since our last word about it
  , afWords     :: !Int     -- ^ how often we have said that it is over
  , afSinceJump :: !Float   -- ^ seconds since the jump key was last down (while not flying)
  } deriving (Eq, Show)

autoFinishStart :: AutoFinish
autoFinishStart = AutoFinish "" 0 0 1000

-- | One frame. @jumpKey@ = the key for up is down; @listed@ = does the sim list this animation for us now? The word that
-- goes out this frame, if any: the animation to stop, and whether the finish flag goes with it.
{-# INLINE autoFinishStep #-}
autoFinishStep :: Bool -> Bool -> Float -> (String -> Bool) -> AutoFinish -> (AutoFinish, Maybe (String, Bool))
autoFinishStep jumpKey flying dt listed st =
  case [ a | a@(key, _, _) <- autoFinishAnims, listed key ] of
    [] -> (AutoFinish "" 0 0 sinceJump, Nothing)
    (key, name, secs) : _
      | name /= afName st -> (AutoFinish name 0 0 sinceJump, Nothing)
      | clock < (if again then autoFinishAgain else secs) -> (st { afClock = clock, afSinceJump = sinceJump }, Nothing)
      | otherwise -> ( AutoFinish name 0 (afWords st + 1) sinceJump
                     , Just (key, again || name == "prejump" || sinceJump >= 1.0) )
  where
    clock = afClock st + max 0 dt
    again = afWords st > 0
    sinceJump | jumpKey && not flying = 0
              | otherwise = min 1000 (afSinceJump st + max 0 dt)

-- | The log line of a step: our word (the first three for one listing, then every thirtieth), or that the sim let go.
autoFinishLine :: AutoFinish -> AutoFinish -> Maybe (String, Bool) -> Maybe String
autoFinishLine old new word = case word of
  Just (_, flag) | n <= 3 || n `mod` 30 == 0 ->
    Just ("[ANIMEND] " ++ afName new ++ " is over, word " ++ show n ++ ": stop" ++ (if flag then " + finish flag" else ", no flag"))
  Nothing | afName old /= "" && afName new /= afName old ->
    Just ("[ANIMEND] " ++ afName old ++ " left the list " ++ show (afClock old) ++ " s after "
          ++ (if afWords old > 0 then "word " ++ show (afWords old) else "it came (no word of ours)"))
  _ -> Nothing
  where n = afWords new

-- ================================================================
-- OUR OTHER ANIMATIONS (2026-12-22): the same word for every one that runs out
-- ================================================================
-- An animation overrider (AO) puts its own animation in the place of the pre-jump, a landing or the stand-up
-- (llSetAnimationOverride). The sim then lists that one and waits for its end, so with an AO she would freeze just the
-- same (by reading; no login with an AO yet). And a gesture that was over stayed on the sim's list for good: she kept its
-- last pose, and starting it once more did nothing here, because we start only what is new on the list.
--
-- The Second Life viewer sends the stop for every animation of our own avatar that doesn't loop and has run out
-- (llagent.cpp:2669-2680), the finish flag only for the four above. It has run out (llmotioncontroller.cpp:698-752,
-- 965-979; llkeyframemotion.cpp:730) at duration - ease-out; if the ease-in is longer than that, at the end of the
-- duration. The clock starts when the animation is listed and its asset is here. When the sim lists a new start of it
-- (another sequence number), the clock starts again only while it still eases in or after our stop; one that is fully on
-- goes on to the end of its first start (llmotioncontroller.cpp:400-425). One whose asset never comes gets no stop, there
-- as here. The facial expressions are code there, not assets, and get their stop too; here they stay on the sim's list,
-- which holds nobody.
-- Ours: while the sim still lists it we say it again, after 1 s, then 2, 4, ... at most 60 s. A lost packet must not hold
-- her, and a sim that keeps an animation on purpose isn't asked every second.
-- PIN_RENDER: stepped from the frame loop, right after 'autoFinishStep'.

-- | One of our own listed animations that will run out.
data OwnAnim = OwnAnim
  { oaStart :: !Int32  -- ^ the sim's number of this start
  , oaClock :: !Float  -- ^ seconds since it started here, or since our last word about it
  , oaWords :: !Int    -- ^ how often we have said that it is over
  } deriving (Eq, Show)

-- | Seconds from its start until an animation is over; Nothing = it loops.
ownAnimLength :: String -> AnimAsset -> Maybe Float
ownAnimLength key asset
  | aaLoop asset && key `notElem` landingsSaidToLoop = Nothing
  | early >= aaEaseIn asset                          = Just early
  | otherwise                                        = Just (aaDuration asset)
  where early = max 0 (aaDuration asset - max 0 (aaEaseOut asset))

-- | Two female landings of the library whose assets say that they loop. The Second Life viewer takes them as not looped
-- (llkeyframemotion.cpp:1378-1385), else an AO that lands with one of them would hold her.
landingsSaidToLoop :: [String]
landingsSaidToLoop = ["ca1baf4d-0a18-5a1f-0330-e4bd1e71f09e", "6a9a173b-61fa-3ad5-01fa-a851cfc5f66a"]

-- | One frame: the new state by animation, and the animations for which a stop goes out now. Not for the four that have a
-- rule of their own above.
{-# INLINE ownAnimsStep #-}
ownAnimsStep :: Float -> AvatarAnimState -> Map.Map String OwnAnim -> (Map.Map String OwnAnim, [String])
ownAnimsStep dt st old = (new, [ key | (key, a) <- Map.toList new, oaWords a > maybe 0 oaWords (Map.lookup key old) ])
  where
    new = Map.mapMaybeWithKey step (asSignaled st)
    step key start
      | key == standUpAnimKey || any (\(k, _, _) -> k == key) autoFinishAnims = Nothing
      | otherwise = do
          asset <- apAsset <$> Map.lookup key (asPlaying st)
          secs <- ownAnimLength key asset
          Just $ case Map.lookup key old of
            Just (OwnAnim was t n) | was == start || (n == 0 && t > aaEaseIn asset) ->
              let t' = t + max 0 dt
                  limit = if n == 0 then secs else min 60 (2 ^ (min 7 n - 1))
              in if t' < limit then OwnAnim start t' n else OwnAnim start 0 (n + 1)
            _ -> OwnAnim start 0 0

-- ================================================================
-- THE HOVER POSE AFTER A TELEPORT (2026-12-23): a net under Viewer.UdpCircuit.arriveByTeleport
-- ================================================================
-- A region puts everybody who teleports into the hover pose (4ae8016b, no source); the first list of the new region still
-- has it. A fall at the arrival ends it. Put straight onto a floor, she kept it (3 of 3 on the floor of Sandbox Wanderton, over
-- walking, jumping and landing). arriveByTeleport sends the step that we had left out. In case that isn't enough, or its one
-- packet is lost: still listed 1 s after the loading screen, and she doesn't fly = our stop for it, which ended it in the login
-- of 12-23; then again after 1, 2, 4 .. 60 s as long as the region lists it.
-- Only after a teleport, never behind a border or without one, and only a pose without a source ('tpHoverListed'): when a
-- script lets her float on purpose, the region names the object that plays it. When she flies the pose is hers, and the watch
-- is over. An animation overrider (AO) that puts its own animation in the place of this one isn't covered.
-- The loading screen (5 s and more) hides the first seconds from the watch. So "not on the list" can mean that step, or a fall;
-- the [SELFANIM] rx lines tell: 4ae8016b in the new region's first list, gone in the next, no 666307d9 (falldown) = the step.
-- PIN_RENDER: stepped from the frame loop, after 'ownAnimsStep'.

tpHoverKey :: String
tpHoverKey = "4ae8016b-31b9-03bb-c401-b1ea941db41d"

data TpHover = TpHover
  { thArrival :: !Int    -- ^ which arrival we watch, or watched last (their running number)
  , thOn      :: !Bool   -- ^ the watch is on
  , thSeen    :: !Bool   -- ^ the region has listed the pose since then
  , thClock   :: !Float  -- ^ seconds since the arrival; once it was seen: since then, or since our last word
  , thWords   :: !Int    -- ^ how often we have said stop
  } deriving (Eq, Show)

tpHoverStart :: TpHover
tpHoverStart = TpHover 0 False False 0 0

-- | Does the region hold her in the pose by itself? @sourced@ = the animations on our list that have a source
-- (Viewer.UdpCircuit.selfAnimSourcedRef). One of those is wanted: an object lets her float, or we play it.
tpHoverListed :: Set.Set LLUUID -> AvatarAnimState -> Bool
tpHoverListed sourced st =
  Map.member tpHoverKey (asSignaled st) && maybe True (`Set.notMember` sourced) (uuidFromString tpHoverKey)

-- | One frame. @arrivals@ = how many teleports have ended so far; @listed@ = 'tpHoverListed' now. The new state, whether our
-- stop goes out in this frame, and what the log says.
{-# INLINE tpHoverStep #-}
tpHoverStep :: Int -> Bool -> Float -> Bool -> TpHover -> (TpHover, Bool, Maybe String)
tpHoverStep arrivals flying dt listed st
  | arrivals /= thArrival st  = (TpHover arrivals True False 0 0, False, Nothing)
  | not (thOn st)             = (st, False, Nothing)
  | flying                    = over "she flies, the pose is hers"
  | listed && not (thSeen st) = (st { thSeen = True, thClock = 0 }, False, Nothing)
  | listed && clock >= wait   = (st { thClock = 0, thWords = said + 1 }, True, word)
  | listed                    = (st { thClock = clock }, False, Nothing)
  | thSeen st                 = over ("left the list " ++ show clock ++ " s after " ++ lastly)
  | clock >= 5                = over "not on the list after this teleport, or played by an object"
  | otherwise                 = (st { thClock = clock }, False, Nothing)
  where
    -- a stall (the loading screen) counts as one frame, else the time could be up before the first list is read
    clock = thClock st + min 0.1 (max 0 dt)
    said  = thWords st
    wait | said == 0 = 1
         | otherwise = min 60 (2 ^ (min 7 said - 1))
    word | said < 3 || said `mod` 10 == 9 = Just ("still listed after the teleport, word " ++ show (said + 1) ++ ": stop")
         | otherwise                      = Nothing
    lastly | said == 0 = "we first saw it (no word of ours)"
           | otherwise = "word " ++ show said
    over why = (st { thOn = False }, False, Just why)

-- | Patch 93 [AgentName V0.6+ T-pose oracle]: bypass that returns all-
-- defaultJointPose. Yields bind-pose (identity rotation, no position
-- override) for every joint. Symmetric with FS-side OraclePrivateForceTPose
-- (Patch 92). Called from OpenGirl.hs when NetReplay.getReplayTPoseMode
-- returns True.
resolveJointPosesTPose :: Vector JointPose
resolveJointPosesTPose = V.replicate skeletonBoneCount defaultJointPose

-- palMs-reduction WI2 (2026-07-05 no-eyes arc). Fast path replaces the per-avatar
-- Map-building joint merge with a direct MVector fill (allocation/traversal cut).
-- ⛔ FLIPPED default-OFF 2026-07-07 (opt-IN =1): the 0.1%-lows regression bisect
-- (yeuph anchor e896fb07; full ladder in _REGRESSION_VERDICT_2026-07-07.md) proved
-- HEAD with the palfuse-arc trio (PALFUSE+ANIMPOSE_FAST+COLLECT_OVERFLOW_RESEED)
-- OFF recovers p99.9 936→369ms at MATCHED ~50av crowd; singles inconclusive under
-- crowd drift → all three held OFF pending finer attribution + a tail-gated re-land.
-- The trio's median win (~0.7ms/f mechanism-bucket) is dwarfed by the 2.5× tail cost.
{-# NOINLINE animPoseFastEnabled #-}
animPoseFastEnabled :: Bool
animPoseFastEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_ANIMPOSE_FAST"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }  -- default-OFF (2026-07-07 tail verdict)

-- Opt-in harness: when ON, the hot call site cross-checks Fast vs Ref via
-- 'animPoseDrift' and prints on any nonzero slot. Never ships (default-off).
{-# NOINLINE animPoseOracleEnabled #-}
animPoseOracleEnabled :: Bool
animPoseOracleEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_ANIMPOSE_ORACLE"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }    -- opt-in harness

-- | Resolve per-joint poses from all playing animations.
-- Returns a Vector indexed by joint index [0..158] for O(1) lookup.
-- Highest priority wins per joint. When jaPriority == -1, use aaPriority.
resolveJointPoses :: AvatarAnimState -> Vector JointPose
resolveJointPoses st
  | animPoseFastEnabled = resolveJointPosesFast st
  | otherwise           = resolveJointPosesRef st

-- EXACT current implementation, renamed. Kept as the opt-out path AND oracle baseline.
resolveJointPosesRef :: AvatarAnimState -> Vector JointPose
resolveJointPosesRef st =
  let -- Build Map keyed by joint index (Int) for efficient merging
      indexedMap = Map.foldl' mergeAnim Map.empty (asPlaying st)
      -- Convert to Vector indexed by joint index
  in V.generate skeletonBoneCount $ \i ->
       Map.findWithDefault defaultJointPose i indexedMap
  where
    mergeAnim :: Map.Map Int JointPose -> AnimPlayback -> Map.Map Int JointPose
    mergeAnim !acc pb =
      let asset = apAsset pb
          t = apLocalTime pb
          defaultPri = aaPriority asset
          w = easeWeight pb
      in foldl (mergeJoint t defaultPri w) acc (aaJoints asset)

    mergeJoint :: Float -> Int32 -> Float -> Map.Map Int JointPose -> JointAnim -> Map.Map Int JointPose
    mergeJoint t defaultPri w !acc ja =
      case lookupJointIndex (jaJointName ja) of
        Nothing -> acc  -- unknown joint name, skip
        Just idx ->
          let pri = if jaPriority ja == (-1) then defaultPri else jaPriority ja
              rawRot = evalRotation t (jaRotKeys ja)
              rawPos = if null (jaPosKeys ja)
                       then Nothing
                       else Just (evalPosition t (jaPosKeys ja))
              rot = rawRot
              pos = rawPos
              newPose = JointPose rot pos pri w
          in case Map.lookup idx acc of
               Just existing
                 | jpPriority existing > pri -> acc
                 | jpPriority existing == pri && jpWeight existing >= w -> acc
               _ -> Map.insert idx newPose acc

-- Bit-identical MVector fill: the written-flag replicates the Ref Map.lookup
-- first-writer-wins precedence with the identical predicate; unwritten slots keep
-- defaultJointPose (== the Ref findWithDefault default). Both paths iterate
-- asPlaying values in ascending-key order (Map.elems == Map.foldl') and each
-- anim's aaJoints left-to-right, so the resolution order is identical.
-- idx<skeletonBoneCount guard (RT1-N3) keeps Ref==Fast even under a future OOB
-- alias (Ref silently drops OOB via V.generate over [0..skeletonBoneCount)).
resolveJointPosesFast :: AvatarAnimState -> Vector JointPose
resolveJointPosesFast st = V.create $ do
  poseV    <- VM.replicate skeletonBoneCount defaultJointPose
  writtenV <- VM.replicate skeletonBoneCount False
  let goJoint t defaultPri w ja =
        case lookupJointIndex (jaJointName ja) of
          Just idx | idx < skeletonBoneCount -> do
            -- C1 NF-by-construction fill (2026-07-06, _PALETTE_DEFORCE_DESIGN).
            -- Every written field is banged so that the render-thread `!kind`
            -- force at the dispatch site (OpenGirl.hs:9166) brings each element
            -- to NF HERE, on the render thread — relocating the anim-math out of
            -- the worker-side forcePoses re-walk. LOAD-BEARING: a worker being
            -- the FIRST to force any of these thunks is the -xn optimistic-
            -- blackholing AV class (the project's worst crash). See RC1.
            let !pri = if jaPriority ja == (-1) then defaultPri else jaPriority ja
                !rot = evalRotation t (jaRotKeys ja)                 -- Quaternion Float: WHNF==NF
                -- RC1 CRITICAL: force the Just PAYLOAD, not merely the Maybe.
                -- A bare bang only reaches WHNF = `Just <thunk>`, and that inner
                -- V3 thunk is exactly the hole the worker forces at
                -- PaletteEngine.hs:737-739. `let !pv = … in Just pv` forces the
                -- payload V3 -> NF; `!pos` on the bare `Just (…)` is INSUFFICIENT.
                !pos = if null (jaPosKeys ja) then Nothing
                       else let !pv = evalPosition t (jaPosKeys ja) in Just pv
                !newPose = JointPose rot pos pri w                   -- 4 strict fields, all NF => element NF
            wr <- VM.read writtenV idx
            if not wr
              then VM.write poseV idx newPose >> VM.write writtenV idx True
              else do
                existing <- VM.read poseV idx
                let keep = jpPriority existing > pri
                           || (jpPriority existing == pri && jpWeight existing >= w)
                if keep then pure () else VM.write poseV idx newPose
          _ -> pure ()
      goAnim pb =
        let asset = apAsset pb
        in mapM_ (goJoint (apLocalTime pb) (aaPriority asset) (easeWeight pb)) (aaJoints asset)
  mapM_ goAnim (Map.elems (asPlaying st))
  pure poseV

-- | (mismatchSlots, maxAbsDiff) between Ref and Fast. (0,0) = bit-identical.
-- Field-wise compare (no Eq JointPose needed). Maybe-shape mismatch = +inf.
animPoseDrift :: AvatarAnimState -> (Int, Float)
animPoseDrift st =
  let a = resolveJointPosesRef st
      b = resolveJointPosesFast st
      n = min (V.length a) (V.length b)
      step (!m, !mx) i =
        let x = a V.! i; y = b V.! i
            Quaternion aw (V3 ax ay az) = jpRotation x
            Quaternion bw (V3 bx by bz) = jpRotation y
            posD = case (jpPosition x, jpPosition y) of
                     (Nothing, Nothing) -> 0
                     (Just (V3 px py pz), Just (V3 qx qy qz)) ->
                       maximum [abs (px-qx), abs (py-qy), abs (pz-qz)]
                     _ -> 1/0  -- Maybe-shape mismatch = infinite (forces a fail)
            d = maximum [abs (aw-bw), abs (ax-bx), abs (ay-by), abs (az-bz)
                        , posD, abs (jpWeight x - jpWeight y)]
            slot = if jpRotation x == jpRotation y && jpPosition x == jpPosition y
                      && jpPriority x == jpPriority y && jpWeight x == jpWeight y
                   then 0 else 1
        in (m + slot, max mx d)
  in foldl' step (0, 0) [0 .. n - 1]

defaultJointPose :: JointPose
defaultJointPose = JointPose (Quaternion 1 (V3 0 0 0)) Nothing 0 0

-- | Compute the ease-in/ease-out blend weight [0..1] for an animation.
-- ease-in ramps from 0→1 over the first easeIn seconds.
-- ease-out ramps from 1→0 over easeOut seconds after stop is signaled.
easeWeight :: AnimPlayback -> Float
easeWeight pb =
  let asset = apAsset pb
      gt = apGlobalTime pb
      -- Ease-in: ramp up from 0 to 1
      eIn = aaEaseIn asset
      wIn = if eIn > 0 && gt < eIn
            then gt / eIn
            else 1.0
      -- Ease-out: ramp down from 1 to 0
      wOut = if apStopping pb
             then let elapsed = gt - apStopTime pb
                      eOut = max 0.01 (aaEaseOut asset)
                  in max 0 (1.0 - elapsed / eOut)
             else 1.0
  in wIn * wOut

identityQuat :: Quaternion Float
identityQuat = Quaternion 1 (V3 0 0 0)

v3scale :: Float -> V3 Float -> V3 Float
v3scale s (V3 x y z) = V3 (s*x) (s*y) (s*z)

-- | Normalized linear interpolation (shortest path).
nlerp :: Float -> Quaternion Float -> Quaternion Float -> Quaternion Float
nlerp u (Quaternion w0 (V3 x0 y0 z0)) (Quaternion w1 (V3 x1 y1 z1)) =
  let dot = w0*w1 + x0*x1 + y0*y1 + z0*z1
      (w1', x1', y1', z1') = if dot < 0
        then (-w1, -x1, -y1, -z1)
        else (w1, x1, y1, z1)
      w = w0 + u * (w1' - w0)
      x = x0 + u * (x1' - x0)
      y = y0 + u * (y1' - y0)
      z = z0 + u * (z1' - z0)
      mag = sqrt (w*w + x*x + y*y + z*z)
  in if mag > 0.0001
     then Quaternion (w/mag) (V3 (x/mag) (y/mag) (z/mag))
     else Quaternion 1 (V3 0 0 0)

-- | Compute animated world matrices for all skeleton joints.
-- Two-pass approach matching Firestorm's mScaleChildOffset=true (LLJoint::init):
--   Pass 1: world positions (child offset scaled by parent scale, then rotated)
--           world rotations (quaternion chain)
--   Pass 2: final matrix = T(worldPos) * R(worldRot) * S(localScale)
-- Distortions and poses are Vector-indexed by joint index for O(1) lookup.
computeAnimatedWorldMatrices :: Vector JointDef -> AvatarDistortions
                             -> Vector JointPose -> Vector (M44 Float)
computeAnimatedWorldMatrices skel distortions poses = matrices
  where
    distScales = adScales distortions
    distOffsets = adOffsets distortions

    -- Local scale for joint at index i: 1 + VP delta
    jointScale i =
      let V3 x y z = distScales V.! i
      in V3 (1+x) (1+y) (1+z)

    -- Pass 1: world positions and world rotations
    worldPos = V.generate (V.length skel) $ \i ->
      let j = skel V.! i
          vpOffset = distOffsets V.! i
          jp = poses V.! i
          -- Animation positions REPLACE rest+VP (matching Firestorm).
          -- No animation position → use rest + visual param offset.
          localPos = case jpPosition jp of
            Just p  -> p  -- animation sets absolute local position
            Nothing -> jdRestPos j + vpOffset
      in if jdParent j < 0
         then localPos
         else let parentPos = worldPos V.! jdParent j
                  parentRot = worldRot V.! jdParent j
                  parentSc  = jointScale (jdParent j)
              in parentPos + quatRotateV3 parentRot (localPos * parentSc)

    worldRot = V.generate (V.length skel) $ \i ->
      let j = skel V.! i
          animRot = jpRotation (poses V.! i)
      in if jdParent j < 0
         then animRot
         else quatMul (worldRot V.! jdParent j) animRot

    -- Pass 2: final matrices — T(worldPos) * R(worldRot) * S(localScale)
    matrices = V.generate (V.length skel) $ \i ->
      let V3 sx sy sz = jointScale i
          V3 px py pz = worldPos V.! i
          rotM = quatToM44 (worldRot V.! i)
          -- T * R * S combined
          V4 (V4 r00 r01 r02 _) (V4 r10 r11 r12 _)
             (V4 r20 r21 r22 _) (V4 _ _ _ _) = rotM
      in V4 (V4 (r00*sx) (r01*sy) (r02*sz) px)
            (V4 (r10*sx) (r11*sy) (r12*sz) py)
            (V4 (r20*sx) (r21*sy) (r22*sz) pz)
            (V4 0        0        0        1)

-- | Convert a unit quaternion to a 4x4 rotation matrix.
quatToM44 :: Quaternion Float -> M44 Float
quatToM44 (Quaternion w (V3 x y z)) =
  let x2 = x + x; y2 = y + y; z2 = z + z
      xx = x * x2; xy = x * y2; xz = x * z2
      yy = y * y2; yz = y * z2; zz = z * z2
      wx = w * x2; wy = w * y2; wz = w * z2
  in V4 (V4 (1-yy-zz)  (xy-wz)    (xz+wy)   0)
        (V4 (xy+wz)    (1-xx-zz)  (yz-wx)    0)
        (V4 (xz-wy)    (yz+wx)    (1-xx-yy)  0)
        (V4 0           0          0          1)

-- ================================================================
-- Quaternion helpers
-- ================================================================

-- | Rotate a V3 by a unit quaternion: q * v * q^-1
quatRotateV3 :: Quaternion Float -> V3 Float -> V3 Float
quatRotateV3 (Quaternion w (V3 qx qy qz)) (V3 vx vy vz) =
  let -- t = 2 * cross(q.xyz, v)
      tx = 2 * (qy * vz - qz * vy)
      ty = 2 * (qz * vx - qx * vz)
      tz = 2 * (qx * vy - qy * vx)
      -- result = v + w * t + cross(q.xyz, t)
  in V3 (vx + w * tx + (qy * tz - qz * ty))
        (vy + w * ty + (qz * tx - qx * tz))
        (vz + w * tz + (qx * ty - qy * tx))

-- | Hamilton product of two quaternions.
quatMul :: Quaternion Float -> Quaternion Float -> Quaternion Float
quatMul (Quaternion w1 (V3 x1 y1 z1)) (Quaternion w2 (V3 x2 y2 z2)) =
  Quaternion (w1*w2 - x1*x2 - y1*y2 - z1*z2)
             (V3 (w1*x2 + x1*w2 + y1*z2 - z1*y2)
                 (w1*y2 - x1*z2 + y1*w2 + z1*x2)
                 (w1*z2 + x1*y2 - y1*x2 + z1*w2))

-- ================================================================
-- Matrix helpers
-- ================================================================

mkTranslation4 :: V3 Float -> M44 Float
mkTranslation4 (V3 x y z) = V4
  (V4 1 0 0 x)
  (V4 0 1 0 y)
  (V4 0 0 1 z)
  (V4 0 0 0 1)

mkScale4 :: V3 Float -> M44 Float
mkScale4 (V3 sx sy sz) = V4
  (V4 sx 0  0  0)
  (V4 0  sy 0  0)
  (V4 0  0  sz 0)
  (V4 0  0  0  1)

-- | Float modulo (positive result for positive divisor).
fmod :: Float -> Float -> Float
fmod a b
  | b == 0    = 0
  | otherwise = a - b * fromIntegral (floor (a / b) :: Int)
