{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE BangPatterns #-}
-- | RLV restriction state tracking.
-- Maintains the set of active restrictions imposed by in-world objects,
-- with per-object source tracking, priority, expiry, and exception lists.
module Viewer.RLVState
  ( RLVRestriction(..)
  , RLVStateData(..)
  , RLVActions(..)
  , RLVWornAtt(..)
  , RLVException(..)
  , newRLVStateData
  , rlvActiveGroupRef
  , rlvSetActiveGroup
    -- * Restriction management
  , rlvAddRestriction
  , rlvRemoveRestriction
  , rlvAddException
  , rlvRemoveException
  , rlvClearAllRestrictions
  , rlvClearRestrictionsFrom
  , rlvClearFrom
  , rlvIsRestricted
  , rlvIsRestrictedOpt
  , rlvIsExcepted
  , rlvRestrictionKey
  , rlvExceptionKey
    -- * Pure store operations (applied by the IO functions above)
  , RLVStore
  , rlvStoreAdd
  , rlvStoreRemove
  , rlvStoreClearFrom
  , rlvExceptionsClearFrom
  , rlvStorePrune
  , rlvStoreHasExpired
  , rlvGetRestrictions
  , rlvGetExceptions
  , rlvGetSourceObjects
    -- * Query helpers
  , rlvCanTeleport
  , rlvCanShout
  , rlvCanSayNormal
  , rlvCanWhisper
  , rlvCanSendIM
  , rlvCanRecvIM
  , rlvShowNames
  , rlvShowLocation
  , rlvCanSit
  , rlvCanUnsit
  , rlvBlocksStand
  , rlvBlocksSit
  , rlvSeatedWalk
    -- * The user's own outgoing local chat
  , RLVChatRules(..)
  , RLVChatDecision(..)
  , rlvNoChatRules
  , rlvChatRulesOf
  , rlvReadChatRules
  , rlvIsEmote
  , rlvOutgoingChat
  , rlvCanFarTouch
  , rlvCanShowInventory
  , rlvMaxChatRange
    -- * Persistence
  , rlvSaveRestrictions
  , rlvLoadRestrictions
    -- * Version
  , rlvVersionString
    -- * Which rules this viewer applies
  , rlvRules
  , rlvIgnoredRules
  , rlvIsApplied
  ) where

import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Time.Clock (UTCTime, addUTCTime, getCurrentTime, diffUTCTime)
import Control.Monad (when, forM_)
import Control.Exception (catch, SomeException)
import System.IO (withFile, IOMode(..), hPutStrLn, hGetContents')
import System.Directory (doesFileExist)
import System.IO.Unsafe (unsafePerformIO)

-- | A single active restriction imposed by an object.
data RLVRestriction = RLVRestriction
  { rrCommand    :: !Text          -- ^ The RLV command name (e.g. "tploc", "chatshout")
  , rrOption     :: !Text          -- ^ The option after ':' ("spine" in @detach:spine=n); empty if none
  , rrSourceUUID :: !Text          -- ^ UUID string of the object that set this restriction
  , rrSourceName :: !Text          -- ^ Display name of the source object (if known)
  , rrPriority   :: !Int           -- ^ Priority level (higher = harder to override)
  , rrExpiry     :: !(Maybe UTCTime)  -- ^ Optional expiry time (Nothing = permanent until removed)
  , rrTimestamp  :: !UTCTime       -- ^ When this restriction was added
  } deriving (Show)

-- | An exception to a restriction (e.g., allow a specific avatar to send IM).
data RLVException = RLVException
  { reCommand    :: !Text          -- ^ Command this exception applies to
  , reOption     :: !Text          -- ^ The exception value (e.g., avatar UUID)
  , reSourceUUID :: !Text          -- ^ Object that added this exception
  } deriving (Show, Eq, Ord)

-- | One of the user's own worn attachments, as the RLV lock checks and the
-- @getattach / @getpath replies see it (RLV B1). Built from the scene (the own
-- avatar's attachment roots) plus the item -> object bridge.
data RLVWornAtt = RLVWornAtt
  { rwaItem  :: !Text          -- ^ inventory item id, lowercase dashed; "" if not known
  , rwaRoot  :: !Text          -- ^ root prim UUID of the worn object, lowercase dashed; "" if not known
  , rwaPoint :: !(Maybe Int)   -- ^ attach point id (the LSL ATTACH_* value); Nothing if not known
  } deriving (Show, Eq)

-- | Callbacks RLV @-command enforcement needs, published LATE (after
-- ViewerActions is constructed in OpenGirl.hs) through the 'rlvActions' IORef.
-- Plain function fields keep RLVState a leaf module — no ViewerActions/engine
-- imports leak in. The IORef is Nothing until wired, so any force command that
-- arrives during early boot safely no-ops.
data RLVActions = RLVActions
  { rlvaForceSit       :: !(Text -> IO ())
    -- ^ @sit:<uuid>=force — sit on the object with this UUID (dashed string)
  , rlvaUnsit          :: !(IO ())
    -- ^ @unsit=force — stand up
  , rlvaTeleportGlobal :: !(Double -> Double -> Double -> IO ())
    -- ^ @tpto:<X>/<Y>/<Z>=force — teleport to grid-global metres X/Y/Z
  , rlvaSendChat       :: !(Int -> Text -> IO ())
    -- ^ Say a query reply on a chat channel (channel, message). The RLV relay
    --   channel 42 is inbound-only; answers go on the querying object's channel.
  , rlvaAttachPath     :: !(Bool -> Text -> IO ())
    -- ^ @attach[all]:<path>=force — wear objects in the #RLV folder (recurse?, path)
  , rlvaDetachPath     :: !(Bool -> Text -> IO ())
    -- ^ @detach[all]:<path>=force — detach worn objects in the #RLV folder (recurse?, path)
  , rlvaGetInvWorn     :: !(Text -> IO Text)
    -- ^ @getinvworn[:path] — worn-status tri-state over the #RLV tree (read-only)
  , rlvaRemOutfit      :: !(IO ())
    -- ^ @remoutfit=force (bare) — remove ALL worn clothing (bodypart-safe)
  , rlvaWornAtts       :: !(IO [RLVWornAtt])
    -- ^ the user's worn attachments now (@getattach, @detach:<point>=force, @getpath)
  , rlvaDetachItems    :: !([Text] -> IO ())
    -- ^ forced take-off of these worn item ids (each one lock-checked; a locked one is discarded)
  , rlvaRootOf         :: !(Text -> IO (Maybe Text))
    -- ^ any prim UUID -> the root prim UUID of its linkset (Nothing = not in the scene)
  , rlvaSitTarget      :: !(IO (Maybe Text))
    -- ^ UUID of the object the avatar sits on; Nothing = not sitting on an object
  , rlvaGetInv         :: !(Text -> IO Text)
    -- ^ @getinv[:path] — sub-folder names of that #RLV folder ("" = none / no such folder)
  , rlvaItemPaths      :: !([Text] -> IO [Text])
    -- ^ #RLV-relative folder path of each item id that lives under #RLV (others omitted)
  , rlvaWornLayers     :: !(IO (Maybe [(Text, Int)]))
    -- ^ B2: the worn wearables as (item id, wearable type), from the COF + item flags.
    --   Nothing = not known (the COF is not read yet, or a worn item's flags name no layer).
  , rlvaFindFolder     :: !(Text -> IO Text)
    -- ^ B2: @findfolder:<a&&b> — #RLV path of the first matching folder ("" = none)
  , rlvaSeatDistance   :: !(Text -> IO (Maybe Double))
    -- ^ B2: metres from the avatar to this object (Nothing = not in the scene)
  , rlvaRequestAgentData :: !(IO ())
    -- ^ B2: send AgentDataUpdateRequest (Low 386); the active group comes back in
    --   AgentDataUpdate (Low 387) -> 'rlvActiveGroupRef'
  }

-- | RLV B2: the @getgroup reply as last learned from AgentDataUpdate (Low 387):
-- the active group's name, or "none" for the null group. Nothing = no
-- AgentDataUpdate seen yet (no reply is sent: never a made-up "none"). One
-- agent per viewer process, so a process global; the UDP receive thread is
-- its only writer, and it writes forced Text.
{-# NOINLINE rlvActiveGroupRef #-}
rlvActiveGroupRef :: IORef (Maybe Text)
rlvActiveGroupRef = unsafePerformIO (newIORef Nothing)

-- | RLV B2: record an AgentDataUpdate's active group (null id -> "none"). A
-- non-null id with an empty name is not an answer: the old value is kept.
rlvSetActiveGroup :: Bool -> Text -> IO ()
rlvSetActiveGroup isNullGroup name
  | isNullGroup         = atomicWriteIORef rlvActiveGroupRef (Just "none")
  | T.null name         = pure ()
  | otherwise           = do
      let !n = T.copy name
      atomicWriteIORef rlvActiveGroupRef (Just n)

-- | Full RLV state.
data RLVStateData = RLVStateData
  { rlvRestrictions :: !(IORef RLVStore)
    -- ^ Command name -> list of restrictions (several objects, and several options
    --   of one object, can restrict the same command); see 'rlvStoreAdd'
  , rlvExceptions   :: !(IORef (Set.Set RLVException))
    -- ^ Active exceptions
  , rlvEnabled      :: !(IORef Bool)
    -- ^ Whether RLV is enabled at all
  , rlvLastVersion  :: !(IORef (Maybe Text))
    -- ^ Last version query response channel
  , rlvActions      :: !(IORef (Maybe RLVActions))
    -- ^ Force-action bundle, published by OpenGirl once ViewerActions exists
  , rlvHiddenChat   :: !(IORef Int)
    -- ^ RLV command lines kept out of local chat this session (for the RLV panel)
  }

-- | RLV version string reported to objects.
{-# INLINE rlvVersionString #-}
rlvVersionString :: Text
rlvVersionString = "RestrainedLove viewer v3.4.1 (OpenGirl)"

-- | [RLV-LIST] Every rule the public RLV API page names (its "=<y/n>" and "=<rem/add>" commands), and whether
-- this viewer applies it: True = holding it changes what the user can do. An object may ask for any of them;
-- one that is False is stored and reported, and does nothing. This is the ONE list that the RLV panel and the
-- answers to scripts are made from. A rule that gets applied moves up here in the same commit; the gate (suite
-- "rlv_rules") holds each rule in turn and compares the list with what the user can still do.
-- The order is the order of the answers to scripts: one chat line holds 1023 bytes, less than all the names,
-- so the _sec and _except variants of a rule stand last and are what a full line loses.
rlvRules :: [(Text, Bool)]
rlvRules =
  [ (n, True) | n <- concatMap T.words
      [ "unsit sit sendchat chatshout chatnormal chatwhisper redirchat"
      , "detach addattach remattach addoutfit remoutfit"
      , "emote" ] ]      -- @emote=add lifts a cut of long emotes that this viewer never makes
  ++
  [ (n, False) | n <- concatMap T.words
      [ "tploc tplure tplm sendim recvim recvchat showloc shownames showinv showworldmap showminimap"
      , "fartouch touchfar fly edit rez"
      , "sittp"
      , "tprequest recvemote startim shownametags showhovertextall showhovertextworld showhovertexthud"
      , "viewnote viewscript viewtexture touchall touchthis touchme temprun alwaysrun defaultwear"
      , "setenv setdebug editobj acceptpermission notify rediremote permissive"
      , "camunlock setcam_unlock setcam_avdistmax setcam_avdistmin camdistmax camdistmin"
      , "sendchannel sendimto startimto recvchatfrom recvemotefrom recvimfrom sendgesture"
      , "tplocal standtp accepttp accepttprequest interact share setgroup allowidle denypermission"
      , "touchworld touchattach touchattachself touchattachother touchhud editworld editattach"
      , "showhovertext shownearby unsharedwear unsharedunwear sharedwear sharedunwear"
      , "detachthis detachallthis attachthis attachallthis"
      , "camzoommax camzoommin setcam_fovmin setcam_fovmax camdrawmin camdrawmax camdrawalphamin"
      , "camdrawalphamax camdrawcolor camavdist camtextures setcam_textures"
      , "sendchannel_except detachthis_except detachallthis_except attachthis_except attachallthis_except"
      , "sendchannel_sec sendim_sec recvim_sec recvchat_sec recvemote_sec tplure_sec tprequest_sec"
      , "share_sec shownames_sec" ] ]
      -- sittp: only a forced sit (@sit:<id>=force) is held to it, the user's own click on a far seat is not

-- | The rules an object can set and this viewer does not apply, in the order of 'rlvRules'.
rlvIgnoredRules :: [Text]
rlvIgnoredRules = [ n | (n, False) <- rlvRules ]

-- | Does holding this rule change anything for the user? A name the list does not have: no.
rlvIsApplied :: Text -> Bool
rlvIsApplied name = lookup name rlvRules == Just True

-- | Create new empty RLV state.
{-# INLINE newRLVStateData #-}
newRLVStateData :: IO RLVStateData
newRLVStateData = do
  restrictions <- newIORef Map.empty
  exceptions   <- newIORef Set.empty
  enabled      <- newIORef True
  lastVer      <- newIORef Nothing
  acts         <- newIORef Nothing
  hidden       <- newIORef 0
  return RLVStateData
    { rlvRestrictions = restrictions
    , rlvExceptions   = exceptions
    , rlvEnabled      = enabled
    , rlvLastVersion  = lastVer
    , rlvActions      = acts
    , rlvHiddenChat   = hidden
    }

-- | The restriction store: command name -> every active restriction on that name.
-- Keyed by NAME so the name-level query stays one lookup; each entry carries its
-- option, so a restriction is identified by (command, option, source object).
type RLVStore = Map.Map Text [RLVRestriction]

-- | Store a restriction, replacing one with the same (command, option, source).
-- Other options of the same command and other objects are kept.
{-# INLINE rlvStoreAdd #-}
rlvStoreAdd :: RLVRestriction -> RLVStore -> RLVStore
rlvStoreAdd restr m =
  let existing = Map.findWithDefault [] (rrCommand restr) m
      sameKey r = rrOption r == rrOption restr && rrSourceUUID r == rrSourceUUID restr
  in Map.insert (rrCommand restr) (restr : filter (not . sameKey) existing) m

-- | Remove exactly the restriction (command, option, source). The same command
-- with another option, or from another object, is untouched.
{-# INLINE rlvStoreRemove #-}
rlvStoreRemove :: Text -> Text -> Text -> RLVStore -> RLVStore
rlvStoreRemove cmd option sourceUUID m =
  let existing = Map.findWithDefault [] cmd m
      filtered = filter (\r -> not (rrOption r == option && rrSourceUUID r == sourceUUID)) existing
  in if null filtered
     then Map.delete cmd m
     else Map.insert cmd filtered m

-- | How a restriction is shown and reported: "name", or "name:option" when the
-- option is non-empty (the RLV panel and @getstatus use this).
{-# INLINE rlvRestrictionKey #-}
rlvRestrictionKey :: RLVRestriction -> Text
rlvRestrictionKey r
  | T.null (rrOption r) = rrCommand r
  | otherwise           = rrCommand r <> ":" <> rrOption r

-- | Every write to the store (and the exception set) goes through one atomic
-- read-modify-write. Writers run on the UDP thread (@-commands), readers that
-- prune run on the render thread (panel, per-event checks), so a plain
-- read-then-write on either side could lose the other's update.
{-# INLINE rlvModify #-}
rlvModify :: IORef a -> (a -> a) -> IO ()
rlvModify ref f = atomicModifyIORef' ref (\x -> (f x, ()))

-- | Add a restriction (command, option) from a specific object.
{-# INLINE rlvAddRestriction #-}
rlvAddRestriction :: RLVStateData -> Text -> Text -> Text -> Text -> Int -> Maybe UTCTime -> IO ()
rlvAddRestriction st cmd option sourceUUID sourceName priority expiry = do
  now <- getCurrentTime
  let restr = RLVRestriction
        { rrCommand    = cmd
        , rrOption     = option
        , rrSourceUUID = sourceUUID
        , rrSourceName = sourceName
        , rrPriority   = priority
        , rrExpiry     = expiry
        , rrTimestamp  = now
        }
  -- [RLV-STATUS] The stamps are the order of issue (@getstatus answers in it). The rules of one line can read the same
  -- clock value, so a new one is put a picosecond behind the newest stamp when the clock has not moved on. A rule this
  -- object already holds keeps its stamp: asking for it a second time changes nothing.
  rlvModify (rlvRestrictions st) $ \m ->
    let held   = [ rrTimestamp r | r <- Map.findWithDefault [] cmd m, rrOption r == option, rrSourceUUID r == sourceUUID ]
        !stamp = case held of
          t : _ -> t
          []    -> maximum (now : [ addUTCTime 1e-12 (rrTimestamp r) | rs <- Map.elems m, r <- rs, rrTimestamp r >= now ])
        !new   = restr { rrTimestamp = stamp }
    in rlvStoreAdd new m

-- | Remove the restriction (command, option) set by a specific object.
-- Only the object that set a restriction can remove it, and only that option:
-- @detach:spine=y leaves the same object's @detach:skull=n in place.
-- (Until 10-24 this was keyed by name only, and also dropped the object's
-- exceptions on that name. =y now removes exactly one restriction; exceptions
-- go with =rem or @clear.)
{-# INLINE rlvRemoveRestriction #-}
rlvRemoveRestriction :: RLVStateData -> Text -> Text -> Text -> IO ()
rlvRemoveRestriction st cmd option sourceUUID =
  rlvModify (rlvRestrictions st) (rlvStoreRemove cmd option sourceUUID)

-- | Add an exception to a restriction.
{-# INLINE rlvAddException #-}
rlvAddException :: RLVStateData -> Text -> Text -> Text -> IO ()
rlvAddException st cmd option sourceUUID = do
  let exc = RLVException
        { reCommand    = cmd
        , reOption     = option
        , reSourceUUID = sourceUUID
        }
  rlvModify (rlvExceptions st) (Set.insert exc)

-- | Remove an exception.
{-# INLINE rlvRemoveException #-}
rlvRemoveException :: RLVStateData -> Text -> Text -> Text -> IO ()
rlvRemoveException st cmd option sourceUUID = do
  let exc = RLVException
        { reCommand    = cmd
        , reOption     = option
        , reSourceUUID = sourceUUID
        }
  rlvModify (rlvExceptions st) (Set.delete exc)

-- | Clear all restrictions and exceptions.
{-# INLINE rlvClearAllRestrictions #-}
rlvClearAllRestrictions :: RLVStateData -> IO ()
rlvClearAllRestrictions st = do
  atomicWriteIORef (rlvRestrictions st) Map.empty
  atomicWriteIORef (rlvExceptions st) Set.empty

-- | Clear all restrictions and exceptions from a specific object (the panel's
-- per-source button, and bare @clear).
{-# INLINE rlvClearRestrictionsFrom #-}
rlvClearRestrictionsFrom :: RLVStateData -> Text -> IO ()
rlvClearRestrictionsFrom st sourceUUID = rlvClearFrom st sourceUUID T.empty

-- | @clear / @clear=<string>: remove the restrictions AND exceptions set by this
-- object whose shown key ("name", or "name:option" when there is an option)
-- contains the string, case-sensitively. An empty string matches every key, so
-- it clears everything from that object. Other objects are never touched.
-- Meaning taken from memory of the public RLV API, not from the extract (which
-- lists only the syntax @clear and @clear=<string>).
{-# INLINE rlvClearFrom #-}
rlvClearFrom :: RLVStateData -> Text -> Text -> IO ()
rlvClearFrom st sourceUUID filt = do
  rlvModify (rlvRestrictions st) (rlvStoreClearFrom sourceUUID filt)
  rlvModify (rlvExceptions st) (rlvExceptionsClearFrom sourceUUID filt)

-- | Pure restriction half of 'rlvClearFrom'.
{-# INLINE rlvStoreClearFrom #-}
rlvStoreClearFrom :: Text -> Text -> RLVStore -> RLVStore
rlvStoreClearFrom sourceUUID filt = Map.mapMaybe $ \rs ->
  let hit r = rrSourceUUID r == sourceUUID && filt `T.isInfixOf` rlvRestrictionKey r
      kept = filter (not . hit) rs
  in if null kept then Nothing else Just kept

-- | Pure exception half of 'rlvClearFrom'.
{-# INLINE rlvExceptionsClearFrom #-}
rlvExceptionsClearFrom :: Text -> Text -> Set.Set RLVException -> Set.Set RLVException
rlvExceptionsClearFrom sourceUUID filt =
  Set.filter (\e -> not (reSourceUUID e == sourceUUID && filt `T.isInfixOf` rlvExceptionKey e))

-- | An exception's shown key, same shape as 'rlvRestrictionKey'.
{-# INLINE rlvExceptionKey #-}
rlvExceptionKey :: RLVException -> Text
rlvExceptionKey e
  | T.null (reOption e) = reCommand e
  | otherwise           = reCommand e <> ":" <> reOption e

-- | Check if a command name is currently restricted (by ANY option from ANY
-- object: @detach:spine=n makes "detach" restricted). Also prunes expired ones.
{-# INLINE rlvIsRestricted #-}
rlvIsRestricted :: RLVStateData -> Text -> IO Bool
rlvIsRestricted st cmd = rlvIsRestrictedWhere st cmd (const True)

-- | Check if (command, option) is restricted by any object. The option must match
-- exactly; an empty option asks about the bare @cmd=n only.
{-# INLINE rlvIsRestrictedOpt #-}
rlvIsRestrictedOpt :: RLVStateData -> Text -> Text -> IO Bool
rlvIsRestrictedOpt st cmd option = rlvIsRestrictedWhere st cmd ((== option) . rrOption)

-- | Shared body of the two queries: does any active restriction on this name pass?
rlvIsRestrictedWhere :: RLVStateData -> Text -> (RLVRestriction -> Bool) -> IO Bool
rlvIsRestrictedWhere st cmd wanted = do
  enabled <- readIORef (rlvEnabled st)
  if not enabled then return False
  else do
    now <- getCurrentTime
    restrictions <- readIORef (rlvRestrictions st)
    case Map.lookup cmd restrictions of
      Nothing -> return False
      Just rs -> do
        let active = filter (rlvIsLive now) rs
        -- Prune the CURRENT map, never write back this snapshot: the UDP thread
        -- may have stored a restriction since the read above (job 7 race fix).
        when (length active /= length rs) $
          rlvModify (rlvRestrictions st) (rlvStorePrune now)
        return (any wanted active)

-- | Check if a specific option is excepted from a restriction.
{-# INLINE rlvIsExcepted #-}
rlvIsExcepted :: RLVStateData -> Text -> Text -> IO Bool
rlvIsExcepted st cmd option = do
  exceptions <- readIORef (rlvExceptions st)
  return $ any (\e -> reCommand e == cmd && reOption e == option) (Set.toList exceptions)

-- | Get all active restrictions.
{-# INLINE rlvGetRestrictions #-}
rlvGetRestrictions :: RLVStateData -> IO [(Text, [RLVRestriction])]
rlvGetRestrictions st = do
  now <- getCurrentTime
  restrictions <- readIORef (rlvRestrictions st)
  -- Until job 7 this wrote the pruned SNAPSHOT back with writeIORef on every
  -- call (the panel calls it every frame on the render thread), which could
  -- drop an =n the UDP thread stored between the read and the write. Now the
  -- store is only written when something expired, and then the prune is
  -- applied to the current map inside atomicModifyIORef'.
  if rlvStoreHasExpired now restrictions
    then Map.toList <$> atomicModifyIORef' (rlvRestrictions st)
           (\cur -> let p = rlvStorePrune now cur in (p, p))
    else return (Map.toList restrictions)

-- | Is this restriction still live at this time? (No expiry = live.)
{-# INLINE rlvIsLive #-}
rlvIsLive :: UTCTime -> RLVRestriction -> Bool
rlvIsLive now r = case rrExpiry r of
  Nothing -> True
  Just ex -> diffUTCTime ex now > 0

-- | Drop every restriction that has expired at this time (and names left empty).
-- Pure, so a reader can apply it to whatever map is current when it writes.
{-# INLINE rlvStorePrune #-}
rlvStorePrune :: UTCTime -> RLVStore -> RLVStore
rlvStorePrune now = Map.mapMaybe $ \rs ->
  case filter (rlvIsLive now) rs of
    []     -> Nothing
    active -> Just active

-- | Has anything in the store expired at this time?
{-# INLINE rlvStoreHasExpired #-}
rlvStoreHasExpired :: UTCTime -> RLVStore -> Bool
rlvStoreHasExpired now = any (any (not . rlvIsLive now)) . Map.elems

-- | Get all active exceptions.
{-# INLINE rlvGetExceptions #-}
rlvGetExceptions :: RLVStateData -> IO [RLVException]
rlvGetExceptions st = Set.toList <$> readIORef (rlvExceptions st)

-- | Get list of unique source object UUIDs with active restrictions.
{-# INLINE rlvGetSourceObjects #-}
rlvGetSourceObjects :: RLVStateData -> IO [(Text, Text)]
rlvGetSourceObjects st = do
  restrictions <- readIORef (rlvRestrictions st)
  let allRs = concatMap snd (Map.toList restrictions)
      pairs = map (\r -> (rrSourceUUID r, rrSourceName r)) allRs
      unique = Map.toList $ Map.fromList pairs
  return unique

-- ------------------------------------------------------------------
-- Convenience query functions
-- ------------------------------------------------------------------

-- | Can the user teleport?
{-# INLINE rlvCanTeleport #-}
rlvCanTeleport :: RLVStateData -> IO Bool
rlvCanTeleport st = do
  tploc  <- rlvIsRestricted st "tploc"
  tplure <- rlvIsRestricted st "tplure"
  return (not tploc && not tplure)

-- | Can the user shout?
{-# INLINE rlvCanShout #-}
rlvCanShout :: RLVStateData -> IO Bool
rlvCanShout st = not <$> rlvIsRestricted st "chatshout"

-- | Can the user chat normally?
{-# INLINE rlvCanSayNormal #-}
rlvCanSayNormal :: RLVStateData -> IO Bool
rlvCanSayNormal st = not <$> rlvIsRestricted st "chatnormal"

-- | Can the user whisper?
{-# INLINE rlvCanWhisper #-}
rlvCanWhisper :: RLVStateData -> IO Bool
rlvCanWhisper st = not <$> rlvIsRestricted st "chatwhisper"

-- | Can the user send IMs?
{-# INLINE rlvCanSendIM #-}
rlvCanSendIM :: RLVStateData -> IO Bool
rlvCanSendIM st = not <$> rlvIsRestricted st "sendim"

-- | Can the user receive IMs?
{-# INLINE rlvCanRecvIM #-}
rlvCanRecvIM :: RLVStateData -> IO Bool
rlvCanRecvIM st = not <$> rlvIsRestricted st "recvim"

-- | Should avatar names be shown?
{-# INLINE rlvShowNames #-}
rlvShowNames :: RLVStateData -> IO Bool
rlvShowNames st = not <$> rlvIsRestricted st "shownames"

-- | Should location be shown?
{-# INLINE rlvShowLocation #-}
rlvShowLocation :: RLVStateData -> IO Bool
rlvShowLocation st = not <$> rlvIsRestricted st "showloc"

-- | Can the user sit by their own action? (Until job 7 this asked "sittp", the
-- sit-distance restriction, not "sit". It had no callers.)
{-# INLINE rlvCanSit #-}
rlvCanSit :: RLVStateData -> IO Bool
rlvCanSit st = not <$> rlvBlocksSit st

-- | Can the user stand up by their own action?
{-# INLINE rlvCanUnsit #-}
rlvCanUnsit :: RLVStateData -> IO Bool
rlvCanUnsit st = not <$> rlvBlocksStand st

-- | @unsit=n held by any object, with any option: the user may not stand up by
-- their own action (menus, buttons, /stand, walking off a seat). False when RLV
-- is off. Meaning from memory of the public RLV API; the extract has only the
-- syntax @unsit=<y/n>. Server- and script-initiated moves are not checked here.
{-# INLINE rlvBlocksStand #-}
rlvBlocksStand :: RLVStateData -> IO Bool
rlvBlocksStand st = rlvIsRestricted st "unsit"

-- | @sit=n held by any object, with any option: the user may not sit on anything
-- (object or ground) by their own action. False when RLV is off. Meaning from
-- memory of the public RLV API (extract: syntax @sit=<y/n> only). Does not
-- touch @sit:<uuid>=force.
{-# INLINE rlvBlocksSit #-}
rlvBlocksSit :: RLVStateData -> IO Bool
rlvBlocksSit st = rlvIsRestricted st "sit"

-- | Walking forward/back while seated (on an object or the ground) is a stand-up
-- request: the movement writer stands the avatar (auto-stand). Given
-- (stand blocked by @unsit=n, seated or ground-sitting, walk key held) this says
-- (stand now, hold still): when blocked the walk is dropped instead, so the
-- avatar stays seated and the walk bits never reach the sim.
{-# INLINE rlvSeatedWalk #-}
rlvSeatedWalk :: Bool -> Bool -> Bool -> (Bool, Bool)
rlvSeatedWalk standBlocked seated walking =
  let tryStand = seated && walking
  in (tryStand && not standBlocked, tryStand && standBlocked)

-- ------------------------------------------------------------------
-- The user's own outgoing local chat (job 9)
-- ------------------------------------------------------------------
-- Meanings from memory of the public RLV API, NOT from the extract (which has
-- only the syntax lines). Every rule acts on the USER'S own chat, only while RLV
-- is on, and any object holding it counts:
--   @sendchat=n     channel-0 text (not emotes, see 'rlvIsEmote') is not sent
--   @chatshout=n    a shout goes out as normal chat
--   @chatnormal=n   normal chat goes out as a whisper
--   @chatwhisper=n  a whisper goes out as normal chat
--   @redirchat:<ch>=add  channel-0 text goes on <ch> instead (every held channel);
--                   beats @sendchat=n (redirected, not dropped)
-- Other channels (/5 hello) are never touched. Emotes always pass: the real rule
-- may cut an emote short under @sendchat; that is an open spec question.
-- Asked once per line the user sends: a per-message decision, not a frame node.

-- | The chat rules in force, read once per outgoing line.
data RLVChatRules = RLVChatRules
  { rcrNoSendChat  :: !Bool    -- ^ @sendchat=n held
  , rcrNoShout     :: !Bool    -- ^ @chatshout=n held
  , rcrNoNormal    :: !Bool    -- ^ @chatnormal=n held
  , rcrNoWhisper   :: !Bool    -- ^ @chatwhisper=n held
  , rcrRedirect    :: ![Int]   -- ^ @redirchat:<ch>=add channels, ascending, no 0
  } deriving (Show, Eq)

-- | What to do with one outgoing line.
data RLVChatDecision
  = RLVChatSendAsIs                   -- ^ unchanged
  | RLVChatSendAs !Int ![Int] String  -- ^ send as (internal chat type, every channel, text)
  | RLVChatBlock String               -- ^ send nothing; the reason for the notice
  deriving (Show, Eq)

-- | No rule in force (RLV off, or no store yet).
{-# INLINE rlvNoChatRules #-}
rlvNoChatRules :: RLVChatRules
rlvNoChatRules = RLVChatRules False False False False []

-- | The chat rules from a store snapshot and the exception set (pure). Expired
-- restrictions do not count. A redirect option that is not a whole number, or
-- is 0, is ignored.
{-# INLINE rlvChatRulesOf #-}
rlvChatRulesOf :: UTCTime -> RLVStore -> Set.Set RLVException -> RLVChatRules
rlvChatRulesOf now store excs =
  let held c = any (rlvIsLive now) (Map.findWithDefault [] c store)
      chans = Set.toAscList $ Set.fromList
        [ ch | e <- Set.toList excs, reCommand e == "redirchat"
             , [(ch, "")] <- [reads (T.unpack (reOption e)) :: [(Int, String)]]
             , ch /= 0 ]
  in RLVChatRules (held "sendchat") (held "chatshout") (held "chatnormal") (held "chatwhisper") chans

-- | Read the chat rules now. RLV off = no rules.
{-# INLINE rlvReadChatRules #-}
rlvReadChatRules :: RLVStateData -> IO RLVChatRules
rlvReadChatRules st = do
  enabled <- readIORef (rlvEnabled st)
  if not enabled then return rlvNoChatRules
  else do
    now   <- getCurrentTime
    store <- readIORef (rlvRestrictions st)
    excs  <- readIORef (rlvExceptions st)
    return (rlvChatRulesOf now store excs)

-- | An emote: "/me" alone, or "/me" followed by a space or an apostrophe.
{-# INLINE rlvIsEmote #-}
rlvIsEmote :: String -> Bool
rlvIsEmote text = case text of
  '/':'m':'e':rest -> null rest || take 1 rest == " " || take 1 rest == "'"
  _                -> False

-- | Decide one outgoing line: (rules, internal chat type 1 say / 2 shout /
-- 3 whisper, channel, text). The type rules are applied once each, in order
-- shout, whisper, normal, so with both @chatnormal=n and @chatwhisper=n a
-- whisper stays a whisper (the normal ban wins). Other types are never changed.
{-# INLINE rlvOutgoingChat #-}
rlvOutgoingChat :: RLVChatRules -> Int -> Int -> String -> RLVChatDecision
rlvOutgoingChat rules chatType channel text
  | channel /= 0 || rlvIsEmote text = RLVChatSendAsIs
  | not (null (rcrRedirect rules))  = RLVChatSendAs t3 (rcrRedirect rules) text
  | rcrNoSendChat rules             = RLVChatBlock "Can't chat: an object holds @sendchat=n"
  | t3 /= chatType                  = RLVChatSendAs t3 [0] text
  | otherwise                       = RLVChatSendAsIs
  where
    t1 = if chatType == 2 && rcrNoShout rules   then 1 else chatType
    t2 = if t1 == 3       && rcrNoWhisper rules then 1 else t1
    t3 = if t2 == 1       && rcrNoNormal rules  then 3 else t2

-- | Can the user touch at distance?
{-# INLINE rlvCanFarTouch #-}
rlvCanFarTouch :: RLVStateData -> IO Bool
rlvCanFarTouch st = not <$> rlvIsRestricted st "fartouch"

-- | Can the user see inventory?
{-# INLINE rlvCanShowInventory #-}
rlvCanShowInventory :: RLVStateData -> IO Bool
rlvCanShowInventory st = not <$> rlvIsRestricted st "showinv"

-- | Get the maximum chat range allowed. Returns Nothing if no restriction.
{-# INLINE rlvMaxChatRange #-}
rlvMaxChatRange :: RLVStateData -> IO (Maybe Float)
rlvMaxChatRange st = do
  noShout   <- rlvIsRestricted st "chatshout"
  noNormal  <- rlvIsRestricted st "chatnormal"
  noWhisper <- rlvIsRestricted st "chatwhisper"
  return $ if noWhisper then Just 0
           else if noNormal then Just 10  -- whisper range
           else if noShout then Just 20   -- normal range
           else Nothing                   -- no restriction

-- ------------------------------------------------------------------
-- Persistence
-- ------------------------------------------------------------------

-- | Save active restrictions to file.
{-# INLINE rlvSaveRestrictions #-}
rlvSaveRestrictions :: RLVStateData -> FilePath -> IO ()
rlvSaveRestrictions st fp = do
  restrictions <- readIORef (rlvRestrictions st)
  exceptions   <- readIORef (rlvExceptions st)
  (withFile fp WriteMode $ \h -> do
    -- Write restrictions
    forM_ (Map.toList restrictions) $ \(cmd, rs) ->
      forM_ rs $ \r ->
        hPutStrLn h $ "R\t" ++ T.unpack cmd ++ "\t" ++ T.unpack (rrOption r)
          ++ "\t" ++ T.unpack (rrSourceUUID r)
          ++ "\t" ++ T.unpack (rrSourceName r) ++ "\t" ++ show (rrPriority r)
    -- Write exceptions
    forM_ (Set.toList exceptions) $ \e ->
      hPutStrLn h $ "E\t" ++ T.unpack (reCommand e) ++ "\t" ++ T.unpack (reOption e)
        ++ "\t" ++ T.unpack (reSourceUUID e)
    ) `catch` \(_ :: SomeException) -> return ()

-- | Load restrictions from file.
{-# INLINE rlvLoadRestrictions #-}
rlvLoadRestrictions :: RLVStateData -> FilePath -> IO ()
rlvLoadRestrictions st fp = do
  exists <- doesFileExist fp
  when exists $ (do
    contents <- withFile fp ReadMode hGetContents'
    let ls = lines contents
    forM_ ls $ \l ->
      case words l of
        ("R":_) -> case splitTabs (drop 2 l) of  -- skip "R\t"
          (cmd:option:srcUUID:srcName:priStr:_) ->
            let pri = case reads priStr of
                        [(n,_)] -> n
                        _       -> 0
            in rlvAddRestriction st (T.pack cmd) (T.pack option) (T.pack srcUUID) (T.pack srcName) pri Nothing
          _ -> return ()
        ("E":_) -> case splitTabs (drop 2 l) of  -- skip "E\t"
          (cmd:option:srcUUID:_) ->
            rlvAddException st (T.pack cmd) (T.pack option) (T.pack srcUUID)
          _ -> return ()
        _ -> return ()
    ) `catch` \(_ :: SomeException) -> return ()
  where
    splitTabs s = case break (== '\t') s of
      (a, '\t':rest) -> a : splitTabs rest
      (a, _)         -> [a]
