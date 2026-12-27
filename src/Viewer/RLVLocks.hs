{-# LANGUAGE OverloadedStrings #-}
-- | RLV B1 (a): attachment and outfit LOCKS, plus the spec tables the honest
-- query replies (b) need. Clean room: the public RestrainedLove API spec page
-- (wiki.secondlife.com/wiki/LSL_Protocol/RestrainedLoveAPI, "Restrained Love
-- viewer v2.9") and our own code only.
--
-- The spec rules used here (paraphrased from that page):
--   @detach=n               the sending attachment cannot be detached.
--   @detach:<point>=n       the point is locked full (its occupant cannot be
--                           detached) or empty (nothing can be attached there).
--   @addattach[:<point>]=n  nothing can be attached (there); no point = all points.
--   @remattach[:<point>]=n  nothing can be detached (from there); no point = all
--                           points; an occupant cannot be replaced either.
--   @addoutfit[:<part>]=n / @remoutfit[:<part>]=n  the same for clothing layers.
--   A forced action that a restriction forbids is discarded.
--
-- Every inventory wear / take-off / replace path asks the 'RLVGate' (held in
-- InventoryState) before it sends anything. Where our data cannot place an item
-- (its target point or wearable layer is not on the GUI inventory entry), the
-- check is conservative: it refuses, or it sends a replace as an ADD so a
-- locked attachment is never knocked off. B2: the entry's item flags now name
-- the layer ('rlvItemLayer') and the stored point ('rlvItemPoint'); the
-- conservative path is left for items whose flags name neither.
module Viewer.RLVLocks
  ( -- * Spec tables
    rlvAttachPointNames
  , rlvAttachPointByName
  , rlvOutfitLayers
  , rlvOutfitLayerByName
    -- * Pure verdicts
  , RLVWearVerdict(..)
  , RLVLayer(..)
  , rlvLockCommands
  , rlvLiveRestrictions
  , rlvDetachBlockedBy
  , rlvAttachVerdict
  , rlvOutfitBlockedBy
    -- * B2: item layers / points, sends, replies
  , rlvItemLayer
  , rlvItemPoint
  , rlvSendPoint
  , rlvGetOutfitReply
  , rlvForceSitBlockedBy
  , rlvChildWorldPos
  , rlvGateAttachAt
    -- * The gate the inventory paths call
  , RLVOrigin(..)
  , RLVGate(..)
  , RLVLockView(..)
  , rlvLockView
  , rlvGateDetach
  , rlvGateAttach
  , rlvGateOutfit
  , RLVBatchStep(..)
  , rlvGateBatch
    -- * Honest replies (b)
  , rlvGetAttachReply
  , rlvUuidText
  ) where

import Data.Bits ((.&.))
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Maybe (isJust, listToMaybe, mapMaybe, fromMaybe)
import Data.List (find)
import Data.Time.Clock (UTCTime, getCurrentTime, diffUTCTime)
import System.IO (hFlush, stdout)

import Viewer.RLVState

-- ------------------------------------------------------------------
-- Spec tables
-- ------------------------------------------------------------------

-- | The spec's @getattach order. The index of a name is its attach point id
-- (the spec: "exactly equal to the corresponding ATTACH_* macro in LSL");
-- index 0 is "none", whose digit is always '0'.
{-# INLINE rlvAttachPointNames #-}
rlvAttachPointNames :: [Text]
rlvAttachPointNames =
  [ "none", "chest", "skull", "left shoulder", "right shoulder", "left hand"
  , "right hand", "left foot", "right foot", "spine", "pelvis", "mouth", "chin"
  , "left ear", "right ear", "left eyeball", "right eyeball", "nose"
  , "r upper arm", "r forearm", "l upper arm", "l forearm", "right hip"
  , "r upper leg", "r lower leg", "left hip", "l upper leg", "l lower leg"
  , "stomach", "left pec", "right pec", "center 2", "top right", "top"
  , "top left", "center", "bottom left", "bottom", "bottom right", "neck", "root" ]

-- | Attach point id for a spec point name (case and outer spaces ignored).
-- "none" and unknown names give Nothing.
{-# INLINE rlvAttachPointByName #-}
rlvAttachPointByName :: Text -> Maybe Int
rlvAttachPointByName t = case Map.lookup (normName t) pointIndex of
  Just 0 -> Nothing
  r      -> r

pointIndex :: Map.Map Text Int
pointIndex = Map.fromList (zip rlvAttachPointNames [0 ..])

-- | Lowercase, trim, and collapse inner runs of spaces.
normName :: Text -> Text
normName = T.unwords . T.words . T.toLower

-- | The spec's @getoutfit order (the viewer-2 list of 16), each with the SL
-- wearable type number it names (0 shape, 1 skin, 2 hair, 3 eyes, 4 shirt,
-- 5 pants, 6 shoes, 7 socks, 8 jacket, 9 gloves, 10 undershirt, 11 underpants,
-- 12 skirt, 13 alpha, 14 tattoo, 15 physics). The same names are the
-- @addoutfit / @remoutfit parts.
{-# INLINE rlvOutfitLayers #-}
rlvOutfitLayers :: [(Text, Int)]
rlvOutfitLayers =
  [ ("gloves", 9), ("jacket", 8), ("pants", 5), ("shirt", 4), ("shoes", 6)
  , ("skirt", 12), ("socks", 7), ("underpants", 11), ("undershirt", 10)
  , ("skin", 1), ("eyes", 3), ("hair", 2), ("shape", 0), ("alpha", 13)
  , ("tattoo", 14), ("physics", 15) ]

-- | Wearable type for a spec layer name; Nothing for an unknown name.
{-# INLINE rlvOutfitLayerByName #-}
rlvOutfitLayerByName :: Text -> Maybe Int
rlvOutfitLayerByName t = lookup (normName t) rlvOutfitLayers

-- | Lowercase dashed text of a UUID-ish string (how the lock data is keyed).
{-# INLINE rlvUuidText #-}
rlvUuidText :: Text -> Text
rlvUuidText = T.toLower . T.strip

-- ------------------------------------------------------------------
-- Pure verdicts
-- ------------------------------------------------------------------

-- | What a wear request may do.
data RLVWearVerdict
  = RLVWearOk               -- ^ send it as asked
  | RLVWearAsAdd !Text      -- ^ send it as an ADD (keep the point's occupants); why
  | RLVWearRefused !Text    -- ^ do not send it; why
  deriving (Show, Eq)

-- | What we know about a wearable's layer.
data RLVLayer
  = RLVLayerType !Int       -- ^ the wearable type (0-16)
  | RLVLayerUnknown !Bool   -- ^ type unknown; True = a body part (shape/skin/hair/eyes)
  deriving (Show, Eq)

-- | The restriction names the lock checks read. With none of these live, every
-- check passes without reading the scene.
{-# INLINE rlvLockCommands #-}
rlvLockCommands :: [Text]
rlvLockCommands = ["detach", "addattach", "remattach", "addoutfit", "remoutfit"]

-- | Every live restriction in the store at this time.
{-# INLINE rlvLiveRestrictions #-}
rlvLiveRestrictions :: UTCTime -> RLVStore -> [RLVRestriction]
rlvLiveRestrictions now st =
  [ r | rs <- Map.elems st, r <- rs, live r ]
  where live r = maybe True (\ex -> diffUTCTime ex now > 0) (rrExpiry r)

-- | The attach point a restriction's option names, if it names one.
optPoint :: RLVRestriction -> Maybe Int
optPoint r = if T.null (rrOption r) then Nothing else rlvAttachPointByName (rrOption r)

who :: RLVRestriction -> Text
who r = (if T.null (rrSourceName r) then T.take 8 (rrSourceUUID r) else rrSourceName r)

shown :: RLVRestriction -> Text
shown r = "@" <> rlvRestrictionKey r <> "=n (" <> who r <> ")"

-- | Why this worn attachment may not be taken off; Nothing = it may.
-- @rootOf@ maps a restriction's source (the prim that said the command) to its
-- attachment root; @worn@ is every attachment the user wears now (it lets an
-- attachment whose object we cannot place be cleared when every own-lock is
-- held by a DIFFERENT, placed attachment).
{-# INLINE rlvDetachBlockedBy #-}
rlvDetachBlockedBy :: (Text -> Text) -> [RLVRestriction] -> [RLVWornAtt] -> RLVWornAtt -> Maybe Text
rlvDetachBlockedBy rootOf rs worn w = case ownLock of
    Just why -> Just why
    Nothing  -> pointLock
  where
    ownLocks = [ r | r <- rs, rrCommand r == "detach", T.null (rrOption r) ]
    placed   = Set.fromList [ rwaRoot x | x <- worn, not (T.null (rwaRoot x)) ]
    srcRoot r = rootOf (rlvUuidText (rrSourceUUID r))
    ownLock
      | not (T.null (rwaRoot w)) =
          fmap shown (find (\r -> srcRoot r == rwaRoot w) ownLocks)
      | otherwise =
          fmap (\r -> "object not placed; " <> shown r <> " may be this one")
               (find (\r -> not (srcRoot r `Set.member` placed)) ownLocks)
    pointLock = case rwaPoint w of
      Just p -> fmap shown $ find (\r -> (rrCommand r == "detach" && optPoint r == Just p)
                                      || (rrCommand r == "remattach"
                                          && (T.null (rrOption r) || optPoint r == Just p))) rs
      Nothing -> case find (\r -> rrCommand r == "remattach" && T.null (rrOption r)) rs of
        Just r  -> Just (shown r)
        Nothing -> fmap (\r -> "attach point not known; " <> shown r)
                        (find (\r -> rrCommand r `elem` ["detach", "remattach"] && isJust (optPoint r)) rs)

-- | May an object be attached? @target@ = the point it will land on (Nothing =
-- not known: the item's stored point is not on our GUI entry); @replace@ =
-- the request knocks the point's occupants off (point byte without 0x80).
{-# INLINE rlvAttachVerdict #-}
rlvAttachVerdict :: (Text -> Text) -> [RLVRestriction] -> [RLVWornAtt] -> Maybe Int -> Bool -> RLVWearVerdict
rlvAttachVerdict rootOf rs worn target replace
  | Just r <- find (\r -> rrCommand r == "addattach" && T.null (rrOption r)) rs =
      RLVWearRefused (shown r)
  | otherwise = case target of
      Just p
        | Just r <- find (\r -> rrCommand r == "addattach" && optPoint r == Just p) rs ->
            RLVWearRefused (shown r)
        | Just r <- find (\r -> rrCommand r == "detach" && optPoint r == Just p) rs
        , null (occupants p) ->
            RLVWearRefused ("point locked empty by " <> shown r)
        | replace, Just why <- firstBlocked (occupants p) ->
            RLVWearRefused ("would replace a locked attachment: " <> why)
        | otherwise -> RLVWearOk
      Nothing
        | Just r <- find (\r -> rrCommand r == "addattach" && isJust (optPoint r)) rs ->
            RLVWearRefused ("target point not known; " <> shown r)
        | Just r <- find (\r -> rrCommand r == "detach" && maybe False (null . occupants) (optPoint r)) rs ->
            RLVWearRefused ("target point not known; point locked empty by " <> shown r)
        | replace, Just why <- firstBlocked worn ->
            RLVWearAsAdd ("target point not known; sent as add so a locked attachment stays: " <> why)
        | otherwise -> RLVWearOk
  where
    occupants p = [ w | w <- worn, rwaPoint w == Just p ]
    firstBlocked = listToMaybe . mapMaybe (rlvDetachBlockedBy rootOf rs worn)

-- | Why a wearable may not be put on (@adding@ True) or taken off (False);
-- Nothing = it may. A layer lock only reaches the same kind (body part or
-- clothing) when the exact type is not known.
{-# INLINE rlvOutfitBlockedBy #-}
rlvOutfitBlockedBy :: [RLVRestriction] -> Bool -> RLVLayer -> Maybe Text
rlvOutfitBlockedBy rs adding layer =
  case find (T.null . rrOption) mine of
    Just r -> Just (shown r)
    Nothing -> fmap shown (find hits mine)
  where
    cmd  = if adding then "addoutfit" else "remoutfit"
    mine = [ r | r <- rs, rrCommand r == cmd ]
    hits r = case (rlvOutfitLayerByName (rrOption r), layer) of
      (Just t, RLVLayerType ty)        -> t == ty
      (Just t, RLVLayerUnknown isBody) -> (t <= 3) == isBody
      (Nothing, _)                     -> False

-- | RLV B2: the wearable layer an inventory item's flags name. Low byte = the
-- wearable type (asset 13 = a body part, 0-3; anything else = clothing, 4-16).
-- A value outside the item's kind is not trusted: unknown, the B1 path.
{-# INLINE rlvItemLayer #-}
rlvItemLayer :: Int -> Int -> RLVLayer
rlvItemLayer assetType flags
  | assetType == 13 = if t <= 3 then RLVLayerType t else RLVLayerUnknown True
  | otherwise       = if t >= 4 && t <= 16 then RLVLayerType t else RLVLayerUnknown False
  where t = flags .&. 0xFF

-- | RLV B2: the attach point an object item's flags name (low byte, the 0x80
-- add bit cleared); Nothing for 0 (none recorded: the B1 conservative path).
{-# INLINE rlvItemPoint #-}
rlvItemPoint :: Int -> Maybe Int
rlvItemPoint flags = let p = flags .&. 0x7F in if p == 0 then Nothing else Just p

-- | RLV B2: the point byte a checked wear sends. 0 = the sim attaches from its
-- own record (our flags can be stale, so ordinary wears never override it).
-- Only while an attachment lock is live AND the target is known does the
-- checked point itself go out, so the point checked is the point used (Envy
-- 12-04; any attachment lock, since a replace at a stale point could knock a
-- locked attachment off the sim's real point).
{-# INLINE rlvSendPoint #-}
rlvSendPoint :: [RLVRestriction] -> Maybe Int -> Int
rlvSendPoint rs target = case target of
  Just p | any (\r -> rrCommand r `elem` ["detach", "addattach", "remattach"]) rs -> p
  _ -> 0

-- | RLV B2: the @getoutfit reply. @opt@ = "" (one digit per layer, the spec's
-- viewer-2 order of 16) or a part name (one digit); @worn@ = the wearable
-- types worn now. Nothing = the option names no layer (no reply is sent).
{-# INLINE rlvGetOutfitReply #-}
rlvGetOutfitReply :: Text -> [Int] -> Maybe Text
rlvGetOutfitReply opt worn
  | T.null (T.strip opt) = Just (T.pack [ digit t | (_, t) <- rlvOutfitLayers ])
  | otherwise            = fmap (T.singleton . digit) (rlvOutfitLayerByName opt)
  where digit t = if t `elem` worn then '1' else '0'

-- | RLV B2: why a forced sit is discarded; Nothing = it may go. Spec: @sit=n
-- prevents sitting "including with @sit:<UUID>=force"; the force "does not
-- work if the user is prevented from sit-tping and further than 1.5 meters
-- away, or when prevented from unsitting". @rs@ = the live restrictions;
-- @dist@ = metres to the seat (Nothing = not known, which under @sittp
-- discards too). The @sittp limit is 1.5 m, or the smallest custom distance.
{-# INLINE rlvForceSitBlockedBy #-}
rlvForceSitBlockedBy :: [RLVRestriction] -> Maybe Double -> Maybe Text
rlvForceSitBlockedBy rs dist
  | Just r <- find ((== "sit") . rrCommand) rs   = Just ("reason=sit=n " <> shown r)
  | Just r <- find ((== "unsit") . rrCommand) rs = Just ("reason=unsit=n " <> shown r)
  | (r : _) <- tps = case dist of
      Nothing -> Just ("reason=sittp-unknown seat distance not known (or seated); " <> shown r)
      Just d | d > limit -> Just ("reason=sittp-distance seat " <> T.pack (show d) <> " m away, limit "
                                  <> T.pack (show limit) <> " m; " <> shown r)
      _ -> Nothing
  | otherwise = Nothing
  where
    tps = [ r | r <- rs, rrCommand r == "sittp" ]
    limit = minimum (map lim tps)
    lim r = case reads (T.unpack (T.strip (rrOption r))) :: [(Double, String)] of
      [(v, "")] | v > 0, not (isNaN v || isInfinite v) -> v
      _ -> 1.5

-- | RLV B2 @sittp: a child prim's region position, from its root's position,
-- the root's rotation quaternion (x, y, z, w) and the child's root-relative
-- offset (v' = v + w t + q x t, t = 2 q x v).
{-# INLINE rlvChildWorldPos #-}
rlvChildWorldPos :: (Float, Float, Float) -> (Float, Float, Float, Float) -> (Float, Float, Float)
                 -> (Float, Float, Float)
rlvChildWorldPos (px, py, pz) (qx, qy, qz, qw) (vx, vy, vz) =
  let tx = 2 * (qy * vz - qz * vy)
      ty = 2 * (qz * vx - qx * vz)
      tz = 2 * (qx * vy - qy * vx)
  in ( px + vx + qw * tx + (qy * tz - qz * ty)
     , py + vy + qw * ty + (qz * tx - qx * tz)
     , pz + vz + qw * tz + (qx * ty - qy * tx) )

-- ------------------------------------------------------------------
-- The gate (IO)
-- ------------------------------------------------------------------

-- | Who asked: the user (refusal shown to them) or an RLV force (discarded
-- silently, per the spec; still logged).
data RLVOrigin = RLVUser | RLVForced deriving (Show, Eq)

-- | What the lock checks read from the running viewer. Installed by OpenGirl
-- into InventoryState once the RLV state and the scene exist; Nothing before
-- (no restriction can exist then: early RLV lines are queued, RLVEarly).
data RLVGate = RLVGate
  { rgState    :: !RLVStateData
  , rgWorn     :: !(IO [RLVWornAtt])           -- ^ the user's attachments now (scene + bridge)
  , rgItemRoot :: !(Text -> IO (Maybe Text))   -- ^ item id -> worn object root (the bridge)
  , rgRootOf   :: !(Text -> IO (Maybe Text))   -- ^ any prim UUID -> its attachment root
  , rgNotice   :: !(Text -> IO ())             -- ^ show a refusal to the user
  }

-- | One consistent snapshot for a check: the live lock restrictions, the worn
-- attachments, and source -> root for every own-lock source.
data RLVLockView = RLVLockView
  { rlvRestr  :: ![RLVRestriction]
  , rlvWorn   :: ![RLVWornAtt]
  , rlvRootOf :: !(Text -> Text)
  }

-- | Nothing when RLV is off or no lock restriction is live (the fast path:
-- the scene is not read).
{-# INLINE rlvLockView #-}
rlvLockView :: RLVGate -> IO (Maybe RLVLockView)
rlvLockView g = do
  on <- readIORef (rlvEnabled (rgState g))
  now <- getCurrentTime
  st <- readIORef (rlvRestrictions (rgState g))
  let rs = [ r | r <- rlvLiveRestrictions now st, rrCommand r `elem` rlvLockCommands ]
  if not on || null rs then pure Nothing else do
    worn <- rgWorn g
    let srcs = Set.toList (Set.fromList [ rlvUuidText (rrSourceUUID r)
                                        | r <- rs, rrCommand r == "detach", T.null (rrOption r) ])
    roots <- mapM (\s -> (,) s . fromMaybe s <$> rgRootOf g s) srcs
    let m = Map.fromList roots
    pure (Just (RLVLockView rs worn (\s -> Map.findWithDefault s s m)))

refuse :: RLVGate -> RLVOrigin -> Text -> Text -> IO ()
refuse g origin entry why = do
  putStrLn ("[RLV-LOCK] " ++ T.unpack entry ++ " refused (" ++ show origin ++ "): " ++ T.unpack why)
  hFlush stdout
  case origin of
    RLVUser   -> rgNotice g why
    RLVForced -> pure ()

-- | May this worn item be taken off? @entry@ names the entry point in the log
-- (the B1 entry-point list ids, e.g. "A1"). True = go ahead.
{-# INLINE rlvGateDetach #-}
rlvGateDetach :: Maybe RLVGate -> RLVOrigin -> Text -> Text -> IO Bool
rlvGateDetach Nothing _ _ _ = pure True
rlvGateDetach (Just g) origin entry itemT = do
  mv <- rlvLockView g
  case mv of
    Nothing -> pure True
    Just v -> do
      let item = rlvUuidText itemT
      w <- case find ((== item) . rwaItem) (rlvWorn v) of
        Just w  -> pure w
        Nothing -> do
          mroot <- rgItemRoot g item
          let root = maybe "" rlvUuidText mroot
          pure (fromMaybe (RLVWornAtt item root Nothing)
                          (find (\x -> not (T.null root) && rwaRoot x == root) (rlvWorn v)))
      case rlvDetachBlockedBy (rlvRootOf v) (rlvRestr v) (rlvWorn v) w of
        Nothing  -> pure True
        Just why -> refuse g origin entry ("can't take this off: " <> why) >> pure False

-- | May this object be attached, and how? Nothing = refused; Just True = send
-- in replace mode; Just False = send as ADD. @wantReplace@ = what the caller
-- was going to send.
{-# INLINE rlvGateAttach #-}
rlvGateAttach :: Maybe RLVGate -> RLVOrigin -> Text -> Maybe Int -> Bool -> IO (Maybe Bool)
rlvGateAttach g origin entry target wantReplace =
  fmap fst <$> rlvGateAttachAt g origin entry target wantReplace

-- | RLV B2: 'rlvGateAttach' plus the point byte to send ('rlvSendPoint': 0
-- unless an attachment lock is live and the target is known). Nothing =
-- refused; Just (replace, point).
{-# INLINE rlvGateAttachAt #-}
rlvGateAttachAt :: Maybe RLVGate -> RLVOrigin -> Text -> Maybe Int -> Bool -> IO (Maybe (Bool, Int))
rlvGateAttachAt Nothing _ _ _ wantReplace = pure (Just (wantReplace, 0))
rlvGateAttachAt (Just g) origin entry target wantReplace = do
  mv <- rlvLockView g
  case mv of
    Nothing -> pure (Just (wantReplace, 0))
    Just v -> do
      let pt = rlvSendPoint (rlvRestr v) target
      case rlvAttachVerdict (rlvRootOf v) (rlvRestr v) (rlvWorn v) target wantReplace of
        RLVWearOk -> pure (Just (wantReplace, pt))
        RLVWearAsAdd why -> do
          putStrLn ("[RLV-LOCK] " ++ T.unpack entry ++ " as-add: " ++ T.unpack why)
          hFlush stdout
          pure (Just (False, pt))
        RLVWearRefused why -> refuse g origin entry ("can't wear this: " <> why) >> pure Nothing

-- | May a wearable be put on (@adding@) or taken off? True = go ahead.
{-# INLINE rlvGateOutfit #-}
rlvGateOutfit :: Maybe RLVGate -> RLVOrigin -> Text -> Bool -> RLVLayer -> IO Bool
rlvGateOutfit Nothing _ _ _ _ = pure True
rlvGateOutfit (Just g) origin entry adding layer = do
  mv <- rlvLockView g
  case mv of
    Nothing -> pure True
    Just v -> case rlvOutfitBlockedBy (rlvRestr v) adding layer of
      Nothing  -> pure True
      Just why -> do
        refuse g origin entry ((if adding then "can't wear this: " else "can't take this off: ") <> why)
        pure False

-- | One step of a planned outfit batch (B3, C1-C3, C7), as the lock filter
-- sees it. InventoryHandler.rlvFilterBatch maps the CofWriter plan onto these.
data RLVBatchStep
  = RLVStepAttach                     -- ^ an object link is added (attached with ADD)
  | RLVStepAddClothing                -- ^ a clothing link is added (layer not known)
  | RLVStepAddClothingAs !RLVLayer    -- ^ B2: a clothing link is added, layer from the item flags
  | RLVStepAddBodyPart !RLVLayer      -- ^ a body-part link is added (it replaces its slot)
  | RLVStepDetach !Text               -- ^ an object's link is deleted + it is detached (item id)
  | RLVStepRemoveClothing !RLVLayer   -- ^ a clothing link is deleted
  | RLVStepRemoveBodyPart !RLVLayer   -- ^ a body-part link is deleted (a slot fill)
  | RLVStepGesture                    -- ^ the link of a gesture comes or goes: no lock speaks of gestures
  deriving (Show, Eq)

-- | Which steps of a batch may run: (keep flags for the adds, keep flags for
-- the deletes), each in input order. Body parts move together: if any
-- body-part add is refused, no body-part add or delete runs, so a slot is
-- never emptied.
{-# INLINE rlvGateBatch #-}
rlvGateBatch :: Maybe RLVGate -> Text -> [RLVBatchStep] -> [RLVBatchStep] -> IO ([Bool], [Bool])
rlvGateBatch gate label adds dels = do
  addOk <- mapM step adds
  let bodyRefused = or [ not ok | (RLVStepAddBodyPart _, ok) <- zip adds addOk ]
      isBody s = case s of { RLVStepAddBodyPart _ -> True; RLVStepRemoveBodyPart _ -> True; _ -> False }
  delOk <- mapM (\s -> if bodyRefused && isBody s then pure False else step s) dels
  pure ( [ ok && not (bodyRefused && isBody s) | (s, ok) <- zip adds addOk ], delOk )
  where
    step s = case s of
      RLVStepAttach            -> isJust <$> rlvGateAttach gate RLVUser label Nothing False
      RLVStepAddClothing       -> rlvGateOutfit gate RLVUser label True (RLVLayerUnknown False)
      RLVStepAddClothingAs ly  -> rlvGateOutfit gate RLVUser label True ly
      RLVStepAddBodyPart ly    -> do
        a <- rlvGateOutfit gate RLVUser label True ly
        if a then rlvGateOutfit gate RLVUser label False ly else pure False
      RLVStepGesture           -> pure True
      RLVStepDetach item       -> rlvGateDetach gate RLVUser label item
      RLVStepRemoveClothing ly -> rlvGateOutfit gate RLVUser label False ly
      RLVStepRemoveBodyPart ly -> rlvGateOutfit gate RLVUser label False ly

-- ------------------------------------------------------------------
-- Honest replies
-- ------------------------------------------------------------------

-- | @getattach[:point] reply from the occupied point ids. No option: one digit
-- per spec point (41, index = point id, index 0 always '0'). A point name: its
-- one digit. Nothing = the option names no spec point (no reply is sent).
{-# INLINE rlvGetAttachReply #-}
rlvGetAttachReply :: Text -> [Int] -> Maybe Text
rlvGetAttachReply opt occupied
  | T.null (T.strip opt) =
      Just (T.pack [ if i /= 0 && i `Set.member` occ then '1' else '0'
                   | i <- [0 .. length rlvAttachPointNames - 1] ])
  | otherwise = fmap (\p -> if p `Set.member` occ then "1" else "0") (rlvAttachPointByName opt)
  where occ = Set.fromList occupied
