{-# LANGUAGE NamedFieldPuns #-}

-- | Pure inventory identity, link projection, and canonical worn-state model.
-- Raw 'InvEntry' records remain untouched; every display/action decision is a
-- projection over those records.
--
-- Frame-path classification: FREE. Every function in this module consumes
-- immutable values and returns immutable values; it owns no thunk-forcing lane,
-- renderer resource, engine submission, or ordering chain.
module Viewer.InventoryModel
  ( InvEntry(..)
  , InventoryIndex(..)   -- [INV46] fields: Viewer.InventoryDerived updates the index per changed id
  , buildInventoryIndex
  , lookupInventoryItem
  , InventoryActionTarget(..)
  , InventoryActionFrame(..)   -- [INV46] fields: Viewer.InventoryDerived keeps the table per changed target
  , InventoryActionRegistrationError(..)
  , emptyInventoryActionFrame
  , registerInventoryActionAt
  , buildInventoryActionFrame
  , lookupInventoryAction
  , inventoryActionId
  , inventoryActionFrameSize
  , LinkProjection(..)
  , ProjectedInventoryRow(..)
  , ProjectedSemantics(..)
  , projectInventoryEntry
  , ItemPlayAction(..)
  , itemPlayAction
  , sendableAssetId
  , ItemGive(..)
  , itemGive
  , GivePending(..)
  , givePick
  , giveName
  , giveQuestion
  , WornKind(..)
  , WornStatus(..)
  , WornItemState(..)
  , WornState
  , emptyWornState
  , wornStateNull
  , wornStateSize
  , wornStateBaseIds
  , wornStateEntries
  , markWornPending
  , removeWornEntry
  , reconcileCofSnapshot
  , wornSourceLinks
  , inventoryEntryWorn
  , inventoryIdWorn
  , WornRowResolution(..)
  , WornRow(..)
  , projectWornRows
  , findMyOutfitsFolder
  , ReceivedView(..)
  , receivedView
  , receivedMaxRows
  , receivedMaxDays
  , receivedLastOwnerLabel
  , invItemEntry
  , skeletonFolderIds
  , fullLoadTargets
  ) where

import Data.Bits ((.&.))
import Data.Char (toLower)
import Data.List (sortBy)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, fromMaybe)
import Data.Ord (comparing)
import qualified Data.Set as Set
import Data.Word (Word32)

import LLCommon.UUID (LLUUID, uuidFromString, uuidToString, isNull, nullUUID)
import qualified Viewer.GUI.WidgetIds as W
import qualified Viewer.Inventory as Inv

-- | An entry in the raw inventory list (either folder or item).
--
-- Item links are records in their own right: for asset type 24, 'ieItemId' is
-- the link-record UUID and 'ieAssetId' is the target item UUID. Folder links
-- use asset type 25 and the same record/target identity split.
data InvEntry = InvEntryFolder
  { ieName     :: !String
  , ieFolderId :: !String
  , ieType     :: !Int
  }
  | InvEntryItem
  { ieName      :: !String
  , ieItemId    :: !String
  , ieAssetType :: !Int
  , ieInvType   :: !Int
  , ieAssetId   :: !String
  , ieDesc      :: !String
  , ieCreatorId :: !String
  , iePermOwner :: !Word32
  , iePermNext  :: !Word32
  , ieCreatedAt :: !Int
  , ieLastOwnerId :: !String  -- ^ permissions.last_owner_id, "" when the server sent none (or the null id)
  , ieFlags     :: !Int       -- ^ the protocol item flags (0 when the source sent none). Low byte: the
                              --   wearable type for asset 5 / 13, the attach point for an object
                              --   (AttachmentRez reads COF items the same way). RLV B2 reads both.
  }
  deriving (Eq, Show)

-- | Locate the "My Outfits" system folder in the current node map. Prefers the
-- declared folder type (48); falls back to the parent of any type-47 outfit
-- folder (never the Trash, which holds deleted outfits: review F4), then to the
-- name, because a folder can arrive with type_default -1. Lives here (pure) so
-- the OFQC selftest links it without the renderer FFI; PanelState re-exports it.
findMyOutfitsFolder :: Map.Map String [InvEntry] -> Maybe String
{-# INLINE findMyOutfitsFolder #-}
findMyOutfitsFolder nodes = listToMaybe $
     [ fid | es <- Map.elems nodes, InvEntryFolder _ fid t <- es, t == 48 ]
  ++ [ parent
     | (parent, es) <- Map.toAscList nodes
     , any (\e -> case e of InvEntryFolder _ _ t -> t == 47; _ -> False) es
     , parent `notElem` trashIds ]
  ++ [ fid | es <- Map.elems nodes, InvEntryFolder nm fid _ <- es
           , map toLower nm == "my outfits" ]
  where trashIds = [ fid | es <- Map.elems nodes, InvEntryFolder _ fid 14 <- es ]

-- | Exact indexes over the current raw record snapshot. Duplicate raw UUIDs
-- retain the first record in deterministic folder/map order; the action-frame
-- builder separately reports duplicate registration attempts.
data InventoryIndex = InventoryIndex
  { iiItems   :: !(Map.Map String InvEntry)
  , iiFolders :: !(Map.Map String InvEntry)
  }
  deriving (Eq, Show)

{-# INLINE buildInventoryIndex #-}
buildInventoryIndex :: Map.Map String [InvEntry] -> InventoryIndex
buildInventoryIndex nodes =
  InventoryIndex
    { iiItems = Map.fromListWith keepFirst
        [ (ieItemId entry, entry)
        | entries <- Map.elems nodes
        , entry@InvEntryItem{} <- entries
        ]
    , iiFolders = Map.fromListWith keepFirst
        [ (ieFolderId entry, entry)
        | entries <- Map.elems nodes
        , entry@InvEntryFolder{} <- entries
        ]
    }
  where
    -- Map.fromListWith supplies the later value first. Keep the earlier value.
    keepFirst _later earlier = earlier

{-# INLINE lookupInventoryItem #-}
lookupInventoryItem :: InventoryIndex -> String -> Maybe InvEntry
lookupInventoryItem InventoryIndex{iiItems} itemId = Map.lookup itemId iiItems

-- Exact per-frame UI action identity ----------------------------------------

data InventoryActionTarget
  = InventoryItemAction !String
  | InventoryFolderAction !String
  deriving (Eq, Ord, Show)

data InventoryActionFrame = InventoryActionFrame
  { iaById     :: !(Map.Map Word32 InventoryActionTarget)
  , iaByTarget :: !(Map.Map InventoryActionTarget Word32)
  }
  deriving (Eq, Show)

data InventoryActionRegistrationError
  = DuplicateInventoryActionId
      { iarId       :: !Word32
      , iarExisting :: !InventoryActionTarget
      , iarRejected :: !InventoryActionTarget
      }
  | DuplicateInventoryActionTarget
      { iarTarget     :: !InventoryActionTarget
      , iarExistingId :: !Word32
      , iarRejectedId :: !Word32
      }
  | InventoryActionBandExhausted !InventoryActionTarget
  deriving (Eq, Show)

{-# INLINE emptyInventoryActionFrame #-}
emptyInventoryActionFrame :: InventoryActionFrame
emptyInventoryActionFrame = InventoryActionFrame Map.empty Map.empty

-- | Register one exact mapping. Both directions are checked, so a conflicting
-- ID or a second ID for one UUID is rejected rather than silently replacing the
-- first action.
{-# INLINE registerInventoryActionAt #-}
registerInventoryActionAt
  :: Word32
  -> InventoryActionTarget
  -> InventoryActionFrame
  -> Either InventoryActionRegistrationError InventoryActionFrame
registerInventoryActionAt actionId target frame@InventoryActionFrame{iaById, iaByTarget} =
  case Map.lookup actionId iaById of
    Just existing -> Left (DuplicateInventoryActionId actionId existing target)
    Nothing -> case Map.lookup target iaByTarget of
      Just existingId -> Left (DuplicateInventoryActionTarget target existingId actionId)
      Nothing -> Right frame
        { iaById = Map.insert actionId target iaById
        , iaByTarget = Map.insert target actionId iaByTarget
        }

-- | Build an injective action table for one rendered inventory command frame.
-- IDs are sequential inside two disjoint high bands; UUID hashes are not used.
-- Duplicate raw registrations and capacity failures are returned to the caller
-- for logging, while the first exact registration remains active.
{-# INLINE buildInventoryActionFrame #-}
buildInventoryActionFrame
  :: [InvEntry]
  -> (InventoryActionFrame, [InventoryActionRegistrationError])
buildInventoryActionFrame entries =
  let (afterItems, itemErrors) = registerBand
        (fromIntegral W.invItemBase)
        (fromIntegral W.invItemSpan)
        [ InventoryItemAction iid
        | InvEntryItem{ieItemId = iid} <- entries
        ]
        emptyInventoryActionFrame
      (afterFolders, folderErrors) = registerBand
        (fromIntegral W.invFolderBase)
        (fromIntegral W.invFolderSpan)
        [ InventoryFolderAction fid
        | InvEntryFolder{ieFolderId = fid} <- entries
        ]
        afterItems
  in (afterFolders, itemErrors ++ folderErrors)
  where
    registerBand
      :: Word32
      -> Word32
      -> [InventoryActionTarget]
      -> InventoryActionFrame
      -> (InventoryActionFrame, [InventoryActionRegistrationError])
    registerBand base spanSize targets initial =
      let step (frame, errors, offset) target
            | offset >= spanSize =
                (frame, InventoryActionBandExhausted target : errors, offset)
            | otherwise =
                let candidate = base + offset
                in case registerInventoryActionAt candidate target frame of
                     Right frame' -> (frame', errors, offset + 1)
                     Left err@(DuplicateInventoryActionTarget{}) ->
                       -- Rejected duplicate consumes no slot; the next distinct
                       -- UUID can safely use the same still-free candidate.
                       (frame, err : errors, offset)
                     Left err -> (frame, err : errors, offset + 1)
          (result, reversedErrors, _) = foldl' step (initial, [], 0) targets
      in (result, reverse reversedErrors)

{-# INLINE lookupInventoryAction #-}
lookupInventoryAction :: InventoryActionFrame -> Word32 -> Maybe InventoryActionTarget
lookupInventoryAction InventoryActionFrame{iaById} actionId = Map.lookup actionId iaById

{-# INLINE inventoryActionId #-}
inventoryActionId :: InventoryActionFrame -> InventoryActionTarget -> Maybe Word32
inventoryActionId InventoryActionFrame{iaByTarget} target = Map.lookup target iaByTarget

{-# INLINE inventoryActionFrameSize #-}
inventoryActionFrameSize :: InventoryActionFrame -> Int
inventoryActionFrameSize InventoryActionFrame{iaById} = Map.size iaById

-- Raw-record -> ordinary-view projection -----------------------------------

data LinkProjection
  = NotInventoryLink
  | ResolvedItemLink !String !String
  | ResolvedFolderLink !String !String
  | BrokenItemLink !String !String
  | BrokenFolderLink !String !String
  deriving (Eq, Show)

data ProjectedSemantics
  = ProjectedItemSemantics !Int !Int
  | ProjectedFolderSemantics !Int
  | ProjectedBrokenLinkSemantics
  deriving (Eq, Show)

data ProjectedInventoryRow = ProjectedInventoryRow
  { pirRecordId  :: !String
  , pirBaseId    :: !String
  , pirName      :: !String
  , pirSemantics :: !ProjectedSemantics
  , pirLink      :: !LinkProjection
  }
  deriving (Eq, Show)

{-# INLINE projectInventoryEntry #-}
projectInventoryEntry :: InventoryIndex -> InvEntry -> ProjectedInventoryRow
projectInventoryEntry _ entry@InvEntryFolder{} =
  ProjectedInventoryRow
    { pirRecordId = ieFolderId entry
    , pirBaseId = ieFolderId entry
    , pirName = ieName entry
    , pirSemantics = ProjectedFolderSemantics (ieType entry)
    , pirLink = NotInventoryLink
    }
projectInventoryEntry index@InventoryIndex{iiFolders} entry@InvEntryItem{}
  | ieAssetType entry == 24 =
      case lookupInventoryItem index (ieAssetId entry) of
        Just target@InvEntryItem{} -> ProjectedInventoryRow
          { pirRecordId = ieItemId entry
          , pirBaseId = ieItemId target
          -- A link displays as the linked item's own name; the "->" marker lives
          -- in the row icon (projectedInventoryIcon), so outfit contents read as
          -- the wearables they are instead of "X [link]" for every single row.
          , pirName = ieName target
          , pirSemantics = ProjectedItemSemantics
              (ieAssetType target) (ieInvType target)
          , pirLink = ResolvedItemLink (ieItemId entry) (ieItemId target)
          }
        _ -> brokenItemProjection entry
  | ieAssetType entry == 25 =
      case Map.lookup (ieAssetId entry) iiFolders of
        Just target@InvEntryFolder{} -> ProjectedInventoryRow
          { pirRecordId = ieItemId entry
          , pirBaseId = ieFolderId target
          , pirName = ieName target
          , pirSemantics = ProjectedFolderSemantics (ieType target)
          , pirLink = ResolvedFolderLink (ieItemId entry) (ieFolderId target)
          }
        _ -> ProjectedInventoryRow
          { pirRecordId = ieItemId entry
          , pirBaseId = nonEmptyOr (ieItemId entry) (ieAssetId entry)
          , pirName = ieName entry
          , pirSemantics = ProjectedBrokenLinkSemantics
          , pirLink = BrokenFolderLink (ieItemId entry) (ieAssetId entry)
          }
  | otherwise = ProjectedInventoryRow
      { pirRecordId = ieItemId entry
      , pirBaseId = ieItemId entry
      , pirName = ieName entry
      , pirSemantics = ProjectedItemSemantics
          (ieAssetType entry) (ieInvType entry)
      , pirLink = NotInventoryLink
      }
  where
    brokenItemProjection link = ProjectedInventoryRow
      { pirRecordId = ieItemId link
      , pirBaseId = nonEmptyOr (ieItemId link) (ieAssetId link)
      -- A link record carries the target's name, so it is still the right label
      -- even when the target record is not in the snapshot yet. The icon marks it.
      , pirName = ieName link
      , pirSemantics = ProjectedBrokenLinkSemantics
      , pirLink = BrokenItemLink (ieItemId link) (ieAssetId link)
      }
    nonEmptyOr fallback value = if null value then fallback else value

-- | What the item menu's 13013 button does (lane-OUTFIT A1), with the target's
-- ASSET id. Decided on the RESOLVED asset type (a link counts as its target),
-- never on the wire inventory type. A broken link, a gesture (no gesture player
-- yet) and every other type have no such button.
data ItemPlayAction
  = PlayTeleport !String   -- ^ landmark (3)
  | PlayAnimation !String  -- ^ animation (20)
  | PlaySound !String      -- ^ sound (1)
  deriving (Eq, Show)

{-# INLINE itemPlayAction #-}
itemPlayAction :: InventoryIndex -> InvEntry -> Maybe ItemPlayAction
itemPlayAction index entry@InvEntryItem{} =
  case target of
    Just t@InvEntryItem{} -> case ieAssetType t of
      3  -> Just (PlayTeleport (ieAssetId t))
      20 -> Just (PlayAnimation (ieAssetId t))
      1  -> Just (PlaySound (ieAssetId t))
      _  -> Nothing
    _ -> Nothing
  where
    target
      | ieAssetType entry == 24 = lookupInventoryItem index (ieAssetId entry)
      | otherwise = Just entry
itemPlayAction _ _ = Nothing

-- | The id an 'ItemPlayAction' may send: a parsable, non-null UUID only. A null
-- LandmarkID in TeleportLandmarkRequest means "go home", so it is never sent.
{-# INLINE sendableAssetId #-}
sendableAssetId :: String -> Maybe LLUUID
sendableAssetId s = case uuidFromString s of
  Just u | not (isNull u) -> Just u
  _ -> Nothing

-- Give -------------------------------------------------------------------------

-- | What "Give..." may do with a row (INV-4). A link counts as its TARGET, as in 'itemPlayAction': the
-- offer used to carry the link's own id and type 24, which is no item the other person can use.
data ItemGive
  = GiveAsk !InvEntry !Bool  -- ^ the item to offer, never a link; True = no copy, so it leaves the giver
  | GiveRefuse !String       -- ^ why it can't be given, in the user's words
  | GiveUnread !InvEntry     -- ^ its permissions have not been read yet, so there is no answer yet
  deriving (Eq, Show)

-- | The two owner-permission bits a gift turns on, and the reason a folder is refused.
giveTransferBit, giveCopyBit :: Word32
giveTransferBit = 0x00002000
giveCopyBit     = 0x00008000

giveNoFolders :: String
giveNoFolders = "whole folders can't be given from OpenGirl yet; give the items one by one"

{-# INLINE itemGive #-}
itemGive :: InventoryIndex -> WornState -> InvEntry -> ItemGive
itemGive _ _ InvEntryFolder{} = GiveRefuse giveNoFolders
itemGive index worn entry@InvEntryItem{}
  | ieAssetType entry == 25 = GiveRefuse giveNoFolders
  | ieAssetType entry == 24 = case lookupInventoryItem index (ieAssetId entry) of
      Just target@InvEntryItem{} | ieAssetType target /= 24, ieAssetType target /= 25 -> decide target
      _ -> GiveRefuse "it's a link, and the item it points to isn't in your inventory"
  | otherwise = decide entry
  where
    decide t
      -- An owner always has some permission: 0 = the row came without them (UpdateCreateInventoryItem).
      | mask == 0 = GiveUnread t
      | mask .&. giveTransferBit == 0 = GiveRefuse "its permissions don't let you pass it on (no transfer)"
      | noCopy && inventoryIdWorn index worn (ieItemId t) =
          GiveRefuse "it's the only one you have and you're wearing it; take it off first"
      | otherwise = GiveAsk t noCopy
      where
        mask = iePermOwner t
        noCopy = mask .&. giveCopyBit == 0

-- | The open "Give To..." window. The people are fixed by ID when it opens: a row is a place in
-- 'gpPeople', never in the radar list, which the network thread rewrites while the window is up (A6: an
-- arrival between the drawing and the click sent the item to the neighbour).
-- PIN class: PIN_RENDER (the inventory handler writes it, the panel reads it, both on hs-render).
data GivePending = GivePending
  { gpItem   :: !InvEntry                  -- ^ the item itself, never a link
  , gpNoCopy :: !Bool                      -- ^ True = the only one the giver has
  , gpPeople :: ![(String, String)]        -- ^ (agent id, name) of the people near us as the window opened
  , gpChosen :: !(Maybe (String, String))  -- ^ whom the question on screen names; Nothing = nobody picked yet
  }
  deriving (Eq, Show)

-- | A click on a row of the window picks a person. It sends nothing: the question comes first.
{-# INLINE givePick #-}
givePick :: Int -> GivePending -> GivePending
givePick row gp = case drop row (gpPeople gp) of
  (who : _) | row >= 0 -> gp { gpChosen = Just who }
  _ -> gp

-- | The person's name, by id: the name cache first (a name can arrive after the window opened), else
-- the one the list had. Nothing while all we have is the id: nobody is given anything unnamed.
{-# INLINE giveName #-}
giveName :: Map.Map String String -> (String, String) -> Maybe String
giveName names (personId, listed) =
  listToMaybe (filter isName (maybe id (:) (Map.lookup personId names) [listed]))
  where
    isName n = not (null n) && n /= "(unknown)" && maybe True (const False) (uuidFromString n)

-- | The question every Give asks once before it sends: the item, the person, and what a no-copy gift costs.
{-# INLINE giveQuestion #-}
giveQuestion :: String -> String -> Bool -> [String]
giveQuestion itemName person noCopy =
  ("Give " ++ itemName ++ " to " ++ person ++ "?")
  : [ "You have only this one. It will leave your inventory." | noCopy ]

-- Canonical worn state ------------------------------------------------------

data WornKind
  = WornObject
  | WornClothing
  | WornBodyPart
  | WornWearable
  | WornUnsupported !Int !Int
  deriving (Eq, Ord, Show)

data WornStatus = WornPending | WornConfirmed
  deriving (Eq, Ord, Show)

data WornItemState = WornItemState
  { wisBaseItemId :: !String
  , wisSourceLinks :: !(Set.Set String)
  , wisKind :: !WornKind
  , wisStatus :: !WornStatus
  }
  deriving (Eq, Show)

newtype WornState = WornState (Map.Map String WornItemState)
  deriving (Eq, Show)

{-# INLINE emptyWornState #-}
emptyWornState :: WornState
emptyWornState = WornState Map.empty

{-# INLINE wornStateNull #-}
wornStateNull :: WornState -> Bool
wornStateNull (WornState entries) = Map.null entries

{-# INLINE wornStateSize #-}
wornStateSize :: WornState -> Int
wornStateSize (WornState entries) = Map.size entries

{-# INLINE wornStateBaseIds #-}
wornStateBaseIds :: WornState -> Set.Set String
wornStateBaseIds (WornState entries) = Map.keysSet entries

{-# INLINE wornStateEntries #-}
wornStateEntries :: WornState -> [WornItemState]
wornStateEntries (WornState entries) = Map.elems entries

entryWornKind :: InventoryIndex -> InvEntry -> WornKind
entryWornKind index entry@InvEntryItem{}
  | ieAssetType entry == 24 =
      case lookupInventoryItem index (ieAssetId entry) of
        Just target -> directKind target
        Nothing -> invKind (ieInvType entry) (ieAssetType entry)
  | otherwise = directKind entry
  where
    directKind item = invKind (ieInvType item) (ieAssetType item)
entryWornKind _ _ = WornUnsupported (-1) (-1)

invKind :: Int -> Int -> WornKind
invKind invType assetType
  | invType == 6 = WornObject
  | assetType == 13 || invType == 13 = WornBodyPart
  | assetType == 5 || invType == 5 = WornClothing
  | invType == 18 = WornWearable
  | otherwise = WornUnsupported invType assetType

canonicalItemId :: InvEntry -> String
canonicalItemId entry@InvEntryItem{}
  | ieAssetType entry == 24 && not (null (ieAssetId entry)) = ieAssetId entry
  | otherwise = ieItemId entry
canonicalItemId entry = ieFolderId entry

preferKind :: WornKind -> WornKind -> WornKind
preferKind old new = case (old, new) of
  (WornUnsupported _ _, _) -> new
  (_, WornUnsupported _ _) -> old
  _ -> new

insertWorn :: WornItemState -> Map.Map String WornItemState -> Map.Map String WornItemState
insertWorn incoming = Map.insertWith combine (wisBaseItemId incoming) incoming
  where
    combine new old = WornItemState
      { wisBaseItemId = wisBaseItemId old
      , wisSourceLinks = Set.union (wisSourceLinks old) (wisSourceLinks new)
      , wisKind = preferKind (wisKind old) (wisKind new)
      , wisStatus = max (wisStatus old) (wisStatus new)
      }

-- | Add one local pending observation. It is keyed only by the canonical base
-- item. A clicked link is deliberately not promoted to a source COF link; only
-- an authoritative COF snapshot may populate 'wisSourceLinks'.
{-# INLINE markWornPending #-}
markWornPending :: InventoryIndex -> InvEntry -> WornState -> WornState
markWornPending index entry (WornState current) =
  let baseId = canonicalItemId entry
      incoming = WornItemState
        { wisBaseItemId = baseId
        , wisSourceLinks = Set.empty
        , wisKind = entryWornKind index entry
        , wisStatus = WornPending
        }
  in WornState (insertWorn incoming current)

-- | Remove whichever canonical base the supplied row or source-link UUID
-- identifies. This never deletes a raw inventory record.
{-# INLINE removeWornEntry #-}
removeWornEntry :: InventoryIndex -> String -> WornState -> WornState
removeWornEntry index suppliedId (WornState current) =
  case lookupInventoryItem index suppliedId of
    Just entry -> WornState (Map.delete (canonicalItemId entry) current)
    Nothing -> case [ wisBaseItemId worn
                    | worn <- Map.elems current
                    , Set.member suppliedId (wisSourceLinks worn)
                    ] of
      (baseId:_) -> WornState (Map.delete baseId current)
      [] -> WornState (Map.delete suppliedId current)

-- | Apply a complete Current Outfit Folder snapshot. The result is built from
-- an empty map and therefore replaces/reconciles old state instead of appending
-- stale identifiers forever. Link and direct rows for one target coalesce.
{-# INLINE reconcileCofSnapshot #-}
reconcileCofSnapshot :: InventoryIndex -> [InvEntry] -> WornState
reconcileCofSnapshot index entries = WornState $ foldl' add Map.empty entries
  where
    add current entry@InvEntryItem{}
      | isWornKind kind = insertWorn incoming current
      | otherwise = current
      where
        kind = entryWornKind index entry
        baseId = canonicalItemId entry
        sources = if ieAssetType entry == 24
                    then Set.singleton (ieItemId entry)
                    else Set.empty
        incoming = WornItemState
          { wisBaseItemId = baseId
          , wisSourceLinks = sources
          , wisKind = kind
          , wisStatus = WornConfirmed
          }
    add current _ = current

    isWornKind WornObject = True
    isWornKind WornClothing = True
    isWornKind WornBodyPart = True
    isWornKind WornWearable = True
    isWornKind (WornUnsupported _ _) = False

{-# INLINE wornSourceLinks #-}
wornSourceLinks :: WornState -> String -> Set.Set String
wornSourceLinks (WornState entries) baseId =
  maybe Set.empty wisSourceLinks (Map.lookup baseId entries)

{-# INLINE inventoryEntryWorn #-}
inventoryEntryWorn :: InventoryIndex -> WornState -> InvEntry -> Bool
inventoryEntryWorn _ _ InvEntryFolder{} = False
inventoryEntryWorn _ (WornState entries) entry =
  Map.member (canonicalItemId entry) entries

{-# INLINE inventoryIdWorn #-}
inventoryIdWorn :: InventoryIndex -> WornState -> String -> Bool
inventoryIdWorn index state suppliedId =
  case lookupInventoryItem index suppliedId of
    Just entry -> inventoryEntryWorn index state entry
    Nothing -> Set.member suppliedId (wornStateBaseIds state)
            || any (Set.member suppliedId . wisSourceLinks) (wornStateEntries state)

-- Canonical Worn-view projection -------------------------------------------

data WornRowResolution
  = WornTargetResolved
  | WornBrokenSourceLink !String
  | WornMissingBaseRecord
  deriving (Eq, Show)

data WornRow = WornRow
  { wrBaseItemId :: !String
  , wrPreferredRecordId :: !String
  , wrName :: !String
  , wrKind :: !WornKind
  , wrStatus :: !WornStatus
  , wrSourceLinks :: !(Set.Set String)
  , wrResolution :: !WornRowResolution
  }
  deriving (Eq, Show)

{-# INLINE projectWornRows #-}
projectWornRows :: InventoryIndex -> WornState -> [WornRow]
projectWornRows index state =
  sortBy (comparing (\row -> (wrName row, wrBaseItemId row)))
    [ projectOne worn
    | worn <- wornStateEntries state
    , renderableKind (wisKind worn)
    ]
  where
    projectOne worn =
      case lookupInventoryItem index (wisBaseItemId worn) of
        Just target -> WornRow
          { wrBaseItemId = wisBaseItemId worn
          , wrPreferredRecordId = preferredRecord worn
          , wrName = ieName target
          , wrKind = entryWornKind index target
          , wrStatus = wisStatus worn
          , wrSourceLinks = wisSourceLinks worn
          , wrResolution = WornTargetResolved
          }
        Nothing -> case firstSourceRecord worn of
          Just source -> WornRow
            { wrBaseItemId = wisBaseItemId worn
            , wrPreferredRecordId = ieItemId source
            , wrName = ieName source ++ " [broken link]"
            , wrKind = wisKind worn
            , wrStatus = wisStatus worn
            , wrSourceLinks = wisSourceLinks worn
            , wrResolution = WornBrokenSourceLink (ieItemId source)
            }
          Nothing -> WornRow
            { wrBaseItemId = wisBaseItemId worn
            , wrPreferredRecordId = wisBaseItemId worn
            , wrName = take 8 (wisBaseItemId worn) ++ " [missing worn item]"
            , wrKind = wisKind worn
            , wrStatus = wisStatus worn
            , wrSourceLinks = wisSourceLinks worn
            , wrResolution = WornMissingBaseRecord
            }

    preferredRecord worn =
      maybe (wisBaseItemId worn) id (Set.lookupMin (wisSourceLinks worn))

    firstSourceRecord worn = listToMaybe
      [ source
      | sourceId <- Set.toAscList (wisSourceLinks worn)
      , Just source <- [lookupInventoryItem index sourceId]
      ]

    renderableKind WornObject = True
    renderableKind WornClothing = True
    renderableKind WornBodyPart = True
    renderableKind WornWearable = True
    renderableKind (WornUnsupported _ _) = False


-- ---------------------------------------------------------------------------
-- Received view (Inventory "Received" tab)
-- ---------------------------------------------------------------------------

-- | Max rows the Received tab draws.
receivedMaxRows :: Int
receivedMaxRows = 300

-- | The Received tab's widest window in days (its cycle is 3 / 14 / 30).
receivedMaxDays :: Int
receivedMaxDays = 30

-- | One fetched item as an inventory row (the fetch merge files these into invNodes). A null last
-- owner becomes "", so no row carries the null id as a name to look up. PIN class: FREE (pure).
{-# INLINE invItemEntry #-}
invItemEntry :: Inv.InventoryItem -> InvEntry
invItemEntry it =
  InvEntryItem (Inv.iiName it) (uuidToString (Inv.iiItemId it)) (Inv.iiType it)
               (Inv.iiInvType it) (uuidToString (Inv.iiAssetId it)) (Inv.iiDesc it)
               (uuidToString (Inv.iiCreatorId it)) (Inv.iiPermOwner it) (Inv.iiPermNext it)
               (Inv.iiCreatedAt it)
               (if isNull (Inv.iiLastOwnerId it) then "" else uuidToString (Inv.iiLastOwnerId it))
               (Inv.iiFlags it)

-- | A Received row's last-owner note: "last owner: <name>", or the bare id until the name reply
-- lands. None when the server named no last owner, or when it is us (our own items, taken back).
-- A creator who handed the item over directly is a real last owner, so creator == last owner shows.
-- Never the word "from": only this session's IM offer may say that (Panels, Received rows), and a
-- bought item's last owner may be the merchant. PIN class: FREE (pure).
{-# INLINE receivedLastOwnerLabel #-}
receivedLastOwnerLabel :: String -> (String -> Maybe String) -> InvEntry -> Maybe String
receivedLastOwnerLabel ourAgent resolve e = case e of
  InvEntryItem{ieLastOwnerId = lo}
    | null lo || lo == "00000000-0000-0000-0000-000000000000" || lo == ourAgent -> Nothing
    | otherwise -> Just ("last owner: " ++ fromMaybe lo (resolve lo))
  _ -> Nothing

-- | What the Received tab shows. PIN class: FREE (pure).
data ReceivedView = ReceivedView
  { rvRows      :: [(InvEntry, String)]  -- ^ (item, breadcrumb "Folder / Sub"), newest first, capped
  , rvTotal     :: !Int                  -- ^ rows in the window before the cap
  , rvNoDate    :: !Int                  -- ^ items with created_at <= 0 (excluded, counted so none vanish silently)
  , rvHiddenMine :: !Int                 -- ^ items hidden because we created them
  , rvUnfetched :: !Int                  -- ^ folders under the inventory root never read this session, or being read now (list may be incomplete)
  }

-- | Items created within @days@ of @now@ (epoch s) under the inventory root, newest first.
-- Walks from @rootKey@ only (visited-set guarded, invNodes is a graph), so the Library is
-- excluded by construction. Items whose creator is @ourAgent@ are hidden unless @includeMine@;
-- an item with no creator on record is kept. Trash is walked like any folder (breadcrumb shows it).
-- @everRead@ = folders whose contents were merged at least once this session (invEverRead; Refresh
-- never empties it); @loading@ = folders with a read in flight (invLoading). A reachable folder counts
-- as unfetched when it was never read or is being read now. NOT "has no bucket in @nodes@": the login
-- skeleton keys buckets by parent, so a folder with subfolders has a bucket before any read. NOT
-- invFetched either: Refresh empties that set and re-reads only the open folders, which left the
-- "still loading" count stuck above 0 for the rest of the session.
receivedView :: String -> String -> Int -> Int -> Bool -> Set.Set String -> Set.Set String
             -> Map.Map String [InvEntry] -> ReceivedView
receivedView rootKey ourAgent now days includeMine everRead loading nodes =
  ReceivedView
    { rvRows = take receivedMaxRows sorted
    , rvTotal = length sorted
    , rvNoDate = length [ () | (e, _) <- items, ieCreatedAt e <= 0 ]
    , rvHiddenMine = length [ () | (e, _) <- inWindow, mine e ]
    , rvUnfetched = length [ () | f <- folders, Set.notMember f everRead || Set.member f loading ]
    }
  where
    cutoff = now - days * 86400
    (folders, items) = walk (Set.singleton rootKey) [(rootKey, "")] [] []
    walk _ [] fs is = (reverse fs, reverse is)
    walk seen ((fk, crumb) : rest) fs is =
      let kids = Map.findWithDefault [] fk nodes
          subs = [ (fid, extend crumb nm) | InvEntryFolder nm fid _ <- kids, Set.notMember fid seen ]
          seen' = foldr (Set.insert . fst) seen subs
          its = [ (e, crumb) | e@InvEntryItem{} <- kids ]
          fs' = if fk == rootKey then fs else fk : fs
      in walk seen' (subs ++ rest) fs' (reverse its ++ is)
    extend "" nm = nm
    extend c nm = c ++ " / " ++ nm
    inWindow = [ r | r@(e, _) <- items, ieCreatedAt e > 0, ieCreatedAt e >= cutoff ]
    mine e = not (null (ieCreatorId e)) && ieCreatorId e == ourAgent
    sorted = sortBy (comparing (\(e, _) -> (negate (ieCreatedAt e), ieItemId e)))
               [ r | r@(e, _) <- inWindow, includeMine || not (mine e) ]

-- | [INVSEARCH F4] Every real folder id the node map names: its keys plus every child folder
-- id, WITHOUT the null key. The null key is the synthetic root bucket (it holds the inventory
-- and Library roots), not a server folder, so a read of it is a wasted request (hlscout1:
-- the search full-load asked for it once INVPRE had fetched everything else). The INVPRE
-- preload and the search full-load both start from this one set. PIN class: FREE (pure).
{-# INLINE skeletonFolderIds #-}
skeletonFolderIds :: Map.Map String [InvEntry] -> Set.Set String
skeletonFolderIds nodes = Set.delete (uuidToString nullUUID) $ Set.fromList $
  Map.keys nodes ++ [ f | es <- Map.elems nodes, InvEntryFolder _ f _ <- es ]

-- | [INVSEARCH F4] The folders the search full-load still has to read: the skeleton minus
-- the folders already fetched, in id order. PIN class: FREE (pure).
{-# INLINE fullLoadTargets #-}
fullLoadTargets :: Map.Map String [InvEntry] -> Set.Set String -> [String]
fullLoadTargets nodes fetched = Set.toList (skeletonFolderIds nodes `Set.difference` fetched)
