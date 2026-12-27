{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
-- | [INVFILTER] The inventory panel's Browse rows, built once per CHANGE instead of on every
-- panel rebuild.
--
-- The GUI rebuilds every open panel on a fixed timer (every 5th frame, 'Viewer.Frame.PanelSubmit').
-- Before this module the Browse rows were rebuilt on each of those rebuilds with nothing changed:
-- every open folder re-sorted, and under a search or type filter a whole-subtree match walk per
-- shown folder per tree level (O(n x depth)), lower-casing every name and description each walk.
-- Measured 2026-12-06 (O3 r1, BoxName): +0.51 ms per rebuild at 158 items with "jeans" typed.
--
-- Now:
--
-- * 'buildSearchIndex': the lower-cased name / description / projected asset type of each entry,
--   built once per inventory version (lazy per entry: only what a search actually reads).
-- * 'matchingFolders': ONE bottom-up pass. Seeds are the folders whose own bucket holds a
--   self-matching entry; every folder that lists a matched folder is matched in turn. This is the
--   least fixed point of the old recursive rule, i.e. exactly the old visited-set walk's answer
--   (a match reachable from the folder), cycles and duplicate listings included.
-- * 'inventoryBrowseRows': the same rows as before, in the same order. The caller
--   (Panels.renderInventory) memoises them on every input they read ('BrowseMemo').
--
-- The icon helpers moved here from Panels.hs unchanged so this module and its oracle share them.
--
-- PIN class: PIN_RENDER. Everything here is pure; the only caller builds, forces and stores it
-- on hs-render (Panels.renderInventory), and the memo IORef is read and written there only.
module Viewer.GUI.InventoryRows
  ( IxEntry(..)
  , buildSearchIndex
  , entrySelfMatches
  , matchingFolders
  , BrowseInputs(..)
  , inventoryBrowseRows
  , BrowseMemo(..)
  , folderTypeIcon
  , assetTypeIcon
  , projectedInventoryIcon
  ) where

import Data.List (partition, sortBy)
import qualified Data.Map as MapL
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

import Viewer.GUI.FilterBox (rowsOrNoMatches)
import Viewer.InventoryModel
import Viewer.UITypes (UICmd(..))

-- | One inventory entry with its search keys. The keys are LAZY on purpose: with no search on,
-- only the open folders' entries are touched and their keys are never computed.
data IxEntry = IxEntry
  { ixEntry   :: !InvEntry
  , ixLowName :: Text   -- ^ item: lower-cased projected name (a link reads as its target); folder: lower-cased name
  , ixLowDesc :: Text   -- ^ item: lower-cased description; folder: empty
  , ixAssetTy :: Int    -- ^ item: projected asset type (the type filter's key); folder: -1
  }

-- | The search keys of every entry, aligned with the inventory view (same keys, same list order).
-- Built once per inventory version; lazy in the map values and in each entry's keys.
{-# INLINE buildSearchIndex #-}
buildSearchIndex :: InventoryIndex -> Map.Map String [InvEntry] -> Map.Map String [IxEntry]
buildSearchIndex index = MapL.map (map keyed)
  where
    keyed entry@InvEntryItem{ieDesc = desc} =
      let projected = projectInventoryEntry index entry
          assetTy = case pirSemantics projected of
            ProjectedItemSemantics at _ -> at
            _ -> ieAssetType entry
      in IxEntry entry (T.toLower (T.pack (pirName projected))) (T.toLower (T.pack desc)) assetTy
    keyed entry@InvEntryFolder{ieName = name} =
      IxEntry entry (T.toLower (T.pack name)) T.empty (-1)

-- | Does the entry match ON ITS OWN (no descendants)? Same rule as before:
-- an item matches the lower-cased search text in its name or description AND the type filter;
-- a folder matches by its own name, and every folder passes an empty search text.
{-# INLINE entrySelfMatches #-}
entrySelfMatches :: Text -> Int -> IxEntry -> Bool
entrySelfMatches needle typeFilter ix = case ixEntry ix of
  InvEntryItem{} ->
    (T.null needle || T.isInfixOf needle (ixLowName ix) || T.isInfixOf needle (ixLowDesc ix))
      && (typeFilter < 0 || ixAssetTy ix == typeFilter)
  InvEntryFolder{} -> T.null needle || T.isInfixOf needle (ixLowName ix)

-- | The folders whose contents hold a match somewhere below them, in one bottom-up pass.
-- A folder entry shows under a filter when it matches on its own OR its id is in this set.
-- Seeds: every bucket with a self-matching entry. Then: a bucket that lists a matched folder is
-- matched. Each folder id is visited once (the set doubles as the visited set), so a cycle in
-- the folder graph ends the climb instead of looping.
{-# INLINE matchingFolders #-}
matchingFolders :: Text -> Int -> Map.Map String [IxEntry] -> Set.Set String
matchingFolders needle typeFilter ixNodes = climb Set.empty seeds
  where
    seeds = [ key | (key, entries) <- Map.toList ixNodes, any (entrySelfMatches needle typeFilter) entries ]
    listedIn = Map.fromListWith (++)
      [ (fid, [key])
      | (key, entries) <- Map.toList ixNodes
      , IxEntry{ixEntry = InvEntryFolder{ieFolderId = fid}} <- entries ]
    climb seen [] = seen
    climb seen (fid : rest)
      | Set.member fid seen = climb seen rest
      | otherwise = climb (Set.insert fid seen) (Map.findWithDefault [] fid listedIn ++ rest)

-- | Everything the Browse rows read. One field per input; the memo key is exactly this set.
data BrowseInputs = BrowseInputs
  { biNodes       :: Map.Map String [InvEntry]   -- ^ the inventory view (Panels.deriveInventoryView)
  , biIndex       :: InventoryIndex
  , biRootKey     :: String
  , biOpenFolders :: Set.Set String
  , biLoading     :: Set.Set String
  , biActionFrame :: InventoryActionFrame
  , biWornState   :: WornState
  , biSearchText  :: Text
  , biTypeFilter  :: Int
  , biSortMode    :: Int
  , biSortAsc     :: Bool
  }

-- | The Browse tab's tree rows. Same rows, same order as the pre-memo renderInventory
-- (the oracle in app/InvFilterBench.hs is that code, verbatim, and the bench checks equality).
{-# INLINE inventoryBrowseRows #-}
inventoryBrowseRows :: Map.Map String [IxEntry] -> BrowseInputs -> [UICmd]
inventoryBrowseRows ixNodes BrowseInputs{ biIndex, biRootKey, biOpenFolders, biLoading, biActionFrame
                                        , biWornState, biSearchText, biTypeFilter, biSortMode, biSortAsc } =
  case Map.lookup biRootKey ixNodes of
    Just children ->
      let shown = keep (sortEntries children)
      in rowsOrNoMatches biSearchText (null shown) (concatMap (renderNode Set.empty 0) shown)
    Nothing -> [UIText "(loading inventory...)"]
  where
    needle = T.toLower biSearchText
    filtering = not (T.null needle) || biTypeFilter >= 0
    deepMatches = if filtering then matchingFolders needle biTypeFilter ixNodes else Set.empty
    matches ix = entrySelfMatches needle biTypeFilter ix || case ixEntry ix of
      InvEntryFolder{ieFolderId = fid} -> Set.member fid deepMatches
      _ -> False
    keep = if filtering then filter matches else id
    childCount fid = maybe 0 length (Map.lookup fid ixNodes)
    -- Sort: system folders first (by type_default order), then items. sortBy is stable, so
    -- sorting the keyed entries by their entry gives the old order exactly.
    sortEntries :: [IxEntry] -> [IxEntry]
    sortEntries entries =
      let (folders, items) = partition (isFolder . ixEntry) entries
          sortedFolders = sortBy (comparing (folderSortKey . ixEntry)) folders
          applySortDir = if biSortAsc then id else reverse
          sortedItems = applySortDir $ case biSortMode of
            1 -> sortBy (comparing (itemDate . ixEntry)) items        -- By date
            2 -> sortBy (comparing (itemAssetType . ixEntry)) items   -- By type
            _ -> sortBy (comparing (ieName . ixEntry)) items          -- By name (default)
      in sortedFolders ++ sortedItems
    itemDate InvEntryItem{ieCreatedAt = t} = t
    itemDate _ = 0
    itemAssetType InvEntryItem{ieAssetType = t} = t
    itemAssetType _ = -1
    isFolder InvEntryFolder{} = True
    isFolder _ = False
    folderSortKey (InvEntryFolder _ _ ft) = if ft >= 0 then ft else 999
    folderSortKey _ = 1000 :: Int
    -- seen = folder ids already on this render path (a graph cycle must not repeat rows).
    renderNode :: Set.Set String -> Int -> IxEntry -> [UICmd]
    renderNode seen depth ix = case ixEntry ix of
      InvEntryFolder name fid ftype
        | depth > 64 -> []  -- absolute backstop
        | otherwise ->
            let isOpen = Set.member fid biOpenFolders
                isLoading = Set.member fid biLoading
                prefix = T.pack (replicate (depth * 2) ' ')
                arrow = if isOpen then "v " else "> "
                ftIcon = folderTypeIcon ftype
                countStr = let n = childCount fid
                           in if n > 0 then " (" ++ show n ++ ")" else ""
                label = if isLoading then ftIcon ++ name ++ " ..." else ftIcon ++ name ++ countStr
                rowLabel = prefix <> T.pack (arrow ++ label) <> "##f" <> T.pack fid
            in (case inventoryActionId biActionFrame (InventoryFolderAction fid) of
                  Just btnId -> [ButtonRow btnId rowLabel]
                  Nothing -> [ColorText (prefix <> T.pack (arrow ++ label ++ " [action unavailable]")) 0.8 0.3 0.3])
              ++ if (isOpen || (filtering && matches ix)) && Set.notMember fid seen
                   then case Map.lookup fid ixNodes of
                     Just children -> concatMap (renderNode (Set.insert fid seen) (depth + 1)) (keep (sortEntries children))
                     Nothing -> [UIText (prefix <> "  (loading...)")]
                   else []
      entry@InvEntryItem{ieItemId = iid} ->
        let prefix = T.pack (replicate (depth * 2) ' ')
            projected = projectInventoryEntry biIndex entry
            icon = projectedInventoryIcon projected
            worn = inventoryEntryWorn biIndex biWornState entry
            wornBadge = if worn then " (worn)" else ""
            rowLabel = prefix <> "  " <> T.pack icon <> " " <> T.pack (pirName projected)
                       <> wornBadge <> "##i" <> T.pack iid
        in case inventoryActionId biActionFrame (InventoryItemAction iid) of
             Just itemBtnId -> [ButtonRow itemBtnId rowLabel]
             Nothing -> [ColorText (prefix <> "  [action unavailable] " <> T.pack (pirName projected)) 0.8 0.3 0.3]

-- | The memoised Browse rows and the inputs they were built from (Panels.renderInventory).
-- The map / set / table / worn fields are compared by POINTER (each IORef write swaps in a new
-- object), so they stay LAZY fields: a strict field would store the evaluated object while the
-- next readIORef can return the indirection to it, and the pointer test would miss forever.
-- bmIndex depends on bmNodesRaw + bmIndexKey only, so a query or folder change reuses it.
-- [INV46] bmNodesRaw is the memo KEY: the view object (InventoryDerived.dView) by default, so a
-- publish that changes no bucket keeps the rows hitting; the raw invNodes map under OPENGIRL_INV_INCR=0.
data BrowseMemo = BrowseMemo
  { bmNodesRaw   :: Map.Map String [InvEntry]
  , bmIndexKey   :: InventoryIndex                 -- ^ [INV46] the inventory index bmIndex was built with
  , bmIndex      :: Map.Map String [IxEntry]
  , bmOpen       :: Set.Set String
  , bmLoading    :: Set.Set String
  , bmActions    :: InventoryActionFrame
  , bmWorn       :: WornState
  , bmRootKey    :: !String
  , bmSearchText :: !Text
  , bmTypeFilter :: !Int
  , bmSortMode   :: !Int
  , bmSortAsc    :: !Bool
  , bmRows       :: [UICmd]
  }

-- | Icon prefix for folder types.
{-# INLINE folderTypeIcon #-}
folderTypeIcon :: Int -> String
folderTypeIcon 0  = "[TEX] "
folderTypeIcon 1  = "[SND] "
folderTypeIcon 3  = "[LM] "
folderTypeIcon 5  = "[CLO] "
folderTypeIcon 6  = "[OBJ] "
folderTypeIcon 7  = "[NC] "
folderTypeIcon 8  = "[LSL] "
folderTypeIcon 13 = "[BP] "
folderTypeIcon 14 = "[TRS] "
folderTypeIcon 20 = "[ANI] "
folderTypeIcon 21 = "[GES] "
folderTypeIcon 46 = "[CUR] "
-- 47 = one saved outfit, 48 = the "My Outfits" system folder that holds them.
-- (47 was previously labelled [MKT]; marketplace listings are 53.)
folderTypeIcon 47 = "[FIT] "
folderTypeIcon 48 = "[OUT] "
folderTypeIcon 49 = "[MAT] "
folderTypeIcon 53 = "[MKT] "
folderTypeIcon _  = ""

-- | Icon prefix for asset types.
{-# INLINE assetTypeIcon #-}
assetTypeIcon :: Int -> String
assetTypeIcon 0  = "[TEX]"
assetTypeIcon 1  = "[SND]"
assetTypeIcon 3  = "[LM]"
assetTypeIcon 5  = "[CLO]"
assetTypeIcon 6  = "[OBJ]"
assetTypeIcon 7  = "[NC]"
assetTypeIcon 10 = "[LSL]"
assetTypeIcon 13 = "[BP]"
assetTypeIcon 20 = "[ANI]"
assetTypeIcon 21 = "[GES]"
assetTypeIcon 24 = "[LNK]"
assetTypeIcon 25 = "[FLK]"
assetTypeIcon 49 = "[MAT]"
assetTypeIcon _  = "[---]"

-- | Icon for an ordinary projected row. Resolved links inherit target
-- semantics; the row name supplies the explicit link decoration.
{-# INLINE projectedInventoryIcon #-}
projectedInventoryIcon :: ProjectedInventoryRow -> String
projectedInventoryIcon row = linkMark ++ base
  where
    -- "->" (ASCII: the ImGui default font has no U+2192 glyph) marks a row that
    -- is an inventory LINK. Outfit folders are nothing but links, so this is the
    -- marker that keeps them readable instead of suffixing every name.
    linkMark = case pirLink row of
      NotInventoryLink -> ""
      _                -> "->"
    base = case pirSemantics row of
      ProjectedItemSemantics assetType _ -> assetTypeIcon assetType
      ProjectedFolderSemantics folderType -> "[DIR]" ++ folderTypeIcon folderType
      ProjectedBrokenLinkSemantics -> "[?]"
