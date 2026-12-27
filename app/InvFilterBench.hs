{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -fno-full-laziness #-}
-- | [INVFILTER] lane-DEVFIX 2026-12-06: the inventory panel's Browse rows, old vs new.
--
--   inv-filter-bench --check
--     Q  QuickCheck: on random folder GRAPHS (cycles, self-loops, duplicate listings, missing
--        buckets, links, upper-case queries, type filters, all sorts) the new rows
--        (Viewer.GUI.InventoryRows.inventoryBrowseRows) equal the ORACLE rows below.
--     E  the bench trees (1k, 10k), every case: new == oracle, and the row counts the tree
--        predicts (a filter that ran, not a short-circuit).
--     N  NEG: renaming one non-matching item to contain the query MUST change the rows, in both
--        implementations, and they must still agree.
--     M  the memo, through the real Panels.renderInventory: nothing changed = the SAME rows
--        object; each input change (inventory map, open folder, query, type filter, sort, worn,
--        loading) = rows that differ from before and equal the oracle on the new state.
--     X  [INV46] the shared index memo (PanelState.inventoryIndexOf), through the production call
--        shape (each call reads invNodes itself): cold = builds +1 and equals buildInventoryIndex;
--        unchanged invNodes = hits (builds +0) via a handler read and guiMarkWorn; a changed
--        invNodes (one item renamed) = builds +1, then hits, and the NEW map's index.
--        NEG: that rename must change the index.
--     Exit 0 = every check PASS.
--
--   inv-filter-bench --bench [sizes]   (default 1000 10000 50000 100000)
--     Per tree size and case: the oracle's rows per rebuild (= what master pays EVERY 5th frame),
--     the new per-rebuild cost (refresh + renderInventory, memo warm), the cost per inventory
--     change (fresh map: every memo misses), per query/toggle (rows miss, index warm), and
--     cmdsToRaws over the rows (row volume: paid every rebuild either way). Each case runs the
--     new path first, then the gate (new == oracle) and the OLD path. Every cell, tree build,
--     gate and first build is capped at 60 s and reports ">60s" instead of hanging; lines are
--     flushed as printed. Exit 0 only when every gate PASSed (a FAIL or a capped gate = exit 1).
--     [INV46] One "-- index:" row per tree size, before its cases: the whole buildInventoryIndex
--     (what renderInventory's view, renderWorn and renderRecentItems each paid on master; Worn and
--     Recent on EVERY 5th-frame rebuild while open) and the shared memo's hit on the same map (what
--     they pay now while the inventory is unchanged).
--
-- The ORACLE is renderInventory's row code at origin/master 6931a0983 (Panels.hs:4713-4811),
-- verbatim except that its free variables are now the fields of BrowseInputs.
module Main (main) where

import qualified OpenGirl.Env
import Control.Exception (evaluate)
import Control.Monad (forM, forM_, when)
import Data.IORef
import Data.List (intercalate, partition, sort, sortBy)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Ord (comparing)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode(..), hFlush, hSetBuffering, stdout)
import System.Mem (performMajorGC)
import qualified System.Timeout as Timeout
-- hiding label: the oracle (verbatim master code) binds a local `label`
import Test.QuickCheck hiding (label)
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)
import Text.Printf (printf)
import Data.Foldable (toList)
import qualified Data.Sequence as Seq
import Data.Sequence (Seq)

import LLCommon.UUID (LLUUID, uuidFromString, uuidToString)
import Viewer.GUI.FilterBox (rowsOrNoMatches)
import Viewer.GUI.InventoryRows
import qualified Viewer.GUI.PanelSpec as PanelSpec
import Viewer.GUI.PanelState (GUIState, InventoryState(..), guiMarkWorn, inventoryIndexOf,
                              newGUIStateWith, newInventoryState, refreshInventoryActionFrame, samePtr,
                              refreshInvDerivedWith, InvDerivedStats(..))
import Viewer.GUI.Panels (renderInventory, deriveInventoryView)
import Viewer.InventoryModel
import Viewer.InventoryDerived
import Viewer.UITypes (UICmd(..), cmdsToRaws)

-- ------------------------------------------------------------------------------- the oracle

referenceRows :: BrowseInputs -> [UICmd]
referenceRows BrowseInputs{ biNodes = nodes, biIndex = inventoryIndex, biRootKey = rootKey
                          , biOpenFolders = openFolders, biLoading = loading, biActionFrame = actionFrame
                          , biWornState = wornState, biSearchText = searchText, biTypeFilter = typeFilter
                          , biSortMode = sortMode, biSortAsc = sortAsc } = rootNodes
  where
      needle = T.toLower searchText
      searching = not (T.null needle)
      childCount fid = case Map.lookup fid nodes of
        Just children -> length children
        Nothing -> 0
      -- Sort: system folders first (by type_default order), then items
      sortEntries :: [InvEntry] -> [InvEntry]
      sortEntries entries =
        let (folders, items) = partition isFolder entries
            sortedFolders = sortBy (comparing folderSortKey) folders
            applySortDir = if sortAsc then id else reverse
            sortedItems = applySortDir $ case sortMode of
              1 -> sortBy (comparing itemDate) items  -- By date
              2 -> sortBy (comparing itemAssetType) items  -- By type
              _ -> sortBy (comparing ieName) items  -- By name (default)
        in sortedFolders ++ sortedItems
      itemDate (InvEntryItem {ieCreatedAt = t}) = t
      itemDate _ = 0
      itemAssetType (InvEntryItem {ieAssetType = t}) = t
      itemAssetType _ = -1
      isFolder (InvEntryFolder {}) = True
      isFolder _ = False
      folderSortKey (InvEntryFolder _ _ ft) = if ft >= 0 then ft else 999
      folderSortKey _ = 1000
      filtering = searching || typeFilter >= 0
      nodeMatches :: InvEntry -> Bool
      nodeMatches = nodeMatchesD Set.empty
      nodeMatchesD :: Set.Set String -> InvEntry -> Bool
      nodeMatchesD _ entry@InvEntryItem{ieDesc = desc} =
        let projected = projectInventoryEntry inventoryIndex entry
            projectedAssetType = case pirSemantics projected of
              ProjectedItemSemantics at _ -> at
              _ -> ieAssetType entry
        in (not searching || T.isInfixOf needle (T.toLower (T.pack (pirName projected)))
                        || T.isInfixOf needle (T.toLower (T.pack desc)))
        && (typeFilter < 0 || projectedAssetType == typeFilter)
      nodeMatchesD seen (InvEntryFolder name fid _) =
        (not searching || T.isInfixOf needle (T.toLower (T.pack name)))
        || (Set.notMember fid seen && case Map.lookup fid nodes of
                        Just children -> any (nodeMatchesD (Set.insert fid seen)) children
                        Nothing -> False)
      renderNode :: Set.Set String -> Int -> InvEntry -> [UICmd]
      renderNode _    depth (InvEntryFolder _ _ _) | depth > 64 = []  -- absolute backstop
      renderNode seen depth (InvEntryFolder name fid ftype) =
        let isOpen = Set.member fid openFolders
            isLoading = Set.member fid loading
            prefix = T.pack (replicate (depth * 2) ' ')
            arrow = if isOpen then "v " else "> "
            ftIcon = folderTypeIcon ftype
            countStr = let n = childCount fid
                       in if n > 0 then " (" ++ show n ++ ")" else ""
            label = if isLoading then ftIcon ++ name ++ " ..." else ftIcon ++ name ++ countStr
            rowLabel = prefix <> T.pack (arrow ++ label) <> "##f" <> T.pack fid
        in (case inventoryActionId actionFrame (InventoryFolderAction fid) of
              Just btnId -> [ButtonRow btnId rowLabel]
              Nothing -> [ColorText (prefix <> T.pack (arrow ++ label ++ " [action unavailable]")) 0.8 0.3 0.3])
          ++ if (isOpen || (filtering && nodeMatches (InvEntryFolder name fid ftype)))
                && Set.notMember fid seen
             then case Map.lookup fid nodes of
               Just children ->
                 let sorted = sortEntries children
                     filtered = if filtering
                       then filter nodeMatches sorted
                       else sorted
                 in concatMap (renderNode (Set.insert fid seen) (depth + 1)) filtered
               Nothing -> [UIText (prefix <> "  (loading...)")]
             else []
      renderNode _ depth entry@InvEntryItem{ieItemId = iid} =
        let prefix = T.pack (replicate (depth * 2) ' ')
            projected = projectInventoryEntry inventoryIndex entry
            icon = projectedInventoryIcon projected
            worn = inventoryEntryWorn inventoryIndex wornState entry
            wornBadge = if worn then " (worn)" else ""
            rowLabel = prefix <> "  " <> T.pack icon <> " " <> T.pack (pirName projected)
                       <> wornBadge <> "##i" <> T.pack iid
        in case inventoryActionId actionFrame (InventoryItemAction iid) of
             Just itemBtnId -> [ButtonRow itemBtnId rowLabel]
             Nothing -> [ColorText (prefix <> "  [action unavailable] " <> T.pack (pirName projected)) 0.8 0.3 0.3]
      rootNodes = case Map.lookup rootKey nodes of
        Just children ->
          let sorted = sortEntries children
              filtered = if filtering
                then filter nodeMatches sorted
                else sorted
          in rowsOrNoMatches searchText (null filtered) (concatMap (renderNode Set.empty 0) filtered)   -- [INVSEARCH] F3
        Nothing -> [UIText "(loading inventory...)"]

-- | The new rows from scratch (fresh search keys), as Panels.renderInventory builds them on a miss.
newRows :: BrowseInputs -> [UICmd]
newRows inp = inventoryBrowseRows (buildSearchIndex (biIndex inp) (biNodes inp)) inp

-- | Inputs over a raw node map, as renderInventory would see them (index from the same map).
inputsFor :: String -> Map.Map String [InvEntry] -> Set.Set String -> Set.Set String
          -> InventoryActionFrame -> WornState -> Text -> Int -> Int -> Bool -> BrowseInputs
inputsFor rootKey nodes open loading frame worn query tf sm asc = BrowseInputs
  { biNodes = nodes, biIndex = buildInventoryIndex nodes, biRootKey = rootKey
  , biOpenFolders = open, biLoading = loading, biActionFrame = frame, biWornState = worn
  , biSearchText = query, biTypeFilter = tf, biSortMode = sm, biSortAsc = asc }

allEntries :: Map.Map String [InvEntry] -> [InvEntry]
allEntries = concat . Map.elems

frameFor :: Map.Map String [InvEntry] -> InventoryActionFrame
frameFor = fst . buildInventoryActionFrame . allEntries

-- ------------------------------------------------------------------------------- Q: random graphs

data Scene = Scene
  { scNodes :: Map.Map String [InvEntry]
  , scOpen :: Set.Set String
  , scLoading :: Set.Set String
  , scQuery :: Text
  , scType :: Int
  , scSort :: Int
  , scAsc :: Bool
  , scFramed :: Bool
  , scWornIds :: [String]
  } deriving Show

folderPool :: [String]
folderPool = "R" : [ 'f' : show i | i <- [0 .. 9 :: Int] ]

genName :: Gen String
genName = do
  n <- choose (0, 6)
  vectorOf n (elements "abcAB e")

genEntry :: Gen InvEntry
genEntry = frequency
  [ (2, do nm <- genName; fid <- elements folderPool; ft <- elements [-1, -1, 0, 5, 6, 46, 47]
           pure (InvEntryFolder nm fid ft))
  , (5, do nm <- genName; iid <- elements [ 'i' : show i | i <- [0 .. 14 :: Int] ]
           at <- elements [0, 5, 6, 10, 13, 24]
           target <- elements [ 'i' : show i | i <- [0 .. 14 :: Int] ]
           desc <- genName; created <- choose (0, 50)
           let assetId = if at == 24 then target else ""   -- 24 = a link: its asset id is the target item
           pure (InvEntryItem nm iid at 0 assetId desc "" 0 0 created "" 0)) ]

genScene :: Gen Scene
genScene = do
  keys <- sublistOf folderPool
  buckets <- forM ("R" : keys) $ \k -> do
    n <- choose (0, 6)
    es <- vectorOf n genEntry
    pure (k, es)
  open <- Set.fromList <$> sublistOf folderPool
  loading <- Set.fromList <$> sublistOf folderPool
  q <- elements ["", "", "a", "b", "ab", "A", "e", "zz", " "]
  tf <- elements [-1, -1, -1, 0, 5, 6, 24]
  sm <- choose (0, 2)
  asc <- arbitrary
  framed <- frequency [(4, pure True), (1, pure False)]
  worn <- sublistOf [ 'i' : show i | i <- [0 .. 4 :: Int] ]
  pure (Scene (Map.fromListWith (++) buckets) open loading q tf sm asc framed worn)

sceneInputs :: Scene -> BrowseInputs
sceneInputs sc =
  let nodes = scNodes sc
      index = buildInventoryIndex nodes
      worn = foldl (\st iid -> case [ e | e@InvEntryItem{ieItemId = i} <- allEntries nodes, i == iid ] of
                                 (e : _) -> markWornPending index e st
                                 [] -> st) emptyWornState (scWornIds sc)
      frame = if scFramed sc then frameFor nodes else emptyInventoryActionFrame
  in inputsFor "R" nodes (scOpen sc) (scLoading sc) frame worn (scQuery sc) (scType sc) (scSort sc) (scAsc sc)

prop_newEqualsOracle :: Property
prop_newEqualsOracle = forAll genScene $ \sc ->
  let inp = sceneInputs sc
      old = referenceRows inp
      new = newRows inp
  in counterexample ("oracle rows: " ++ show (length old) ++ ", new rows: " ++ show (length new)) (old == new)

-- ------------------------------------------------------------------------------- bench trees

data Tree = Tree
  { trRoot :: LLUUID
  , trRootKey :: String
  , trNodes :: Map.Map String [InvEntry]
  , trObjects :: String     -- ^ the Objects system folder (N/5 items, flat)
  , trClothing :: String    -- ^ a system folder holding user folders (memo checks toggle one)
  , trFirstUser :: String   -- ^ user folder 0 (under Clothing)
  , trPlanted :: Int        -- ^ items whose name holds "jeans"
  , trItems :: Int
  , trFolders :: Int
  }

-- | The first element; a bench tree without one is a bench bug (no partial head: -Wx-partial).
firstOf :: String -> [a] -> a
firstOf _ (x : _) = x
firstOf what [] = error ("inv-filter-bench: no " ++ what)

-- | A unique UUID string per (kind, n). The leading 8 hex digits are a multiplicative scramble
-- (odd multiplier: a bijection mod 2^32), so ids differ in their first characters as real SL
-- ids do. (The first version put the counter last: every String compare on a Map / Set key walked
-- ~30 equal characters before it could decide; cb50b892's partial table had that shape.)
uuidOf :: Int -> Int -> String
uuidOf kind n = printf "%08x-%04x-4%03x-8%03x-%012x" (scramble :: Int) kind (n `mod` 4096) ((n `div` 4096) `mod` 4096) n
  where scramble = (n * 2654435761 + kind * 97531) `mod` 4294967296

sysFolders :: [(Int, String)]
sysFolders = [ (0, "Textures"), (1, "Sounds"), (3, "Landmarks"), (5, "Clothing"), (6, "Objects")
             , (7, "Notecards"), (8, "Scripts"), (13, "Body Parts"), (14, "Trash"), (20, "Animations")
             , (21, "Gestures"), (46, "Current Outfit") ]

itemWords :: [String]
itemWords = [ "Shirt", "Hair base", "Skin tone", "Shoes", "Dress", "Necklace", "Ring", "Hat", "Jacket"
            , "Pants", "Socks", "Gloves", "Eyes", "Shape", "Tattoo", "Alpha", "Pose", "Dance", "Chair"
            , "Table", "Lamp", "Tree", "Rock", "House", "Car", "Boat", "Sword", "Wings", "Tail", "Ears"
            , "Horns", "Mask", "Glasses", "Bag", "Belt", "Scarf", "Coat", "Skirt", "Boots", "Gown" ]

mkItem :: String -> String -> Int -> Int -> InvEntry
mkItem name iid at j =
  InvEntryItem name iid at at "" "(No Description)" "" 0x0008e000 0x0008e000 (1700000000 + (j * 7919) `mod` 86400000) "" 0

buildTree :: Int -> Tree
buildTree n =
  let rootStr = uuidOf 1 0
      root = maybe (error "root uuid") id (uuidFromString rootStr)
      rootKey = uuidToString root
      sysIds = [ (ft, nm, uuidOf 2 i) | (i, (ft, nm)) <- zip [0 ..] sysFolders ]
      objectsId = firstOf "Objects folder" [ fid | (6, _, fid) <- sysIds ]
      clothingId = firstOf "Clothing folder" [ fid | (5, _, fid) <- sysIds ]
      otherSys = [ fid | (ft, _, fid) <- sysIds, ft /= 6 ]          -- 11 system folders take user folders
      nObjects = n `div` 5
      nUserItems = n - nObjects
      nFolders = max (length otherSys) (nUserItems `div` 25)
      userId i = uuidOf 3 i
      -- user folder i: the first 11 sit in the 11 non-Objects system folders, the rest in a
      -- 6-ary heap under them (depth ~ log6 of the folder count, as SL inventories nest)
      parentOf i = if i < length otherSys then otherSys !! i else userId ((i - length otherSys) `div` 6)
      clothingSlot = length (takeWhile (/= clothingId) otherSys)
      folderEntries = [ (parentOf i, InvEntryFolder ("Folder " ++ show i) (userId i) (-1)) | i <- [0 .. nFolders - 1] ]
      sysEntries = [ (rootKey, InvEntryFolder nm fid ft) | (ft, nm, fid) <- sysIds ]
      assetTypes = [0, 5, 6, 7, 10, 13, 20, 21, 3, 1]
      userItems = [ (userId (j `mod` nFolders), mkItem nm (uuidOf 4 j) (assetTypes !! (j `mod` 10)) j)
                  | j <- [0 .. nUserItems - 1]
                  , let nm = if j `mod` 200 == 17 then "Blue jeans " ++ show j
                             else itemWords !! ((j * 7919) `mod` length itemWords) ++ " " ++ show j ]
      objItems = [ (objectsId, mkItem ("Prim object " ++ show j) (uuidOf 5 j) 6 j) | j <- [0 .. nObjects - 1] ]
      empties = [ (fid, []) | (_, _, fid) <- sysIds ] ++ [ (userId i, []) | i <- [0 .. nFolders - 1] ]
      -- buckets in input order. (fromListWith (flip (++)) gave the same map but left-nested one
      -- append per entry: forcing a k-entry bucket was O(k^2), 20000 entries in Objects at 100k.)
      nodes = Map.map reverse (Map.fromListWith (++) ([ (k, [e]) | (k, e) <- sysEntries ++ folderEntries ++ userItems ++ objItems ] ++ empties))
      planted = length [ () | j <- [0 .. nUserItems - 1], j `mod` 200 == 17 ]
  in Tree root rootKey nodes objectsId clothingId (userId clothingSlot) planted n (nFolders + length sysIds)

-- The four cases: name, open folders, query
data Case = Case { csName :: String, csOpen :: Tree -> Set.Set String, csQuery :: Text }

cases :: [Case]
cases =
  [ Case "C0-empty-closed" (const Set.empty) ""
  , Case "C1-empty-objects-open" (\t -> Set.singleton (trObjects t)) ""
  , Case "C2-narrow-jeans" (const Set.empty) "jeans"
  , Case "C3-broad-e" (const Set.empty) "e" ]

caseInputs :: Tree -> Case -> BrowseInputs
caseInputs t c = inputsFor (trRootKey t) (trNodes t) (csOpen c t) Set.empty (frameFor (trNodes t)) emptyWornState
                           (csQuery c) (-1) 0 True

-- ------------------------------------------------------------------------------- live state

data Live = Live { lvGs :: GUIState, lvInv :: InventoryState }

newLive :: Tree -> IO Live
newLive t = do
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  inv <- newInventoryState
  writeIORef (invRootFolderId inv) (trRoot t)
  writeIORef (invNodes inv) (trNodes t)
  pure (Live gs inv)

-- | One panel rebuild as renderAllPanels does it for the inventory panel: refresh the action
-- table (Panels.hs:508-519), then renderInventory. Returns the Browse tree rows it drew.
rebuild :: Live -> IO [UICmd]
rebuild lv = do
  let inv = lvInv lv
  refreshInventoryActionFrame (lvGs lv) inv
  cmds <- renderInventory (lvGs lv) inv 1920 1080
  _ <- forceCmds cmds
  pure (treeRows cmds)

treeRows :: [UICmd] -> [UICmd]
treeRows cmds = case dropWhile (not . isTree) cmds of
  (_ : rest) -> takeWhile (/= EndChild) rest
  [] -> []
  where isTree (BeginChild l _ _ _) = l == "##inv_tree"
        isTree _ = False

-- | The oracle on exactly the state the live panel holds now.
oracleNow :: Live -> IO [UICmd]
oracleNow (Live _ inv) = do
  rootId <- readIORef (invRootFolderId inv)
  nodesRaw <- readIORef (invNodes inv)
  open <- readIORef (invOpenFolders inv)
  loading <- readIORef (invLoading inv)
  frame <- readIORef (invActionFrame inv)
  worn <- readIORef (invWornState inv)
  q <- readIORef (invSearchText inv)
  tf <- readIORef (invTypeFilter inv)
  sm <- readIORef (invSortMode inv)
  asc <- readIORef (invSortAsc inv)
  -- renderInventory draws from the de-duplicated view of the map; the bench trees have no
  -- duplicate ids, so the view equals the map (checked: E compares row counts too).
  pure (referenceRows (inputsFor (uuidToString rootId) nodesRaw open loading frame worn q tf sm asc))

-- ------------------------------------------------------------------------------- R: the derived state

-- [INV46 steps 1+2] R: random folder graphs (cycles, self-loops, an id in two buckets, an item and a
-- folder sharing an id, links to items and folders, missing buckets) x random steps through a model
-- of each writer (fetch replace / fetch merge = InventoryHandler.mergeFetchResultWith, insert =
-- insertNodesStrict, update-create = CallbackWiring UpdateCreateInventoryItem, login skeleton) +
-- rename / move / delete / recent add / no-content publish (Map.map id). After every step the
-- incremental state (stepDerived) == the reference from scratch: view + count = Panels.
-- deriveInventoryView, index = buildInventoryIndex, table + alloc = fullStableTable over the
-- REFERENCE's OWN previous alloc (never the incremental one's, so an alloc drift shows instead of
-- being copied), dups = the duplicate registrations of today's table build.

-- | One R state: the op that made it, the raw map, the recent list.
type RState = (String, Map.Map String [InvEntry], Seq InvEntry)

rKeyPool :: Bool -> [String]
rKeyPool big = "R" : [ 'f' : show i | i <- [0 .. (if big then 79 else 11) :: Int] ]

-- | Item ids: a small pool (ids repeat across buckets), two of them shared with folder ids.
rItemIds :: [String]
rItemIds = [ 'i' : show i | i <- [0 .. 19 :: Int] ] ++ ["f3", "f7"]

genRItem :: [String] -> Gen InvEntry
genRItem keys = do
  nm <- genName
  iid <- elements rItemIds
  at <- elements [0, 5, 6, 24, 25]          -- 24 = link to an item, 25 = link to a folder
  target <- elements (rItemIds ++ drop 1 keys)
  pure (InvEntryItem nm iid at 0 (if at >= 24 then target else "") "" "" 0 0 0 "" 0)

genREntry :: [String] -> Gen InvEntry
genREntry keys = frequency
  [ (2, do nm <- genName; fid <- elements (drop 1 keys); ft <- elements [-1, 0, 5, 46]
           pure (InvEntryFolder nm fid ft))
  , (5, genRItem keys) ]

genRMap :: [String] -> Gen (Map.Map String [InvEntry])
genRMap keys = do
  ks <- sublistOf keys
  buckets <- forM ("R" : ks) $ \k -> do
    n <- choose (0, 5)
    es <- vectorOf n (genREntry keys)
    pure (k, es)
  pure (Map.fromListWith (++) buckets)

rRecordId :: InvEntry -> String
rRecordId InvEntryItem{ieItemId = i} = i
rRecordId InvEntryFolder{ieFolderId = f} = f

genROp :: [String] -> Map.Map String [InvEntry] -> Seq InvEntry -> Gen RState
genROp keys m r = frequency
  [ (3, do k <- elements keys; n <- choose (0, 5); es <- vectorOf n (genREntry keys)
           pure ("fetch-replace " ++ k, Map.insert k es m, r))
  , (3, do k <- elements keys; n <- choose (1, 5); es <- vectorOf n (genREntry keys)
           let ids = Set.fromList (map rRecordId es)
               kept = [ e | e <- Map.findWithDefault [] k m, Set.notMember (rRecordId e) ids ]
           pure ("fetch-merge " ++ k, Map.insert k (kept ++ es) m, r))
  , (3, do k <- elements keys; n <- choose (1, 3); es <- vectorOf n (genREntry keys)
           pure ("insert " ++ k, Map.insert k (es ++ Map.findWithDefault [] k m) m, r))
  , (3, do k <- elements keys; e <- genRItem keys
           let others = [ x | x <- Map.findWithDefault [] k m, not (isItem (rRecordId e) x) ]
           pure ("update-create " ++ k, Map.insert k (e : others) m, r))
  , (3, withEntry $ \(k, i, e) ->
          pure ("rename " ++ rRecordId e ++ " in " ++ k, Map.adjust (setAt i e { ieName = ieName e ++ "x" }) k m, r))
  , (2, withEntry $ \(k, i, e) -> do
          k2 <- elements keys
          let m1 = Map.adjust (dropAt i) k m
          pure ("move " ++ rRecordId e ++ " " ++ k ++ " -> " ++ k2, Map.insert k2 (e : Map.findWithDefault [] k2 m1) m1, r))
  , (2, withEntry $ \(k, i, e) ->
          let m1 = Map.adjust (dropAt i) k m
              m2 = case e of
                InvEntryFolder{ieFolderId = f} -> Map.delete f m1
                _ -> m1
          in pure ("delete " ++ rRecordId e ++ " in " ++ k, m2, r))
  , (2, do e <- frequency [ (1, genRItem keys)
                          , (1, elements (genRItemFallback ++ [ x | x@InvEntryItem{} <- concat (Map.elems m) ])) ]
           pure ("recent add " ++ rRecordId e, m, Seq.take 50 (e Seq.<| Seq.filter (not . isItem (rRecordId e)) r)))
  , (1, do m' <- genRMap keys; pure ("login skeleton", m', r))
  , (2, pure ("no-content publish", Map.map id m, r)) ]
  where
    located = [ (k, i, e) | (k, es) <- Map.toList m, (i, e) <- zip [0 :: Int ..] es ]
    withEntry f = if null located then pure ("no-content publish", Map.map id m, r) else elements located >>= f
    setAt i x xs = [ if j == i then x else y | (j, y) <- zip [0 :: Int ..] xs ]
    dropAt i xs = [ y | (j, y) <- zip [0 :: Int ..] xs, j /= i ]
    isItem iid InvEntryItem{ieItemId = j} = j == iid
    isItem _ _ = False
    genRItemFallback = [InvEntryItem "recent only" "r0" 0 0 "" "" "" 0 0 0 "" 0]

genRSeq :: Int -> Gen [RState]
genRSeq steps = do
  big <- frequency [(9, pure False), (1, pure True)]   -- 81 keys: a login skeleton passes the guard
  let keys = rKeyPool big
  m0 <- genRMap keys
  let go i m r
        | i <= 0 = pure []
        | otherwise = do
            st@(_, m', r') <- genROp keys m r
            rest <- go (i - 1 :: Int) m' r'
            pure (st : rest)
  (("start", m0, Seq.empty) :) <$> go steps m0 Seq.empty

-- | The reference from scratch over its own previous alloc: (alloc, view, index, count, table, dups).
refDerive :: StableAlloc -> Map.Map String [InvEntry] -> Seq InvEntry
          -> (StableAlloc, Map.Map String [InvEntry], InventoryIndex, Int, InventoryActionFrame, Map.Map InventoryActionTarget Int)
refDerive alloc0 m r =
  let ix = buildInventoryIndex m
      (view, _, count) = deriveInventoryView ix m
      raw = allEntries m
      rawTs = Set.fromList (map actionTargetOf raw)
      recentOnly = [ e | e <- toList r, Set.notMember (actionTargetOf e) rawTs ]
      present = Set.union rawTs (Set.fromList (map actionTargetOf recentOnly))
      (alloc1, table, _) = fullStableTable alloc0 present
      dups = Map.filter (> 1) (Map.fromListWith (+) [ (actionTargetOf e, 1 :: Int) | e <- raw ++ recentOnly ])
  in (alloc1, view, ix, count, table, dups)

data ROk = ROk { roSteps :: !Int, roIncr :: !Int, roGuard :: !Int, roKeys :: !Int, roStable :: !Bool }

-- | Left (global step, "op: fields that differ") at the first mismatch, else the totals.
runR :: DerivedNeg -> [[RState]] -> Either (Int, String) ROk
runR neg = goSeq (ROk 0 0 0 0 True)
  where
    goSeq acc [] = Right acc
    goSeq acc ([] : rest) = goSeq acc rest
    goSeq acc (((_, m0, r0) : steps) : rest) =
      let (a0, _, _, _, _, _) = refDerive emptyStableAlloc m0 r0
      in case goStep (fullDerived m0 r0) a0 steps acc of
           Left f -> Left f
           Right acc' -> goSeq acc' rest
    goStep _ _ [] acc = Right acc
    goStep d a ((op, m, r) : steps) acc =
      let (d', keys) = stepDerivedWith neg d m r
          (a', view, ix, count, table, dups) = refDerive a m r
          mism = [ w | (w, ok) <- [ ("view", dView d' == view), ("index", dIndex d' == ix), ("count", dCount d' == count)
                                  , ("table", dTable d' == table), ("alloc", dAlloc d' == a')
                                  , ("dups", derivedDups d' == dups) ], not ok ]
          before = iaByTarget (dTable d)
          after = iaByTarget (dTable d')
          stableOk = and [ Map.lookup t after == Just i | (t, i) <- Map.toList before, Map.member t after ]
          acc' = acc { roSteps = roSteps acc + 1
                     , roIncr = roIncr acc + maybe 0 (const 1) keys
                     , roGuard = roGuard acc + maybe 1 (const 0) keys
                     , roKeys = roKeys acc + maybe 0 id keys
                     , roStable = roStable acc && stableOk }
      in if null mism then goStep d' a' steps acc'
         else Left (roSteps acc + 1, op ++ ": " ++ unwords mism)

rSeqs, rSteps :: Int
rSeqs = 400
rSteps = 25

-- ------------------------------------------------------------------------------- checks

data Tally = Tally { tPass :: IORef Int, tFail :: IORef Int }

check :: Tally -> String -> Bool -> String -> IO ()
check tl name ok detail = do
  if ok then modifyIORef' (tPass tl) (+ 1) else modifyIORef' (tFail tl) (+ 1)
  printf "%s %s%s\n" (if ok then "PASS" else "FAIL" :: String) name (if null detail then "" else "  (" ++ detail ++ ")")
  hFlush stdout

countItemRows :: [UICmd] -> Int
countItemRows rows = length [ () | ButtonRow _ l <- rows, "##i" `T.isInfixOf` l ]

runChecks :: IO Bool
runChecks = do
  tl <- Tally <$> newIORef 0 <*> newIORef 0
  -- Q
  r <- quickCheckWithResult stdArgs { maxSuccess = 3000, maxSize = 30, chatty = True } prop_newEqualsOracle
  check tl "Q new == oracle on 3000 random folder graphs" (isSuccess r) ""
  -- E + N on the bench trees
  forM_ [1000, 10000] $ \n -> do
    let t = buildTree n
    forM_ cases $ \c -> do
      let inp = caseInputs t c
          old = referenceRows inp
          new = newRows inp
          items = countItemRows new
          expected = case csName c of
            "C0-empty-closed" -> 0
            "C1-empty-objects-open" -> n `div` 5
            "C2-narrow-jeans" -> trPlanted t
            _ -> n
      check tl (printf "E n=%d %s new == oracle" n (csName c)) (old == new) (printf "%d rows" (length new))
      check tl (printf "E n=%d %s item rows = %d" n (csName c) expected) (items == expected) (printf "got %d" items)
    -- N: one non-matching item renamed to hold the query
    let victim = firstOf "non-matching item" [ e | e@InvEntryItem{ieName = nm} <- trNodes t Map.! trFirstUser t, not ("jeans" `T.isInfixOf` T.toLower (T.pack nm)) ]
        renamed = Map.map (map (\e -> if e == victim then victim { ieName = "Red JEANS neg" } else e)) (trNodes t)
        inpA = caseInputs t (cases !! 2)
        inpB = inpA { biNodes = renamed, biIndex = buildInventoryIndex renamed, biActionFrame = frameFor renamed }
        (oldA, oldB, newA, newB) = (referenceRows inpA, referenceRows inpB, newRows inpA, newRows inpB)
    check tl (printf "N n=%d rename -> oracle rows change" n) (oldA /= oldB) ""
    check tl (printf "N n=%d rename -> new rows change" n) (newA /= newB) ""
    check tl (printf "N n=%d renamed tree new == oracle" n) (oldB == newB) (printf "%d vs %d item rows" (countItemRows oldB) (countItemRows newB))
  -- M: the memo through renderInventory
  let t = buildTree 1000
  lv <- newLive t
  let inv = lvInv lv
      step name change = do
        before <- rebuild lv
        _ <- change
        after <- rebuild lv
        oracle <- oracleNow lv
        check tl ("M " ++ name ++ " -> rows change") (before /= after) ""
        check tl ("M " ++ name ++ " -> rows == oracle") (after == oracle) (printf "%d vs %d" (length after) (length oracle))
  _ <- rebuild lv
  m1 <- readIORef (invBrowseMemo inv)
  same <- rebuild lv
  m2 <- readIORef (invBrowseMemo inv)
  oracle0 <- oracleNow lv
  -- a hit leaves the memo IORef untouched, so both reads return the very same object
  check tl "M nothing changed -> the memo was not rebuilt (same object)" (isJust m1 && samePtr m1 m2) ""
  check tl "M nothing changed -> rows == oracle" (same == oracle0) (printf "%d rows" (length same))
  step "open a folder" (modifyIORef' (invOpenFolders inv) (Set.insert (trClothing t)))
  step "open a nested folder" (modifyIORef' (invOpenFolders inv) (Set.insert (trFirstUser t)))
  step "inventory map (rename an open item)" $ modifyIORef' (invNodes inv) $ \m ->
    Map.adjust (\es -> case es of
                         (e@InvEntryItem{} : rest) -> e { ieName = "Renamed item zzz" } : rest
                         other -> other ++ [mkItem "Added item zzz" (uuidOf 9 1) 5 1])
               (trFirstUser t) m
  step "query" (writeIORef (invSearchText inv) "jeans")
  step "type filter" (writeIORef (invTypeFilter inv) 5)
  writeIORef (invTypeFilter inv) (-1)
  writeIORef (invSearchText inv) ""
  step "sort mode" (writeIORef (invSortMode inv) 1)
  step "sort direction" (writeIORef (invSortAsc inv) False)
  wornTarget <- do
    m <- readIORef (invNodes inv)
    pure (firstOf "item to wear" [ iid | InvEntryItem{ieItemId = iid} <- m Map.! trFirstUser t ])
  step "worn (guiMarkWorn)" (guiMarkWorn inv wornTarget)
  step "loading" (modifyIORef' (invLoading inv) (Set.insert (trFirstUser t)))
  -- X: [INV46] the shared index memo, on a fresh panel state over the same 1k tree, through the
  -- PRODUCTION call shape only (Envy R1, 12-09): every call reads invNodes itself, as the callers do
  -- (the handlers' `readIORef (invNodes inv) >>= inventoryIndexOf inv`, and guiMarkWorn itself);
  -- never a pre-bound map. A build always stores a NEW memo object and a hit never writes, so
  -- "built" = the memo object changed across the call (builds +1), "hit" = it did not (builds +0).
  lvX <- newLive t
  let invX = lvInv lvX
      viaHandler = readIORef (invNodes invX) >>= inventoryIndexOf invX
      memoIndex = do
        m <- readIORef (invIndexMemo invX)
        pure (fmap snd m)
      built :: IO a -> IO Bool
      built act = do
        before <- readIORef (invIndexMemo invX)
        _ <- act
        after <- readIORef (invIndexMemo invX)
        pure (not (samePtr before after))
  xTarget <- do
    m <- readIORef (invNodes invX)
    pure (firstOf "item to wear (X)" [ iid | InvEntryItem{ieItemId = iid} <- m Map.! trFirstUser t ])
  nA <- readIORef (invNodes invX)
  bCold <- built viaHandler
  ixA <- memoIndex
  check tl "X cold call -> builds +1, index == buildInventoryIndex (same map)"
    (bCold && ixA == Just (buildInventoryIndex nA)) ""
  bHitH <- built viaHandler
  bHitW <- built (guiMarkWorn invX xTarget)
  check tl "X HIT unchanged invNodes, production shape (handler read, then guiMarkWorn) -> hits +2, builds +0"
    (not bHitH && not bHitW) ""
  modifyIORef' (invNodes invX) $ Map.adjust
    (map (\e -> case e of
                  InvEntryItem{} -> e { ieName = ieName e ++ " renamed x46" }
                  _ -> e))
    (trFirstUser t)
  nB <- readIORef (invNodes invX)
  bChgW <- built (guiMarkWorn invX xTarget)
  bChgH <- built viaHandler
  ixB <- memoIndex
  check tl "X CHANGED invNodes -> guiMarkWorn builds +1, the next handler read hits (builds +0)"
    (bChgW && not bChgH) ""
  check tl "X new map -> index == buildInventoryIndex (new map)" (ixB == Just (buildInventoryIndex nB)) ""
  check tl "X NEG the rename changes the index (a stale memo would FAIL the line above)" (ixB /= ixA) ""
  -- R + N: [INV46 steps 1+2] the incremental derived state == the reference after every random step
  let seqsR = unGen (vectorOf rSeqs (genRSeq rSteps)) (mkQCGen 4646) 30
      totalR = rSeqs * rSteps
  case runR NegNone seqsR of
    Left (s, why) -> do
      check tl (printf "R %d sequences x %d steps: view, index, count, table, alloc, dups == reference after every step" rSeqs rSteps)
        False (printf "first mismatch at step %d: %s" s why)
      check tl "R incremental steps" False "R failed"
      check tl "R stable: every target present before and after a step kept its ID" False "R failed"
    Right ok -> do
      check tl (printf "R %d sequences x %d steps: view, index, count, table, alloc, dups == reference after every step" rSeqs rSteps)
        (roSteps ok == totalR) (printf "%d steps; reference alloc = its own chain (fullStableTable over its own previous alloc)" (roSteps ok))
      check tl (printf "R incremental steps %d of %d (guard full builds %d), mean changed keys / incr step %.2f"
                  (roIncr ok) totalR (roGuard ok)
                  (if roIncr ok == 0 then 0 else fromIntegral (roKeys ok) / fromIntegral (roIncr ok) :: Double))
        (roIncr ok * 10 >= totalR * 9) ""
      check tl "R stable: every target present before and after a step kept its ID" (roStable ok) ""
  forM_ [ (NegSkipOldHome, "N1 skip the old-home re-filter")
        , (NegAllocListOrder, "N3 allocate in list order")
        , (NegDiffDropsDeleted, "N6 diff drops deleted keys")
        , (NegTableKeepsAbsent, "N7 table keeps absent targets") ] $ \(neg, name) ->
    case runR neg seqsR of
      Left (s, why) -> check tl (printf "%s -> R FAILS at step %d (%s)" (name :: String) s why) True ""
      Right _ -> check tl (printf "%s -> R FAILS" (name :: String)) False "R never failed: the NEG is not seen"
  -- P (+ N8): a no-content publish (Map.map id) through the real refresh + renderInventory keeps
  -- dView, dIndex, dTable and the Browse rows memo the SAME objects. Under N8 (fresh view / table
  -- objects on zero changed keys) the same check must FAIL. The pointer keys are bound by pattern
  -- (12-06 samePtr rule).
  pOk <- forM [NegNone, NegFreshOnNoChange] $ \neg -> do
    lvP <- newLive (buildTree 1000)
    let invP = lvInv lvP
    _ <- rebuild lvP
    md0 <- readIORef (invDerived invP)
    mb0 <- readIORef (invBrowseMemo invP)
    s0 <- idsSteps <$> readIORef (invDerivedStats invP)
    modifyIORef' (invNodes invP) (Map.map id)
    _ <- refreshInvDerivedWith neg invP
    _ <- rebuild lvP
    md1 <- readIORef (invDerived invP)
    mb1 <- readIORef (invBrowseMemo invP)
    s1 <- idsSteps <$> readIORef (invDerivedStats invP)
    let sameObjs = case (md0, md1) of
          (Just InvDerived{dView = v0, dIndex = i0, dTable = t0}, Just InvDerived{dView = v1, dIndex = i1, dTable = t1}) ->
            samePtr v0 v1 && samePtr i0 i1 && samePtr t0 t1
          _ -> False
    pure (s1 == s0 + 1, sameObjs && isJust mb0 && samePtr mb0 mb1)
  case pOk of
    [(steppedP, okP), (steppedN8, okN8)] -> do
      check tl "P no-content publish -> dView, dIndex, dTable and the Browse rows are the same objects"
        (steppedP && okP) (if steppedP then "" else "no step ran: the publish was not seen")
      check tl "N8 fresh dView / dTable objects on zero changed keys -> P FAILS"
        (steppedN8 && not okN8) (if steppedN8 then "" else "no step ran")
    _ -> check tl "P" False "bench bug"
  p <- readIORef (tPass tl)
  f <- readIORef (tFail tl)
  printf "CHECKS: %d PASS, %d FAIL\n" p f
  pure (f == 0)

-- ------------------------------------------------------------------------------- bench

forceCmds :: [UICmd] -> IO Int
forceCmds cs = evaluate (foldl' (\k c -> c `seq` k + 1) 0 cs)

timed :: IO a -> IO Double
timed act = do
  t0 <- getMonotonicTimeNSec
  _ <- act
  t1 <- getMonotonicTimeNSec
  pure (fromIntegral (t1 - t0) / 1e6)

-- | The wall cap for each measured cell, each tree build, each gate and each first build: a step
-- that runs past it reports ">60s" for that cell instead of hanging the run (Envy 2026-12-06,
-- after 77f84824's run sat 29 min at 100k with nothing printed).
capSec :: Double
capSec = 60

capUs :: Int
capUs = round (capSec * 1e6)

-- | Up to k timed reps, each after an untimed prep. No rep starts once capSec has passed since
-- the first; a rep still running at the cap is abandoned. Returns the completed rep times (ms).
repsCapped :: Int -> IO () -> IO a -> IO [Double]
repsCapped k prep act = do
  t0 <- getMonotonicTimeNSec
  let go i acc
        | i >= k = pure (reverse acc)
        | otherwise = do
            now <- getMonotonicTimeNSec
            let leftUs = capUs - fromIntegral ((now - t0) `div` 1000)
            if leftUs <= 0 then pure (reverse acc) else do
              r <- Timeout.timeout leftUs (prep >> timed act)
              case r of
                Just ms -> go (i + 1) (ms : acc)
                Nothing -> pure (reverse acc)
  go (0 :: Int) []

-- | "median/max" over the completed reps; "(j/k)" when the cap stopped it after j; ">60s" for none.
cell :: Int -> [Double] -> String
cell k ts = case sort ts of
  [] -> printf ">%.0fs" capSec
  s -> printf "%.2f/%.2f" (s !! (length s `div` 2)) (last s)
         ++ (if length s < k then printf "(%d/%d)" (length s) k else "")

data GateResult = GatePass | GateFail | GateCapped deriving (Eq)

runBench :: [Int] -> IO Bool
runBench sizes = do
  printf "%-8s %-22s %7s | %16s %16s %16s | %16s | %16s\n" ("items" :: String) ("case" :: String) ("rows" :: String)
    ("NEW reb" :: String) ("NEW query" :: String) ("NEW change" :: String) ("raws/reb" :: String) ("OLD rows/reb" :: String)
  printf "%s\n" (replicate 140 '-')
  summaryRef <- newIORef []
  gates <- forM sizes $ \n -> do
    let t = buildTree n
    built <- Timeout.timeout capUs (timed (evaluate (Map.foldl' (\acc es -> acc + length es) (0 :: Int) (trNodes t))))
    case built of
      Nothing -> do
        printf "-- tree: %d items: BUILD >%.0fs, size skipped\n" n capSec
        pure [GateCapped]
      Just ms -> do
        printf "-- tree: %d items, %d folders, %d named \"jeans\" (built in %.0f ms)\n" (trItems t) (trFolders t) (trPlanted t) ms
        benchIndex n t
        gs <- forM cases (benchCase n t)
        when (n >= 10000) $ do
          f <- benchF n t
          bs <- benchB n t
          modifyIORef' summaryRef ((n, f, bs) :)
        pure gs
  summary <- reverse <$> readIORef summaryRef
  printSummary summary
  let allGates = concat gates
      countOf g = length (filter (== g) allGates)
      allPass = countOf GatePass == length allGates
  printf "cells: median/max ms over 11 reps (7 at >=50k); (j/k) = the %.0f s cap stopped it after j reps; >%.0fs = none finished.\n" capSec capSec
  printf "NEW reb = refresh + renderInventory, memo warm (the whole inventory panel, every 5th frame).\n"
  printf "NEW query = the same after a rows-only miss (search index warm) = one query keystroke or folder toggle.\n"
  printf "NEW change = the same after a new inventory map (every memo misses). raws/reb = cmdsToRaws over the rows.\n"
  printf "OLD rows/reb = master's row build (the oracle), paid every 5th frame. Each case runs the new path first.\n"
  printf "BENCH GATE (new == oracle): %d PASS, %d FAIL, %d not finished (cap) -> %s\n"
    (countOf GatePass) (countOf GateFail) (countOf GateCapped) (if allPass then "PASS" else "FAIL" :: String)
  pure allPass

-- | [INV46] The ONE index row per tree size: the whole buildInventoryIndex (master: paid by each of
-- the inventory view, renderWorn and renderRecentItems; Worn / Recent on every 5th-frame rebuild)
-- and the shared memo's hit on the same map (now, while the inventory is unchanged). An untimed
-- warm call first forces the tree's strings, as each case's untimed first build does.
benchIndex :: Int -> Tree -> IO ()
benchIndex n t = do
  let k = if n >= 50000 then 7 else 11
      -- 'cell' at 4 decimals: a hit is microseconds
      fine :: [Double] -> String
      fine ts = case sort ts of
        [] -> printf ">%.0fs" capSec
        s -> printf "%.4f/%.4f" (s !! (length s `div` 2)) (last s)
               ++ (if length s < k then printf "(%d/%d)" (length s) k else "")
  performMajorGC
  lv <- newLive t
  let inv = lvInv lv
  _ <- Timeout.timeout capUs (readIORef (invNodes inv) >>= inventoryIndexOf inv)
  build <- repsCapped k (pure ()) (readIORef (invNodes inv) >>= evaluate . buildInventoryIndex)
  hit <- repsCapped k (pure ()) (readIORef (invNodes inv) >>= inventoryIndexOf inv)
  printf "-- index: %d items: whole build %s ms | shared memo hit %s ms\n" n (cell k build) (fine hit)
  hFlush stdout

-- | One tree size x case: the new path first (so it always reports), then the gate and the OLD path.
benchCase :: Int -> Tree -> Case -> IO GateResult
benchCase n t c = do
  let inp = caseInputs t c
      k = if n >= 50000 then 7 else 11
  performMajorGC
  lv <- newLive t
  let inv = lvInv lv
  writeIORef (invOpenFolders inv) (csOpen c t)
  writeIORef (invSearchText inv) (csQuery c)
  firstRows <- Timeout.timeout capUs (rebuild lv)          -- the first build: every memo misses
  reb <- repsCapped k (pure ()) (rebuild lv)
  -- A rows-only miss: a NEW loading-set object holding an id no folder has, so the rows stay the
  -- same but are rebuilt (search index warm). Not a re-built empty set: every empty Set is the same
  -- static object, so the memo would hit (77f84824's query column measured exactly that).
  bumpRef <- newIORef (0 :: Int)
  let bump = do
        i <- readIORef bumpRef
        writeIORef bumpRef (i + 1)
        writeIORef (invLoading inv) (Set.singleton ("bench-not-a-folder-" ++ show i))
  qry <- repsCapped k bump (rebuild lv)
  rowsRef <- newIORef (maybe [] id firstRows)
  -- read the rows back each rep so cmdsToRaws is a new thunk every time (one shared thunk
  -- would be forced by the first rep and cost nothing after)
  raws <- repsCapped k (pure ())
    (readIORef rowsRef >>= \rs -> evaluate (foldl' (\a r -> r `seq` a + 1) (0 :: Int) (cmdsToRaws rs)))
  -- per inventory change: a new map object (same content), so every memo misses
  chg <- repsCapped k (modifyIORef' (invNodes inv) (Map.map id)) (rebuild lv)
  gate <- Timeout.timeout capUs (evaluate (newRows inp == referenceRows inp))
  inpRef <- newIORef inp
  -- OLD: the oracle's rows, rebuilt from the inputs every time (master: every rebuild)
  old <- repsCapped k (pure ()) (readIORef inpRef >>= forceCmds . referenceRows)
  let verdict = case gate of
        Just True -> GatePass
        Just False -> GateFail
        Nothing -> GateCapped
      gateNote = case verdict of
        GatePass -> ""
        GateFail -> "   GATE FAIL: new /= oracle"
        GateCapped -> printf "   GATE not finished in %.0f s" capSec
      rowsShown = maybe "?" (show . length) firstRows
  printf "%-8d %-22s %7s | %16s %16s %16s | %16s | %16s%s\n" n (csName c) (rowsShown :: String)
    (cell k reb) (cell k qry) (cell k chg) (cell k raws) (cell k old) (gateNote :: String)
  hFlush stdout
  pure verdict

-- | The median of the completed reps (Nothing = none finished).
medianMs :: [Double] -> Maybe Double
medianMs ts = case sort ts of
  [] -> Nothing
  s -> Just (s !! (length s `div` 2))

medCell :: [Double] -> String
medCell ts = maybe (printf ">%.0fs" capSec) (printf "%.2f") (medianMs ts)

-- | [INV46] R3: the whole derived build (the session's first map; the guard over a carried alloc)
-- vs today's whole-map derivation (deriveInventoryView + buildInventoryIndex + the positional
-- table build), on the same map. Returns (fullDerived median, OLD median).
benchF :: Int -> Tree -> IO (Maybe Double, Maybe Double)
benchF n t = do
  let k = if n >= 50000 then 7 else 11
  performMajorGC
  ref <- newIORef (trNodes t)
  _ <- Timeout.timeout capUs (readIORef ref >>= \m -> evaluate (fullDerived m Seq.empty))
  full <- repsCapped k (pure ()) (readIORef ref >>= \m -> evaluate (fullDerived m Seq.empty))
  alloc <- readIORef ref >>= \m -> evaluate (dAlloc (fullDerived m Seq.empty))
  carried <- repsCapped k (pure ()) (readIORef ref >>= \m -> evaluate (fullDerivedFrom alloc m Seq.empty))
  old <- repsCapped k (pure ()) $ readIORef ref >>= \m -> do
    let ix = buildInventoryIndex m
        (_, _, c) = deriveInventoryView ix m
        (fr, errs) = buildInventoryActionFrame (allEntries m)
    _ <- evaluate ix
    _ <- evaluate c
    _ <- evaluate (inventoryActionFrameSize fr)
    evaluate (length errs)
  printf "-- F %d fullDerived %s ms | fullDerivedFrom (carried alloc = the guard) %s ms | OLD derive+index+table %s ms\n"
    n (cell k full) (cell k carried) (cell k old)
  hFlush stdout
  pure (medianMs full, medianMs old)

-- | [INV46] B: the panel's cost of ONE inventory change, case C0 (nothing open, no search, so the
-- step-4 search remainder is not paid). Each rep, untimed: the map goes back to the base and one
-- rebuild settles it, then the changed map (forced) is written; timed: one rebuild (refresh +
-- renderInventory). OLD = the same panel with invIncr = False (OPENGIRL_INV_INCR=0). The split is
-- the NEW path's pure parts on the same maps: the pointer diff, the whole step (diff included), the
-- search keys of the new view (buildSearchIndex: step 4's job), the C0 rows.
benchB :: Int -> Tree -> IO [(String, Maybe Double, Maybe Double)]
benchB n t = do
  let k = if n >= 50000 then 7 else 11
      base = trNodes t
      cofId = uuidOf 2 (length sysFolders - 1)   -- Current Outfit, the last system folder
      newItem j = mkItem ("Bench new item " ++ show j) (uuidOf 6 j) 5 j
      link j = InvEntryItem ("Bench link " ++ show j) (uuidOf 8 j) 24 24 (uuidOf 4 j) "" "" 0 0 0 "" 0
      renameFirst es = case es of
        (e@InvEntryItem{} : rest) -> e { ieName = ieName e ++ " (renamed)" } : rest
        _ -> es
      changes :: [(String, Map.Map String [InvEntry] -> Map.Map String [InvEntry])]
      changes =
        [ ("1 item into a 25-item folder", Map.adjust (newItem 1 :) (trFirstUser t))
        , ("1 item into Objects", Map.adjust (newItem 2 :) (trObjects t))
        , ("a rename", Map.adjust renameFirst (trFirstUser t))
        , ("a 200-item folder fetch", Map.insert (uuidOf 7 0) [ newItem (100 + j) | j <- [0 .. 199] ])
        , ("a 20-link batch into one bucket", Map.adjust ([ link j | j <- [0 .. 19] ] ++) cofId) ]
      forceIx = Map.foldl' (\a xs -> foldl' (\b x -> ixLowName x `seq` ixLowDesc x `seq` b + 1) a xs) (0 :: Int)
      inputsOf d = BrowseInputs
        { biNodes = dView d, biIndex = dIndex d, biRootKey = trRootKey t, biOpenFolders = Set.empty
        , biLoading = Set.empty, biActionFrame = dTable d, biWornState = emptyWornState, biSearchText = ""
        , biTypeFilter = -1, biSortMode = 0, biSortAsc = True }
  forM changes $ \(name, change) -> do
    let timeOn incr = do
          performMajorGC
          lv0 <- newLive t
          let lv = lv0 { lvInv = (lvInv lv0) { invIncr = incr } }
              inv = lvInv lv
          _ <- Timeout.timeout capUs (rebuild lv)
          repsCapped k (do writeIORef (invNodes inv) base
                           _ <- rebuild lv
                           changed <- evaluate (change base)
                           writeIORef (invNodes inv) changed)
                       (rebuild lv)
    oldT <- timeOn False
    newT <- timeOn True
    changed <- evaluate (change base)
    d0 <- evaluate (fullDerived base Seq.empty)
    inRef <- newIORef (base, changed, d0)
    diffT <- repsCapped k (pure ()) (readIORef inRef >>= \(b, c, _) -> evaluate (length (changedKeys b c)))
    derT <- repsCapped k (pure ()) (readIORef inRef >>= \(_, c, d) -> evaluate (fst (stepDerived d c (dRecent d))))
    d1 <- evaluate (fst (stepDerived d0 changed Seq.empty))
    dRef <- newIORef d1
    keysT <- repsCapped k (pure ()) (readIORef dRef >>= \d -> evaluate (forceIx (buildSearchIndex (dIndex d) (dView d))))
    si <- evaluate (buildSearchIndex (dIndex d1) (dView d1))
    _ <- evaluate (forceIx si)
    siRef <- newIORef si
    rowsT <- repsCapped k (pure ()) (do d <- readIORef dRef
                                        s <- readIORef siRef
                                        forceCmds (inventoryBrowseRows s (inputsOf d)))
    printf "-- B %d %s: OLD %s ms | NEW %s ms | split diff %s derived %s keys %s rows %s ms\n"
      n name (cell k oldT) (cell k newT) (medCell diffT) (medCell derT) (medCell keysT) (medCell rowsT)
    hFlush stdout
    pure (name, medianMs oldT, medianMs newT)

-- | Informational roll-up of the B / F lines (the RESULT reads the lines themselves).
printSummary :: [(Int, (Maybe Double, Maybe Double), [(String, Maybe Double, Maybe Double)])] -> IO ()
printSummary rows = forM_ rows $ \(n, (fullM, oldM), bs) -> do
  case (fullM, oldM) of
    (Just f, Just o) -> printf "-- R3 F %d: fullDerived %.2f <= OLD x 1.10 = %.2f -> %s\n" n f (o * 1.1) (metStr (f <= o * 1.1))
    _ -> printf "-- R3 F %d: not measured\n" n
  let worse = [ name | (name, Just o, Just w) <- bs, w > o ]
  printf "-- R3 B %d: changes with NEW median > OLD median: %s\n" n (if null worse then "none" else intercalate "; " worse)
  when (n == 50000) $ case [ (o, w) | (name, Just o, Just w) <- bs, name == "1 item into a 25-item folder" ] of
    ((o, w) : _) -> printf "-- LAND 50k 1 item into a 25-item folder: NEW %.2f <= OLD / 3 = %.2f -> %s\n" w (o / 3) (metStr (w <= o / 3))
    [] -> printf "-- LAND 50k: not measured\n"
  where
    metStr ok = if ok then "MET" else "NOT MET" :: String

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  -- every line reaches the file as it is printed (a block buffer hid 77f84824's 100k tree line)
  hSetBuffering stdout LineBuffering
  args <- getArgs
  ok <- case args of
    ["--check"] -> runChecks
    ("--bench" : rest) -> runBench (if null rest then [1000, 10000, 50000, 100000] else map read rest)
    _ -> do putStrLn "usage: inv-filter-bench --check | --bench [sizes]"; pure False
  if ok then exitSuccess else exitFailure
