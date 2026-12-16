{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
-- | [INV46 steps 1+2] The Inventory panel's derived state, updated per changed raw bucket instead of
-- rebuilt from the whole inventory on every new map (paper ITEM46_STEPS12_PAPER_r1.md B08D786E, Envy
-- GLANCE D0836F34). PURE: no IO here. PIN class of the callers: PIN_RENDER (render thread only).
--
-- 'changedKeys' is the pointer diff of two raw maps. Same subtree object -> skip; same root key ->
-- recurse both sides and compare the two values by pointer; otherwise split the old tree on the new
-- root key ('M.splitLookup' reuses the untouched subtrees, so the pointer test hits again lower down);
-- a 'MI.Tip' on one side = every key of the other side. The shape is
-- 'Viewer.LegacyReferenceDelta.snapshotDelta''s.
--
-- A pointer MISS only costs work (the bucket is re-derived and found equal); a pointer HIT is always
-- "unchanged" (the same heap object holds the same value). Every pointer compare is on a variable bound
-- by pattern, never on a field selection (12-06 samePtr rule: the primitive does not force, so a
-- selector thunk would never hit).
--
-- 'InvDerived' holds what the panel derives from the raw map: the view (== the view of
-- Panels.deriveInventoryView), the index (== 'buildInventoryIndex'), the row count, and the action
-- table. 'stepDerived' updates it per changed raw bucket; 'fullDerived' builds it whole (first map,
-- and the guard: more than 'derivedGuardLimit' changed keys).
--
-- Stable action IDs: every item / folder keeps ONE action ID for the session ('StableAlloc'; IDs are
-- never reused). One step's new targets get IDs in ASCENDING target order; the table is the
-- allocation restricted to the present targets (raw records + recent-only items).
module Viewer.InventoryDerived
  ( -- * The pointer diff
    changedKeys
  , changedKeysUpTo
  , derivedGuardLimit
    -- * Stable action IDs
  , StableAlloc(..)
  , emptyStableAlloc
  , fullStableTable
    -- * The derived state
  , Homes
  , InvDerived(..)
  , DerivedNeg(..)
  , fullDerived
  , fullDerivedFrom
  , stepDerived
  , stepDerivedWith
  , derivedDups
  , derivedWarnings
  , actionTargetOf
  ) where

import GHC.Exts (isTrue#, reallyUnsafePtrEquality#)
import qualified Data.Map.Strict as M
import qualified Data.Map.Internal as MI
import qualified Data.Set as S
import Data.Foldable (toList)
import Data.Sequence (Seq)
import Data.Word (Word32)
import Viewer.InventoryModel
  ( InvEntry(..), InventoryIndex(..), InventoryActionTarget(..), InventoryActionFrame(..)
  , InventoryActionRegistrationError(..), buildInventoryIndex )
import qualified Viewer.GUI.WidgetIds as W

-- | Same heap object (local copy of PanelState.samePtr: PanelState imports this module).
{-# INLINE same #-}
same :: a -> a -> Bool
same a b = isTrue# (reallyUnsafePtrEquality# a b)

-- | The raw keys whose bucket differs between @old@ and @new@ (present in one map only, or a value that
-- is not the same heap object), in ascending order. Lazy in its result: a caller that only needs to know
-- whether more than /n/ keys changed stops the walk early ('changedKeysUpTo').
{-# INLINE changedKeys #-}
changedKeys :: Ord k => M.Map k a -> M.Map k a -> [k]
changedKeys old0 new0 = go old0 new0 []
  where
    go !old !new acc
      | same old new = acc
    go MI.Tip new acc = M.foldrWithKey (\k _ r -> k : r) acc new
    go old MI.Tip acc = M.foldrWithKey (\k _ r -> k : r) acc old
    go old@(MI.Bin _ ko vo lo ro) (MI.Bin _ kn vn ln rn) acc
      | ko == kn = go lo ln (if same vo vn then go ro rn acc else kn : go ro rn acc)
      | otherwise =
          let (l, mv, r) = M.splitLookup kn old
              keep = case mv of
                Just v0 -> same v0 vn
                Nothing -> False
          in go l ln (if keep then go r rn acc else kn : go r rn acc)

-- | 'changedKeys' when at most @limit@ keys changed, else 'Nothing' (the caller then takes the full
-- build). Forces at most @limit + 1@ elements of the walk.
{-# INLINE changedKeysUpTo #-}
changedKeysUpTo :: Ord k => Int -> M.Map k a -> M.Map k a -> Maybe [k]
changedKeysUpTo limit old new =
  let ks = changedKeys old new
      over = not (null (drop limit ks))
  in if over then Nothing else Just (forceSpine ks)
  where
    forceSpine xs = length xs `seq` xs

-- | The guard: more changed raw keys than this for a map of @n@ buckets -> the full build (counted on
-- the live line). @max 32 (n / 8)@ (paper design item 2).
{-# INLINE derivedGuardLimit #-}
derivedGuardLimit :: Int -> Int
derivedGuardLimit n = max 32 (n `div` 8)

-- Stable action IDs ---------------------------------------------------------------------------------

-- | Every target given an action ID this session (IDs are never reused: a target that leaves and comes
-- back gets its own ID again), and the next free offset of each band ('W.invItemBase' /
-- 'W.invFolderBase', 'W.invItemSpan' / 'W.invFolderSpan' IDs each).
data StableAlloc = StableAlloc
  { saAlloc      :: !(M.Map InventoryActionTarget Word32)
  , saNextItem   :: !Word32
  , saNextFolder :: !Word32
  }
  deriving (Eq, Show)

{-# INLINE emptyStableAlloc #-}
emptyStableAlloc :: StableAlloc
emptyStableAlloc = StableAlloc M.empty 0 0

itemBase, itemSpan, folderBase, folderSpan :: Word32
itemBase = fromIntegral W.invItemBase
itemSpan = fromIntegral W.invItemSpan
folderBase = fromIntegral W.invFolderBase
folderSpan = fromIntegral W.invFolderSpan

-- | Give the targets IDs in list order (the caller passes only targets with no ID yet). A full band
-- gives the target no ID: it is returned (today's 'InventoryActionBandExhausted', the target gets no
-- button). No targets -> the SAME allocation object.
allocateTargets :: StableAlloc -> [InventoryActionTarget] -> (StableAlloc, [InventoryActionTarget])
allocateTargets a0 ts0 = go a0 [] ts0
  where
    go !a ex [] = (a, reverse ex)
    go !a ex (t : ts) = case t of
      InventoryItemAction _
        | saNextItem a >= itemSpan -> go a (t : ex) ts
        | otherwise -> go a { saAlloc = M.insert t (itemBase + saNextItem a) (saAlloc a)
                            , saNextItem = saNextItem a + 1 } ex ts
      InventoryFolderAction _
        | saNextFolder a >= folderSpan -> go a (t : ex) ts
        | otherwise -> go a { saAlloc = M.insert t (folderBase + saNextFolder a) (saAlloc a)
                            , saNextFolder = saNextFolder a + 1 } ex ts

isItemTarget :: InventoryActionTarget -> Bool
isItemTarget (InventoryItemAction _) = True
isItemTarget (InventoryFolderAction _) = False

-- | The table oracle: give every present target with no ID one (ascending target order), then the
-- table = the allocation restricted to the present targets. Returns the new allocation, the table and
-- the present targets left with no ID (full band). From an empty allocation the IDs follow ascending
-- target order in each band, so both directions build in linear time.
{-# INLINE fullStableTable #-}
fullStableTable
  :: StableAlloc -> S.Set InventoryActionTarget
  -> (StableAlloc, InventoryActionFrame, S.Set InventoryActionTarget)
fullStableTable a0 present
  | M.null (saAlloc a0)
  , (its, fts) <- S.spanAntitone isItemTarget present   -- items sort before folders
  , S.size its <= fromIntegral itemSpan
  , S.size fts <= fromIntegral folderSpan =
      let pairs = zip (S.toAscList its) [itemBase ..] ++ zip (S.toAscList fts) [folderBase ..]
          byTarget = M.fromDistinctAscList pairs
          byId = M.fromDistinctAscList [ (i, t) | (t, i) <- pairs ]
          a1 = StableAlloc byTarget (fromIntegral (S.size its)) (fromIntegral (S.size fts))
      in (a1, InventoryActionFrame byId byTarget, S.empty)
  | otherwise =
      let (a1, ex) = allocateTargets a0 [ t | t <- S.toAscList present, M.notMember t (saAlloc a0) ]
          byTarget = M.restrictKeys (saAlloc a1) present
          byId = M.fromList [ (i, t) | (t, i) <- M.toAscList byTarget ]
      in (a1, InventoryActionFrame byId byTarget, S.fromList ex)

-- The derived state -----------------------------------------------------------------------------------

-- | Raw record id -> (raw bucket key -> records with that id in that bucket), one map per kind. Never
-- holds an empty inner map.
type Homes = M.Map String (M.Map String Int)

-- | The panel's derived state for one raw map + recent list. Every field strict; built only by
-- 'fullDerivedFrom' / 'stepDerivedWith'.
data InvDerived = InvDerived
  { dNodes       :: !(M.Map String [InvEntry])          -- ^ the raw map this is current for
  , dRecent      :: !(Seq InvEntry)                     -- ^ the recent list this is current for
  , dItemHomes   :: !Homes                              -- ^ item records per id and bucket
  , dFolderHomes :: !Homes                              -- ^ folder records per id and bucket
  , dView        :: !(M.Map String [InvEntry])          -- ^ == the view of Panels.deriveInventoryView
  , dIndex       :: !InventoryIndex                     -- ^ == 'buildInventoryIndex' dNodes
  , dCount       :: !Int                                -- ^ rows in dView
  , dRecentOnly  :: !(M.Map InventoryActionTarget Int)  -- ^ recent targets with no raw record -> recent records
  , dAlloc       :: !StableAlloc
  , dTable       :: !InventoryActionFrame               -- ^ dAlloc restricted to the present targets
  , dExhausted   :: !(S.Set InventoryActionTarget)      -- ^ present targets with no ID (full band)
  , dDups        :: !(M.Map InventoryActionTarget Int)  -- ^ raw targets with more than one record -> records
  }

-- | The NEG variants (inv-filter-bench N1 / N3 / N6 / N7 / N8): each breaks one design claim, and R /
-- P must FAIL under it. 'NegNone' is the shipped code.
data DerivedNeg
  = NegNone
  | NegSkipOldHome       -- ^ N1: a moved home re-filters only its new bucket
  | NegAllocListOrder    -- ^ N3: one step's new targets get IDs in list order, not ascending
  | NegDiffDropsDeleted  -- ^ N6: the diff drops keys present only in the old map
  | NegTableKeepsAbsent  -- ^ N7: a target that left keeps its table entry
  | NegFreshOnNoChange   -- ^ N8: zero changed keys still builds fresh view / table objects
  deriving (Eq, Show)

recordIdOf :: InvEntry -> String
recordIdOf InvEntryItem{ieItemId = iid} = iid
recordIdOf InvEntryFolder{ieFolderId = fid} = fid

-- | The action target of a raw record.
{-# INLINE actionTargetOf #-}
actionTargetOf :: InvEntry -> InventoryActionTarget
actionTargetOf InvEntryItem{ieItemId = iid} = InventoryItemAction iid
actionTargetOf InvEntryFolder{ieFolderId = fid} = InventoryFolderAction fid

-- | The view home of a record id: the smallest raw key holding a record with that id, of either kind
-- (deriveInventoryView keys its home map on the id string alone).
minHome :: Homes -> Homes -> String -> Maybe String
minHome ih fh rid = case (M.lookup rid ih, M.lookup rid fh) of
  (Nothing, Nothing) -> Nothing
  (Just a, Nothing) -> minKey a
  (Nothing, Just b) -> minKey b
  (Just a, Just b) -> min <$> minKey a <*> minKey b
  where
    minKey m = fst <$> M.lookupMin m

forceList :: [a] -> [a]
forceList xs = length xs `seq` xs

-- | The first record (list order) of each wanted id in one bucket, in ONE pass; stops once every
-- wanted id is found. @idOf@ picks the kind (an item id and a folder id may be the same string).
firstsOf :: (InvEntry -> Maybe String) -> S.Set String -> [InvEntry] -> M.Map String InvEntry
firstsOf idOf wanted = go M.empty
  where
    total = S.size wanted
    go !acc [] = acc
    go !acc (e : es)
      | M.size acc == total = acc
      | Just rid <- idOf e, S.member rid wanted, M.notMember rid acc = go (M.insert rid e acc) es
      | otherwise = go acc es

-- | One view bucket: every record of the raw bucket whose home is this bucket (all copies kept, as
-- deriveInventoryView does). Spine forced, so no filter thunk keeps an old map alive.
viewBucket :: Homes -> Homes -> String -> [InvEntry] -> [InvEntry]
viewBucket ih fh k es = forceList [ e | e <- es, minHome ih fh (recordIdOf e) == Just k ]

-- | Records per id in one raw bucket: (items, folders).
bucketCounts :: [InvEntry] -> (M.Map String Int, M.Map String Int)
bucketCounts = foldl' step (M.empty, M.empty)
  where
    step (!is, !fs) InvEntryItem{ieItemId = iid} = (M.insertWith (+) iid 1 is, fs)
    step (!is, !fs) InvEntryFolder{ieFolderId = fid} = (is, M.insertWith (+) fid 1 fs)

-- | Set the record count of @rid@ in bucket @k@ (0 = remove).
setHome :: String -> String -> Int -> Homes -> Homes
setHome k rid n = M.alter f rid
  where
    f Nothing
      | n <= 0 = Nothing
      | otherwise = Just (M.singleton k n)
    f (Just hs) =
      let hs' = if n <= 0 then M.delete k hs else M.insert k n hs
      in if M.null hs' then Nothing else Just hs'

-- | Bucket @k@ went from the old counts to the new counts.
applyCounts :: String -> M.Map String Int -> M.Map String Int -> Homes -> Homes
applyCounts k co cn h0 = foldl' upd h0 (S.toList (S.union (M.keysSet co) (M.keysSet cn)))
  where
    upd h rid =
      let o = M.findWithDefault 0 rid co
          n = M.findWithDefault 0 rid cn
      in if o == n then h else setHome k rid n h

rawPresent :: Homes -> Homes -> InventoryActionTarget -> Bool
rawPresent ih _ (InventoryItemAction i) = M.member i ih
rawPresent _ fh (InventoryFolderAction f) = M.member f fh

-- | Recent targets with no raw record -> how many recent records name them.
recentOnlyOf :: Homes -> Homes -> Seq InvEntry -> M.Map InventoryActionTarget Int
recentOnlyOf ih fh recent = M.fromListWith (+)
  [ (t, 1) | e <- toList recent, let t = actionTargetOf e, not (rawPresent ih fh t) ]

homesDups :: (String -> InventoryActionTarget) -> Homes -> M.Map InventoryActionTarget Int
homesDups mk h = M.mapKeysMonotonic mk (M.mapMaybe more h)
  where
    more hs = let n = sum hs in if n > 1 then Just n else Nothing

-- | Every present target with more than one record (raw + recent-only) -> its record count.
{-# INLINE derivedDups #-}
derivedDups :: InvDerived -> M.Map InventoryActionTarget Int
derivedDups d = M.union (dDups d) (M.filter (> 1) (dRecentOnly d))

-- | Today's identity warning set: one line per duplicated target (one ID, no slot spent) and per
-- target left with no ID by a full band. The caller logs only lines not in its previous set.
{-# INLINE derivedWarnings #-}
derivedWarnings :: InvDerived -> S.Set String
derivedWarnings d = S.fromList $
     [ "[InventoryIdentity] duplicate action target (" ++ show n ++ " records, one ID): " ++ show t
     | (t, n) <- M.toList (derivedDups d) ]
  ++ [ "[InventoryIdentity] " ++ show (InventoryActionBandExhausted t) | t <- S.toList (dExhausted d) ]

-- | The whole build, from an empty allocation (the first map of the session).
{-# INLINE fullDerived #-}
fullDerived :: M.Map String [InvEntry] -> Seq InvEntry -> InvDerived
fullDerived = fullDerivedFrom emptyStableAlloc

-- | The whole build over a previous allocation (the guard path: IDs stay stable through it).
{-# INLINE fullDerivedFrom #-}
fullDerivedFrom :: StableAlloc -> M.Map String [InvEntry] -> Seq InvEntry -> InvDerived
fullDerivedFrom a0 nodes recent =
  let ih = M.fromListWith (M.unionWith (+))
             [ (iid, M.singleton k 1) | (k, es) <- M.toAscList nodes, InvEntryItem{ieItemId = iid} <- es ]
      fh = M.fromListWith (M.unionWith (+))
             [ (fid, M.singleton k 1) | (k, es) <- M.toAscList nodes, InvEntryFolder{ieFolderId = fid} <- es ]
      view = M.mapWithKey (viewBucket ih fh) nodes
      count = M.foldl' (\n es -> n + length es) 0 view
      ro = recentOnlyOf ih fh recent
      present = S.union
        (S.fromDistinctAscList (map InventoryItemAction (M.keys ih) ++ map InventoryFolderAction (M.keys fh)))
        (M.keysSet ro)
      (a1, table, ex) = fullStableTable a0 present
      dups = M.union (homesDups InventoryItemAction ih) (homesDups InventoryFolderAction fh)
  in InvDerived
       { dNodes = nodes, dRecent = recent, dItemHomes = ih, dFolderHomes = fh, dView = view
       , dIndex = buildInventoryIndex nodes, dCount = count, dRecentOnly = ro, dAlloc = a1
       , dTable = table, dExhausted = ex, dDups = dups }

-- | One step to a new raw map + recent list. Returns the new state and @Just keys@ (the changed raw
-- keys of an incremental step) or 'Nothing' (the guard took the full build). Same map and same recent
-- list -> the SAME state.
{-# INLINE stepDerived #-}
stepDerived :: InvDerived -> M.Map String [InvEntry] -> Seq InvEntry -> (InvDerived, Maybe Int)
stepDerived = stepDerivedWith NegNone

-- | 'stepDerived' with a NEG variant (bench only; 'NegNone' is the shipped code).
{-# INLINE stepDerivedWith #-}
stepDerivedWith
  :: DerivedNeg -> InvDerived -> M.Map String [InvEntry] -> Seq InvEntry -> (InvDerived, Maybe Int)
stepDerivedWith neg d !nodes1 !recent1 = case d of
  InvDerived{ dNodes = nodes0, dRecent = recent0, dItemHomes = ih0, dFolderHomes = fh0
            , dView = view0, dIndex = index0, dCount = count0, dRecentOnly = ro0
            , dAlloc = a0, dTable = table0, dExhausted = ex0, dDups = dups0 }
    | same nodes0 nodes1 && same recent0 recent1 -> (d, Just 0)
    | otherwise -> case changedKeysUpTo (derivedGuardLimit (M.size nodes1)) nodes0 nodes1 of
        Nothing -> (fullDerivedFrom a0 nodes1 recent1, Nothing)
        Just ks0 ->
          let ks | neg == NegDiffDropsDeleted = filter (`M.member` nodes1) ks0
                 | otherwise = ks0
              noChange = null ks
              freshN8 = neg == NegFreshOnNoChange && noChange
              changes = [ (k, M.findWithDefault [] k nodes0, M.findWithDefault [] k nodes1) | k <- ks ]

              -- 1. the homes maps, and the ids each changed bucket held before or holds now
              homesStep (!ih, !fh, !ai, !af) (k, o, n) =
                let (oi, of') = bucketCounts o
                    (ni, nf) = bucketCounts n
                in ( applyCounts k oi ni ih, applyCounts k of' nf fh
                   , S.unions [ai, M.keysSet oi, M.keysSet ni]
                   , S.unions [af, M.keysSet of', M.keysSet nf] )
              (ih1, fh1, affI, affF) = foldl' homesStep (ih0, fh0, S.empty, S.empty) changes

              -- 2. the re-filter set: the changed keys + the old and new home of every id whose home moved
              moved = [ (h0, h1)
                      | rid <- S.toList (S.union affI affF)
                      , let h0 = minHome ih0 fh0 rid
                      , let h1 = minHome ih1 fh1 rid
                      , h0 /= h1 ]
              movedHomes = concat
                [ [ h | neg /= NegSkipOldHome, Just h <- [h0] ] ++ [ h | Just h <- [h1] ] | (h0, h1) <- moved ]
              refilter = S.union (S.fromList ks) (S.fromList movedHomes)

              -- 3. the view and the row count
              oldLen r = maybe 0 length (M.lookup r view0)
              viewStep (!v, !c) r = case M.lookup r nodes1 of
                Nothing -> (M.delete r v, c - oldLen r)
                Just es -> let nb = viewBucket ih1 fh1 r es
                           in (M.insert r nb v, c - oldLen r + length nb)
              (view1, count1)
                | freshN8 = (fresh view0, count0)
                | otherwise = S.foldl' viewStep (view0, count0) refilter

              -- 4. the index: per affected id, its first record in its smallest home bucket of that kind.
              --    ONE pass per home bucket for all of its affected ids. (One pass per id was O(k^2) on a
              --    changed bucket of k records: 1 item into the 10,000-item Objects took 1.6 s at 50k.)
              fixIndex idOf h m aff =
                let wanted = M.fromListWith S.union
                      [ (k, S.singleton rid) | rid <- S.toList aff, Just (k, _) <- [M.lookup rid h >>= M.lookupMin] ]
                    found = M.foldlWithKey'
                      (\acc k ids -> M.union acc (firstsOf idOf ids (M.findWithDefault [] k nodes1))) M.empty wanted
                in M.union found (M.withoutKeys m aff)
              itemIdOf InvEntryItem{ieItemId = iid} = Just iid
              itemIdOf _ = Nothing
              folderIdOf InvEntryFolder{ieFolderId = fid} = Just fid
              folderIdOf _ = Nothing
              index1
                | S.null affI && S.null affF = index0
                | otherwise = InventoryIndex
                    { iiItems = fixIndex itemIdOf ih1 (iiItems index0) affI
                    , iiFolders = fixIndex folderIdOf fh1 (iiFolders index0) affF }

              -- 5. presence, the allocation and the table: only targets whose presence changed
              ro1' = recentOnlyOf ih1 fh1 recent1
              ro1 = if ro1' == ro0 then ro0 else ro1'
              candidates = S.unions
                [ S.fromList (map InventoryItemAction (S.toList affI))
                , S.fromList (map InventoryFolderAction (S.toList affF))
                , M.keysSet ro0, M.keysSet ro1 ]
              wasPresent t = rawPresent ih0 fh0 t || M.member t ro0
              isPresent t = rawPresent ih1 fh1 t || M.member t ro1
              onTs = [ t | t <- S.toAscList candidates, isPresent t, not (wasPresent t) ]
              offTs = [ t | t <- S.toAscList candidates, wasPresent t, not (isPresent t) ]
              allocOrder
                | neg == NegAllocListOrder =
                    let onSet = S.fromList onTs
                    in filter (`S.member` onSet) (nubOrd ([ actionTargetOf e | (_, _, n) <- changes, e <- n ]
                                                          ++ map actionTargetOf (toList recent1)))
                | otherwise = onTs
              (a1, exNew) = allocateTargets a0 [ t | t <- allocOrder, M.notMember t (saAlloc a0) ]
              addT fr@(InventoryActionFrame bi bt) t = case M.lookup t (saAlloc a1) of
                Just i -> InventoryActionFrame (M.insert i t bi) (M.insert t i bt)
                Nothing -> fr
              delT fr@(InventoryActionFrame bi bt) t = case M.lookup t bt of
                Just i -> InventoryActionFrame (M.delete i bi) (M.delete t bt)
                Nothing -> fr
              table1
                | freshN8 = case table0 of InventoryActionFrame bi bt -> InventoryActionFrame (fresh bi) (fresh bt)
                | null onTs && null offTs = table0
                | neg == NegTableKeepsAbsent = foldl' addT table0 onTs
                | otherwise = foldl' delT (foldl' addT table0 onTs) offTs
              ex1 | null offTs && null exNew = ex0
                  | otherwise = S.union (foldl' (flip S.delete) ex0 offTs) (S.fromList exNew)

              -- 6. the duplicates: per affected id, its record count
              dupFix mk h m rid = case M.lookup rid h of
                Just hs | n <- sum hs, n > 1 -> M.insert (mk rid) n m
                _ -> M.delete (mk rid) m
              dups1 = S.foldl' (dupFix InventoryFolderAction fh1)
                        (S.foldl' (dupFix InventoryItemAction ih1) dups0 affI) affF
          in ( InvDerived
                 { dNodes = nodes1, dRecent = recent1, dItemHomes = ih1, dFolderHomes = fh1
                 , dView = view1, dIndex = index1, dCount = count1, dRecentOnly = ro1, dAlloc = a1
                 , dTable = table1, dExhausted = ex1, dDups = dups1 }
             , Just (length ks) )
  where
    fresh :: M.Map k v -> M.Map k v
    fresh m = M.fromDistinctAscList (M.toAscList m)
    nubOrd :: Ord a => [a] -> [a]
    nubOrd = go S.empty
      where
        go _ [] = []
        go seen (x : xs)
          | S.member x seen = go seen xs
          | otherwise = x : go (S.insert x seen) xs
