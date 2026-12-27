-- | lane-OUTFIT QC (2026-11-04): the pure parts of server outfits + inventory W4
-- ('Viewer.OutfitStore'), with a negative control. Exit 1 on any failure.
--
--   1. A Save writes exactly the COF's item-link targets, each once; folder links
--      (25) and links outside the COF are never saved.
--   2. A failed COF read, or a COF with no item links, writes nothing.
--   3. The Save target rule: no outfit with that exact name -> new; one -> that
--      folder; two or more -> refused. An Update needs its folder still listed.
--   4. The once-per-account import never plans an unresolved id, a name the
--      server already has, or a name already imported for this account.
--   5. The move guard (Delete = move to Trash, Cut / Paste here): our own
--      entries only, nothing worn, nothing in the COF, no system folder, no folder
--      into itself; an ordinary item or an outfit folder may go to Trash.
--   5c. (review F3) A folder is refused while it, or any folder under it, hasn't
--      loaded; the same folders loaded may go.
--   NEGCTL 5c: master's guard (blind to loading: as if every folder had loaded) fails 5c.
--   5d. (review F4) With no type-48 folder, the My Outfits fallback never picks the
--      Trash (it holds deleted outfits); an untyped "My Outfits" beside it wins.
--   NEGCTL 5d: master's fallback (any parent of a type-47 folder) fails 5d.
--   NEGCTL: master's local Save (outfits.txt only: zero server records) fails 1.
--   6. (A1) The item menu's Teleport / Play follow the RESOLVED asset type: a link
--      acts with its TARGET's asset id, a broken link or a gesture gets nothing,
--      and the wire inventory type plays no part.
--   6b. A null or unparsable asset id is never sent (null LandmarkID = go home).
--   NEGCTL A1: master's 13013 (no handler: never an action) fails 6.
--   7. (lane-DEVTOOLS, Paper C) The Received row's last-owner note, from a parsed fetch reply:
--      null / absent / = owner (us) -> none; = creator and a third party -> "last owner: <name>",
--      the bare id until the name reply lands. last_owner_id comes as a <string> (and as a uuid).
--   NEGCTL 7: master (never a last-owner note) fails 7; a note that ignores our own id fails 7.
--   8. (lane-HUNTH, INV-4) Give: a link offers its TARGET (id and type), never itself; a link to a
--      folder, a broken link, a no-transfer item and a no-copy item we wear are refused with a reason;
--      a no-copy item is asked about as the only one; no permissions read yet = no answer yet.
--   8b. (A6) The person is fixed by id when the window opens: whatever the radar list does next, a
--      click on a row picks the person that row shows.
--   8c. The question names the item and the person, and says what a no-copy gift costs; a person whose
--      name is still an id has no name to ask with; a row past the end picks nobody.
--   NEGCTL 8: master's Give (the clicked row as it is, no warning) fails 8.
--   NEGCTL 8b: master's pick (the row's place in the list as it is by then) fails 8b.
module Main (main) where

import qualified OpenGirl.Env
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Bits (testBit)
import Data.Char (toLower)
import Data.Either (isLeft)
import Data.Maybe (fromJust, isJust, isNothing, listToMaybe)
import Data.Word (Word32)
import System.Exit (exitFailure, exitSuccess)
import Test.QuickCheck
import Text.Printf (printf)

import LLCommon.UUID (LLUUID, uuidFromString, uuidToString)
import Viewer.Inventory (InventoryItem(..), fetchReplyFor)
import LLCommon.LLSD (LLSD(..), llsdMap, llsdArray)
import Viewer.InventoryModel (InvEntry(..), ItemPlayAction(..), itemPlayAction, sendableAssetId, buildInventoryIndex,
                              findMyOutfitsFolder, invItemEntry, receivedLastOwnerLabel,
                              InventoryIndex, WornState, emptyWornState, markWornPending,
                              ItemGive(..), itemGive, GivePending(..), givePick, giveName, giveQuestion)
import Viewer.CofWriter (TreeRec(..), BatchTarget(..), NewLink(..))
import Viewer.OutfitStore

u :: Int -> LLUUID
u n = fromJust (uuidFromString (printf "00000000-0000-0000-0000-%012x" n))

us :: Int -> String
us = uuidToString . u

item :: String -> Int -> Int -> Int -> Int -> Int -> InventoryItem
item name iid aid parent ty invTy = InventoryItem
  { iiName = name, iiItemId = u iid, iiAssetId = u aid, iiParentId = u parent
  , iiType = ty, iiInvType = invTy, iiFlags = 0, iiDesc = ""
  , iiCreatorId = u 0, iiOwnerId = u 0, iiGroupId = u 0, iiCreatedAt = 0
  , iiPermBase = 0, iiPermOwner = 0, iiPermGroup = 0, iiPermEvery = 0, iiPermNext = 0
  , iiSaleType = 0, iiSalePrice = 0, iiLastOwnerId = u 0 }

cofId :: LLUUID
cofId = u 1

-- | A fresh COF read: the COF's links (some to the same item twice), folder
-- links, links in another folder, and (sometimes) the inlined base items.
-- Returns the reply and the set of item ids a Save must write.
genCofRead :: Gen ([InventoryItem], Set.Set String)
genCofRead = do
  nBase <- choose (0, 12)
  let kinds = [(5, 18), (13, 18), (6, 6)]
      bases = [ item ("base" ++ show i) (100 + i) (5000 + i) 2 t it
              | i <- [1 .. nBase], let (t, it) = kinds !! (i `mod` 3) ]
  linked <- sublistOf bases
  dupes <- sublistOf linked
  nFolderLinks <- choose (0, 2)
  stray <- sublistOf bases
  inline <- arbitrary
  let links = [ (item "link" (1000 + k) (100 + n) 1 24 (iiInvType b)) { iiDesc = "@" ++ show (400 + k) }
              | (k, b) <- zip [0 ..] (linked ++ dupes), let n = baseNo b ]
      folderLinks = [ item "flink" (2000 + k) 3 1 25 8 | k <- [1 .. nFolderLinks] ]
      strayLinks = [ item "stray" (3000 + k) (100 + baseNo b) 4 24 18 | (k, b) <- zip [0 ..] stray ]
      baseNo b = read (drop 4 (iiName b)) :: Int
  reply <- shuffle (links ++ folderLinks ++ strayLinks ++ (if inline then bases else []))
  pure (reply, Set.fromList [ us (100 + baseNo b) | b <- linked ])

-- 1 + NEGCTL
planWritesLinkTargets :: (LLUUID -> Either String [InventoryItem] -> Either String [NewLink]) -> Property
planWritesLinkTargets plan = forAll genCofRead $ \(reply, want) ->
  case plan cofId (Right reply) of
    Left _ -> property (Set.null want)
    Right ts ->
      let got = map (uuidToString . nlTarget) ts
      in counterexample (show (got, Set.toList want)) $
           not (Set.null want) && Set.fromList got == want && length got == Set.size want

-- 1b + NEGCTL. Which shirt lies over which stands in the description of the link ("@" and a number). Of two links to one
-- item the first counts.
planKeepsLayers :: (LLUUID -> Either String [InventoryItem] -> Either String [NewLink]) -> Property
planKeepsLayers plan = forAll genCofRead $ \(reply, _) ->
  let layer t = listToMaybe [ iiDesc l | l <- reply, iiType l == 24, iiParentId l == cofId, iiAssetId l == t ]
      got = either (const []) id (plan cofId (Right reply))
  in counterexample (show got) (map (Just . nlDesc) got == map (layer . nlTarget) got)

-- | Master's Save wrote every link with an empty description.
masterNoLayers :: LLUUID -> Either String [InventoryItem] -> Either String [NewLink]
masterNoLayers cof = fmap (map (\l -> l { nlDesc = "" })) . savePlan cof

-- | Master's Save wrote outfits.txt and nothing to the server.
masterLocalSavePlan :: LLUUID -> Either String [InventoryItem] -> Either String [NewLink]
masterLocalSavePlan _ _ = Right []

-- 2
failedReadWritesNothing :: Property
failedReadWritesNothing = forAll (elements ["timeout", "HTTP 500", "no entry for the folder"]) $ \why ->
  isLeft (savePlan cofId (Left why)) && isLeft (savePlan cofId (Right []))

-- 3
genRows :: Gen [(String, String)]
genRows = do
  n <- choose (0, 6)
  mapM (\i -> (,) (us (700 + i)) <$> elements ["Red", "red", "Party", "Gym"]) [1 .. n]

saveTargetRule :: Property
saveTargetRule = forAll genRows $ \rows ->
  forAll (elements ["Red", "red", "Party", "Gym", "Beach"]) $ \name ->
    let same = [ fid | (fid, n) <- rows, n == name ]
        byName = case (same, pickSaveTarget (Left name) rows) of
          ([], Right (SaveNew n)) -> n == name
          ([fid], Right (SaveInto f)) -> uuidToString f == fid
          (_ : _ : _, Left _) -> True
          _ -> False
        update = forAll (elements (us 799 : map fst rows)) $ \fid ->
          case pickSaveTarget (Right fid) rows of
            Right (SaveInto f) -> uuidToString f == fid && fid `elem` map fst rows
            Left _ -> fid `notElem` map fst rows
            _ -> False
    in counterexample (show (rows, name)) (byName .&&. update)

-- 4
genImport :: Gen (Map.Map String TreeRec, Set.Set String, Set.Set String, [(String, [String])])
genImport = do
  owned <- sublistOf [1 .. 20 :: Int]
  linksTo <- sublistOf owned
  let tree = Map.fromList $
               [ (us (300 + i), TreeRec 5 18 "" ("item" ++ show i)) | i <- owned ]
            ++ [ (us (400 + i), TreeRec 24 18 (us (300 + i)) ("link" ++ show i)) | i <- linksTo ]
      names = ["Red", "Party", "Gym", "Beach", "Club"]
  server <- Set.fromList <$> sublistOf names
  done <- Set.fromList <$> sublistOf names
  outfits <- mapM (\nm -> do
                     ids <- listOf (elements ([ us (300 + i) | i <- [1 .. 25] ] ++ [ us (400 + i) | i <- [1 .. 25] ]))
                     pure (nm, ids)) names
  pure (tree, server, done, outfits)

-- | TreeRec has no Show (product type); the counterexample prints its fields.
showImport :: (Map.Map String TreeRec, Set.Set String, Set.Set String, [(String, [String])]) -> String
showImport (tree, server, done, outfits) =
  show ([ (k, trAssetType r, trAssetId r) | (k, r) <- Map.toList tree ], server, done, outfits)

importPlansOnlyResolvable :: Property
importPlansOnlyResolvable = forAllShow genImport showImport $ \(tree, server, done, outfits) ->
  let look i = Map.lookup i tree
      plan = importCandidates look server done outfits
  in counterexample (show [ (n, map (uuidToString . btId) ts) | (n, ts) <- plan ]) $
       all (\(n, ts) -> not (Set.member n server) && not (Set.member n done) && not (null ts)
                        && all (\t -> isJust (look (uuidToString (btId t)))) ts) plan

-- 5: one fixture tree, every case written down.
fixture :: MoveCtx
fixture = MoveCtx nodes "root" (Just "cof") (Set.fromList ["wis", "shirtw"]) (Map.keysSet nodes)
  where
    folder n f t = InvEntryFolder n f t
    it n i = InvEntryItem n i 5 18 ("a-" ++ i) "" "" 0 0 0 "" 0
    nodes = Map.fromList
      [ ("top", [folder "My Inventory" "root" 8, folder "Library" "lib" 8])
      , ("root", [ folder "Clothing" "clo" 5, folder "Mine" "mine" (-1), folder "Trash" "trash" 14
                 , folder "Current Outfit" "cof" 46, folder "My Outfits" "myo" 48 ])
      , ("mine", [folder "Sub" "sub" (-1), it "shirt" "shirt", it "worn shirt" "shirtw"])
      , ("sub", [folder "Deep" "deep" (-1), it "worn in sub" "wis"])
      , ("deep", [])
      , ("cof", [InvEntryItem "cof link" "cofl" 24 18 "shirtw" "" "" 0 0 0 "" 0])
      , ("lib", [it "library item" "libitem"])
      , ("myo", [folder "Outfit 1" "of1" 47])
      , ("of1", [InvEntryItem "outfit link" "ofl" 24 18 "shirt" "" "" 0 0 0 "" 0])
      , ("trash", [])
      ]

entryOf :: String -> InvEntry
entryOf i = head [ e | es <- Map.elems (mcNodes fixture), e <- es, key e == i ]
  where key InvEntryFolder{ieFolderId = f} = f
        key InvEntryItem{ieItemId = k} = k

moveGuardCases :: [(String, String, Bool)]   -- (entry, target, allowed)
moveGuardCases =
  [ ("shirt", "trash", True)     -- positive control: an ordinary item to Trash
  , ("shirt", "sub", True)       -- an ordinary move
  , ("deep", "trash", True)      -- an empty folder
  , ("of1", "trash", True)       -- an outfit folder (Delete outfit)
  , ("ofl", "trash", True)       -- a link inside an outfit (not the COF)
  , ("libitem", "trash", False)  -- the Library
  , ("cofl", "trash", False)     -- in the COF: that is Take Off
  , ("shirtw", "trash", False)   -- worn
  , ("sub", "trash", False)      -- holds a worn item
  , ("mine", "sub", False)       -- into its own descendant
  , ("mine", "mine", False)      -- into itself
  , ("clo", "trash", False)      -- a system folder
  , ("trash", "mine", False)     -- a system folder
  , ("shirt", "cof", False)      -- into the COF
  , ("shirt", "lib", False)      -- into the Library
  , ("shirt", "mine", False)     -- already there
  , ("shirt", "nowhere", False)  -- not a folder we know
  ]

moveGuard :: Property
moveGuard = conjoin
  [ counterexample (e ++ " -> " ++ t ++ ": " ++ show r) (isNothing r == allowed)
  | (e, t, allowed) <- moveGuardCases, let r = moveRefusal fixture (entryOf e) t ]

-- 5b: a folder chain of random depth never moves into its own subtree.
noFolderIntoOwnSubtree :: Property
noFolderIntoOwnSubtree = forAll (choose (1, 8 :: Int)) $ \depth ->
  forAll (choose (0, depth)) $ \i ->
    forAll (choose (i, depth)) $ \j ->
      let name k = "f" ++ show k
          nodes = Map.fromList $ ("top", [InvEntryFolder "root" "root" 8])
                    : ("root", [InvEntryFolder (name 0) (name 0) (-1)])
                    : [ (name k, [InvEntryFolder (name (k + 1)) (name (k + 1)) (-1)]) | k <- [0 .. depth - 1] ]
          mc = MoveCtx nodes "root" Nothing Set.empty (Map.keysSet nodes)
      in isJust (moveRefusal mc (InvEntryFolder (name i) (name i) (-1)) (name j))

-- 5c (review F3): a folder is refused while it, or any folder under it, hasn't
-- loaded (a worn item in it would be unseen); the same folders loaded may go.
-- @view@ = what the guard is given (the product: the real loaded set).
notLoadedRefused :: (MoveCtx -> MoveCtx) -> Property
notLoadedRefused view = conjoin
  [ counterexample "deep loaded -> allowed" (allowed fixture "deep")
  , counterexample "deep not loaded -> refused" (not (allowed (unload "deep" fixture) "deep"))
  , counterexample "sub (nothing worn) loaded -> allowed" (allowed noWorn "sub")
  , counterexample "sub (nothing worn), deep not loaded -> refused" (not (allowed (unload "deep" noWorn) "sub"))
  ]
  where
    allowed mc e = isNothing (moveRefusal (view mc) (entryOf e) "trash")
    unload f mc = mc { mcFetched = Set.delete f (mcFetched mc) }
    noWorn = fixture { mcWorn = Set.empty }

-- | Master (a0c563bd5) never looked at what had loaded: as if every folder had.
masterLoadView :: MoveCtx -> MoveCtx
masterLoadView mc = mc { mcFetched = Map.keysSet (mcNodes mc) }

-- 5d (review F4): no type-48 folder anywhere. "a-trash" sorts before "m-mine",
-- so a fallback that takes any parent of a type-47 folder lands on the Trash.
myOutfitsNotTrash :: (Map.Map String [InvEntry] -> Maybe String) -> Property
myOutfitsNotTrash pick = conjoin
  [ counterexample "only outfit folder sits under Trash -> not the Trash" (pick trashOnly /= Just "a-trash")
  , counterexample "untyped My Outfits beside it -> My Outfits" (pick withMine == Just "m-mine")
  ]
  where
    trashOnly = Map.fromList
      [ ("root", [InvEntryFolder "Trash" "a-trash" 14])
      , ("a-trash", [InvEntryFolder "old look" "o1" 47]) ]
    withMine = Map.insert "root" [InvEntryFolder "Trash" "a-trash" 14, InvEntryFolder "My Outfits" "m-mine" (-1)]
             $ Map.insert "m-mine" [InvEntryFolder "look" "o2" 47] trashOnly

-- | Master (a0c563bd5): the type-47 fallback took any parent, the Trash included.
masterFindMyOutfits :: Map.Map String [InvEntry] -> Maybe String
masterFindMyOutfits nodes = listToMaybe $
     [ fid | es <- Map.elems nodes, InvEntryFolder _ fid t <- es, t == 48 ]
  ++ [ parent
     | (parent, es) <- Map.toAscList nodes
     , any (\e -> case e of InvEntryFolder _ _ t -> t == 47; _ -> False) es ]
  ++ [ fid | es <- Map.elems nodes, InvEntryFolder nm fid _ <- es
           , map toLower nm == "my outfits" ]

-- 6 (A1): (asset type, the row is a link?, its target is loaded?, wire inv type)
genPlayCase :: Gen (Int, Bool, Bool, Int)
genPlayCase = (,,,) <$> elements [0, 1, 3, 5, 6, 7, 10, 13, 20, 21] <*> arbitrary <*> arbitrary <*> choose (0, 25)

expectedPlay :: Int -> String -> Maybe ItemPlayAction
expectedPlay 3 a = Just (PlayTeleport a)
expectedPlay 20 a = Just (PlayAnimation a)
expectedPlay 1 a = Just (PlaySound a)
expectedPlay _ _ = Nothing

playFollowsResolvedType :: (Map.Map String [InvEntry] -> InvEntry -> Maybe ItemPlayAction) -> Property
playFollowsResolvedType decide = forAll genPlayCase $ \(at, asLink, present, invTy) ->
  let base = InvEntryItem "base" (us 600) at invTy (us 6000) "" "" 0 0 0 "" 0
      link = InvEntryItem "link" (us 601) 24 invTy (us 600) "" "" 0 0 0 "" 0
      nodes = Map.fromList [("f", link : [ base | present || not asLink ])]
      entry = if asLink then link else base
      want | asLink && not present = Nothing
           | otherwise = expectedPlay at (us 6000)
  in counterexample (show (at, asLink, present, invTy)) (decide nodes entry == want)

productPlay :: Map.Map String [InvEntry] -> InvEntry -> Maybe ItemPlayAction
productPlay nodes = itemPlayAction (buildInventoryIndex nodes)

-- | Master: 13013 had no handler, so no row ever got an action.
masterPlay :: Map.Map String [InvEntry] -> InvEntry -> Maybe ItemPlayAction
masterPlay _ _ = Nothing

-- 6b
nullNeverSent :: Property
nullNeverSent = forAll (choose (1, 100000 :: Int)) $ \n ->
  isNothing (sendableAssetId (us 0)) && isNothing (sendableAssetId "")
  && isNothing (sendableAssetId "not-a-uuid")
  && fmap uuidToString (sendableAssetId (us n)) == Just (us n)

-- 7. (name, last_owner_id as the server sent it, the note the Received row must show).
-- We are 900, the creator is 901; 902 has a name on record, 903 does not yet.
lastOwnerCases :: [(String, Maybe LLSD, Maybe String)]
lastOwnerCases =
  [ ("null",          Just (LLSDString "00000000-0000-0000-0000-000000000000"), Nothing)
  , ("absent",        Nothing,                    Nothing)
  , ("owner",         Just (LLSDString (us 900)), Nothing)
  , ("creator",       Just (LLSDUUID (u 901)),    Just "last owner: Maker Name")
  , ("third",         Just (LLSDString (us 902)), Just "last owner: Giver Name")
  , ("third unnamed", Just (LLSDString (us 903)), Just ("last owner: " ++ us 903))
  ]

lastOwnerNotes :: (String -> (String -> Maybe String) -> InvEntry -> Maybe String) -> Property
lastOwnerNotes label =
  let folder = u 950
      perms lo = llsdMap ([ ("creator_id", LLSDUUID (u 901)), ("owner_id", LLSDUUID (u 900)) ]
                          ++ [ ("last_owner_id", v) | Just v <- [lo] ])
      itemMap k (n, lo, _) = llsdMap [ ("name", LLSDString n), ("item_id", LLSDUUID (u (910 + k)))
                                     , ("parent_id", LLSDUUID folder), ("permissions", perms lo) ]
      reply = llsdMap [ ("folders", llsdArray [ llsdMap [ ("folder_id", LLSDUUID folder)
                                                         , ("items", llsdArray (zipWith itemMap [0 ..] lastOwnerCases)) ] ]) ]
      names = Map.fromList [ (us 901, "Maker Name"), (us 902, "Giver Name") ]
      got = case fetchReplyFor folder reply of
              Right (_, its) -> [ (iiName it, label (us 900) (`Map.lookup` names) (invItemEntry it)) | it <- its ]
              Left why -> [ ("reply refused: " ++ why, Nothing) ]
  in got === [ (n, want) | (n, _, want) <- lastOwnerCases ]

-- 8: (asset type, 0 = the item / 1 = a link to it / 2 = a link to a folder, target loaded?, owner mask, worn?)
type GiveCase = (Int, Int, Bool, Word32, Bool)

genGiveCase :: Gen GiveCase
genGiveCase = (,,,,) <$> elements [0, 1, 3, 5, 6, 7, 10, 13, 20, 21] <*> choose (0, 2) <*> arbitrary
                     <*> (sum <$> sublistOf [0x2000, 0x4000, 0x8000, 0x80000]) <*> arbitrary

-- | Right (item id, asset type, the only one) = the question; Left = why there is none.
expectedGive :: GiveCase -> Either String (String, Int, Bool)
expectedGive (at, kind, loaded, mask, worn)
  | kind == 2 || (kind == 1 && not loaded) = Left "refused"
  | mask == 0 = Left "unread"
  | not (testBit mask 13) || (only && worn) = Left "refused"
  | otherwise = Right (us 700, at, only)
  where only = not (testBit mask 15)

giveRule :: (InventoryIndex -> WornState -> InvEntry -> Either String (String, Int, Bool)) -> Property
giveRule decide = forAll genGiveCase $ \c@(at, kind, loaded, mask, worn) ->
  let base = InvEntryItem "base" (us 700) at 0 (us 7000) "" "" mask 0 0 "" 0
      linkTo t target = InvEntryItem "link" (us 701) t 0 target "" "" 0xE000 0 0 "" 0   -- its own mask plays no part
      row = case kind of 0 -> base
                         1 -> linkTo 24 (us 700)
                         _ -> linkTo 25 (us 710)
      index = buildInventoryIndex (Map.fromList [("f", row : [ base | kind == 1, loaded ])])
      wornNow = if worn then markWornPending index base emptyWornState else emptyWornState
  in counterexample (show c) (decide index wornNow row === expectedGive c)

productGive :: InventoryIndex -> WornState -> InvEntry -> Either String (String, Int, Bool)
productGive index worn row = case itemGive index worn row of
  GiveAsk t only -> Right (ieItemId t, ieAssetType t, only)
  GiveRefuse why -> Left (if null why then "refused without a reason" else "refused")
  GiveUnread _ -> Left "unread"

-- | Master: the clicked row's own id and type went out at the click on a name.
masterGive :: InventoryIndex -> WornState -> InvEntry -> Either String (String, Int, Bool)
masterGive _ _ row = Right (ieItemId row, ieAssetType row, False)

-- 8b: the list as the window drew it, the radar list as it is at the click, the row clicked
personStaysFixed :: ([(String, String)] -> [(String, String)] -> Int -> Maybe (String, String)) -> Property
personStaysFixed pick = forAll gen $ \(drawn, byThen, row) ->
  pick (map person drawn) (map person byThen) row === Just (person (drawn !! row))
  where
    person i = (us (800 + i), "Person " ++ show i)
    gen = do
      n <- choose (1, 20)
      drawn <- take n <$> shuffle [0 .. 30 :: Int]
      byThen <- shuffle [0 .. 30] >>= sublistOf
      row <- choose (0, n - 1)
      pure (drawn, byThen, row)

giveWindow :: [(String, String)] -> GivePending
giveWindow people = GivePending (InvEntryItem "Red Dress" (us 700) 5 18 (us 7000) "" "" 0xE000 0 0 "" 0) False people Nothing

productPick, masterPick :: [(String, String)] -> [(String, String)] -> Int -> Maybe (String, String)
productPick drawn _ row = gpChosen (givePick row (giveWindow drawn))
masterPick _ byThen row = listToMaybe (drop row byThen)

-- 8c
questionNames :: Property
questionNames = conjoin
  [ giveQuestion "Red Dress" "Jane Doe" False === [ "Give Red Dress to Jane Doe?" ]
  , giveQuestion "Red Dress" "Jane Doe" True
      === [ "Give Red Dress to Jane Doe?", "You have only this one. It will leave your inventory." ]
  , giveName Map.empty (us 801, "Jane Doe") === Just "Jane Doe"
  , giveName Map.empty (us 801, us 801) === Nothing
  , giveName Map.empty (us 801, "") === Nothing
  , giveName (Map.fromList [(us 801, "Jane Doe"), (us 802, "John Roe")]) (us 801, us 801) === Just "Jane Doe"
  , gpChosen (givePick 1 (giveWindow [(us 801, "Jane Doe")])) === Nothing
  , gpChosen (givePick (-1) (giveWindow [(us 801, "Jane Doe")])) === Nothing
  ]

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  let args = stdArgs { maxSuccess = 500 }
  rs <- sequence
    [ quickCheckWithResult args (counterexample "1 save plan = COF item-link targets" (planWritesLinkTargets savePlan))
    , quickCheckWithResult args (counterexample "1b save plan keeps the order of the layers" (planKeepsLayers savePlan))
    , quickCheckWithResult args (counterexample "NEGCTL links without a description fail 1b"
                                   (expectFailure (planKeepsLayers masterNoLayers)))
    , quickCheckWithResult args (counterexample "2 failed read writes nothing" failedReadWritesNothing)
    , quickCheckWithResult args (counterexample "3 save target rule" saveTargetRule)
    , quickCheckWithResult args (counterexample "4 import plans only resolvable, new, unimported" importPlansOnlyResolvable)
    , quickCheckWithResult (args { maxSuccess = 1 }) (counterexample "5 move guard fixture" moveGuard)
    , quickCheckWithResult args (counterexample "5b no folder into its own subtree" noFolderIntoOwnSubtree)
    , quickCheckWithResult (args { maxSuccess = 1 }) (counterexample "5c a folder not loaded is refused" (notLoadedRefused id))
    , quickCheckWithResult (args { maxSuccess = 1 }) (counterexample "NEGCTL 5c master's load-blind guard fails 5c"
                                   (expectFailure (notLoadedRefused masterLoadView)))
    , quickCheckWithResult (args { maxSuccess = 1 }) (counterexample "5d My Outfits is never the Trash"
                                   (myOutfitsNotTrash findMyOutfitsFolder))
    , quickCheckWithResult (args { maxSuccess = 1 }) (counterexample "NEGCTL 5d master's fallback picks the Trash"
                                   (expectFailure (myOutfitsNotTrash masterFindMyOutfits)))
    , quickCheckWithResult args (counterexample "NEGCTL master local Save fails 1"
                                   (expectFailure (planWritesLinkTargets masterLocalSavePlan)))
    , quickCheckWithResult args (counterexample "6 A1 play follows the resolved type" (playFollowsResolvedType productPlay))
    , quickCheckWithResult args (counterexample "6b A1 a null id is never sent" nullNeverSent)
    , quickCheckWithResult args (counterexample "NEGCTL A1 master 13013 fails 6"
                                   (expectFailure (playFollowsResolvedType masterPlay)))
    , quickCheckWithResult (args { maxSuccess = 1 }) (counterexample "7 Received last-owner note"
                                   (lastOwnerNotes receivedLastOwnerLabel))
    , quickCheckWithResult (args { maxSuccess = 1 }) (counterexample "NEGCTL 7 master shows no last owner"
                                   (expectFailure (lastOwnerNotes (\_ _ _ -> Nothing))))
    , quickCheckWithResult (args { maxSuccess = 1 }) (counterexample "NEGCTL 7 a note blind to our own id"
                                   (expectFailure (lastOwnerNotes (\_ r e -> receivedLastOwnerLabel "" r e))))
    , quickCheckWithResult args (counterexample "8 INV-4 give: the target, refusals, the only one" (giveRule productGive))
    , quickCheckWithResult args (counterexample "8b A6 the person is fixed by id" (personStaysFixed productPick))
    , quickCheckWithResult (args { maxSuccess = 1 }) (counterexample "8c the question's words" questionNames)
    , quickCheckWithResult args (counterexample "NEGCTL 8 master gives the row as it is" (expectFailure (giveRule masterGive)))
    , quickCheckWithResult args (counterexample "NEGCTL 8b master picks by the row's place" (expectFailure (personStaysFixed masterPick)))
    ]
  let ok = all isSuccess rs
  putStrLn ("[OFQC] " ++ (if ok then "PASS" else "FAIL") ++ " " ++ show (length (filter isSuccess rs)) ++ "/" ++ show (length rs))
  if ok then exitSuccess else exitFailure
