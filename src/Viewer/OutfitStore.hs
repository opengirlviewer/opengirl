{-# LANGUAGE OverloadedStrings #-}
-- | Server outfits (lane-OUTFIT, 2026-11-04): the account's "My Outfits" folder
-- is the ONLY outfit store. An outfit is a folder of type 47 under My Outfits
-- (type 48) holding item LINKS (asset type 24) to the real items, so every
-- viewer on the account sees the same outfits (owner rule: server-backed state
-- syncs to the account). OpenGirl keeps no outfit list of its own; the old local
-- outfits.txt is only read once per account, to copy it to the server.
--
-- Sources: the protocol docs (SL wiki "Linden Lab Official:Inventory API v3":
-- POST /category/{id} with "categories" / "links", PUT /category/{id}/links,
-- PATCH /category/{id} and /item/{id} with "name", DELETE /category/{id}/children;
-- MOVE is not implemented there, so moves stay on the UDP messages) and our own
-- live logs. Replies are read as tolerantly as 'Viewer.CofWriter' reads them.
--
-- Every call is blocking HTTP and logs one "[OUTFIT]" or "[INVW]" line: run it
-- off the render thread.
module Viewer.OutfitStore
  ( SaveTo(..)
  , SaveResult(..)
  , pickSaveTarget
  , saveResultFolder
  , savePlan
  , outfitLinkTargets
  , saveOutfitToServer
  , aisCreateCategory
  , aisRenameCategory
  , aisRenameItem
  , aisPurgeChildren
  , protectedFolderType
  , importCandidates
  , ofLog
    -- inventory writes (W4): the pure guard
  , MoveCtx(..)
  , moveRefusal
  , underRoot
  , parentMap
  , ancestorsOf
  , subtreeFolders
  , invwLog
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Vector as V
import Control.Monad (forM_)
import Data.Maybe (listToMaybe)
import System.IO (hFlush, stdout)

import LLCommon.UUID (LLUUID, uuidToString, uuidFromString, generateUUID)
import LLCommon.LLSD
import Viewer.Inventory (InventoryItem(..), fetchInventoryFolderR)
import Viewer.InventoryModel (InvEntry(..))
import Viewer.CofWriter (withCofWrite, aisAddLinks, aisReplaceLinks, llsdRequest, aisUrl, ok2xx, idsUnder,
                         BatchTarget(..), TreeRec, resolveBatchIds)

ofLog :: String -> IO ()
ofLog s = putStrLn ("[OUTFIT] " ++ s) >> hFlush stdout

invwLog :: String -> IO ()
invwLog s = putStrLn ("[INVW] " ++ s) >> hFlush stdout

short :: LLUUID -> String
short = take 8 . uuidToString

-- ---------------------------------------------------------------------------
-- Pure planning

-- | What an outfit Save writes, from ONE fresh checked read of the COF: one
-- (target, inv type, name) per item the COF links (asset type 24 records whose
-- parent is the COF), each target once. The target's own inlined record names
-- it when the reply carries it. Folder links (25) are never saved. Left = the
-- read failed, or the COF lists nothing worn: nothing may be written (an outfit
-- saved from a failed read would be an empty outfit).
savePlan :: LLUUID -> Either String [InventoryItem] -> Either String [(LLUUID, Int, String)]
savePlan cofId fresh = do
  items <- either (\w -> Left ("the COF could not be read: " ++ w)) Right fresh
  let byId = Map.fromList [ (uuidToString (iiItemId it), it) | it <- items, iiType it /= 24, iiType it /= 25 ]
      links = [ l | l <- items, iiType l == 24, iiParentId l == cofId ]
      one l = case Map.lookup (uuidToString (iiAssetId l)) byId of
        Just t  -> (iiAssetId l, iiInvType t, iiName t)
        Nothing -> (iiAssetId l, iiInvType l, iiName l)
      dedupe = go Set.empty
        where go _ [] = []
              go seen (x@(t, _, _) : xs)
                | Set.member (uuidToString t) seen = go seen xs
                | otherwise = x : go (Set.insert (uuidToString t) seen) xs
      targets = dedupe (map one links)
  if null targets then Left "the COF lists nothing you are wearing" else Right targets

-- | One outfit folder's contents from a fresh read: (item link targets, folder
-- links skipped). Only records whose parent IS the folder count: the reply also
-- inlines every link's target with its own parent.
outfitLinkTargets :: LLUUID -> [InventoryItem] -> ([LLUUID], [LLUUID])
outfitLinkTargets fid items =
  ( [ iiAssetId l | l <- items, iiType l == 24, iiParentId l == fid ]
  , [ iiItemId l | l <- items, iiType l == 25, iiParentId l == fid ] )

-- | A folder our writes must never rename, move or delete: any folder with a
-- system type. -1 is an ordinary folder; 47 is an outfit (user data).
protectedFolderType :: Int -> Bool
protectedFolderType t = t /= (-1) && t /= 47

-- | The once-per-account import of the old local outfits.txt: the outfits to
-- create, in file order. An outfit is skipped when the server already has an
-- outfit of that name, when it was imported for this account before, or when
-- none of its ids resolve in THIS account's inventory (the file is shared by
-- every account on the machine; another account's ids never resolve here).
importCandidates :: (String -> Maybe TreeRec) -> Set.Set String -> Set.Set String
                 -> [(String, [String])] -> [(String, [BatchTarget])]
importCandidates look serverNames done outfits =
  [ (name, targets)
  | (name, ids) <- outfits
  , not (Set.member name serverNames)
  , not (Set.member name done)
  , let (targets, _) = resolveBatchIds look ids
  , not (null targets) ]

-- ---------------------------------------------------------------------------
-- Inventory writes (W4): the pure guard

-- | What a move is checked against: our tree, our inventory root, the Current
-- Outfit folder, the worn BASE item ids and the folders whose contents have
-- loaded (invFetched).
data MoveCtx = MoveCtx
  { mcNodes   :: Map.Map String [InvEntry]
  , mcRoot    :: String
  , mcCof     :: Maybe String
  , mcWorn    :: Set.Set String
  , mcFetched :: Set.Set String
  }

entryKey :: InvEntry -> String
entryKey InvEntryFolder{ieFolderId = f} = f
entryKey InvEntryItem{ieItemId = i} = i

-- | Our tree as entry id -> the folder it sits in.
parentMap :: Map.Map String [InvEntry] -> Map.Map String String
parentMap nodes = Map.fromList [ (entryKey e, p) | (p, es) <- Map.toList nodes, e <- es ]

-- | The folders above an id, nearest first (cycle-safe).
ancestorsOf :: Map.Map String String -> String -> [String]
ancestorsOf parents = go Set.empty
  where
    go seen i
      | Set.member i seen = []
      | otherwise = case Map.lookup i parents of
          Nothing -> []
          Just p -> p : go (Set.insert i seen) p

-- | True when the id sits somewhere under our inventory root (the Library has
-- its own root and is never under ours).
underRoot :: Map.Map String [InvEntry] -> String -> String -> Bool
underRoot nodes root i = root `elem` ancestorsOf (parentMap nodes) i

-- | Every item id inside a folder, at any depth (cycle-safe).
subtreeItems :: Map.Map String [InvEntry] -> String -> [String]
subtreeItems nodes = go Set.empty
  where
    go seen f
      | Set.member f seen = []
      | otherwise = concat [ case e of
                               InvEntryItem{ieItemId = i} -> [i]
                               InvEntryFolder{ieFolderId = c} -> go (Set.insert f seen) c
                           | e <- Map.findWithDefault [] f nodes ]

-- | A folder and every folder under it that our tree knows (cycle-safe).
subtreeFolders :: Map.Map String [InvEntry] -> String -> [String]
subtreeFolders nodes = go Set.empty
  where
    go seen f
      | Set.member f seen = []
      | otherwise = f : concat [ go (Set.insert f seen) c
                               | InvEntryFolder{ieFolderId = c} <- Map.findWithDefault [] f nodes ]

-- | Why moving this entry into the target folder (Trash for a Delete) must not
-- happen; Nothing = it may. Refused: anything not under our own root (the
-- Library), anything in the Current Outfit folder (that is Take Off), a worn
-- item or a folder holding one (take it off first), a folder whose contents (or
-- any folder under it) haven't loaded yet (a worn item in it would be unseen;
-- review F3), a system folder, a folder into itself or a folder inside it, and
-- any target that is not one of our folders or is in the Current Outfit folder.
moveRefusal :: MoveCtx -> InvEntry -> String -> Maybe String
moveRefusal mc entry target
  | not (mine k) = Just "it isn't in your inventory (Library items can't be moved)"
  | inCof k = Just "it's part of what you're wearing; use Take Off"
  | not targetOk = Just "the destination isn't one of your folders"
  | Map.lookup k parents == Just target = Just "it's already there"
  | otherwise = case entry of
      InvEntryItem{}
        | Set.member k (mcWorn mc) -> Just "you're wearing it; take it off first"
        | otherwise -> Nothing
      InvEntryFolder _ f ft
        | protectedFolderType ft -> Just "it's a system folder"
        | target == f || f `elem` ancestorsOf parents target -> Just "a folder can't go inside itself"
        | any (`Set.notMember` mcFetched mc) (subtreeFolders (mcNodes mc) f) -> Just "its contents haven't finished loading; try again in a moment"
        | any (`Set.member` mcWorn mc) (subtreeItems (mcNodes mc) f) -> Just "you're wearing something in it; take it off first"
        | otherwise -> Nothing
  where
    parents = parentMap (mcNodes mc)
    k = entryKey entry
    mine i = mcRoot mc `elem` ancestorsOf parents i
    inCof i = maybe False (\c -> i == c || c `elem` ancestorsOf parents i) (mcCof mc)
    folderIds = Set.fromList [ f | es <- Map.elems (mcNodes mc), InvEntryFolder _ f _ <- es ]
    targetOk = (target == mcRoot mc || (Set.member target folderIds && mine target)) && not (inCof target)

-- ---------------------------------------------------------------------------
-- AISv3 calls

-- | Create one folder under a parent: POST /category/{parent}?tid={uuid} with one
-- "categories" record. Right (the new folder's id from "_created_categories").
-- The tid is required: without it the server answers 400 "Transaction id not
-- specified" (A12 OF1 11-09); same fresh-tid pattern as CofWriter.aisAddLink.
aisCreateCategory :: String -> LLUUID -> String -> Int -> IO (Either String LLUUID)
aisCreateCategory cap parent name folderType = do
  tid <- generateUUID
  let rec = LLSDMap (Map.fromList [ ("name", LLSDString name)
                                  , ("type_default", LLSDInteger (fromIntegral folderType)) ])
      body = LLSDMap (Map.fromList [("categories", LLSDArray (V.singleton rec))])
  r <- llsdRequest "POST" (aisUrl cap ("/category/" ++ uuidToString parent ++ "?tid=" ++ uuidToString tid)) (Just body)
  case r of
    Left err -> ofLog ("create " ++ show name ++ " FAILED " ++ err) >> pure (Left err)
    Right (st, mr, snip)
      | ok2xx st, Just fid <- listToMaybe (maybe [] (idsUnder "_created_categories") mr) -> do
          ofLog ("create " ++ show name ++ " type=" ++ show folderType ++ " status=" ++ show st ++ " folder=" ++ short fid)
          pure (Right fid)
      | otherwise -> do
          ofLog ("create " ++ show name ++ " status=" ++ show st ++ " body=" ++ snip)
          pure (Left ("HTTP " ++ show st))

-- | One PATCH of a category or an item with a new name. Right status.
aisPatchName :: String -> String -> String -> String -> IO (Either String Int)
aisPatchName cap what path name = do
  let body = LLSDMap (Map.fromList [("name", LLSDString name)])
  r <- llsdRequest "PATCH" (aisUrl cap path) (Just body)
  case r of
    Left err -> invwLog ("rename " ++ what ++ " FAILED " ++ err) >> pure (Left err)
    Right (st, _, snip)
      | ok2xx st -> invwLog ("rename " ++ what ++ " -> " ++ show name ++ " status=" ++ show st) >> pure (Right st)
      | otherwise -> do
          invwLog ("rename " ++ what ++ " status=" ++ show st ++ " body=" ++ snip)
          pure (Left ("HTTP " ++ show st))

-- | Rename a folder: PATCH /category/{id} {"name"}.
aisRenameCategory :: String -> LLUUID -> String -> IO (Either String Int)
aisRenameCategory cap fid = aisPatchName cap ("folder " ++ short fid) ("/category/" ++ uuidToString fid)

-- | Rename an item: PATCH /item/{id} {"name"}. Only the name changes; the
-- server keeps the description and permissions.
aisRenameItem :: String -> LLUUID -> String -> IO (Either String Int)
aisRenameItem cap iid = aisPatchName cap ("item " ++ short iid) ("/item/" ++ uuidToString iid)

-- | Permanently delete everything inside a folder: DELETE
-- /category/{id}/children. Only Empty Trash calls it, after its confirm.
-- Right (items removed, folders removed) as the reply lists them.
aisPurgeChildren :: String -> LLUUID -> IO (Either String (Int, Int))
aisPurgeChildren cap fid = do
  r <- llsdRequest "DELETE" (aisUrl cap ("/category/" ++ uuidToString fid ++ "/children")) Nothing
  case r of
    Left err -> invwLog ("purge " ++ short fid ++ " FAILED " ++ err) >> pure (Left err)
    Right (st, mr, snip)
      | ok2xx st -> do
          let n k = maybe 0 (length . idsUnder k) mr
              counts = (n "_category_items_removed", n "_categories_removed")
          invwLog ("purge " ++ short fid ++ " status=" ++ show st ++ " items=" ++ show (fst counts)
                   ++ " folders=" ++ show (snd counts))
          pure (Right counts)
      | otherwise -> do
          invwLog ("purge " ++ short fid ++ " status=" ++ show st ++ " body=" ++ snip)
          pure (Left ("HTTP " ++ show st))

-- ---------------------------------------------------------------------------
-- Save

-- | Where a Save writes: a new outfit folder with this name, or into an existing
-- outfit folder (Update), replacing its links.
data SaveTo = SaveNew String | SaveInto LLUUID
  deriving (Eq, Show)

data SaveResult
  = SaveRefused String          -- ^ nothing written (the COF read failed or listed nothing)
  | SaveFailed String           -- ^ a write failed; what the server holds is unknown until a read
  | SaveDone LLUUID Int         -- ^ the folder's fresh read holds exactly the n planned items
  | SaveMismatch LLUUID Int Int -- ^ written, but the fresh read holds k of the n planned items
  deriving (Eq, Show)

-- | The outfit folder a Save wrote, when it got that far.
saveResultFolder :: SaveResult -> Maybe LLUUID
saveResultFolder r = case r of
  SaveDone fid _ -> Just fid
  SaveMismatch fid _ _ -> Just fid
  _ -> Nothing

-- | Where a Save goes, from a fresh read of My Outfits as (folder id, name)
-- rows. Left name = Save by name: no outfit has exactly that name -> a new one;
-- exactly one -> Update it; two or more -> refused (no write). Right fid = an
-- Update from a row button: that folder, if My Outfits still holds it.
pickSaveTarget :: Either String String -> [(String, String)] -> Either String SaveTo
pickSaveTarget target rows = case target of
  Left name -> case [ fid | (fid, n) <- rows, n == name ] of
    [] -> Right (SaveNew name)
    [fid] -> into fid
    _ -> Left ("two outfits are named " ++ name ++ "; rename one first")
  Right fid
    | fid `elem` map fst rows -> into fid
    | otherwise -> Left "it is no longer in My Outfits"
  where
    into fid = maybe (Left "its folder id is bad") (Right . SaveInto) (uuidFromString fid)

-- | Save what is worn now as a server outfit. One fresh checked COF read (under
-- the COF write lock, so no wear batch is half done), then one create + one
-- links POST (new) or one links PUT (update), then one fresh read of the outfit
-- folder: the result says what the SERVER holds.
saveOutfitToServer :: String -> String -> LLUUID -> LLUUID -> LLUUID -> SaveTo -> IO SaveResult
saveOutfitToServer fetchCap ais agentId cofId myOutfits to = do
  plan <- withCofWrite $ do
    r <- fetchInventoryFolderR fetchCap agentId cofId agentId True
    pure (savePlan cofId (fmap snd r))
  case plan of
    Left why -> ofLog ("save refused: " ++ why ++ " (nothing written)") >> pure (SaveRefused why)
    Right targets -> do
      written <- case to of
        SaveNew name -> do
          mf <- aisCreateCategory ais myOutfits name 47
          case mf of
            Left err -> pure (Left err)
            Right fid -> fmap (const fid) <$> aisAddLinks ais fid targets
        SaveInto fid -> fmap (const fid) <$> aisReplaceLinks ais fid targets
      case written of
        Left err -> ofLog ("save FAILED: " ++ err) >> pure (SaveFailed err)
        Right fid -> do
          back <- fetchInventoryFolderR fetchCap agentId fid agentId True
          let want = Set.fromList [ uuidToString t | (t, _, _) <- targets ]
          case back of
            Left why -> do
              ofLog ("save " ++ short fid ++ ": written, read-back failed: " ++ why)
              pure (SaveMismatch fid 0 (Set.size want))
            Right (_, items) -> do
              let (got, _) = outfitLinkTargets fid items
                  gotSet = Set.fromList (map uuidToString got)
                  k = Set.size (Set.intersection want gotSet)
              forM_ (Set.toList (Set.difference want gotSet)) $ \t -> ofLog ("save " ++ short fid ++ ": missing " ++ take 8 t)
              ofLog ("save " ++ short fid ++ " planned=" ++ show (Set.size want) ++ " onServer=" ++ show k
                     ++ " extra=" ++ show (Set.size (Set.difference gotSet want)))
              pure (if k == Set.size want && Set.size gotSet == k then SaveDone fid k else SaveMismatch fid k (Set.size want))
