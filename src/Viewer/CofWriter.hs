{-# LANGUAGE OverloadedStrings #-}
-- | Outfits W1: the Current Outfit Folder (COF) writer.
--
-- Something we wear only counts server-side once the COF holds a LINK to it:
-- the link is what survives relog, what the Worn panel lists, and what the
-- server bakes clothing from. Our wear paths only ever sent the attach message,
-- and the sim adds no link for us (measured 10-21 and 10-22: COF 15 -> 15 after
-- a clothing wear and two object attaches). So this module writes the links
-- itself over the InventoryAPIv3 cap (AISv3), reads the COF back the same way,
-- and asks UpdateAvatarAppearance for a rebake after a wearable link changes.
--
-- Sources: the protocol docs (SL wiki "Inventory API v3", "Server Side
-- Appearance") and our own live logs. Reply shapes are read tolerantly (any map
-- carrying item_id + linked_id is a link, wherever it sits) because only the
-- request shapes are pinned by the docs.
--
-- Every call is blocking HTTP and logs one "[COFW]" line: run it off the render
-- thread. 'withCofWrite' serialises write+rebake sequences so two quick wears
-- never rebake against each other's COF version.
--
-- Outfits W2: body parts (shape, skin, hair, eyes) are one of each. The COF must
-- hold a link to one of every slot at all times, so wearing one REPLACES its
-- slot's link and no delete may empty a slot. Slots come from the server's own
-- records, read fresh (see 'cofRecords').
module Viewer.CofWriter
  ( CofLink(..)
  , CofDel(..)
  , CofRec(..)
  , TargetKind(..)
  , AddPlan(..)
  , cofAddPlan
  , aisAddLink
  , aisRemoveCofLink
  , cofLinkDeletable
  , cofDelDecision
  , bodyPartSlots
  , bodyPartSlot
  , slotName
  , cofRecords
  , slotLinks
  , planBodyPartWear
  , bodyPartOldLinks
  , cofOutfitMissing
  , BatchMode(..)
  , BatchKind(..)
  , BatchTarget(..)
  , NewLink(..)
  , batchLink
  , BatchPlan(..)
  , TreeRec(..)
  , batchKind
  , ItemAnswer(..)
  , aisAskItem
  , resolveBatchIds
  , planOutfitBatch
  , batchDeletesOnRead
  , aisAddLinks
  , aisRemoveCofLinksOnRead
  , aisReplaceLinks
  , refusedWrite
  , OutfitLinkPlan(..)
  , outfitLinkPlan
  , aisUnnameOthers
  , aisNameOutfit
  , aisReadLinks
  , cofVersionViaFetch
  , requestRebake
  , withCofWrite
  , cofwLog
    -- shared with Viewer.OutfitStore (server outfits + inventory writes)
  , llsdRequest
  , aisUrl
  , ok2xx
  , idsUnder
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Vector as V
import qualified Network.HTTP.Client.TLS as TLS
import qualified Network.HTTP.Types.Status as HT
import qualified Viewer.ReplayHttpClient as HC
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (SomeException, try)
import Control.Monad (filterM, forM_, unless, void, when)
import Data.Bits ((.&.))
import Data.Either (isRight)
import Data.List (isPrefixOf, partition)
import Data.Maybe (listToMaybe)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

import LLCommon.UUID (LLUUID, uuidToString, uuidFromString, generateUUID)
import LLCommon.LLSD
import LLCommon.LLSDSerialize (serializeXML, deserialize)
import Viewer.LaunchManifest (maskUuidsIn)
import LLAppearance.WearableType (EWearableType(..))
import Viewer.HttpErrorText (showHttpError)
import Viewer.Inventory (stripXmlDecl, fetchInventoryFolder, fetchSettledFolderR, parseItem, InventoryItem(..))

-- | One link record in the COF: its own item id, the item it points at, its
-- asset type (24 = item link, 25 = folder link) and its name.
data CofLink = CofLink
  { clLinkId   :: !LLUUID
  , clTargetId :: !LLUUID
  , clType     :: !Int
  , clName     :: !String
  } deriving (Eq, Show)

cofwLog :: String -> IO ()
cofwLog s = putStrLn ("[COFW] " ++ s) >> hFlush stdout

cofWriteLock :: MVar ()
cofWriteLock = unsafePerformIO (newMVar ())
{-# NOINLINE cofWriteLock #-}

-- | Run one COF write sequence (write, version read, rebake) under the module lock.
withCofWrite :: IO a -> IO a
withCofWrite act = withMVar cofWriteLock (const act)

-- | The AISv3 cap URL joined with a path that starts with "/".
aisUrl :: String -> String -> String
aisUrl cap path = reverse (dropWhile (== '/') (reverse cap)) ++ path

-- | One LLSD-XML exchange. Right (HTTP status, parsed reply if any, first 300
-- letters of the reply for the log, with a tag for every key in it).
llsdRequest :: BS.ByteString -> String -> Maybe LLSD -> IO (Either String (Int, Maybe LLSD, String))
llsdRequest method url mbody = do
  r <- try $ do
    mgr <- TLS.newTlsManager
    req0 <- HC.parseRequest url
    let req = req0
              { HC.method = method
              , HC.requestBody = HC.RequestBodyBS (maybe BS.empty serializeXML mbody)
              , HC.requestHeaders =
                  [ ("Content-Type", "application/llsd+xml")
                  , ("Accept", "application/llsd+xml")
                  ]
              , HC.responseTimeout = HC.responseTimeoutMicro (30 * 1000000)
              }
    HC.httpLbs req mgr
  pure $ case r :: Either SomeException (HC.Response LBS.ByteString) of
    Left e -> Left ("HTTP error: " ++ take 200 (showHttpError e))
    Right resp ->
      let status = HT.statusCode (HC.responseStatus resp)
          bodyBytes = LBS.toStrict (HC.responseBody resp)
          parsed | BS.null bodyBytes = Nothing
                 | otherwise = either (const Nothing) Just (deserialize (stripXmlDecl bodyBytes))
          snippet = map flat (take 300 (maskUuidsIn (BS8.unpack (BS.take 1200 bodyBytes))))
          flat c = if c == '\n' || c == '\r' then ' ' else c
      in Right (status, parsed, snippet)

ok2xx :: Int -> Bool
ok2xx s = s >= 200 && s < 300

-- ---------------------------------------------------------------------------
-- Tolerant reply readers

-- | Every map anywhere in the reply that carries item_id + linked_id.
collectLinks :: LLSD -> [CofLink]
collectLinks v = case v of
  LLSDMap m ->
    let here = case (uuidOf =<< Map.lookup "item_id" m, uuidOf =<< Map.lookup "linked_id" m) of
          (Just i, Just t) -> [CofLink i t (maybe 0 id (intOf =<< Map.lookup "type" m))
                                       (maybe "" id (strOf =<< Map.lookup "name" m))]
          _ -> []
    in here ++ concatMap collectLinks [ x | (k, x) <- Map.toList m, k /= "item_id", k /= "linked_id" ]
  LLSDArray a -> concatMap collectLinks (V.toList a)
  _ -> []

-- | The version the reply names for one category: an "_updated_category_versions"
-- (or "_category_versions") map keyed by the category id, or the category's own
-- "version" when the reply IS that category.
versionFor :: String -> LLSD -> Maybe Int
versionFor cat v = case v of
  LLSDMap m ->
    let fromTable k = case Map.lookup k m of
          Just (LLSDMap t) -> intOf =<< Map.lookup cat t
          _ -> Nothing
        own = case (uuidOf =<< Map.lookup "category_id" m, intOf =<< Map.lookup "version" m) of
          (Just c, Just n) | uuidToString c == cat -> Just n
          _ -> Nothing
    in listToMaybe (concat [ maybe [] pure (fromTable "_updated_category_versions")
                           , maybe [] pure (fromTable "_category_versions")
                           , maybe [] pure own
                           , concat [ maybe [] pure (versionFor cat x) | x <- Map.elems m ] ])
  LLSDArray a -> listToMaybe [ n | x <- V.toList a, Just n <- [versionFor cat x] ]
  _ -> Nothing

-- | Ids the reply lists under a key (e.g. "_created_items"), as uuids or strings.
idsUnder :: String -> LLSD -> [LLUUID]
idsUnder key v = case v of
  LLSDMap m -> case Map.lookup key m of
    Just (LLSDArray a) -> [ u | x <- V.toList a, Just u <- [uuidOf x] ]
    _ -> concatMap (idsUnder key) (Map.elems m)
  _ -> []

uuidOf :: LLSD -> Maybe LLUUID
uuidOf (LLSDUUID u) = Just u
uuidOf (LLSDString s) = uuidFromString s
uuidOf _ = Nothing

intOf :: LLSD -> Maybe Int
intOf (LLSDInteger i) = Just (fromIntegral i)
intOf (LLSDReal d) = Just (round d)
intOf (LLSDString s) = case reads s of
  [(n, "")] -> Just n
  _ -> Nothing
intOf _ = Nothing

strOf :: LLSD -> Maybe String
strOf (LLSDString s) = Just s
strOf _ = Nothing

boolOf :: LLSD -> Maybe Bool
boolOf (LLSDBool b) = Just b
boolOf (LLSDInteger i) = Just (i /= 0)
boolOf _ = Nothing

short :: LLUUID -> String
short = take 8 . uuidToString

-- ---------------------------------------------------------------------------
-- Calls

-- | A link to write: the item it points at, its inventory type, its name and its description. Linden's viewers keep the
-- order of the clothing layers in the descriptions of the links ("@" and a number) and carry it along whenever they
-- copy a link (LGPL source, commit 7cf7086a, llappearancemgr.cpp:1801-1805 and 2215-2231), and so do we. Until 12-22
-- every link got "": an outfit made in another viewer lost its order at the first Save, Update or Wear here.
data NewLink = NewLink
  { nlTarget  :: !LLUUID
  , nlInvType :: !Int
  , nlName    :: !String
  , nlDesc    :: !String
  } deriving (Eq, Show)

-- | Inventory type 8 is a folder, and a link to a folder has an asset type of its own (LGPL source, commit 7cf7086a,
-- llviewerinventory.cpp:1377-1416).
linkRecord :: NewLink -> LLSD
linkRecord l = LLSDMap $ Map.fromList
  [ ("linked_id", LLSDUUID (nlTarget l))
  , ("type", LLSDInteger (if nlInvType l == 8 then 25 else 24))
  , ("inv_type", LLSDInteger (fromIntegral (nlInvType l)))
  , ("name", LLSDString (nlName l))
  , ("desc", LLSDString (nlDesc l))
  ]

-- | Add one item link to the COF. Right (the new link's id when the reply names
-- it, the COF version when the reply names it).
aisAddLink :: String -> LLUUID -> LLUUID -> Int -> String -> IO (Either String (Maybe LLUUID, Maybe Int))
aisAddLink cap cofId target invType name = do
  tid <- generateUUID
  let body = LLSDMap (Map.fromList [("links", LLSDArray (V.singleton (linkRecord (NewLink target invType name ""))))])
      url = aisUrl cap ("/category/" ++ uuidToString cofId ++ "?tid=" ++ uuidToString tid)
  r <- llsdRequest "POST" url (Just body)
  case r of
    Left err -> cofwLog ("add target=" ++ short target ++ " FAILED " ++ err) >> pure (Left err)
    Right (st, mr, snip)
      | ok2xx st -> do
          let created = maybe [] (idsUnder "_created_items") mr
              viaRec  = [ clLinkId l | Just v <- [mr], l <- collectLinks v, clTargetId l == target ]
              newId   = listToMaybe (created ++ viaRec)
              ver     = mr >>= versionFor (uuidToString cofId)
          cofwLog ("add target=" ++ short target ++ " status=" ++ show st
                   ++ " link=" ++ maybe "?" short newId ++ " cofVersion=" ++ maybe "?" show ver)
          pure (Right (newId, ver))
      | otherwise -> do
          cofwLog ("add target=" ++ short target ++ " status=" ++ show st ++ " body=" ++ snip)
          pure (Left ("HTTP " ++ show st))

-- | FU3: what one COF add does, decided on a fresh read of the COF.
data AddPlan
  = AddLink              -- ^ the COF links no record to the target: add one
  | SkipLinked           -- ^ the COF already links the target: nothing is sent
  | RefuseUnread String  -- ^ the read failed: nothing is sent (fail closed)
  deriving (Eq, Show)

-- | May the target be linked into the COF now? Pure, on the result of a fresh
-- CHECKED read of the COF (Left = the read failed, never an empty COF), taken
-- under the COF lock. A link counts as a type-24 record whose parent is the COF
-- and whose target is this id ('cofRecords', as the delete guard reads it).
cofAddPlan :: LLUUID -> LLUUID -> Either String [InventoryItem] -> AddPlan
cofAddPlan cofId target fresh = case fresh of
  Left why -> RefuseUnread why
  Right items
    | any ((== target) . crTarget) (cofRecords cofId items) -> SkipLinked
    | otherwise -> AddLink

-- | What a guarded COF link delete did.
data CofDel
  = DelOk !(Maybe Int)  -- ^ deleted; the COF version when the reply names it
  | DelRefused          -- ^ not a link record in the COF: nothing was sent
  | DelFailed           -- ^ the guard passed but the delete failed (transport / HTTP)
  deriving (Eq, Show)

-- | Delete one COF link, GUARDED. A fresh FetchInventoryDescendents2 of the COF
-- must show this exact id as a type-24 link record whose parent is the COF.
-- Anything else (a linked item's own id, an id in another folder, an unknown id,
-- a failed read) is refused with a "[COFW] refuse" line and nothing is sent: a
-- wrong id here would delete the user's real item, not a link (Envy, 10-22).
-- W2: the same read must also show the link's target, and the last link of a
-- body-part slot is never deleted ('cofDelDecision').
aisRemoveCofLink :: String -> String -> LLUUID -> LLUUID -> LLUUID -> IO CofDel
aisRemoveCofLink ais fetchCap agentId cofId linkId = do
  (_, items) <- if null fetchCap then pure ([], []) else fetchInventoryFolder fetchCap agentId cofId agentId True
  let cofLinks = [ it | it <- items, iiType it == 24, iiParentId it == cofId ]
  case cofDelDecision cofId linkId items of
    Left why -> do
      cofwLog ("refuse del " ++ short linkId ++ ": " ++ why ++ " (fresh read: "
               ++ show (length cofLinks) ++ " links of " ++ show (length items) ++ " records)")
      pure DelRefused
    Right () -> either (const DelFailed) DelOk <$> aisRemoveItem ais cofId linkId

-- | The guard's decision, pure: the id may be deleted only when this fresh COF
-- reply holds it as a type-24 link record whose parent is the COF itself, the
-- reply also holds its target, and, for a body part, another link of the same
-- slot stays.
cofLinkDeletable :: LLUUID -> LLUUID -> [InventoryItem] -> Bool
cofLinkDeletable cofId linkId items = either (const False) (const True) (cofDelDecision cofId linkId items)

-- | 'cofLinkDeletable' with the reason for a refusal.
cofDelDecision :: LLUUID -> LLUUID -> [InventoryItem] -> Either String ()
cofDelDecision cofId linkId items =
  case [ r | r <- recs, crLink r == linkId ] of
    [] -> Left "not a type-24 link record in the COF"
    (r : _) -> case crKind r of
      TkOther -> Right ()
      TkUnknown -> Left "its target is not in the reply (type unknown)"
      TkBodyPart s
        | length (slotLinks recs s) >= 2 -> Right ()
        | otherwise -> Left ("the last " ++ slotName s ++ " link (body parts are one of each)")
  where
    recs = cofRecords cofId items

-- ---------------------------------------------------------------------------
-- W2: body parts, one of each

-- | The four body-part slots. The COF always holds one link to each.
bodyPartSlots :: [EWearableType]
bodyPartSlots = [WT_SHAPE, WT_SKIN, WT_HAIR, WT_EYES]

slotName :: EWearableType -> String
slotName s = case s of
  WT_SHAPE -> "shape"
  WT_SKIN  -> "skin"
  WT_HAIR  -> "hair"
  WT_EYES  -> "eyes"
  _        -> show s

-- | A body part's slot: asset type 13 with the wearable type in the low byte of
-- its flags (0 shape, 1 skin, 2 hair, 3 eyes). Nothing for anything else, and
-- for a body part whose flags name no body-part slot.
bodyPartSlot :: InventoryItem -> Maybe EWearableType
bodyPartSlot it
  | iiType it == 13, w <- iiFlags it .&. 0xFF, w <= 3 = Just (toEnum w)
  | otherwise = Nothing

-- | What a COF link points at, read from the same reply.
data TargetKind
  = TkBodyPart !EWearableType
  | TkOther      -- ^ clothing, an object, anything not a body part
  | TkUnknown    -- ^ target not in the reply, or a body part with no slot
  deriving (Eq, Show)

-- | One COF link as the guard sees it.
data CofRec = CofRec
  { crLink   :: !LLUUID
  , crTarget :: !LLUUID
  , crKind   :: !TargetKind
  } deriving (Eq, Show)

-- | The COF's link records with their targets' kinds, from ONE fresh
-- FetchInventoryDescendents2 reply of the COF: it lists each link's target inline
-- next to the links (measured 10-22: 17 links of 34 records).
cofRecords :: LLUUID -> [InventoryItem] -> [CofRec]
cofRecords cofId items =
  [ CofRec (iiItemId l) (iiAssetId l) (kindOf (iiAssetId l))
  | l <- items, iiType l == 24, iiParentId l == cofId ]
  where
    targets = Map.fromList [ (uuidToString (iiItemId it), it) | it <- items, iiType it /= 24, iiType it /= 25 ]
    kindOf t = case Map.lookup (uuidToString t) targets of
      Nothing -> TkUnknown
      Just it
        | iiType it == 13 -> maybe TkUnknown TkBodyPart (bodyPartSlot it)
        | otherwise -> TkOther

-- | The links of one body-part slot.
slotLinks :: [CofRec] -> EWearableType -> [CofRec]
slotLinks recs s = [ r | r <- recs, crKind r == TkBodyPart s ]

-- | May this body part be worn now? Pure, on a fresh COF reply and a fresh read
-- of the item (the BASE item: a link row is resolved first, so the COF never
-- holds a link to a link). Right (its slot, the OTHER slots the COF already
-- lacks); Left why not. "already worn" is a no-op, not an error. A missing other
-- slot is only a warning: a wear adds, and removes only its own slot's old
-- links once the new one is in, so it can never empty another slot, and wearing
-- one part at a time is how a COF missing several gets repaired (Envy, 10-22).
-- Never-zero is a DELETE rule ('cofDelDecision').
planBodyPartWear :: LLUUID -> [InventoryItem] -> InventoryItem -> Either String (EWearableType, [EWearableType])
planBodyPartWear cofId items target =
  case bodyPartSlot target of
    Nothing -> Left "not a body part with a known slot"
    Just s
      | any ((== iiItemId target) . crTarget) recs -> Left "already worn"
      | otherwise -> Right (s, [ o | o <- bodyPartSlots, o /= s, null (slotLinks recs o) ])
  where
    recs = cofRecords cofId items

-- | After the new link is in: the slot's OLD links, to delete. Left when this
-- fresh reply does not yet show the new target linked in that slot; then
-- nothing is deleted (the slot holds two links for a while, never none).
bodyPartOldLinks :: LLUUID -> [InventoryItem] -> LLUUID -> EWearableType -> Either String [LLUUID]
bodyPartOldLinks cofId items newTarget s
  | any ((== newTarget) . crTarget) inSlot = Right [ crLink r | r <- inSlot, crTarget r /= newTarget ]
  | otherwise = Left ("the new " ++ slotName s ++ " link is not in the COF yet")
  where
    inSlot = slotLinks (cofRecords cofId items) s

-- | The body-part slots this fresh COF reply has NO link for. A rebake is asked
-- for only when this is empty: a bake from a COF without a shape, skin, hair or
-- eyes link can come out broken (Envy 10-22, after a live burner COF with no
-- body-part links at all). Empty reply = all four missing (fail closed).
cofOutfitMissing :: LLUUID -> [InventoryItem] -> [EWearableType]
cofOutfitMissing cofId items =
  [ s | s <- bodyPartSlots, null (slotLinks (cofRecords cofId items) s) ]

-- | Delete one inventory item. Internal: 'aisRemoveCofLink', 'aisRemoveCofLinksOnRead', 'aisUnnameOthers' and
-- 'aisNameOutfit' call it, each after its own guard.
aisRemoveItem :: String -> LLUUID -> LLUUID -> IO (Either String (Maybe Int))
aisRemoveItem cap cofId linkId = do
  r <- llsdRequest "DELETE" (aisUrl cap ("/item/" ++ uuidToString linkId)) Nothing
  case r of
    Left err -> cofwLog ("del link=" ++ short linkId ++ " FAILED " ++ err) >> pure (Left err)
    Right (st, mr, snip)
      | ok2xx st -> do
          let ver = mr >>= versionFor (uuidToString cofId)
          cofwLog ("del link=" ++ short linkId ++ " status=" ++ show st ++ " cofVersion=" ++ maybe "?" show ver)
          pure (Right ver)
      | otherwise -> do
          cofwLog ("del link=" ++ short linkId ++ " status=" ++ show st ++ " body=" ++ snip)
          pure (Left ("HTTP " ++ show st))

-- | Replace every link in a category (an outfit folder on Update) with the given
-- ones. CategoryLinks-PUT takes a TOP-LEVEL ARRAY of link
-- records (public Inventory API v3 wiki), not the {"links": [...]} map POST takes:
-- the map drew 400 "List of links required." live (A12b OF1' 11-09).
aisReplaceLinks :: String -> LLUUID -> [NewLink] -> IO (Either String (Maybe Int))
aisReplaceLinks cap cofId targets = do
  tid <- generateUUID
  let body = LLSDArray (V.fromList (map linkRecord targets))
      url = aisUrl cap ("/category/" ++ uuidToString cofId ++ "/links?tid=" ++ uuidToString tid)
  r <- llsdRequest "PUT" url (Just body)
  case r of
    Left err -> cofwLog ("replace n=" ++ show (length targets) ++ " FAILED " ++ err) >> pure (Left err)
    Right (st, mr, snip)
      | ok2xx st -> do
          let ver = mr >>= versionFor (uuidToString cofId)
          cofwLog ("replace n=" ++ show (length targets) ++ " status=" ++ show st ++ " cofVersion=" ++ maybe "?" show ver)
          pure (Right ver)
      | otherwise -> do
          cofwLog ("replace n=" ++ show (length targets) ++ " status=" ++ show st ++ " body=" ++ snip)
          pure (Left ("HTTP " ++ show st))

-- | Read the server's COF links fresh over AISv3.
aisReadLinks :: String -> LLUUID -> IO (Either String [CofLink])
aisReadLinks cap cofId = do
  r <- llsdRequest "GET" (aisUrl cap ("/category/" ++ uuidToString cofId ++ "/links")) Nothing
  case r of
    Left err -> cofwLog ("read FAILED " ++ err) >> pure (Left err)
    Right (st, mr, snip)
      | ok2xx st, Just v <- mr -> do
          let ls = dedupe (collectLinks v)
          cofwLog ("read status=" ++ show st ++ " links=" ++ show (length ls))
          pure (Right ls)
      | otherwise -> do
          cofwLog ("read status=" ++ show st ++ " body=" ++ snip)
          pure (Left ("HTTP " ++ show st))
  where
    dedupe = Map.elems . Map.fromList . map (\l -> (uuidToString (clLinkId l), l))

-- | The COF's current version, from a FetchInventoryDescendents2 of the COF alone.
cofVersionViaFetch :: String -> LLUUID -> LLUUID -> IO (Maybe Int)
cofVersionViaFetch fetchCap agentId cofId = do
  let one = LLSDMap $ Map.fromList
        [ ("folder_id", LLSDUUID cofId)
        , ("owner_id", LLSDUUID agentId)
        , ("fetch_folders", LLSDBool False)
        , ("fetch_items", LLSDBool False)
        , ("sort_order", LLSDInteger 0)
        ]
  r <- llsdRequest "POST" fetchCap (Just (LLSDMap (Map.fromList [("folders", LLSDArray (V.singleton one))])))
  pure $ case r of
    Right (st, Just (LLSDMap m), _) | ok2xx st, Just (LLSDArray a) <- Map.lookup "folders" m ->
      listToMaybe [ n | LLSDMap fm <- V.toList a, Just n <- [intOf =<< Map.lookup "version" fm] ]
    _ -> Nothing

-- | Ask the server to rebake from the COF at a given version. Right True on an
-- accepted request; Right False with the version the reply expects, if it names one.
requestRebake :: String -> Int -> IO (Either String (Bool, Maybe Int))
requestRebake cap ver = do
  r <- llsdRequest "POST" cap (Just (LLSDMap (Map.fromList [("cof_version", LLSDInteger (fromIntegral ver))])))
  case r of
    Left err -> cofwLog ("rebake cof_version=" ++ show ver ++ " FAILED " ++ err) >> pure (Left err)
    Right (st, mr, snip) -> do
      let m = case mr of { Just (LLSDMap mm) -> mm; _ -> Map.empty }
          success = maybe (ok2xx st) id (boolOf =<< Map.lookup "success" m)
          expected = intOf =<< Map.lookup "expected" m
          accepted = ok2xx st && success
      cofwLog ("rebake cof_version=" ++ show ver ++ " status=" ++ show st ++ " success=" ++ show accepted
               ++ (if accepted then "" else " body=" ++ snip))
      pure (Right (accepted, expected))

-- ---------------------------------------------------------------------------
-- W3: an outfit Load (or a multi-select Wear) as ONE batch

-- | Load = REPLACE: after it the COF links exactly the outfit's items, except
-- that a body-part slot the outfit does not fill keeps its part. A multi-select
-- Wear = ADD: nothing is taken off, but a body part still replaces its slot.
data BatchMode = BatchReplace | BatchAdd
  deriving (Eq, Show)

data BatchKind
  = BkClothing
  | BkObject
  | BkBodyPart
  | BkGesture    -- ^ Only a server outfit brings one (Viewer.OutfitStore.outfitLinks). The COF links it; there is
                 --   nothing to put on and nothing to bake.
  deriving (Eq, Show)

-- | One item a batch wears: always a BASE item, never a link ('resolveBatchIds').
data BatchTarget = BatchTarget
  { btId      :: !LLUUID
  , btKind    :: !BatchKind
  , btInvType :: !Int
  , btName    :: !String
  , btDesc    :: !String  -- ^ goes into the description of its link: its place among the clothing layers ('NewLink')
  } deriving (Eq, Show)

batchLink :: BatchTarget -> NewLink
batchLink t = NewLink (btId t) (btInvType t) (btName t) (btDesc t)

-- | What our inventory tree holds for one record id.
data TreeRec = TreeRec
  { trAssetType :: !Int
  , trInvType   :: !Int
  , trAssetId   :: !String  -- ^ for a link (asset type 24): the item it points at
  , trName      :: !String
  } deriving (Eq, Show)

-- | Saved or selected ids -> BASE items. A base item in our tree is itself; a
-- link in our tree whose target is in our tree is that target; anything else
-- (an id we do not hold, e.g. a saved COF link id that died when the item was
-- taken off, a folder link, an item that is not clothing, an object or a body
-- part) is UNRESOLVED: returned with the reason and never planned. Each base
-- item comes out once, in first-seen order.
resolveBatchIds :: (String -> Maybe TreeRec) -> [String] -> ([BatchTarget], [(String, String)])
resolveBatchIds look ids = (dedupeTargets [ t | Right t <- rs ], [ (i, why) | (i, Left why) <- zip ids rs ])
  where
    rs = map resolve ids
    resolve i = case look i of
      Nothing -> Left "not in our inventory"
      Just r
        | trAssetType r == 24 -> case look (trAssetId r) of
            Just t | trAssetType t /= 24, trAssetType t /= 25 -> target (trAssetId r) t
            _ -> Left "a link whose item is not in our inventory"
        | trAssetType r == 25 -> Left "a folder link"
        | otherwise -> target i r
    target i r = case (uuidFromString i, kindOf r) of
      (Just u, Just k) -> Right (BatchTarget u k (trInvType r) (trName r) "")
      (Nothing, _) -> Left "not an item id"
      (_, Nothing) -> Left "not clothing, an object or a body part"
    kindOf r = batchKind (trAssetType r) (trInvType r)

-- | What a person can wear, by asset type and inventory type.
batchKind :: Int -> Int -> Maybe BatchKind
batchKind assetType invType
  | invType == 6 || assetType == 6 = Just BkObject
  | assetType == 13 = Just BkBodyPart
  | assetType == 5 = Just BkClothing
  | otherwise = Nothing

-- | What the server says about one item.
data ItemAnswer
  = ItemThere TreeRec      -- ^ it exists
  | ItemGone               -- ^ it does not exist (any more): the server said so
  | ItemNoAnswer String    -- ^ nobody knows: no usable answer, and why
  deriving (Eq, Show)

-- | Ask AISv3 for one item (GET /item/{id}). 410 means that it is gone (Linden's viewer: "Item does not exist or was
-- already deleted from server", LGPL source, commit 7cf7086a, llaisapi.cpp:886; it takes no other number for that). 404
-- is also what an address says to everything once it is no longer ours, after a teleport for example. So 404 counts only
-- when the same address then shows us @known@, an item that exists. Everything else is no answer: a failure, a broken
-- connection, 30 seconds without a reply ('llsdRequest'), a reply that is not the item.
aisAskItem :: String -> LLUUID -> LLUUID -> IO ItemAnswer
aisAskItem cap known item = do
  (status, said) <- ask item
  answer <- if status /= 404 then pure said else do
    (_, other) <- ask known
    pure $ case other of
      ItemThere _ -> ItemGone
      _           -> ItemNoAnswer "HTTP 404, and an item that exists isn't shown, either"
  cofwLog ("item " ++ take 8 (uuidToString item) ++ ": " ++ case answer of
    ItemThere r -> "is there (" ++ show status ++ "), type " ++ show (trAssetType r) ++ "/" ++ show (trInvType r)
    ItemGone -> "is gone (" ++ show status ++ ")"
    ItemNoAnswer why -> "no answer: " ++ why)
  pure answer
  where
    -- The HTTP number (0: there was none) and what it means.
    ask :: LLUUID -> IO (Int, ItemAnswer)
    ask i = do
      r <- llsdRequest "GET" (aisUrl cap ("/item/" ++ uuidToString i)) Nothing
      pure $ case r of
        Left why -> (0, ItemNoAnswer why)
        Right (410, _, _) -> (410, ItemGone)
        Right (st, reply, _)
          | ok2xx st, Just v@(LLSDMap m) <- reply, Just (LLSDInteger _) <- Map.lookup "type" m
          , it <- parseItem v, iiItemId it == i ->
              (st, ItemThere (TreeRec (iiType it) (iiInvType it) (uuidToString (iiAssetId it)) (iiName it)))
          | ok2xx st -> (st, ItemNoAnswer ("HTTP " ++ show st ++ ", but not the item"))
          | otherwise -> (st, ItemNoAnswer ("HTTP " ++ show st))

-- | Each target once, in first-seen order.
dedupeTargets :: [BatchTarget] -> [BatchTarget]
dedupeTargets = go Set.empty
  where
    go _ [] = []
    go seen (t : ts)
      | Set.member (btId t) seen = go seen ts
      | otherwise = t : go (Set.insert (btId t) seen) ts

-- | One batch, planned on ONE fresh checked COF read and fresh records of the
-- batch's body parts. Adds go out first (one POST), deletes after them.
data BatchPlan = BatchPlan
  { bpAdds      :: ![BatchTarget]               -- ^ new COF links, all in one POST
  , bpDeletes   :: ![LLUUID]                    -- ^ COF link ids, guarded again after the adds
  , bpFills     :: ![(EWearableType, LLUUID)]   -- ^ body-part slots the batch fills, with the part
  , bpAttach    :: ![LLUUID]                    -- ^ objects to attach once linked (Add flag)
  , bpDetach    :: ![(LLUUID, LLUUID)]          -- ^ (link, object): detach once that link is deleted
  , bpWanted    :: ![LLUUID]                    -- ^ the items the batch ends wearing
  , bpSkipped   :: ![(LLUUID, String)]          -- ^ targets not planned, and why
  , bpKeptOther :: ![LLUUID]                    -- ^ links REPLACE keeps: not clothing, an object or a gesture
  , bpGestures  :: ![LLUUID]                    -- ^ the deletes that are gestures: no bake for them
  } deriving (Eq, Show)

-- | What a COF link points at, read from the same reply (finer than 'TargetKind').
data LinkClass = LcClothing | LcObject | LcBodyPart | LcGesture | LcOther
  deriving (Eq, Show)

-- | The batch plan, pure. Left = a read failed: nothing at all may be sent.
-- Targets are deduplicated; one already linked is not added again (FU3). A body
-- part's slot comes from its fresh record (W2); the first part of a slot fills
-- it and replaces the slot's other links; a part no fresh read finds is skipped,
-- so its slot keeps what it has. REPLACE also deletes the link of every clothing
-- item or object the batch does not wear (objects are then detached; HUDs are
-- objects too: our worn state has no attach point to tell them apart), and of
-- every gesture the batch does not bring, as Linden's viewer does (LGPL source,
-- commit 7cf7086a, llappearancemgr.cpp:2131-2256, updateCOF: the COF gets the
-- outfit's gestures and loses the old ones). A link whose target the reply does
-- not show as one of these is kept. ADD deletes nothing but the old links of
-- the slots it fills.
planOutfitBatch :: BatchMode -> LLUUID -> Either String [InventoryItem] -> Either String [InventoryItem]
                -> [BatchTarget] -> Either String BatchPlan
planOutfitBatch mode cof cofRead partsRead targets0 = do
  items <- either (\w -> Left ("the COF could not be read: " ++ w)) Right cofRead
  parts <- either (\w -> Left ("a body part could not be read: " ++ w)) Right partsRead
  let recs = cofRecords cof items
      linked t = any ((== t) . crTarget) recs
      targets = dedupeTargets targets0
      partSlot t = listToMaybe [ s | it <- parts, iiItemId it == t, iiType it /= 24, Just s <- [bodyPartSlot it] ]
      step (fs, ws, sk) t = case btKind t of
        BkBodyPart -> case partSlot (btId t) of
          Nothing -> (fs, ws, sk ++ [(btId t, "not found as a body part by a fresh read")])
          Just s
            | Just _ <- lookup s fs ->
                (fs, ws, sk ++ [(btId t, "its " ++ slotName s ++ " slot is filled by another part of this batch")])
            | otherwise -> (fs ++ [(s, btId t)], ws ++ [t], sk)
        _ -> (fs, ws ++ [t], sk)
      (fills, wanted, skipped) = foldl' step ([], [], []) targets
      wantedIds = Set.fromList (map btId wanted)
      adds = [ t | t <- wanted, not (linked (btId t)) ]
      targetRecs = Map.fromList [ (uuidToString (iiItemId it), it) | it <- items, iiType it /= 24, iiType it /= 25 ]
      classOf r = case crKind r of
        TkBodyPart _ -> LcBodyPart
        TkUnknown -> LcOther
        TkOther -> case Map.lookup (uuidToString (crTarget r)) targetRecs of
          Just it | iiInvType it == 6 || iiType it == 6 -> LcObject
                  | iiType it == 5 -> LcClothing
                  | iiType it == 21 -> LcGesture
          _ -> LcOther
      slotDel r = case crKind r of
        TkBodyPart s | Just f <- lookup s fills -> crTarget r /= f
        _ -> False
      unwanted r = not (Set.member (crTarget r) wantedIds)
      replaceDel r = mode == BatchReplace && unwanted r && classOf r `elem` [LcClothing, LcObject, LcGesture]
      dels = [ r | r <- recs, slotDel r || replaceDel r ]
  pure BatchPlan
    { bpAdds = adds
    , bpDeletes = map crLink dels
    , bpFills = fills
    , bpAttach = [ btId t | t <- adds, btKind t == BkObject ]
    , bpDetach = [ (crLink r, crTarget r) | r <- dels, classOf r == LcObject ]
    , bpWanted = map btId wanted
    , bpSkipped = skipped
    , bpKeptOther = [ crLink r | mode == BatchReplace, r <- recs, unwanted r, classOf r == LcOther ]
    , bpGestures = [ crLink r | r <- dels, classOf r == LcGesture ]
    }

-- | Which planned deletes may go, decided on the ONE re-read taken after the
-- adds, in order, each as if the earlier allowed ones were done: 'cofDelDecision'
-- on what the COF holds by then (so no delete ever empties a body-part slot),
-- and a filled slot's old link only once this read shows the slot's new part
-- linked (a failed add never costs the slot its old part).
batchDeletesOnRead :: LLUUID -> [InventoryItem] -> BatchPlan -> [(LLUUID, Either String ())]
batchDeletesOnRead cof items0 plan = go items0 (bpDeletes plan)
  where
    newPartIn s = case lookup s (bpFills plan) of
      Just p -> any ((== p) . crTarget) (slotLinks (cofRecords cof items0) s)
      Nothing -> True
    go _ [] = []
    go items (d : ds) =
      let dec = do
            cofDelDecision cof d items
            case [ s | r <- cofRecords cof items, crLink r == d, TkBodyPart s <- [crKind r] ] of
              (s : _) | not (newPartIn s) -> Left ("the new " ++ slotName s ++ " link is not in the COF yet")
              _ -> Right ()
          items' = either (const items) (const (filter ((/= d) . iiItemId) items)) dec
      in (d, dec) : go items' ds

-- | W3: link several items into the COF with ONE AISv3 POST (the `links` array
-- 'aisAddLink' sends with one record). Right (the COF version when the reply
-- names it). Which links landed is read back from the COF, not from this reply.
aisAddLinks :: String -> LLUUID -> [NewLink] -> IO (Either String (Maybe Int))
aisAddLinks cap cofId targets = do
  tid <- generateUUID
  let body = LLSDMap (Map.fromList [("links", LLSDArray (V.fromList (map linkRecord targets)))])
      url = aisUrl cap ("/category/" ++ uuidToString cofId ++ "?tid=" ++ uuidToString tid)
      what = "add n=" ++ show (length targets) ++ " targets=" ++ unwords (map (short . nlTarget) targets)
  r <- llsdRequest "POST" url (Just body)
  case r of
    Left err -> cofwLog (what ++ " FAILED " ++ err) >> pure (Left err)
    Right (st, mr, snip)
      | ok2xx st -> do
          let created = maybe [] (idsUnder "_created_items") mr
              ver = mr >>= versionFor (uuidToString cofId)
          cofwLog (what ++ " status=" ++ show st ++ " created=" ++ show (length created)
                   ++ " cofVersion=" ++ maybe "?" show ver)
          pure (Right ver)
      | otherwise -> do
          cofwLog (what ++ " status=" ++ show st ++ " body=" ++ snip)
          pure (Left ("HTTP " ++ show st))

-- | The error of a failed 'aisAddLinks': did the server refuse it (a 4xx)? Then nothing was written. After any other
-- error nobody knows: the answer was lost ('llsdRequest'), or the server broke down over the request (a 5xx).
refusedWrite :: String -> Bool
refusedWrite = isPrefixOf "HTTP 4"

-- | W3: the batch's deletes, ALL guarded on one fresh read taken after the adds
-- ('batchDeletesOnRead'). A refused id is never sent; the first failed DELETE
-- stops the rest. (deleted link ids in order, the last COF version a reply
-- named, whether a DELETE failed).
aisRemoveCofLinksOnRead :: String -> LLUUID -> [InventoryItem] -> BatchPlan -> IO ([LLUUID], Maybe Int, Bool)
aisRemoveCofLinksOnRead ais cofId items plan = go (batchDeletesOnRead cofId items plan) [] Nothing
  where
    go [] done ver = pure (reverse done, ver, False)
    go ((d, Left why) : ds) done ver = do
      cofwLog ("refuse del " ++ short d ++ ": " ++ why ++ " (batch read: "
               ++ show (length (cofRecords cofId items)) ++ " links)")
      go ds done ver
    go ((d, Right ()) : ds) done ver = do
      r <- aisRemoveItem ais cofId d
      case r of
        Left _ -> pure (reverse done, ver, True)
        Right v -> go ds (d : done) (maybe ver Just v)

-- ---------------------------------------------------------------------------
-- The link to the outfit that is worn

-- | What becomes of the COF's links to outfit FOLDERS (asset type 25). Linden's viewers keep one, to the outfit that is
-- worn, and their "Save" writes what is worn into THAT outfit: a link to another one costs the person that outfit.
-- Without any such link their "Save" is off and does no harm (LGPL source, commit 7cf7086a, llappearancemgr.cpp:1367,
-- 2066, 2236, 3304, 3599).
data OutfitLinkPlan = OutfitLinkPlan
  { olMissing :: !Bool      -- ^ no link leads to this outfit
  , olDeletes :: ![LLUUID]  -- ^ these links go, by their OWN ids: those to other outfits, and all but one to this one
  , olStrange :: ![LLUUID]  -- ^ these stay: they lead to a folder that is no outfit
  } deriving (Eq, Show)

-- | The plan for this outfit, pure, on one read of the COF. @isOutfit@: is this folder an outfit (folder type 47), or can
-- it be one?
outfitLinkPlan :: LLUUID -> (LLUUID -> Bool) -> LLUUID -> [InventoryItem] -> OutfitLinkPlan
outfitLinkPlan cofId isOutfit outfit items = OutfitLinkPlan
  { olMissing = null ours
  , olDeletes = map iiItemId (drop 1 ours ++ others)
  , olStrange = map iiItemId strange
  }
  where
    (ours, rest) = partition ((== outfit) . iiAssetId) [ l | l <- items, iiType l == 25, iiParentId l == cofId ]
    (others, strange) = partition (isOutfit . iiAssetId) rest

-- | In a Wear of this outfit, when all its things are in and before the first old thing comes off: the links to other
-- outfits go. The old things come off one by one; if that breaks off (a teleport, the end of the program), the new things
-- would stand under the name of the old outfit. Gives back the read without the links that are gone; 'aisNameOutfit'
-- tries the others once more.
aisUnnameOthers :: String -> LLUUID -> (LLUUID -> Bool) -> LLUUID -> [InventoryItem] -> IO [InventoryItem]
aisUnnameOthers cap cofId isOutfit outfit items = do
  gone <- filterM (fmap isRight . aisRemoveItem cap cofId) (olDeletes (outfitLinkPlan cofId isOutfit outfit items))
  pure (filter ((`notElem` gone) . iiItemId) items)

-- | After a Wear or a Save of this outfit: make the COF name it. Inside their hold of the COF lock and before the
-- rebake, because every write raises the COF's version. @name@ = the outfit's name when it is worn whole, or when what is
-- worn was saved in it. Nothing = its Wear changed something and did not get everything on: no outfit is worn then, so no
-- link is added and those to other outfits go. @had@ = the last read of the COF; when that leaves nothing to do, nothing
-- is sent or read. Else the new link goes in first, and one fresh read after it decides what goes. When that read fails
-- @had@ decides: as long as a link to another outfit is there, that outfit is in danger. Whatever fails is a line in
-- the log and nothing else; the next Wear finds what is left.
aisNameOutfit :: String -> String -> LLUUID -> LLUUID -> (LLUUID -> Bool) -> LLUUID -> Maybe String -> [InventoryItem] -> IO ()
aisNameOutfit cap fetchCap agentId cofId isOutfit outfit name had = do
  r <- try $ if null new && null (olDeletes (plan had)) then stays (plan had) else do
    unless (null new) $ void (aisAddLinks cap cofId new)
    fresh <- fetchSettledFolderR fetchCap agentId cofId
    now <- case plan . snd <$> fresh of
      Left why -> plan had <$ say ("the last read decides what goes: " ++ why)
      Right p  -> p <$ when (olMissing p && not (null new)) (say "the new link is not in the COF")
    stays now
    mapM_ (aisRemoveItem cap cofId) (olDeletes now)
  case r :: Either SomeException () of
    Left e   -> say ("stopped: " ++ take 200 (showHttpError e))
    Right () -> pure ()
  where
    plan = outfitLinkPlan cofId isOutfit outfit
    new = [ NewLink outfit 8 n "" | Just n <- [name], olMissing (plan had) ]
    say what = cofwLog ("outfit link " ++ short outfit ++ ": " ++ what)
    stays p = forM_ (olStrange p) $ \l -> say ("the link " ++ short l ++ " leads to a folder that is no outfit, it stays")
