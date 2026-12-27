{-# LANGUAGE OverloadedStrings #-}
-- | Inventory fetching via capabilities (FetchInventoryDescendents2).
module Viewer.Inventory
  ( InventoryItem(..)
  , InventoryFolder(..)
  , InventoryNode(..)
  , fetchInventoryFolder
  , fetchInventoryFolderR
  , fetchWholeFolderR
  , fetchSettledFolderR
  , fetchReplyFor
  , wholeReplyFor
  , onFolderRead
  , fetchInventoryFolders
  , moveInventoryItems
  , removeInventoryItems
  , createInventoryCategory
  , purgeInventoryFolder
  , updateInventoryItem
  , updateInventoryFolder
  , postCapability
  , parseItem
  , stripXmlDecl
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Vector as V
import qualified Viewer.ReplayHttpClient as HC
import Viewer.HttpErrorText (showHttpError)
import qualified Network.HTTP.Client.TLS as TLS
import qualified Network.HTTP.Types.Status as HT
import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Data.Bits (xor)
import Data.Int (Int32)
import Data.List (sort)
import Data.Word (Word32)

import LLCommon.UUID (LLUUID(..), uuidToString, uuidFromString, nullUUID)
import LLCommon.LLSD
import LLCommon.LLSDSerialize (serializeXML, deserialize)
import System.IO (hFlush, stdout)

-- | An inventory item (object, texture, script, notecard, etc.)
data InventoryItem = InventoryItem
  { iiName       :: !String
  , iiItemId     :: !LLUUID
  , iiAssetId    :: !LLUUID
  , iiParentId   :: !LLUUID
  , iiType       :: !Int     -- ^ Asset type (0=texture, 5=clothing, 6=object, 7=notecard, 10=script, ...)
  , iiInvType    :: !Int     -- ^ Inventory type
  , iiFlags      :: !Int
  , iiDesc       :: !String
  , iiCreatorId  :: !LLUUID
  , iiOwnerId    :: !LLUUID
  , iiGroupId    :: !LLUUID
  , iiCreatedAt  :: !Int     -- ^ Epoch seconds
  , iiPermBase   :: !Word32
  , iiPermOwner  :: !Word32
  , iiPermGroup  :: !Word32
  , iiPermEvery  :: !Word32
  , iiPermNext   :: !Word32
  , iiSaleType   :: !Int
  , iiSalePrice  :: !Int
  , iiLastOwnerId :: !LLUUID  -- ^ permissions.last_owner_id: who held it before us (null when the server sends none)
  } deriving (Show)

-- | An inventory folder.
data InventoryFolder = InventoryFolder
  { ifName       :: !String
  , ifFolderId   :: !LLUUID
  , ifParentId   :: !LLUUID
  , ifType       :: !Int     -- ^ Folder preferred type (-1=any, 0=texture, 6=object, ...)
  , ifVersion    :: !Int
  } deriving (Show)

-- | A node in the inventory tree.
data InventoryNode
  = InvFolder InventoryFolder
  | InvItem InventoryItem
  deriving (Show)

-- | Fetch the contents of an inventory folder via FetchInventoryDescendents2.
-- Returns (folders, items) contained in the requested folder. Any failure
-- (transport, HTTP status, LLSD parse) returns ([], []), the same as an empty
-- folder: a caller that REPLACES state from the reply uses 'fetchInventoryFolderR'.
fetchInventoryFolder :: String -> LLUUID -> LLUUID -> LLUUID -> Bool -> IO ([InventoryFolder], [InventoryItem])
fetchInventoryFolder capUrl ownerId folderId agentId fetchItems = do
  r <- fetchFolderRaw capUrl ownerId folderId fetchItems
  case r of
    Left _ -> return ([], [])
    Right llsd -> logGot folderId (parseFetchResponse llsd)

-- | 'fetchInventoryFolder' that says when the read failed: Left on a transport /
-- HTTP / parse failure, or when the reply holds no entry for the requested
-- folder ('fetchReplyFor'). The COF worn snapshot uses it: ([], []) from a
-- failed read is not an empty COF (outfits FU4, 10-23).
fetchInventoryFolderR :: String -> LLUUID -> LLUUID -> LLUUID -> Bool
                      -> IO (Either String ([InventoryFolder], [InventoryItem]))
fetchInventoryFolderR capUrl ownerId folderId _agentId fetchItems = do
  r <- fetchFolderRaw capUrl ownerId folderId fetchItems
  case r >>= fetchReplyFor folderId of
    Left why -> return (Left why)
    Right fi -> Right <$> logGot folderId fi

-- | 'fetchInventoryFolderR' for a caller that takes something off because this folder lacks it: a reply that holds less
-- than the folder has is a failed read here ('wholeReplyFor').
fetchWholeFolderR :: String -> LLUUID -> LLUUID -> IO (Either String ([InventoryFolder], [InventoryItem]))
fetchWholeFolderR capUrl ownerId folderId = do
  r <- fetchFolderRaw capUrl ownerId folderId True
  case r >>= wholeReplyFor folderId of
    Left why -> return (Left why)
    Right fi -> Right <$> logGot folderId fi

-- | 'fetchInventoryFolderR' for a caller that replaces something by what this folder holds. When the reply holds less than
-- the folder's own number of children ('wholeReplyFor'), it asks once more, a second later: the whole folder, or the same
-- children again, is the answer; other children are a failed read. The same again has to do, because nobody has seen yet
-- if that number counts links the server does not send.
fetchSettledFolderR :: String -> LLUUID -> LLUUID -> IO (Either String ([InventoryFolder], [InventoryItem]))
fetchSettledFolderR capUrl ownerId folderId = ask >>= either (pure . Left) settle
  where
    -- What is missing, if we know of something, and what came.
    ask = do
      r <- fetchFolderRaw capUrl ownerId folderId True
      case r >>= fetchReplyFor folderId of
        Left why   -> pure (Left why)
        Right came -> do
          got <- logGot folderId came
          pure (Right (either Just (const Nothing) (r >>= wholeReplyFor folderId), got))
    settle (Nothing, got) = pure (Right got)
    settle (Just short, got) = do
      putStrLn ("[Inventory] " ++ short ++ ": asking once more") >> hFlush stdout
      threadDelay 1000000
      again <- ask
      pure $ case again of
        Left why -> Left why
        Right (Nothing, got2) -> Right got2
        Right (Just _, got2)
          | children got2 == children got -> Right got2
          | otherwise -> Left (short ++ ", and the second one holds others")
    children (folders, items) = sort (map ifFolderId folders ++ map iiItemId items)

logGot :: LLUUID -> ([InventoryFolder], [InventoryItem]) -> IO ([InventoryFolder], [InventoryItem])
logGot folderId (folders, items) = do
  putStrLn $ "[Inventory] Got " ++ show (length folders) ++ " folders, "
           ++ show (length items) ++ " items for "
           ++ take 8 (uuidToString folderId)
  hFlush stdout
  return (folders, items)

-- | One FetchInventoryDescendents2 request for one folder: the reply's LLSD, or
-- Left (logged) on a transport / HTTP / parse failure.
fetchFolderRaw :: String -> LLUUID -> LLUUID -> Bool -> IO (Either String LLSD)
fetchFolderRaw capUrl ownerId folderId fetchItems = do
  let reqBody = LLSDMap $ Map.fromList
        [ ("folders", LLSDArray $ V.singleton $ LLSDMap $ Map.fromList
            [ ("folder_id", LLSDUUID folderId)
            , ("owner_id", LLSDUUID ownerId)
            , ("fetch_folders", LLSDBool True)
            , ("fetch_items", LLSDBool fetchItems)
            , ("sort_order", LLSDInteger 0)
            ])
        ]
      bodyXml = serializeXML reqBody
  result <- try $ do
    mgr <- TLS.newTlsManager
    req0 <- HC.parseRequest capUrl
    let req = req0
              { HC.method = "POST"
              , HC.requestBody = HC.RequestBodyBS bodyXml
              , HC.requestHeaders =
                  [ ("Content-Type", "application/llsd+xml")
                  , ("Accept", "application/llsd+xml")
                  ]
              , HC.responseTimeout = HC.responseTimeoutMicro (30 * 1000000)
              }
    HC.httpLbs req mgr
  case result :: Either SomeException (HC.Response LBS.ByteString) of
    Left e -> do
      putStrLn $ "[Inventory] HTTP error: " ++ showHttpError e
      return (Left "transport error")
    Right resp -> do
      let status = HT.statusCode (HC.responseStatus resp)
          bodyBytes = LBS.toStrict (HC.responseBody resp)
      if status < 200 || status >= 300
        then do
          putStrLn $ "[Inventory] HTTP " ++ show status
          return (Left ("HTTP " ++ show status))
        else case deserialize (stripXmlDecl bodyBytes) of
          Left err -> do
            putStrLn $ "[Inventory] LLSD parse error: " ++ err
            return (Left "LLSD parse error")
          Right llsd -> return (Right llsd)

-- | Pure: the reply's entry for exactly this folder, parsed as
-- 'parseFetchResponse' parses one. Left when the reply has no folders array or
-- no entry whose folder_id is this folder (a refused folder comes back in
-- "bad_folders" with no entry here). An entry with no items is a Right: an
-- empty folder. A single entry that names no folder_id at all is taken as the
-- answer (a reply format without the key must not read as a failure).
fetchReplyFor :: LLUUID -> LLSD -> Either String ([InventoryFolder], [InventoryItem])
fetchReplyFor folderId reply = parseFolderEntry <$> replyEntry folderId reply

-- | 'fetchReplyFor' that also says Left when the entry holds fewer children than its own "descendents" number. That
-- number counts the folder's own items and folders; the items its links point at come on top of them in the reply (the
-- same in all 7 replies of our recordings, 12-22). Nobody has seen yet if the folder that a folder link points at comes
-- along, too, so a folder counts by its parent as well. Linden's viewer calls a folder incomplete by this comparison
-- (LGPL source, commit 7cf7086a, llinventorymodel.cpp:2838, isCategoryComplete).
wholeReplyFor :: LLUUID -> LLSD -> Either String ([InventoryFolder], [InventoryItem])
wholeReplyFor folderId reply = do
  entry <- replyEntry folderId reply
  let got@(_, items) = parseFolderEntry entry
      folders = case Map.lookup "categories" entry of
        Just (LLSDArray cats) -> [ getUUID "parent_id" c | LLSDMap c <- V.toList cats ]
        _ -> []
      own = length (filter (`elem` [folderId, nullUUID]) (map iiParentId items ++ folders))
      said = getInt "descendents" entry
  if own < said then Left ("the reply holds " ++ show own ++ " of the folder's " ++ show said ++ " children") else Right got

-- | The reply's entry for this folder, by the rules of 'fetchReplyFor'.
replyEntry :: LLUUID -> LLSD -> Either String (Map.Map String LLSD)
replyEntry folderId (LLSDMap m) = case Map.lookup "folders" m of
  Just (LLSDArray arr) ->
    let entries = V.toList arr
    in case [ f | LLSDMap f <- entries, getUUID "folder_id" f == folderId ] of
         (f : _) -> Right f
         [] | [LLSDMap f] <- entries, getUUID "folder_id" f == nullUUID -> Right f
            | otherwise -> Left ("no entry for folder " ++ take 8 (uuidToString folderId) ++ " in the reply ("
                                 ++ show (length entries) ++ " entries"
                                 ++ (if Map.member "bad_folders" m then ", bad_folders present)" else ")"))
  _ -> Left "the reply has no folders array"
replyEntry _ _ = Left "the reply is not a map"

{-# INLINE onFolderRead #-}
-- | One folder read for the Inventory panel: a good read (an empty folder too)
-- goes to @merge@, which files it and marks the folder fetched; a FAILED read
-- goes to @failed@ only, never to @merge@, so the folder stays unfetched and the
-- next open reads it again. Merging a failed read's ([], []) marked the folder
-- fetched and empty for the whole session (invFetched follow-up, 10-23).
onFolderRead :: Monad m => (String -> m ()) -> (([InventoryFolder], [InventoryItem]) -> m a)
             -> Either String ([InventoryFolder], [InventoryItem]) -> m (Either String a)
onFolderRead failed merge r = case r of
  Left why -> failed why >> pure (Left why)
  Right fi -> Right <$> merge fi

-- | [INVPRE] Fetch SEVERAL folders in ONE FetchInventoryDescendents2 request (the cap takes a
-- "folders" array and answers one entry per folder, keyed "folder_id"), on the caller's HTTP
-- manager so a whole-inventory preload does not open a TLS session per folder. Right carries each
-- answered folder's direct children, the folders the sim refused ("bad_folders"), and the reply
-- size in bytes. Left on any transport / HTTP / parse failure: the caller keeps the batch queued.
fetchInventoryFolders :: HC.Manager -> String -> LLUUID -> [LLUUID]
                      -> IO (Either String ([(LLUUID, [InventoryFolder], [InventoryItem])], [LLUUID], Int))
fetchInventoryFolders mgr capUrl ownerId folderIds = do
  let one fid = LLSDMap $ Map.fromList
        [ ("folder_id", LLSDUUID fid)
        , ("owner_id", LLSDUUID ownerId)
        , ("fetch_folders", LLSDBool True)
        , ("fetch_items", LLSDBool True)
        , ("sort_order", LLSDInteger 0)
        ]
      bodyXml = serializeXML (LLSDMap (Map.fromList [("folders", LLSDArray (V.fromList (map one folderIds)))]))
  result <- try $ do
    req0 <- HC.parseRequest capUrl
    let req = req0
              { HC.method = "POST"
              , HC.requestBody = HC.RequestBodyBS bodyXml
              , HC.requestHeaders =
                  [ ("Content-Type", "application/llsd+xml")
                  , ("Accept", "application/llsd+xml")
                  ]
              , HC.responseTimeout = HC.responseTimeoutMicro (30 * 1000000)
              }
    HC.httpLbs req mgr
  pure $ case result :: Either SomeException (HC.Response LBS.ByteString) of
    Left e -> Left ("HTTP error: " ++ take 160 (showHttpError e))
    Right resp ->
      let status = HT.statusCode (HC.responseStatus resp)
          bodyBytes = LBS.toStrict (HC.responseBody resp)
      in if status < 200 || status >= 300
           then Left ("HTTP " ++ show status)
           else case deserialize (stripXmlDecl bodyBytes) of
             Left err -> Left ("LLSD parse error: " ++ take 160 err)
             Right (LLSDMap m) ->
               let answered = case Map.lookup "folders" m of
                     Just (LLSDArray arr) -> [ r | LLSDMap fm <- V.toList arr, Just r <- [parseFolderResp fm] ]
                     _ -> []
                   bad = case Map.lookup "bad_folders" m of
                     Just (LLSDArray arr) -> [ u | v <- V.toList arr, Just u <- [badId v] ]
                     _ -> []
               in Right (answered, bad, BS.length bodyBytes)
             Right _ -> Left "LLSD reply is not a map"
  where
    parseFolderResp fm = case Map.lookup "folder_id" fm of
      Just (LLSDUUID fid) ->
        let folders = case Map.lookup "categories" fm of
              Just (LLSDArray cats) -> filter (\f -> ifFolderId f /= nullUUID) (map parseFolder (V.toList cats))
              _ -> []
            items = case Map.lookup "items" fm of
              Just (LLSDArray its) -> map parseItem (V.toList its)
              _ -> []
        in Just (fid, folders, items)
      _ -> Nothing
    badId (LLSDUUID u) = Just u
    badId (LLSDMap bm) = case Map.lookup "folder_id" bm of
      Just (LLSDUUID u) -> Just u
      _ -> Nothing
    badId _ = Nothing

-- | POST LLSD XML to a capability URL. Returns True on HTTP 2xx.
postCapability :: String -> LLSD -> IO Bool
postCapability capUrl body = do
  let bodyXml = serializeXML body
  result <- try $ do
    mgr <- TLS.newTlsManager
    req0 <- HC.parseRequest capUrl
    let req = req0
              { HC.method = "POST"
              , HC.requestBody = HC.RequestBodyBS bodyXml
              , HC.requestHeaders =
                  [ ("Content-Type", "application/llsd+xml")
                  , ("Accept", "application/llsd+xml")
                  ]
              , HC.responseTimeout = HC.responseTimeoutMicro (30 * 1000000)
              }
    HC.httpLbs req mgr
  case result :: Either SomeException (HC.Response LBS.ByteString) of
    Left e -> do
      putStrLn $ "[Inventory] Cap POST error: " ++ showHttpError e
      return False
    Right resp -> do
      let status = HT.statusCode (HC.responseStatus resp)
      return (status >= 200 && status < 300)

-- | Move inventory items to new folders.
-- Each tuple is (itemId, newFolderId).
moveInventoryItems :: String -> LLUUID -> [(LLUUID, LLUUID)] -> IO Bool
moveInventoryItems capUrl agentId moves = do
  let items = V.fromList [ LLSDMap $ Map.fromList
                [ ("item_id", LLSDUUID iid)
                , ("folder_id", LLSDUUID fid)
                ] | (iid, fid) <- moves ]
      body = LLSDMap $ Map.fromList
        [ ("agent_id", LLSDUUID agentId)
        , ("items", LLSDArray items)
        ]
  postCapability capUrl body

-- | Remove inventory items.
removeInventoryItems :: String -> LLUUID -> [LLUUID] -> IO Bool
removeInventoryItems capUrl agentId itemIds = do
  let items = V.fromList [ LLSDMap $ Map.fromList
                [ ("item_id", LLSDUUID iid) ] | iid <- itemIds ]
      body = LLSDMap $ Map.fromList
        [ ("agent_id", LLSDUUID agentId)
        , ("items", LLSDArray items)
        ]
  postCapability capUrl body

-- | Create an inventory folder. Returns the new folder UUID on success.
createInventoryCategory :: String -> LLUUID -> LLUUID -> String -> Int -> IO (Maybe LLUUID)
createInventoryCategory capUrl agentId parentId name folderType = do
  let body = LLSDMap $ Map.fromList
        [ ("agent_id", LLSDUUID agentId)
        , ("parent_id", LLSDUUID parentId)
        , ("name", LLSDString name)
        , ("type", LLSDInteger (fromIntegral folderType))
        ]
  let bodyXml = serializeXML body
  result <- try $ do
    mgr <- TLS.newTlsManager
    req0 <- HC.parseRequest capUrl
    let req = req0
              { HC.method = "POST"
              , HC.requestBody = HC.RequestBodyBS bodyXml
              , HC.requestHeaders =
                  [ ("Content-Type", "application/llsd+xml")
                  , ("Accept", "application/llsd+xml")
                  ]
              , HC.responseTimeout = HC.responseTimeoutMicro (30 * 1000000)
              }
    HC.httpLbs req mgr
  case result :: Either SomeException (HC.Response LBS.ByteString) of
    Left e -> do
      putStrLn $ "[Inventory] CreateCategory error: " ++ showHttpError e
      return Nothing
    Right resp -> do
      let status = HT.statusCode (HC.responseStatus resp)
          bodyBytes = LBS.toStrict (HC.responseBody resp)
      if status < 200 || status >= 300
        then return Nothing
        else case deserialize bodyBytes of
          Right (LLSDMap rm) -> case Map.lookup "folder_id" rm of
            Just (LLSDUUID u) -> return (Just u)
            _ -> return Nothing
          _ -> return Nothing

-- | Purge all contents of a folder (e.g. Empty Trash).
purgeInventoryFolder :: String -> LLUUID -> LLUUID -> IO Bool
purgeInventoryFolder capUrl agentId folderId = do
  let body = LLSDMap $ Map.fromList
        [ ("agent_id", LLSDUUID agentId)
        , ("folder_id", LLSDUUID folderId)
        ]
  postCapability capUrl body

-- | Update an inventory item (rename, change description).
-- Uses the UpdateInventoryItem cap.
updateInventoryItem :: String -> LLUUID -> LLUUID -> LLUUID -> String -> String -> IO Bool
updateInventoryItem capUrl agentId itemId folderId newName newDesc = do
  let item = LLSDMap $ Map.fromList
              [ ("item_id", LLSDUUID itemId)
              , ("folder_id", LLSDUUID folderId)
              , ("name", LLSDString newName)
              , ("desc", LLSDString newDesc)
              ]
      body = LLSDMap $ Map.fromList
        [ ("agent_id", LLSDUUID agentId)
        , ("items", LLSDArray (V.singleton item))
        ]
  postCapability capUrl body

-- | Update an inventory folder (rename).
-- Uses the UpdateInventoryFolder cap.
updateInventoryFolder :: String -> LLUUID -> LLUUID -> LLUUID -> String -> Int -> IO Bool
updateInventoryFolder capUrl agentId folderId parentId newName folderType = do
  let folder = LLSDMap $ Map.fromList
              [ ("folder_id", LLSDUUID folderId)
              , ("parent_id", LLSDUUID parentId)
              , ("name", LLSDString newName)
              , ("type", LLSDInteger (fromIntegral folderType :: Int32))
              ]
      body = LLSDMap $ Map.fromList
        [ ("agent_id", LLSDUUID agentId)
        , ("folders", LLSDArray (V.singleton folder))
        ]
  postCapability capUrl body

-- | Parse the FetchInventoryDescendents2 response.
parseFetchResponse :: LLSD -> ([InventoryFolder], [InventoryItem])
parseFetchResponse (LLSDMap m) =
  case Map.lookup "folders" m of
    Just (LLSDArray arr) ->
      case V.toList arr of
        (LLSDMap folderResp : _) -> parseFolderEntry folderResp
        _ -> ([], [])
    _ -> ([], [])
parseFetchResponse _ = ([], [])

-- | One folder entry of a FetchInventoryDescendents2 reply: (subfolders, items).
parseFolderEntry :: Map.Map String LLSD -> ([InventoryFolder], [InventoryItem])
parseFolderEntry folderResp =
          let folders = case Map.lookup "categories" folderResp of
                -- Drop malformed categories with a null/empty folder id. The
                -- null UUID is the parent-key of the whole ROOT bucket in
                -- invNodes (inventory + Library roots), so a child folder with a
                -- null id closes a high-fanout GRAPH CYCLE that hard-freezes the
                -- search render (exponential path blow-up). Belt to the render's
                -- visited-set (Panels.hs) — kill the bad edge at the source too.
                Just (LLSDArray cats) ->
                  filter (\f -> ifFolderId f /= nullUUID) (map parseFolder (V.toList cats))
                _ -> []
              items = case Map.lookup "items" folderResp of
                Just (LLSDArray its) -> map parseItem (V.toList its)
                _ -> []
          in (folders, items)

parseFolder :: LLSD -> InventoryFolder
parseFolder (LLSDMap m) = InventoryFolder
  { ifName     = getStr "name" m
  -- A category inside the "categories" array is keyed "category_id", NOT
  -- "folder_id" ("folder_id" is the key of the ENCLOSING folder-response, one
  -- level up). Reading "folder_id" here gave every fetched subfolder the null
  -- UUID, which is the parent-key of the whole ROOT bucket in invNodes — the
  -- high-fanout graph cycle that eee64a94 then papered over by DROPPING every
  -- null-id category. Net effect since then: no fetch ever returned a single
  -- subfolder, so the folder tree came only from the login skeleton and any
  -- folder created after login (a saved outfit!) was invisible. "folder_id" is
  -- kept as a fallback for grids that spell it the other way.
  , ifFolderId = case getUUID "category_id" m of
                   u | u /= nullUUID -> u
                   _ -> getUUID "folder_id" m
  , ifParentId = getUUID "parent_id" m
  , ifType     = getInt "type_default" m
  , ifVersion  = getInt "version" m
  }
parseFolder _ = InventoryFolder "" nullUUID nullUUID (-1) 0

parseItem :: LLSD -> InventoryItem
parseItem (LLSDMap m) =
  let perms = case Map.lookup "permissions" m of
                Just (LLSDMap pm) -> pm
                _ -> Map.empty
      sale = case Map.lookup "sale_info" m of
               Just (LLSDMap sm) -> sm
               _ -> Map.empty
  in InventoryItem
  { iiName      = getStr "name" m
  , iiItemId    = getUUID "item_id" m
  -- Link records point at their target through "asset_id" on this cap, but
  -- AISv3-shaped replies spell it "linked_id". Prefer the explicit one when the
  -- sim sends it (same rule AttachmentRez.hs already uses on the live COF fetch).
  , iiAssetId   = case getUUID "linked_id" m of
                    u | u /= nullUUID -> u
                    _ -> case getUUID "asset_id" m of
                      u | u /= nullUUID -> u
                      _ -> unhidden (getUUID "shadow_id" m)
  , iiParentId  = getUUID "parent_id" m
  , iiType      = getInt "type" m
  , iiInvType   = getInt "inv_type" m
  , iiFlags     = getInt "flags" m
  , iiDesc      = getStr "desc" m
  , iiCreatorId = getUUID "creator_id" perms
  , iiOwnerId   = getUUID "owner_id" perms
  , iiGroupId   = getUUID "group_id" perms
  , iiCreatedAt = getInt "created_at" m
  , iiPermBase  = getWord32 "base_mask" perms
  , iiPermOwner = getWord32 "owner_mask" perms
  , iiPermGroup = getWord32 "group_mask" perms
  , iiPermEvery = getWord32 "everyone_mask" perms
  , iiPermNext  = getWord32 "next_owner_mask" perms
  , iiSaleType  = getInt "sale_type" sale
  , iiSalePrice = getInt "sale_price" sale
  -- The server sends it as a <string> (getUUID reads LLSDString too).
  , iiLastOwnerId = getUUID "last_owner_id" perms
  }
parseItem _ = InventoryItem "" nullUUID nullUUID nullUUID 0 0 0 "" nullUUID nullUUID nullUUID 0 0 0 0 0 0 0 0 nullUUID

-- | The asset id of an item without full rights (llinventory.cpp, LLInventoryItem::fromLLSD, commit 7cf7086a,
-- Copyright (C) 2010, Linden Research, Inc., LGPL 2.1).
unhidden :: LLUUID -> LLUUID
unhidden u
  | u == nullUUID = u
  | otherwise     = LLUUID (BS.pack (BS.zipWith xor (uuidBytes u) magic))
  where magic = BS.pack [0x3c, 0x11, 0x5e, 0x51, 0x04, 0xf4, 0x52, 0x3c, 0x9f, 0xa6, 0x98, 0xaf, 0xf1, 0x03, 0x47, 0x30]

-- Helpers
getStr :: String -> Map.Map String LLSD -> String
getStr k m = case Map.lookup k m of
  Just (LLSDString s) -> s
  _ -> ""

getUUID :: String -> Map.Map String LLSD -> LLUUID
getUUID k m = case Map.lookup k m of
  Just (LLSDUUID u) -> u
  Just (LLSDString s) -> case uuidFromString s of
    Just u  -> u
    Nothing -> nullUUID
  _ -> nullUUID

getInt :: String -> Map.Map String LLSD -> Int
getInt k m = case Map.lookup k m of
  Just (LLSDInteger i) -> fromIntegral i
  _ -> 0

getWord32 :: String -> Map.Map String LLSD -> Word32
getWord32 k m = case Map.lookup k m of
  Just (LLSDInteger i) -> fromIntegral i
  _ -> 0

-- | Strip <?xml ...?> processing instruction from the beginning of a ByteString.
-- The SL caps server returns standard XML with this header, but our LLSD
-- deserializer expects <llsd> directly.
stripXmlDecl :: BS.ByteString -> BS.ByteString
stripXmlDecl bs
  | BS.length bs >= 5
  , BS8.isPrefixOf "<?xml" bs =
    let rest = BS8.drop 1 $ BS8.dropWhile (/= '>') bs
    in BS8.dropWhile (\c -> c == ' ' || c == '\n' || c == '\r' || c == '\t') rest
  | otherwise = bs
