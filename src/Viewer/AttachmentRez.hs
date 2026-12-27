{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
-- | Attachment rez flow: fetch COF contents, filter for objects, send
-- RezMultipleAttachmentsFromInv to activate AO HUDs and other attachments.
module Viewer.AttachmentRez
  ( rezAttachmentsFromCOF
  ) where

import Control.DeepSeq (force)
import Control.Exception (SomeException, try)
import Data.Bits ((.&.), (.|.))
import Data.Int (Int32)
import Data.Word (Word8, Word32)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import qualified Viewer.ReplayHttpClient as HC
import Viewer.HttpErrorText (showHttpError)
import qualified Network.HTTP.Client.TLS as TLS
import qualified Network.HTTP.Types.Status as HT
import System.IO (hFlush, stdout)

import LLCommon.UUID (LLUUID, uuidToString, nullUUID, isNull)
import LLCommon.LLSD (LLSD(..), asInteger, asString, asUUID)
import LLCommon.LLSDSerialize (deserialize)
import Viewer.UdpCircuit (UdpConfig, sendRezMultipleAttachments)
import Viewer.LaunchManifest (maskFolderId, maskUuidsIn)
-- httpLbsCaptured (2026-08-01): both attachment-inventory caps POSTs were
-- outside the capture wrapper — the replayed self-avatar "loses her clothes"
-- because FetchInventoryDescendents2/FetchInventory2 had no canned responses.
import Viewer.HttpThrottle (httpLbsCaptured)

-- | An item parsed from COF contents.
data COFItem = COFItem
  { cofItemId    :: !LLUUID   -- ^ Item UUID (or linked item UUID for links)
  , cofAssetId   :: !LLUUID   -- ^ Asset UUID
  , cofType      :: !Int32    -- ^ Asset type (6 = AT_OBJECT)
  , cofInvType   :: !Int32    -- ^ Inventory type (24 = IT_LINK)
  , cofFlags     :: !Word32   -- ^ Item flags (low byte = attachment point)
  , cofName      :: !String   -- ^ Item name
  , cofDesc      :: !String   -- ^ Item description
  , cofOwnerId   :: !LLUUID   -- ^ Owner UUID (from permissions)
  , cofGroupMask :: !Word32
  , cofEveryMask :: !Word32
  , cofNextMask  :: !Word32
  } deriving (Show)

-- | Full attachment rez flow: fetch COF, filter objects, send rez messages.
-- Runs in a background thread after login.
-- BUG-A5-009 fix: takes a shared HC.Manager from caller instead of creating
-- a fresh TlsManager each invocation. Was leaking ~1 Manager per attachment-
-- rez call (every login + every fresh-attach session).
rezAttachmentsFromCOF :: HC.Manager -> Map.Map String String -> LLUUID -> LLUUID -> UdpConfig -> IO ()
rezAttachmentsFromCOF mgr caps cofFolderId agentId udpCfg = do
  let fetchDescUrl = Map.lookup "FetchInventoryDescendents2" caps
      fetchItemUrl = Map.lookup "FetchInventory2" caps
  case fetchDescUrl of
    Nothing -> putStrLn "[Attach] No FetchInventoryDescendents2 capability - cannot rez attachments"
    Just descUrl -> do
      putStrLn $ "[Attach] Fetching COF contents: " ++ maskFolderId (uuidToString cofFolderId)
      hFlush stdout
      cofItems <- fetchCOFContents mgr descUrl cofFolderId agentId
      putStrLn $ "[Attach] COF has " ++ show (length cofItems) ++ " items"
      hFlush stdout

      -- Separate direct objects (type=6) from links (inv_type=24)
      let directObjects = filter (\i -> cofType i == 6) cofItems
          linkItems     = filter (\i -> cofInvType i == 24) cofItems

      attachItems <- if not (null directObjects)
        then do
          putStrLn $ "[Attach] Found " ++ show (length directObjects) ++ " direct object items in COF"
          pure directObjects
        else if not (null linkItems)
          then case fetchItemUrl of
            Nothing -> do
              putStrLn $ "[Attach] COF has " ++ show (length linkItems) ++ " links but no FetchInventory2 cap"
              putStrLn "[Attach] Trying links as attachment items (using asset_id as item_id)"
              -- Fallback: use asset_id as the item ID, attachment point 0
              pure [ item { cofItemId = cofAssetId item, cofFlags = 0 }
                   | item <- linkItems
                   , not (isNull (cofAssetId item))
                   ]
            Just itemUrl -> do
              putStrLn $ "[Attach] Resolving " ++ show (length linkItems) ++ " COF links via FetchInventory2"
              hFlush stdout
              resolveLinkedItems mgr itemUrl agentId linkItems
          else do
            putStrLn "[Attach] No objects or links in COF - nothing to rez"
            pure []

      -- Filter resolved items for AT_OBJECT (type=6)
      let objects = filter (\i -> cofType i == 6) attachItems
      if null objects
        then putStrLn "[Attach] No object attachments found in COF"
        else do
          putStrLn $ "[Attach] Rezzing " ++ show (length objects) ++ " attachments:"
          mapM_ (\i -> putStrLn $ "  - " ++ cofName i
                        ++ " (pt=" ++ show (cofFlags i .&. 0xFF)
                        ++ ", item=" ++ take 8 (uuidToString (cofItemId i)) ++ "...)") objects
          hFlush stdout
          let rezItems = [ (cofItemId i, cofOwnerId i, mkAttachPt i,
                            cofFlags i, cofGroupMask i, cofEveryMask i, cofNextMask i,
                            cofName i, cofDesc i)
                         | i <- objects ]
              mkAttachPt i = let pt = fromIntegral (cofFlags i .&. 0xFF) :: Word8
                             in pt .|. 0x80  -- ATTACHMENT_ADD flag
          sendRezMultipleAttachments udpCfg agentId rezItems

-- | Fetch COF folder contents via FetchInventoryDescendents2 HTTP capability.
fetchCOFContents :: HC.Manager -> String -> LLUUID -> LLUUID -> IO [COFItem]
fetchCOFContents mgr capUrl folderId ownerId = do
  let reqBody = BS8.pack $ concat
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
        , "<llsd><map>\n"
        , "<key>folders</key><array><map>\n"
        , "<key>folder_id</key><uuid>", uuidToString folderId, "</uuid>\n"
        , "<key>owner_id</key><uuid>", uuidToString ownerId, "</uuid>\n"
        , "<key>sort_order</key><integer>1</integer>\n"
        , "<key>fetch_folders</key><boolean>false</boolean>\n"
        , "<key>fetch_items</key><boolean>true</boolean>\n"
        , "</map></array>\n"
        , "</map></llsd>\n"
        ]
  result <- try $ do
    req0 <- HC.parseRequest capUrl
    let req = req0
              { HC.method = "POST"
              , HC.requestBody = HC.RequestBodyBS reqBody
              , HC.requestHeaders =
                  [ ("Content-Type", "application/llsd+xml")
                  , ("Accept", "application/llsd+xml")
                  ]
              , HC.responseTimeout = HC.responseTimeoutMicro (30 * 1000000)
              }
    httpLbsCaptured req mgr
  case result :: Either SomeException (HC.Response LBS.ByteString) of
    Left e -> do
      putStrLn $ "[Attach] FetchInventoryDescendents2 HTTP error: " ++ showHttpError e
      pure []
    Right resp -> do
      let status = HT.statusCode (HC.responseStatus resp)
          body = LBS.toStrict (HC.responseBody resp)
      if status < 200 || status >= 300
        then do
          putStrLn $ "[Attach] FetchInventoryDescendents2 HTTP " ++ show status
          pure []
        else do
          -- Strip <?xml ...?> processing instruction if present
          let body' = stripXmlDecl body
          case deserialize body' of
            Left err -> do
              putStrLn $ "[Attach] LLSD parse error: " ++ err
              putStrLn $ "[Attach] Response first 300 bytes: " ++ take 300 (maskUuidsIn (BS8.unpack (BS8.take 1200 body)))
              hFlush stdout
              pure []
            Right llsd -> do
              let items = parseCOFResponse llsd
              putStrLn $ "[Attach] Parsed " ++ show (length items) ++ " items from LLSD"
              hFlush stdout
              pure items

-- | Parse the LLSD response from FetchInventoryDescendents2.
-- Response structure: { "folders": [ { "folder_id": ..., "items": [...] } ] }
parseCOFResponse :: LLSD -> [COFItem]
parseCOFResponse llsd =
  case llsd of
    LLSDMap m -> case Map.lookup "folders" m of
      Just (LLSDArray folders) ->
        concatMap parseFolder (V.toList folders)
      _ -> []
    _ -> []
  where
    parseFolder (LLSDMap fm) = case Map.lookup "items" fm of
      Just (LLSDArray items) -> concatMap parseItem (V.toList items)
      _ -> []
    parseFolder _ = []

    parseItem (LLSDMap im) =
      -- Fix#3 Path A: force extractor thunks at decode-time so no thunk
      -- survives to retain upstream LLSD parse-tree in cache entries.
      -- asUUID/asInteger: WHNF=NF (newtype ByteString / Int32). Bang sufficient.
      -- asString: WHNF forces first cons only. `force` walks full String spine.
      let !itemId   = asUUID (Map.findWithDefault LLSDUndefined "item_id" im)
          !assetId  = asUUID (Map.findWithDefault LLSDUndefined "asset_id" im)
          !linkedId = asUUID (Map.findWithDefault LLSDUndefined "linked_id" im)
          !typ      = asInteger (Map.findWithDefault LLSDUndefined "type" im)
          !invTyp   = asInteger (Map.findWithDefault LLSDUndefined "inv_type" im)
          !flags    = fromIntegral (asInteger (Map.findWithDefault (LLSDInteger 0) "flags" im)) :: Word32
          !name     = force (asString (Map.findWithDefault LLSDUndefined "name" im))
          !desc     = force (asString (Map.findWithDefault LLSDUndefined "desc" im))
          -- Permissions
          perms    = case Map.lookup "permissions" im of
                       Just (LLSDMap pm) -> pm
                       _ -> Map.empty
          !ownerId  = asUUID (Map.findWithDefault LLSDUndefined "owner_id" perms)
          !grpMask  = fromIntegral (asInteger (Map.findWithDefault (LLSDInteger 0) "group_mask" perms)) :: Word32
          !evryMask = fromIntegral (asInteger (Map.findWithDefault (LLSDInteger 0) "everyone_mask" perms)) :: Word32
          !nextMask = fromIntegral (asInteger (Map.findWithDefault (LLSDInteger 0) "next_owner_mask" perms)) :: Word32
          -- For links, prefer linked_id over asset_id
          !effectiveAsset = if not (isNull linkedId) then linkedId else assetId
      in [COFItem
          { cofItemId    = itemId
          , cofAssetId   = effectiveAsset
          , cofType      = typ
          , cofInvType   = invTyp
          , cofFlags     = flags
          , cofName      = name
          , cofDesc      = desc
          , cofOwnerId   = ownerId
          , cofGroupMask = grpMask
          , cofEveryMask = evryMask
          , cofNextMask  = nextMask
          }]
    parseItem _ = []

-- | Resolve linked items via FetchInventory2 capability.
-- Takes COF link items, fetches their targets, returns resolved items with real types.
resolveLinkedItems :: HC.Manager -> String -> LLUUID -> [COFItem] -> IO [COFItem]
resolveLinkedItems mgr capUrl ownerId linkItems = do
  -- Build request: { "items": [ { "item_id": linkedId, "owner_id": ownerId } ] }
  let linkedIds = [ cofAssetId item | item <- linkItems, not (isNull (cofAssetId item)) ]
  if null linkedIds
    then pure []
    else do
      let reqBody = BS8.pack $ concat
            [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
            , "<llsd><map>\n"
            , "<key>items</key><array>\n"
            , concatMap (\uid -> concat
                [ "<map>"
                , "<key>item_id</key><uuid>", uuidToString uid, "</uuid>"
                , "<key>owner_id</key><uuid>", uuidToString ownerId, "</uuid>"
                , "</map>\n"
                ]) linkedIds
            , "</array>\n"
            , "</map></llsd>\n"
            ]
      result <- try $ do
        req0 <- HC.parseRequest capUrl
        let req = req0
                  { HC.method = "POST"
                  , HC.requestBody = HC.RequestBodyBS reqBody
                  , HC.requestHeaders =
                      [ ("Content-Type", "application/llsd+xml")
                      , ("Accept", "application/llsd+xml")
                      ]
                  , HC.responseTimeout = HC.responseTimeoutMicro (30 * 1000000)
                  }
        httpLbsCaptured req mgr
      case result :: Either SomeException (HC.Response LBS.ByteString) of
        Left e -> do
          putStrLn $ "[Attach] FetchInventory2 HTTP error: " ++ showHttpError e
          pure []
        Right resp -> do
          let status = HT.statusCode (HC.responseStatus resp)
              body = LBS.toStrict (HC.responseBody resp)
          if status < 200 || status >= 300
            then do
              putStrLn $ "[Attach] FetchInventory2 HTTP " ++ show status
              pure []
            else case deserialize (stripXmlDecl body) of
              Left err -> do
                putStrLn $ "[Attach] FetchInventory2 LLSD parse error: " ++ err
                pure []
              Right llsd -> pure (parseFetchInventory2Response llsd)

-- | Parse FetchInventory2 response.
-- Response structure: { "items": [ { item fields... } ] }
parseFetchInventory2Response :: LLSD -> [COFItem]
parseFetchInventory2Response llsd =
  case llsd of
    LLSDMap m -> case Map.lookup "items" m of
      Just (LLSDArray items) -> concatMap parseItem (V.toList items)
      _ -> []
    _ -> []
  where
    parseItem (LLSDMap im) =
      -- Fix#3 Path A: force extractor thunks at decode-time (same rationale
      -- as parseFolder above — asUUID/asInteger bang forces NF, asString
      -- needs `force` to walk the [Char] spine).
      let !itemId   = asUUID (Map.findWithDefault LLSDUndefined "item_id" im)
          !assetId  = asUUID (Map.findWithDefault LLSDUndefined "asset_id" im)
          !typ      = asInteger (Map.findWithDefault LLSDUndefined "type" im)
          !invTyp   = asInteger (Map.findWithDefault LLSDUndefined "inv_type" im)
          !flags    = fromIntegral (asInteger (Map.findWithDefault (LLSDInteger 0) "flags" im)) :: Word32
          !name     = force (asString (Map.findWithDefault LLSDUndefined "name" im))
          !desc     = force (asString (Map.findWithDefault LLSDUndefined "desc" im))
          perms    = case Map.lookup "permissions" im of
                       Just (LLSDMap pm) -> pm
                       _ -> Map.empty
          !ownerId  = asUUID (Map.findWithDefault LLSDUndefined "owner_id" perms)
          !grpMask  = fromIntegral (asInteger (Map.findWithDefault (LLSDInteger 0) "group_mask" perms)) :: Word32
          !evryMask = fromIntegral (asInteger (Map.findWithDefault (LLSDInteger 0) "everyone_mask" perms)) :: Word32
          !nextMask = fromIntegral (asInteger (Map.findWithDefault (LLSDInteger 0) "next_owner_mask" perms)) :: Word32
      in [COFItem
          { cofItemId    = itemId
          , cofAssetId   = assetId
          , cofType      = typ
          , cofInvType   = invTyp
          , cofFlags     = flags
          , cofName      = name
          , cofDesc      = desc
          , cofOwnerId   = ownerId
          , cofGroupMask = grpMask
          , cofEveryMask = evryMask
          , cofNextMask  = nextMask
          }]
    parseItem _ = []

-- | Strip <?xml ...?> processing instruction from the beginning of a ByteString.
-- The SL caps server returns standard XML with this header, but our LLSD
-- deserializer expects <llsd> directly.
stripXmlDecl :: BS.ByteString -> BS.ByteString
stripXmlDecl bs
  | BS.length bs >= 5
  , BS8.isPrefixOf "<?xml" bs =
    let rest = BS8.drop 1 $ BS8.dropWhile (/= '>') bs  -- skip past first '>'
    in BS8.dropWhile (\c -> c == ' ' || c == '\n' || c == '\r' || c == '\t') rest
  | otherwise = bs
