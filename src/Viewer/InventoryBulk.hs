-- | UDP BulkUpdateInventory (Low 281): the pure parse, and the rule for which folders it makes stale.
-- Kept apart from Viewer.UdpCircuit so a selftest can feed it hand-built packets (received-view-selftest).
--
-- Layout: the public SL wiki message page "BulkUpdateInventory" (Low, Trusted, Zerocoded):
--
-- >   AgentData  Single   { AgentID LLUUID, TransactionID LLUUID }
-- >   FolderData Variable { FolderID LLUUID, ParentID LLUUID, Type S8, Name Variable 1 }
-- >   ItemData   Variable { ItemID LLUUID, CallbackID U32, FolderID LLUUID, CreatorID LLUUID, OwnerID LLUUID,
-- >                         GroupID LLUUID, BaseMask U32, OwnerMask U32, GroupMask U32, EveryoneMask U32,
-- >                         NextOwnerMask U32, GroupOwned BOOL, AssetID LLUUID, Type S8, InvType S8, Flags U32,
-- >                         SaleType U8, SalePrice S32, Name Variable 1, Description Variable 1,
-- >                         CreationDate S32, CRC U32 }
--
-- A Variable block is a one-byte count and then that many blocks. The page does not say who sends the
-- message or when; the layout above is all that is taken from it. No live packet has been seen yet, so
-- the offsets are the page's, checked by the selftest against a packet built from the same page.
-- PIN class: FREE (pure; bytes in, plain values out).
module Viewer.InventoryBulk
  ( BulkUpdate(..)
  , parseBulkUpdateInventory
  , bulkStaleFolders
  ) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.Set as Set

import LLCommon.UUID (LLUUID(LLUUID), uuidToString, isNull)

data BulkUpdate = BulkUpdate
  { buTransaction :: !LLUUID
  , buFolders     :: ![(LLUUID, LLUUID)]  -- ^ (FolderID, ParentID) of each FolderData block, in order
  , buItemFolders :: ![LLUUID]            -- ^ FolderID of each ItemData block, in order
  , buComplete    :: !Bool                -- ^ False: a count promised more blocks than the bytes hold (the blocks read so far are kept)
  } deriving (Eq, Show)

-- | Parse the message body (the bytes after the 4-byte message number, already zero-decoded).
-- Total: every read is bounds-checked first; a block that does not fit ends the parse with
-- 'buComplete' False. Nothing when even AgentData and the first count byte are missing.
{-# INLINE parseBulkUpdateInventory #-}
parseBulkUpdateInventory :: ByteString -> Maybe BulkUpdate
parseBulkUpdateInventory p
  | len < 33 = Nothing
  | otherwise =
      let (folders, offF, okF) = goF (byteAt 32) 33 []
          (items, okI) | not okF || offF >= len = ([], False)
                       | otherwise = goI (byteAt offF) (offF + 1) []
      in Just (BulkUpdate (uuidAt 16) folders items (okF && okI))
  where
    len = BS.length p
    byteAt o = fromIntegral (BS.index p o) :: Int
    uuidAt o = LLUUID (BS.take 16 (BS.drop o p))
    -- FolderData: FolderID(16) ParentID(16) Type(1), then Name = length byte + bytes.
    goF :: Int -> Int -> [(LLUUID, LLUUID)] -> ([(LLUUID, LLUUID)], Int, Bool)
    goF 0 o acc = (reverse acc, o, True)
    goF n o acc
      | o + 34 > len = (reverse acc, o, False)
      | otherwise =
          let next = o + 34 + byteAt (o + 33)
          in if next > len then (reverse acc, o, False)
             else goF (n - 1) next ((uuidAt o, uuidAt (o + 16)) : acc)
    -- ItemData: 132 fixed bytes (FolderID at +20), Name and Description (length byte + bytes each),
    -- CreationDate(4) CRC(4).
    goI :: Int -> Int -> [LLUUID] -> ([LLUUID], Bool)
    goI 0 _ acc = (reverse acc, True)
    goI n o acc
      | o + 133 > len = (reverse acc, False)
      | otherwise =
          let descLenAt = o + 133 + byteAt (o + 132)
          in if descLenAt >= len then (reverse acc, False)
             else let next = descLenAt + 1 + byteAt descLenAt + 8
                  in if next > len then (reverse acc, False)
                     else goI (n - 1) next (uuidAt (o + 20) : acc)

-- | The folders to read again: each changed folder, its parent, and every changed item's folder; the
-- null id dropped, each id once. The same rule as the event-queue copy of the message
-- (EventQueue.handleBulkUpdateInventory).
{-# INLINE bulkStaleFolders #-}
bulkStaleFolders :: BulkUpdate -> [String]
bulkStaleFolders bu = Set.toList (Set.fromList
  [ uuidToString u | u <- concat [ [f, par] | (f, par) <- buFolders bu ] ++ buItemFolders bu, not (isNull u) ])
