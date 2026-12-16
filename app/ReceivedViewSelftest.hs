-- | lane-DEVTOOLS (2026-11-18): the pure parts of the inventory-offer fix, checked without a viewer.
--   (A) the Received tab's "still loading N folders" count ('Viewer.InventoryModel.receivedView'):
--       1 nothing read yet -> every folder counts; 2 all read, 3 being read again -> 3; 3 they land -> 0;
--       4 a Refresh (it empties invFetched, never invEverRead) with one folder re-read -> 1, then 0;
--       5 the rows are the same before and after a Refresh; 6 a parent whose bucket exists before any
--       read (the login skeleton keys buckets by parent) still counts.
--       NEGATIVE CONTROLS: the rule at 335357e14 (not in invFetched) must give a non-zero count after
--       the Refresh of case 4; the "no bucket = never read" rule must give 0 in case 6. If a control
--       matches the new rule, its case does not discriminate.
--   (D) the UDP BulkUpdateInventory parse ('Viewer.InventoryBulk'): a body built byte by byte from the
--       public wiki message page (see that module) parses to the stated ids; every strict prefix is
--       flagged incomplete or refused and none throws; a count byte that promises too much is flagged;
--       the stale-folder rule keeps each folder, its parent and each item's folder once, null dropped.
--       No live packet has been seen: this checks the code against the page, not the page against the grid.
-- Run by the land gate (lane-DEVTOOLS gate script), which records its exit code.
module Main (main) where

import qualified OpenGirl.Env
import Control.Exception (SomeException, evaluate, try)
import qualified Data.ByteString as BS
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hFlush, stdout)

import LLCommon.UUID (LLUUID(..), uuidToString)
import Viewer.InventoryBulk
import Viewer.InventoryModel (InvEntry(..), ReceivedView(..), receivedView)

-- ---------------------------------------------------------------- (A) the tree

now :: Int
now = 1800000000

item :: String -> String -> Int -> InvEntry
item nm iid age = InvEntryItem nm iid 0 0 "" "" "someone-else" 0 0 (now - age) "" 0

-- Root R holds A, B, C, D and P; P holds Q. As at login: R and P have buckets (the skeleton keys
-- them by parent), the other five do not.
skeleton :: Map.Map String [InvEntry]
skeleton = Map.fromList
  [ ("R", [ InvEntryFolder n n (-1) | n <- ["A", "B", "C", "D", "P"] ])
  , ("P", [ InvEntryFolder "Q" "Q" (-1) ]) ]

allFolders :: [String]
allFolders = ["A", "B", "C", "D", "P", "Q"]

-- Every folder read once: each gets its bucket, three of them hold a dated item.
readAll :: Map.Map String [InvEntry]
readAll = Map.unionWith (++) skeleton (Map.fromList
  [ ("A", [item "gift one" "i1" 100]), ("B", []), ("C", [item "gift two" "i2" 5000]), ("D", [])
  , ("P", [item "gift three" "i3" 90000]), ("Q", []) ])

view :: Set.Set String -> Set.Set String -> Map.Map String [InvEntry] -> ReceivedView
view = receivedView "R" "me" now 14 False

set :: [String] -> Set.Set String
set = Set.fromList

-- The count rule at 335357e14: a folder not in invFetched (the same formula, fed invFetched, no loading set).
ruleLandE :: Set.Set String -> Map.Map String [InvEntry] -> Int
ruleLandE fetched nodes = rvUnfetched (view fetched Set.empty nodes)

-- The first fix shape: a folder with no bucket, or one being read.
ruleNoBucket :: Set.Set String -> Map.Map String [InvEntry] -> Int
ruleNoBucket loading nodes = length [ () | f <- allFolders, Map.notMember f nodes || Set.member f loading ]

casesA :: [(String, Bool)]
casesA =
  [ ("A1 nothing read: all 6 folders count", rvUnfetched (view Set.empty Set.empty skeleton) == 6)
  , ("A2 all read, 3 being read again: 3", rvUnfetched (view (set allFolders) (set ["A", "B", "C"]) readAll) == 3)
  , ("A3 they land: 0", rvUnfetched (view (set allFolders) Set.empty readAll) == 0)
  , ("A4 Refresh re-reads one open folder: 1, then 0",
       rvUnfetched (view (set allFolders) (set ["A"]) readAll) == 1
       && rvUnfetched (view (set allFolders) Set.empty readAll) == 0)
  , ("A4 NEGCTL the 335357e14 rule stays at 6 after a Refresh (invFetched emptied)", ruleLandE Set.empty readAll == 6)
  , ("A5 rows equal before / during / after a Refresh, and 3 of them",
       let r0 = rvRows (view (set allFolders) Set.empty readAll)
           r1 = rvRows (view (set allFolders) (set ["A"]) readAll)
       in r0 == r1 && map (ieItemId . fst) r0 == ["i1", "i2", "i3"])
  , ("A6 a parent with a bucket but never read counts: 1",
       Map.member "P" readAll && rvUnfetched (view (set ["A", "B", "C", "D", "Q"]) Set.empty readAll) == 1)
  , ("A6 NEGCTL the no-bucket rule says 0 there", ruleNoBucket Set.empty readAll == 0)
  ]

-- ---------------------------------------------------------------- (D) the packet

u :: Word8 -> LLUUID
u b = LLUUID (BS.replicate 16 b)

var1 :: String -> [Word8]
var1 s = fromIntegral (length s + 1) : map (fromIntegral . fromEnum) s ++ [0]

folderBlock :: LLUUID -> LLUUID -> String -> [Word8]
folderBlock fid par nm = BS.unpack (uuidBytes fid) ++ BS.unpack (uuidBytes par) ++ [2] ++ var1 nm

-- Every other field carries its own filler byte, so a read at a wrong offset cannot return a folder id.
itemBlock :: LLUUID -> String -> String -> [Word8]
itemBlock folder nm desc = concat
  [ replicate 16 0xA1                -- ItemID
  , replicate 4 0xA2                 -- CallbackID
  , BS.unpack (uuidBytes folder)     -- FolderID
  , replicate 16 0xA3, replicate 16 0xA4, replicate 16 0xA5   -- CreatorID, OwnerID, GroupID
  , replicate 20 0xA6                -- the five masks
  , [1]                              -- GroupOwned
  , replicate 16 0xA7                -- AssetID
  , [2, 2]                           -- Type, InvType
  , replicate 4 0xA8, [0], replicate 4 0xA9   -- Flags, SaleType, SalePrice
  , var1 nm, var1 desc
  , replicate 4 0xAA, replicate 4 0xAB        -- CreationDate, CRC
  ]

body :: [[Word8]] -> [[Word8]] -> BS.ByteString
body folders items = BS.pack (concat
  [ replicate 16 0x11, BS.unpack (uuidBytes (u 0x22))    -- AgentID, TransactionID
  , [fromIntegral (length folders)], concat folders
  , [fromIntegral (length items)], concat items ])

pkt1 :: BS.ByteString
pkt1 = body [folderBlock (u 0x31) (u 0x32) "Calling Cards"]
            [itemBlock (u 0x41) "AvatarName" "", itemBlock (u 0x42) "a longer name here" "with a description"]

want1 :: BulkUpdate
want1 = BulkUpdate (u 0x22) [(u 0x31, u 0x32)] [u 0x41, u 0x42] True

casesD :: [(String, Bool)]
casesD =
  [ ("D1 one folder + two items parse to the stated ids", parseBulkUpdateInventory pkt1 == Just want1)
  , ("D2 no folder, one item", parseBulkUpdateInventory (body [] [itemBlock (u 0x41) "x" "y"])
                                 == Just (BulkUpdate (u 0x22) [] [u 0x41] True))
  , ("D3 no folder, no item is complete and empty", parseBulkUpdateInventory (body [] [])
                                                      == Just (BulkUpdate (u 0x22) [] [] True))
  , ("D4 every strict prefix is refused or flagged incomplete",
       all (\k -> maybe True (not . buComplete) (parseBulkUpdateInventory (BS.take k pkt1))) [0 .. BS.length pkt1 - 1])
  , ("D5 a prefix keeps the blocks it holds (cut inside item 2: the folder + item 1)",
       fmap (\b -> (buFolders b, buItemFolders b)) (parseBulkUpdateInventory (BS.take (BS.length pkt1 - 3) pkt1))
         == Just ([(u 0x31, u 0x32)], [u 0x41]))
  , ("D6 a folder count that promises 5 with 1 present is flagged incomplete; the real block stays first",
       let lying = BS.concat [BS.take 32 pkt1, BS.singleton 5, BS.drop 33 pkt1]
       in fmap (\b -> (buComplete b, take 1 (buFolders b))) (parseBulkUpdateInventory lying)
            == Just (False, [(u 0x31, u 0x32)]))
  , ("D7 stale = folder, parent, item folders, once each",
       bulkStaleFolders want1 == sort (map (uuidToString . u) [0x31, 0x32, 0x41, 0x42]))
  , ("D8 stale drops the null id and repeats",
       bulkStaleFolders (BulkUpdate (u 0x22) [(u 0x31, u 0)] [u 0x31, u 0, u 0x41] True)
         == sort (map (uuidToString . u) [0x31, 0x41]))
  ]

-- Every prefix and every single-byte change of pkt1 parses without an exception (the parse is total).
noThrow :: IO Bool
noThrow = do
  let inputs = [ BS.take k pkt1 | k <- [0 .. BS.length pkt1] ]
            ++ [ BS.concat [BS.take k pkt1, BS.singleton 0xFF, BS.drop (k + 1) pkt1] | k <- [0 .. BS.length pkt1 - 1] ]
  r <- try (evaluate (sum [ length (show (parseBulkUpdateInventory i)) | i <- inputs ]))
  pure (either (\e -> const False (e :: SomeException)) (> 0) r)

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  nt <- noThrow
  let results = casesA ++ casesD ++ [("D9 no prefix and no one-byte change of the packet throws", nt)]
  mapM_ (\(n, ok) -> putStrLn ((if ok then "PASS  " else "FAIL  ") ++ n)) results
  let bad = length (filter (not . snd) results)
  putStrLn ("received-view-selftest: " ++ show (length results - bad) ++ "/" ++ show (length results) ++ " PASS")
  hFlush stdout
  if bad == 0 then exitSuccess else exitFailure
