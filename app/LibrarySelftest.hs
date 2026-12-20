-- | library-selftest (lane-GUI Library v1, 2026-12-18): the pure parts of Viewer.Library and the
-- Library login fields of Viewer.Login. No grid, no GPU. Exit 0 = every case PASS (the NEG cases
-- included: each NEG must be REJECTED by the same check that passes the real value).
--
-- 1. CopyInventoryItem: the packet from 'copyInventoryItemPacket', zero-decoded, against bytes built
--    HERE by hand from the verbatim public message template (241,024 B, sha256 1d133208d8efd2b9...):
--    "CopyInventoryItem Low 269 NotTrusted Zerocoded" = FF FF 01 0D; AgentData Single {AgentID,
--    SessionID}; InventoryData Variable {CallbackID U32, OldAgentID, OldItemID, NewFolderID, NewName
--    Variable 1}. UUID bytes come from the UUID text here (not from LLUUID's internals).
--    NEG: the same check on the same packet carrying number 268 (MoveInventoryItem) must FAIL.
-- 2. parseLibraryLogin: the expected keys; the only-UUID fallback; missing / garbled / ambiguous = null.
-- 3. libDestFolder: the top-level folder of the item's type, else the root.
-- 4. libCopyable: the owner mask's copy bit only.
-- 5. libVisibleRows / libSkelNodes: order, open / closed, the why-empty notes, a cycle, no root.
-- 6. libCopyLanded: the destination's read before vs after a copy. NEGCTL: BEFORE fed as AFTER = Left.
-- 7. One sink (Envy 12-18): libCopyConfirmWith - the body the viewer's libCopyConfirm runs - is driven
--    with scripted destination reads; the start line AND the one outcome line must both arrive at the
--    'say' it was handed (the viewer's say = Chat + Console), for each of the four endings.
--    NEGCTL: the old shape (only the outcome at that sink; the start line said elsewhere) = rejected.
module Main (main) where

import Control.Exception (throwIO)
import Data.Bits ((.&.), (.|.))
import qualified Data.ByteString as BS
import Data.Char (digitToInt)
import Data.IORef
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8)
import System.Exit (exitFailure, exitSuccess)

import LLCommon.UUID (LLUUID, nullUUID, uuidFromString)
import LLMessage.ZeroCoding (zeroCodeDecode)
import LLXml.XMLRPC (XmlRpcValue(..))
import Viewer.InventoryModel (InvEntry(..))
import Viewer.Library
import Viewer.Login (LibraryLogin(..), parseLibraryLogin)

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

check :: IORef Int -> String -> Bool -> IO ()
check fails name ok = do
  putStrLn ((if ok then "PASS  " else "FAIL  ") ++ name)
  if ok then pure () else modifyIORef' fails (+ 1)

uuid :: String -> LLUUID
uuid s = maybe (error ("bad uuid literal " ++ s)) id (uuidFromString s)

-- | The 16 wire bytes of a UUID, from its text (hex pairs in order), independent of LLUUID.
textBytes :: String -> [Word8]
textBytes = pairs . filter (/= '-')
  where
    pairs (a : b : rest) = fromIntegral (digitToInt a * 16 + digitToInt b) : pairs rest
    pairs _ = []

item :: String -> String -> Int -> Int -> InvEntry
item name iid at permOwner = InvEntryItem
  { ieName = name, ieItemId = iid, ieAssetType = at, ieInvType = at, ieAssetId = ""
  , ieDesc = "", ieCreatorId = "", iePermOwner = fromIntegral permOwner, iePermNext = 0
  , ieCreatedAt = 0, ieLastOwnerId = "", ieFlags = 0 }

folder :: String -> String -> Int -> InvEntry
folder = InvEntryFolder

-- ---------------------------------------------------------------------------
-- 1. CopyInventoryItem bytes
-- ---------------------------------------------------------------------------

agentS, sessionS, ownerS, itemS, destS :: String
agentS   = "a1a2a3a4-0000-0000-0000-0000000000a5"
sessionS = "51525354-5556-5758-595a-5b5c5d5e5f60"
ownerS   = "ba558a60-0000-0000-0000-000000000001"   -- zero runs inside: exercises the zero coder
itemS    = "1e1e1e1e-2f2f-3a3a-4b4b-5c5c5c5c5c5c"
destS    = "00000000-0000-0000-0000-0000000000de"

-- | The decoded packet the template asks for: reliable + zerocoded flags, sequence 0x01020304
-- big-endian, no acks, FF FF 01 0D, AgentData, one InventoryData block, CallbackID 0x4C490007
-- little-endian, NewName "Notecard" NUL-terminated with its length byte.
expectedDecoded :: [Word8]
expectedDecoded = concat
  [ [0x40 .|. 0x80]
  , [0x01, 0x02, 0x03, 0x04]
  , [0x00]
  , [0xFF, 0xFF, 0x01, 0x0D]
  , textBytes agentS, textBytes sessionS
  , [0x01]
  , [0x07, 0x00, 0x49, 0x4C]
  , textBytes ownerS, textBytes itemS, textBytes destS
  , [9], map (fromIntegral . fromEnum) "Notecard", [0]
  ]

-- | The check both the real packet and the NEG go through.
checkDecoded :: [Word8] -> Either String ()
checkDecoded got
  | take 4 (drop 6 got) /= [0xFF, 0xFF, 0x01, 0x0D] = Left ("message number bytes " ++ show (take 4 (drop 6 got)))
  | got /= expectedDecoded = Left "body differs from the template layout"
  | otherwise = Right ()

packetCases :: IORef Int -> IO ()
packetCases fails = do
  let pkt = copyInventoryItemPacket (uuid agentS) (uuid sessionS) 0x01020304 0x4C490007
                                    (uuid ownerS) (uuid itemS) (uuid destS) "Notecard"
      decoded = BS.unpack (zeroCodeDecode pkt)
  check fails "copy: wire packet carries the zerocode flag (0x80) and the reliable flag (0x40)"
    (BS.head pkt .&. 0xC0 == 0xC0)
  check fails "copy: wire packet is shorter than its decoded form (zero runs encoded)"
    (BS.length pkt < length decoded)
  case checkDecoded decoded of
    Right () -> check fails "copy: decoded bytes == the template layout (Low 269, AgentData, 1 block)" True
    Left why -> check fails ("copy: decoded bytes == the template layout: " ++ why) False
  -- NEG: the same packet carrying 268 (MoveInventoryItem's number) must be rejected.
  let neg = take 9 decoded ++ [0x0C] ++ drop 10 decoded
  check fails "copy NEG: the same check REJECTS the packet with number 268" (either (const True) (const False) (checkDecoded neg))
  -- NEG: a body change past the number (CallbackID big-endian) must be rejected too.
  -- Decoded layout: 0 flags, 1-4 seq, 5 acks, 6-9 number, 10-25 AgentID, 26-41 SessionID, 42 block
  -- count, 43-46 CallbackID, 47-62 OldAgentID, 63-78 OldItemID, 79-94 NewFolderID, 95 name length.
  let negCb = take 43 decoded ++ [0x4C, 0x49, 0x00, 0x07] ++ drop 47 decoded
  check fails "copy NEG: the same check REJECTS a big-endian CallbackID" (either (const True) (const False) (checkDecoded negCb))
  -- NewName is clipped to 254 bytes + NUL (Variable 1).
  let long = copyInventoryItemPacket (uuid agentS) (uuid sessionS) 1 1 (uuid ownerS) (uuid itemS) (uuid destS)
                                     (replicate 300 'x')
      longDec = BS.unpack (zeroCodeDecode long)
      nameLenAt = 6 + 4 + 32 + 1 + 4 + 48
  check fails "copy: a 300-char name goes out as 254 bytes + NUL (length byte 255)"
    (length longDec == nameLenAt + 1 + 255 && longDec !! nameLenAt == 255 && last longDec == 0)

-- ---------------------------------------------------------------------------
-- 2. Login fields
-- ---------------------------------------------------------------------------

rootS, libOwnerS :: String
rootS     = "11111111-2222-3333-4444-555555555555"
libOwnerS = "ba558a60-0000-0000-0000-000000000001"

reply :: [(String, XmlRpcValue)] -> XmlRpcValue
reply = RpcStruct . Map.fromList

entry :: [(String, String)] -> XmlRpcValue
entry kvs = RpcStruct (Map.fromList [ (k, RpcString v) | (k, v) <- kvs ])

skelEntry :: String -> String -> String -> Int -> XmlRpcValue
skelEntry fid pid name t = RpcStruct (Map.fromList
  [ ("folder_id", RpcString fid), ("parent_id", RpcString pid), ("name", RpcString name)
  , ("type_default", RpcInt t), ("version", RpcInt 1) ])

loginCases :: IORef Int -> IO ()
loginCases fails = do
  let skel = RpcArray [ skelEntry rootS "00000000-0000-0000-0000-000000000000" "Library" 8
                      , skelEntry "aaaaaaaa-0000-0000-0000-000000000001" rootS "Animations" (-1)
                      , skelEntry "aaaaaaaa-0000-0000-0000-000000000002" rootS "Clothing" (-1) ]
      normal = parseLibraryLogin (reply
        [ ("inventory-lib-root", RpcArray [entry [("folder_id", rootS)]])
        , ("inventory-lib-owner", RpcArray [entry [("agent_id", libOwnerS)]])
        , ("inventory-skel-lib", skel) ])
  check fails "login: expected keys -> root, owner, 3 skeleton folders"
    (llRoot normal == uuid rootS && llOwner normal == uuid libOwnerS && length (llSkel normal) == 3)
  check fails "login: the [LIB] keys line names what each entry carried"
    (llKeys normal == "inventory-lib-root=folder_id inventory-lib-owner=agent_id")
  let alt = parseLibraryLogin (reply
        [ ("inventory-lib-root", RpcArray [entry [("id", rootS), ("note", "not a uuid")]])
        , ("inventory-lib-owner", RpcArray [entry [("owner", libOwnerS)]]) ])
  check fails "login: other inner key -> the entry's ONLY UUID-valued string"
    (llRoot alt == uuid rootS && llOwner alt == uuid libOwnerS && null (llSkel alt))
  let missing = parseLibraryLogin (reply [("inventory-root", RpcArray [entry [("folder_id", rootS)]])])
  check fails "login: fields missing -> null root / owner, no skeleton (no Library row)"
    (llRoot missing == nullUUID && llOwner missing == nullUUID && null (llSkel missing))
  let garbled = parseLibraryLogin (reply
        [ ("inventory-lib-root", RpcString rootS), ("inventory-lib-owner", RpcArray [])
        , ("inventory-skel-lib", RpcString "x") ])
  check fails "login: garbled shapes -> null, never a failed parse"
    (llRoot garbled == nullUUID && llOwner garbled == nullUUID && null (llSkel garbled))
  let ambiguous = parseLibraryLogin (reply
        [ ("inventory-lib-root", RpcArray [entry [("a", rootS), ("b", libOwnerS)]]) ])
  check fails "login NEG: two UUID strings and no folder_id -> null (no guess)"
    (llRoot ambiguous == nullUUID)

-- ---------------------------------------------------------------------------
-- 3-5. Destination, copy bit, rows
-- ---------------------------------------------------------------------------

pureCases :: IORef Int -> IO ()
pureCases fails = do
  let userRoot = "root-user"
      nodes = Map.fromList
        [ (userRoot, [ folder "Notecards" "f-nc" 7, folder "Textures" "f-tex" 0, folder "Trash" "f-trash" 14
                     , folder "Misc" "f-misc" (-1), item "loose" "i-loose" 7 0x8000 ]) ]
  check fails "dest: a notecard -> the Notecards folder (type_default 7)"
    (libDestFolder userRoot nodes (item "n" "x" 7 0x8000) == "f-nc")
  check fails "dest: a texture -> the Textures folder (type_default 0)"
    (libDestFolder userRoot nodes (item "t" "x" 0 0x8000) == "f-tex")
  check fails "dest: an animation with no Animations folder -> the root"
    (libDestFolder userRoot nodes (item "a" "x" 20 0x8000) == userRoot)
  check fails "dest: no user root bucket -> the root"
    (libDestFolder userRoot Map.empty (item "n" "x" 7 0x8000) == userRoot)

  check fails "copyable: owner mask with 0x8000 -> yes" (libCopyable (item "c" "x" 7 0x8000))
  check fails "copyable NEG: modify + transfer, no copy -> no" (not (libCopyable (item "c" "x" 7 0x42000)))
  check fails "copyable NEG: a folder -> no" (not (libCopyable (folder "F" "f" (-1))))

  let r = "lib-root"
      libNodes = Map.fromList
        [ (r, [ folder "Clothing" "f-clo" (-1), folder "Animals" "f-ani" (-1), item "Readme" "i-readme" 7 0x8000 ])
        , ("f-ani", [ item "Zebra" "i-z" 0 0x8000, item "ant" "i-a" 0 0x8000, folder "Birds" "f-bird" (-1) ])
        , ("f-loop", [ folder "Loop" "f-loop" (-1) ]) ]
      rows open loading fetched = libVisibleRows r libNodes (Set.fromList open) (Set.fromList loading) (Set.fromList fetched)
      rootF = folder "Library" r (-1)
  check fails "rows: no root -> no rows" (null (libVisibleRows "" libNodes (Set.fromList [r]) Set.empty Set.empty))
  check fails "rows: closed root -> the root row only"
    (rows [] [] [] == [LibRowFolder 0 rootF False False])
  check fails "rows: open root -> folders A-Z, then items"
    (rows [r] [] [] == [ LibRowFolder 0 rootF True False
                       , LibRowFolder 1 (folder "Animals" "f-ani" (-1)) False False
                       , LibRowFolder 1 (folder "Clothing" "f-clo" (-1)) False False
                       , LibRowItem 1 (item "Readme" "i-readme" 7 0x8000) ])
  check fails "rows: an open folder lists folders then items, names case-blind (ant < Zebra)"
    (take 4 (drop 2 (rows [r, "f-ani"] [] [])) ==
       [ LibRowFolder 2 (folder "Birds" "f-bird" (-1)) False False
       , LibRowItem 2 (item "ant" "i-a" 0 0x8000)
       , LibRowItem 2 (item "Zebra" "i-z" 0 0x8000)
       , LibRowFolder 1 (folder "Clothing" "f-clo" (-1)) False False ])
  check fails "rows: open + loading + nothing known -> (loading...)"
    (rows [r, "f-clo"] ["f-clo"] [] !! 3 == LibRowNote 2 "(loading...)")
  check fails "rows: open + read + empty -> (empty)"
    (rows [r, "f-clo"] [] ["f-clo"] !! 3 == LibRowNote 2 "(empty)")
  check fails "rows: open + unread + not loading -> says it can't load"
    (rows [r, "f-clo"] [] [] !! 3 == LibRowNote 2 "(can't load this folder here)")
  let loopRows = libVisibleRows "f-loop" libNodes (Set.fromList ["f-loop"]) Set.empty Set.empty
  check fails "rows: a folder listing itself is drawn once more, never entered again (no loop)"
    (length loopRows == 2)

  let skel = [ (uuid rootS, nullUUID, "Library", 8)
             , (uuid "aaaaaaaa-0000-0000-0000-000000000001", uuid rootS, "Animations", -1)
             , (uuid "aaaaaaaa-0000-0000-0000-000000000002", uuid rootS, "Clothing", -1)
             , (uuid "aaaaaaaa-0000-0000-0000-000000000003", uuid "aaaaaaaa-0000-0000-0000-000000000002", "Shirts", 5) ]
      sk = libSkelNodes skel
  check fails "skel: children grouped under their parent, login order kept, the root is no one's child"
    (Map.keys sk == [rootS, "aaaaaaaa-0000-0000-0000-000000000002"]
       && map ieName (Map.findWithDefault [] rootS sk) == ["Animations", "Clothing"]
       && map ieType (Map.findWithDefault [] "aaaaaaaa-0000-0000-0000-000000000002" sk) == [5])

-- ---------------------------------------------------------------------------
-- 6. libCopyLanded: the copy check on the destination's reads (the burner leg's reader)
-- ---------------------------------------------------------------------------

copyCases :: IORef Int -> IO ()
copyCases fails = do
  let me = "bbbbbbbb-0000-0000-0000-00000000000a"
      libOwner = "cccccccc-0000-0000-0000-00000000000b"
      libItem = "dddddddd-0000-0000-0000-000000000001"
      newItem = "eeeeeeee-0000-0000-0000-000000000002"
      before = [ ("eeeeeeee-0000-0000-0000-000000000001", "My old note", me) ]
      after = before ++ [ (newItem, "Library Note", me) ]
      isLeft' r = case r of { Left _ -> True; Right _ -> False }
  check fails "copy: one new row, the Library name, a new id, me as owner -> Right (its id, delta 1)"
    (libCopyLanded libItem "Library Note" me before after == Right (newItem, 1))
  check fails "copy NEGCTL: the BEFORE read fed as the AFTER read -> Left"
    (isLeft' (libCopyLanded libItem "Library Note" me before before))
  check fails "copy NEG: the new row keeps the Library item's id -> Left"
    (isLeft' (libCopyLanded libItem "Library Note" me before (before ++ [ (libItem, "Library Note", me) ])))
  check fails "copy NEG: the new row is owned by the Library owner -> Left"
    (isLeft' (libCopyLanded libItem "Library Note" me before (before ++ [ (newItem, "Library Note", libOwner) ])))
  check fails "copy NEG: a new row with another name -> Left"
    (isLeft' (libCopyLanded libItem "Library Note" me before (before ++ [ (newItem, "Other", me) ])))
  check fails "copy: a second new row is counted (delta 2), the named one is still found"
    (libCopyLanded libItem "Library Note" me before
       (after ++ [ ("eeeeeeee-0000-0000-0000-000000000003", "Other", me) ]) == Right (newItem, 2))
  check fails "copy: an item already there before with the same name does not count -> Left"
    (isLeft' (libCopyLanded libItem "Library Note" me after after))

-- ---------------------------------------------------------------------------
-- 7. One sink: a copy's start line and its outcome line reach the same 'say'
-- ---------------------------------------------------------------------------

me7, lib7, dest7 :: String
me7   = "bbbbbbbb-0000-0000-0000-00000000000a"
lib7  = "dddddddd-0000-0000-0000-000000000001"
dest7 = "00000000-0000-0000-0000-0000000000de"

-- | The line the person sees when a copy starts (pinned here as text, not taken from Viewer.Library).
start7 :: String
start7 = "Copying \"Library Note\" to your Notecards folder."

-- | The check every case-7 run and the NEGCTL go through: exactly two lines at the sink, the start
-- line first, then one outcome line beginning with the expected words.
oneSink :: String -> [String] -> Either String ()
oneSink outcome said = case said of
  [s, o] | s /= start7 -> Left ("the first line is not the start line: " ++ show s)
         | take (length outcome) o /= outcome -> Left ("the outcome line is " ++ show o)
         | otherwise -> Right ()
  _ -> Left (show (length said) ++ " line(s) at the sink: " ++ show said)

-- | Run libCopyConfirmWith (no sleeping) against scripted destination reads; returns the lines said,
-- the number of sends and the stale marks. A read past the script's end fails like a server read.
runCopy :: [IO (Either String [(String, String, String)])] -> IO ([String], Int, [[String]])
runCopy script = do
  q <- newIORef script
  said <- newIORef []
  sends <- newIORef (0 :: Int)
  stale <- newIORef []
  let readDest = do
        rs <- readIORef q
        case rs of
          (r : rest) -> writeIORef q rest >> r
          [] -> pure (Left "script ran out")
  libCopyConfirmWith readDest (\_ -> pure ()) (\s -> modifyIORef' said (++ [s]))
                     (modifyIORef' sends (+ 1)) (\ds -> modifyIORef' stale (++ [ds]))
                     (uuid me7) dest7 "Notecards" lib7 "Library Note"
  (,,) <$> readIORef said <*> readIORef sends <*> readIORef stale

sinkCases :: IORef Int -> IO ()
sinkCases fails = do
  let before = [ ("eeeeeeee-0000-0000-0000-000000000001", "My old note", me7) ]
      after = before ++ [ ("eeeeeeee-0000-0000-0000-000000000002", "Library Note", me7) ]
      okAt outcome (said, n, st) expSends =
        oneSink outcome said == Right () && n == expSends && st == [[dest7] | expSends == 1]
      report name outcome r expSends = do
        let (said, _, _) = r
        check fails (name ++ either (": " ++) (const "") (oneSink outcome said)) (okAt outcome r expSends)
  landed <- runCopy [pure (Right before), pure (Right after)]
  report "sink: LANDED -> \"Copying\" then \"Copied\" at the one say; 1 send, dest marked stale"
    "Copied \"Library Note\" to your Notecards folder." landed 1
  notSeen <- runCopy (replicate 5 (pure (Right before)))
  report "sink: NOT SEEN after 4 read-backs -> \"Copying\" then \"Couldn't confirm\" at the one say"
    "Couldn't confirm the copy of \"Library Note\"" notSeen 1
  unconfirmed <- runCopy [pure (Left "HTTP 502")]
  report "sink: the read before the send fails -> \"Copying\" then \"Sent the copy\" at the one say"
    "Sent the copy of \"Library Note\"" unconfirmed 1
  thrown <- runCopy [throwIO (userError "read threw")]
  report "sink: the read throws -> \"Copying\" then \"Not copied\" at the one say; nothing sent"
    "Not copied: Library Note (" thrown 0
  -- NEGCTL: the old shape - the outcome alone at this sink, the start line said somewhere else.
  check fails "sink NEGCTL: only the outcome line at the sink (the old shape) -> REJECTED"
    (either (const True) (const False) (oneSink "Copied" ["Copied \"Library Note\" to your Notecards folder."]))
  check fails "sink NEG: the start line alone (no outcome) -> REJECTED"
    (either (const True) (const False) (oneSink "Copied" [start7]))

main :: IO ()
main = do
  fails <- newIORef 0
  packetCases fails
  loginCases fails
  pureCases fails
  copyCases fails
  sinkCases fails
  n <- readIORef fails
  if n == 0
    then putStrLn "library-selftest: ALL PASS" >> exitSuccess
    else putStrLn ("library-selftest: " ++ show n ++ " FAIL") >> exitFailure
