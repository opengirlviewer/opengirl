{-# LANGUAGE OverloadedStrings #-}
-- | outfit-wear-selftest (lane-AVATAR, 2026-12-22): Wear and Add on an outfit as they run in a login, against a small
-- Second Life on 127.0.0.1. Until 12-22 one gesture or one dead link in an outfit turned Wear into Add: the new clothes
-- went over the old ones. Everything from Viewer.InventoryHandler.wearServerOutfitNow down to the wire is real here: the
-- reads, Viewer.OutfitStore, Viewer.CofWriter, the RLV locks, the packets. The server keeps one inventory and says no to
-- what it does not know.
--
-- 1. Wear puts on what the outfit holds and takes off the rest; body parts the outfit lacks stay.
-- 2. A link whose item is gone is left out by name. An item that is there, but did not come with the reply, is worn.
-- 3. Nothing changes when the outfit was not read whole, when nobody knows what became of an item, when the worn things
--    cannot be read and when the outfit has nothing to put on. "Nobody knows": the server fails, hangs up, answers
--    something else or says 404 to everything. (30 seconds without a reply end like a connection that broke: the
--    'try' in Viewer.CofWriter.llsdRequest catches both.)
-- 4. Add takes nothing off. A new gesture needs no bake. A lock on shirts keeps the shirt, not the gesture.
-- 5. NEG: two wrong ways that the checks of 1 and 3 must reject.
-- 6. The connection breaks in the middle: nothing old comes off before all the new things are in, and what was linked
--    or unlinked is attached or detached, too. A second Wear finishes what the first one began.
-- 7. The server sends a part of what is worn and says that there is more. Wear and Update (Save into an outfit that is
--    there) ask a second time. The same part again is all there is; another part changes nothing.
-- 8. Wear and Add on one item.
-- 9. The Current Outfit names the outfit that is worn: a link to its folder. The Save of Linden's viewers writes into the
--    outfit named there, so a wrong name costs the person that outfit; without a name that Save is off. A Wear and a Save
--    name their outfit, before the bake; the names of others go, in a Wear before the first old thing does, also when it
--    stopped partway or the new name can't be written. A name that is right costs no request. Whatever fails here, the line and all other writes are the same.
--    Two wrong plans that the same check must reject.
-- 10. The list that knows the item of every worn thing: a thing attached again from the ground, a detach message that
--    got lost, and a crowd that has filled the list before our own new thing comes.
-- In every run: a new link gets the description of the outfit's link. Linden's viewers keep the order of the clothing
-- layers there.
--
-- No grid, no GPU.
module Main (main) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (finally)
import Control.Monad (forM_, forever, unless, void, when)
import Data.Bits ((.&.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as B8
import Data.Char (toLower)
import Data.Foldable (toList)
import Data.IORef
import Data.List (isPrefixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing)
import qualified Data.Text as T
import Data.Word (Word32, Word8)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Storable (peek)
import qualified Network.Socket as NS
import qualified Network.Socket.ByteString as NSB
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.Timeout (timeout)

import LLCommon.LLSD (LLSD (..), llsdArray, llsdMap)
import LLCommon.LLSDSerialize (deserialize, serializeXML)
import LLCommon.UUID (LLUUID (..), nullUUID, uuidFromString, uuidToString)
import LLMessage.ZeroCoding (zeroCodeDecode)
import Viewer.CofWriter (BatchMode (..), OutfitLinkPlan (..), outfitLinkPlan, withCofWrite)
import Viewer.GUI.PanelState (GUIState (gsConsoleLog), InventoryState (..), LogEntry (leMessage), ServerOutfit (..),
                              newGUIStateWith, newInventoryState)
import Viewer.Inventory (InventoryItem (..), stripXmlDecl)
import Viewer.InventoryHandler (WearAs (..), cofResync, pushedOff, saveServerOutfit, wearEntryAs, wearServerOutfitNow)
import Viewer.InventoryModel (InvEntry (..), invItemEntry)
import Viewer.OutfitStore (SaveResult (..), SaveTo (..), saveOutfitToServer)
import Viewer.RLVLocks (RLVGate (..))
import Viewer.RLVState (RLVWornAtt (..), newRLVStateData, rlvAddRestriction)
import Viewer.SceneFFI (cSceneObjectSize, cToSceneObject, sceneInsert, sceneRemove)
import Viewer.SceneTypes (SceneObject (..))
import Viewer.Terrain (newTerrainState)
import Viewer.UdpCircuit (UdpConfig (ucSocketRef), expireDetachedAttachment, lookupAttachItemByObject, newUdpConfig, recordAttachItem, wornObjectHere)

-- ---------------------------------------------------------------------------
-- The inventory
-- ---------------------------------------------------------------------------

u :: Int -> LLUUID
u n = LLUUID (B.pack (replicate 13 0 ++ [ fromIntegral (n `div` d `mod` 256) | d <- [65536, 256, 1] ]))

me, cof, bodyParts, clothes, objects, gestures, pictures, myOutfits, summer, winter, spring, autumn, trash, nowhere :: LLUUID
me        = u 1
cof       = u 10
bodyParts = u 11
clothes   = u 12
objects   = u 13
gestures  = u 14
pictures  = u 15
myOutfits = u 16
summer    = u 17
winter    = u 18
spring    = u 19    -- an outfit in the Trash
autumn    = u 20    -- the number that the server gives a new outfit
trash     = u 21
nowhere   = u 22    -- a folder that our own tree does not know

-- | An item: its number, name, folder, asset type, inventory type and flags.
thing :: Int -> String -> LLUUID -> Int -> Int -> Int -> InventoryItem
thing k name folder kind invKind flags = InventoryItem
  { iiName = name, iiItemId = u k, iiAssetId = u (k + 1000), iiParentId = folder
  , iiType = kind, iiInvType = invKind, iiFlags = flags, iiDesc = ""
  , iiCreatorId = u 2, iiOwnerId = me, iiGroupId = nullUUID, iiCreatedAt = 1700000000
  , iiPermBase = 0x7FFFFFFF, iiPermOwner = 0x7FFFFFFF, iiPermGroup = 0, iiPermEvery = 0, iiPermNext = 0
  , iiSaleType = 0, iiSalePrice = 0, iiLastOwnerId = nullUUID }

shape, skin, hair, eyes, shirt, hat, wave, newSkin, newShirt, glasses, bow, photo, scarf, gloves :: InventoryItem
shape    = thing 100 "Anna" bodyParts 13 18 0
skin     = thing 101 "Pale skin" bodyParts 13 18 1
hair     = thing 102 "Short hair" bodyParts 13 18 2
eyes     = thing 103 "Green eyes" bodyParts 13 18 3
shirt    = thing 104 "Wool shirt" clothes 5 18 4
hat      = thing 105 "Hat" objects 6 6 5
wave     = thing 106 "Wave" gestures 21 20 0
newSkin  = thing 110 "Tanned skin" bodyParts 13 18 1
newShirt = thing 111 "T-shirt" clothes 5 18 4
glasses  = thing 112 "Sunglasses" objects 6 6 2
bow      = thing 113 "Bow" gestures 21 20 0
photo    = thing 114 "Photo of the outfit" pictures 0 0 0
scarf    = thing 115 "Red Scarf" clothes 5 18 8      -- in no inventory below: only links to it are left
gloves   = thing 117 "Gloves" objects 6 6 5          -- only in the last checks: nothing before them attaches it

linkIn :: LLUUID -> Int -> InventoryItem -> InventoryItem
linkIn folder k it = it { iiItemId = u k, iiAssetId = iiItemId it, iiParentId = folder, iiType = 24 }

-- | In the Current Outfit: a link to the folder of an outfit.
outfitLink :: Int -> LLUUID -> InventoryItem
outfitLink k folder = (thing k "an outfit" cof 25 8 0) { iiAssetId = folder }

data World = World
  { wItems   :: !(Map.Map LLUUID InventoryItem)   -- the whole inventory, the links too
  , wFolders :: !(Map.Map LLUUID (LLUUID, String, Int))   -- of each folder: the folder it is in, its name and its type
  , wVersion :: !Int                              -- the version of the Current Outfit
  , wSays    :: !(Map.Map LLUUID (Int, B.ByteString))  -- a folder or an item: the server only says this HTTP number
                                                  -- and this text about it; 0: it hangs up
  , wHides   :: ![LLUUID]                         -- the reply for the outfit's folder comes without these
  , wAnswer  :: !Answer                           -- to the request that links the new things or fills an outfit
  , wNames   :: !Answer                           -- to the request that links an outfit itself
  , wUnnames :: !Answer                           -- to the request that takes such a link away
  , wSlow    :: !Int                              -- so many seconds go by before an outfit is said to be filled
  , wLate    :: !Int                              -- so many reads of the Current Outfit still come without the new things
  , wGaps    :: ![[LLUUID]]                       -- the next reads of the Current Outfit: the links each comes without;
                                                  -- the Current Outfit itself: that read fails
  , wRefuse  :: !Int                              -- the unlink that fails, counted from now; 0: none
  , wReads   :: !Int                              -- so often the Current Outfit was read
  , wWrites  :: ![String]                         -- newest first
  , wPackets :: ![(String, LLUUID)]               -- newest first
  , wPuzzles :: ![String]                         -- requests that must not be
  }

data Answer
  = Answers
  | DoesItAndHangsUp
  | Refuses !Int    -- with this HTTP number; 0: it hangs up

-- | The things a person wears and the links of the outfit "Summer".
world :: [InventoryItem] -> [InventoryItem] -> World
world on outfit = World
  { wItems = Map.fromList [ (iiItemId it, it) | it <- [ shape, skin, hair, eyes, shirt, hat, wave, newSkin, newShirt, glasses, bow, photo, gloves ]
                                                      ++ zipWith (linkIn cof) [200 ..] on
                                                      ++ zipWith (\k it -> (linkIn summer k it) { iiDesc = "@" ++ show (k + 100) }) [300 ..] outfit ]
  , wFolders = Map.fromList [ (myOutfits, (u 9, "My Outfits", 48)), (clothes, (u 9, "Clothing", 5)), (trash, (u 9, "Trash", 14))
                            , (summer, (myOutfits, "Summer", 47)), (winter, (myOutfits, "Winter", 47)), (spring, (trash, "Spring", 47)) ]
  , wVersion = 40, wSays = Map.empty, wHides = [], wAnswer = Answers, wNames = Answers, wUnnames = Answers, wSlow = 0, wLate = 0
  , wGaps = [], wRefuse = 0, wReads = 0, wWrites = [], wPackets = [], wPuzzles = [] }

-- | The same world after another viewer: its Current Outfit names these outfits, by the links 250, 251 ..
naming :: [LLUUID] -> World -> World
naming outfits w = w { wItems = Map.union (wItems w) (Map.fromList [ (u k, outfitLink k f) | (k, f) <- zip [250 ..] outfits ]) }

before, summerThings :: [InventoryItem]
before       = [shape, skin, hair, eyes, shirt, hat, wave]
summerThings = [newSkin, newShirt, glasses, bow]

-- | What the Current Outfit links, but for the outfits that it names.
worn :: World -> [LLUUID]
worn w = sort [ iiAssetId it | it <- Map.elems (wItems w), iiParentId it == cof, iiType it /= 25 ]

-- | The outfits that the Current Outfit names.
named :: World -> [LLUUID]
named w = sort [ iiAssetId it | it <- Map.elems (wItems w), iiParentId it == cof, iiType it == 25 ]

-- | Our own tree as the load after the login leaves it: every folder and what is in it.
tree :: World -> Map.Map String [InvEntry]
tree w = Map.fromListWith (++) $
  [ (uuidToString up, [InvEntryFolder name (uuidToString f) kind]) | (f, (up, name, kind)) <- Map.toList (wFolders w) ]
  ++ [ (uuidToString (iiParentId it), [invItemEntry it]) | it <- Map.elems (wItems w) ]

-- ---------------------------------------------------------------------------
-- The server
-- ---------------------------------------------------------------------------

data Site = Site
  { siWorld :: !(IORef World)
  , siInv   :: !InventoryState
  , siUdp   :: !UdpConfig
  , siOurs  :: !NS.Socket
  , siEnd   :: !(MVar ())          -- filled when the region has read our packet "end"
  }

newSite :: IO Site
newSite = do
  web <- onLoopback NS.Stream
  NS.listen web 16
  region <- onLoopback NS.Datagram
  ours <- NS.socket NS.AF_INET NS.Datagram NS.defaultProtocol
  NS.getSocketName region >>= NS.connect ours
  inv <- newInventoryState
  site <- Site <$> newIORef (world [] []) <*> pure inv <*> (newTerrainState >>= newUdpConfig ours me (u 3) 0) <*> pure ours <*> newEmptyMVar
  port <- NS.socketPort web
  forM_ [(invFetchCapUrl inv, "fetch"), (invAisCapUrl inv, "ais"), (invAppearanceCapUrl inv, "bake")] $ \(ref, name) ->
    writeIORef ref ("http://127.0.0.1:" ++ show port ++ "/" ++ name)
  writeIORef (invCofFolderId inv) (Just (uuidToString cof))
  void (forkIO (webSide site web))
  void (forkIO (udpSide site region))
  pure site
  where
    onLoopback kind = do
      s <- NS.socket NS.AF_INET kind NS.defaultProtocol
      NS.bind s (NS.SockAddrInet 0 (NS.tupleToHostAddress (127, 0, 0, 1)))
      pure s

change :: Site -> (World -> World) -> IO ()
change site act = atomicModifyIORef' (siWorld site) (\w -> (act w, ()))

write :: Site -> String -> (World -> World) -> IO ()
write site name act = change site (\w -> (act w) { wWrites = name : wWrites w })

-- | One request per connection.
webSide :: Site -> NS.Socket -> IO ()
webSide site listener = forever $ do
  (conn, _) <- NS.accept listener
  void $ forkIO $ flip finally (NS.close conn) $ do
    (method, path, body) <- readRequest conn B.empty
    (status, reply) <- webAnswer site method path body
    unless (status == 0) $ NSB.sendAll conn (B.concat [ "HTTP/1.1 ", B8.pack (show status), " .\r\nContent-Length: ", B8.pack (show (B.length reply))
                                                      , "\r\nConnection: close\r\n\r\n", reply ])

-- | Its method, the parts of its address, and its body.
readRequest :: NS.Socket -> B.ByteString -> IO (String, [String], B.ByteString)
readRequest conn got = case B.breakSubstring "\r\n\r\n" got of
  (top, rest)
    | not (B.null rest), B.length rest - 4 >= size -> pure (method, parts path, B.take size (B.drop 4 rest))
    where
      rows = lines (filter (/= '\r') (B8.unpack top))
      (method, path) = case map words rows of { (m : p : _) : _ -> (m, p); _ -> ("", "") }
      size = sum [ read v | row <- drop 1 rows, (k, ':' : v) <- [break (== ':') row], map toLower k == "content-length" ] :: Int
  _ -> do
    more <- NSB.recv conn 65536
    if B.null more then ioError (userError "the request was cut") else readRequest conn (B.append got more)
  where
    parts s = case break (`elem` ("/?" :: String)) s of
      (a, [])       -> [ a | not (null a) ]
      (a, _ : more) -> [ a | not (null a) ] ++ parts more

-- | What the server doesn't know is a puzzle, and that is a fail. A DELETE of a /category/ is one, too: it would take the
-- outfit itself.
webAnswer :: Site -> String -> [String] -> B.ByteString -> IO (Int, B.ByteString)
webAnswer site method path body = do
  w <- readIORef (siWorld site)
  let said = either (const LLSDUndefined) id (deserialize (stripXmlDecl body))
      asked = [ f | LLSDMap m <- listIn "folders" said, Just f <- [Map.lookup "folder_id" m >>= asUuid] ]
      told ids = [ a | i <- ids, Just a <- [Map.lookup i (wSays w)] ]
      itemOf k = uuidFromString k >>= (`Map.lookup` wItems w)
      linked rows = [ it { iiDesc = d } | LLSDMap m <- rows, Just (LLSDInteger 24) <- [Map.lookup "type" m]
                                        , Just (LLSDString d) <- [Map.lookup "desc" m]
                                        , Just it <- [Map.lookup "linked_id" m >>= asUuid >>= (`Map.lookup` wItems w)], iiType it /= 24 ]
      links = listIn "links" said
      new = linked links
      allNew = not (null new) && length new == length links
      -- The link to an outfit, alone and field by field as Linden's viewer writes it (llviewerinventory.cpp:1377-1416).
      outfits = [ f | [LLSDMap m] <- [links], Just f <- [Map.lookup "linked_id" m >>= asUuid], Just (_, name, 47) <- [Map.lookup f (wFolders w)]
                    , m == Map.fromList [ ("linked_id", LLSDUUID f), ("type", int 25), ("inv_type", int 8)
                                        , ("name", LLSDString name), ("desc", LLSDString "") ] ]
      new2000 = Map.filterWithKey (\i it -> i >= u 2000 && iiParentId it == cof) (wItems w)   -- the links of this run
      put from folder its v = v { wItems = Map.union (wItems v) (Map.fromList [ (iiItemId l, l) | l <- zipWith (linkIn folder) [from ..] its ]) }
      newer v = v { wVersion = wVersion v + 1 }   -- every write into the Current Outfit
      gone it v = newer v { wItems = Map.delete (iiItemId it) (wItems v) }
      newest = xml [("_updated_category_versions", llsdMap [(uuidToString cof, int (wVersion w + 1))])]
      does how act reply = case how of
        Answers          -> act >> pure reply
        DoesItAndHangsUp -> act >> pure (0, "")
        Refuses status   -> pure (status, "")
  when (path == ["fetch"] && asked == [cof]) $ change site (\v -> v { wReads = wReads v + 1 })
  case (method, path) of
    ("POST", ["fetch"])
      | a : _ <- told asked -> pure a
      | asked == [cof], wLate w > 0, not (Map.null new2000) -> do
          change site (\v -> v { wLate = wLate v - 1 })
          pure (xml [("folders", llsdArray [folderOf w { wItems = wItems w Map.\\ new2000 } [] cof])])
      | asked == [cof], gap : more <- wGaps w -> do
          change site (\v -> v { wGaps = more })
          pure (if cof `elem` gap then (500, "") else xml [("folders", llsdArray [folderOf w gap cof])])
      | otherwise -> pure (xml [("folders", llsdArray [ folderOf w (if f == summer then wHides w else []) f | f <- asked ])])
    ("GET", ["ais", "item", k])
      | a : _ <- told [ i | Just i <- [uuidFromString k] ] -> pure a
      | Just it <- itemOf k -> pure (200, serializeXML (itemRow it))
      | otherwise -> pure (410, "")
    ("POST", ["ais", "category", folder, _])
      | folder == uuidToString cof, allNew ->
          does (wAnswer w) (write site ("link " ++ show (length new)) (\v -> newer (put (2000 + wVersion v * 10) cof new v))) newest
      | folder == uuidToString cof, f : _ <- outfits ->
          does (wNames w) (write site "outfit link" (\v ->
            let l = outfitLink (2000 + wVersion v * 10) f in newer v { wItems = Map.insert (iiItemId l) l (wItems v) })) newest
      | folder == uuidToString myOutfits, [LLSDMap m] <- listIn "categories" said, Just (LLSDString name) <- Map.lookup "name" m
      , Map.lookup "type_default" m == Just (int 47) -> do
          write site "new outfit" (\v -> v { wFolders = Map.insert autumn (myOutfits, name, 47) (wFolders v) })
          pure (xml [("_created_categories", llsdArray [LLSDUUID autumn])])
      | folder == uuidToString autumn, Map.member autumn (wFolders w), allNew ->
          does (wAnswer w) (write site ("fill " ++ show (length new)) (put 4000 autumn new)) (xml [])
    ("PUT", ["ais", "category", folder, "links", _])
      | folder == uuidToString summer, LLSDArray rows <- said, let now = linked (toList rows), length now == length rows -> do
          answer <- does (wAnswer w) (write site ("replace " ++ show (length now)) (\v ->
            put 3000 summer now v { wItems = Map.filter ((/= summer) . iiParentId) (wItems v) })) (xml [])
          threadDelay (wSlow w * 1000000)
          pure answer
    ("DELETE", ["ais", "item", k])
      | Just it <- itemOf k, iiParentId it == cof, iiType it == 25 -> does (wUnnames w) (write site "outfit unlink" (gone it)) (xml [])
    ("DELETE", ["ais", "item", _]) | wRefuse w == 1 -> change site (\v -> v { wRefuse = 0 }) >> pure (500, "")
    ("DELETE", ["ais", "item", k])
      | Just it <- itemOf k, iiParentId it == cof -> do
          write site "unlink" (\v -> (gone it v) { wRefuse = max 0 (wRefuse v - 1) })
          pure (xml [])
    ("POST", ["bake"])
      | LLSDMap m <- said, Just (LLSDInteger v) <- Map.lookup "cof_version" m, fromIntegral v == wVersion w -> do
          write site "bake" id
          pure (xml [("success", LLSDBool True)])
    _ -> do
      change site (\v -> v { wPuzzles = ("the server doesn't know " ++ unwords (method : path)) : wPuzzles v })
      pure (400, "")
  where xml rows = (200, serializeXML (llsdMap rows))

int :: Int -> LLSD
int = LLSDInteger . fromIntegral

asUuid :: LLSD -> Maybe LLUUID
asUuid (LLSDUUID k)   = Just k
asUuid (LLSDString s) = uuidFromString s
asUuid _              = Nothing

listIn :: String -> LLSD -> [LLSD]
listIn key (LLSDMap m) | Just (LLSDArray rows) <- Map.lookup key m = toList rows
listIn _ _ = []

-- | A folder, how many things are in it, and what is in it, but not what the list names; beside a link the item or the
-- folder it points at, too. Of items the server does that; of folders nobody has seen yet what it does, and this is the
-- harder case.
folderOf :: World -> [LLUUID] -> LLUUID -> LLSD
folderOf w without f = llsdMap
  [ ("folder_id", LLSDUUID f), ("version", int (if f == cof then wVersion w else 1)), ("categories", llsdArray (concatMap folderRow (folders ++ pointedAt)))
  , ("descendents", int (length own + length folders))
  , ("items", llsdArray [ itemRow it | it <- own ++ [ it | l <- own, iiType l == 24, Just it <- [Map.lookup (iiAssetId l) (wItems w)] ]
                                     , iiItemId it `notElem` without ]) ]
  where own = [ it | it <- Map.elems (wItems w), iiParentId it == f ]
        folders = [ k | (k, (up, _, _)) <- Map.toList (wFolders w), up == f ]
        pointedAt = [ iiAssetId l | l <- own, iiType l == 25 ]
        folderRow k = [ llsdMap [ ("category_id", LLSDUUID k), ("parent_id", LLSDUUID up), ("name", LLSDString name)
                                , ("type_default", int kind), ("version", int 1) ]
                      | Just (up, name, kind) <- [Map.lookup k (wFolders w)] ]

itemRow :: InventoryItem -> LLSD
itemRow it = llsdMap
  [ ("item_id", LLSDUUID (iiItemId it)), ("asset_id", LLSDUUID (iiAssetId it)), ("parent_id", LLSDUUID (iiParentId it))
  , ("name", LLSDString (iiName it)), ("desc", LLSDString (iiDesc it)), ("type", int (iiType it)), ("inv_type", int (iiInvType it))
  , ("flags", int (iiFlags it)), ("permissions", llsdMap [("owner_id", LLSDUUID me), ("owner_mask", LLSDInteger 0x7FFFFFFF)]) ]

-- | The region: RezMultipleAttachmentsFromInv (Low 396) and DetachAttachmentIntoInv (Low 397), read by hand from the layout
-- in the public message template.
udpSide :: Site -> NS.Socket -> IO ()
udpSide site region = forever $ do
  packet <- NSB.recv region 65536
  let plain = if B.head packet .&. 0x80 /= 0 then zeroCodeDecode packet else packet
      itemAt n = LLUUID (B.take 16 (B.drop (10 + n) plain))
      note what n = change site (\w -> w { wPackets = (what, itemAt n) : wPackets w })
  if packet == "end" then putMVar (siEnd site) () else case B.unpack (B.take 4 (B.drop 6 plain)) of
    -- The object comes and is seen on us from then on, or it goes.
    [0xFF, 0xFF, 0x01, 0x8C] -> do
      let (full, lid) = objectOf (itemAt 51)
      note "attach" 51
      arrives lid full 9
      recordAttachItem (siUdp site) 1 (itemAt 51) full
    [0xFF, 0xFF, 0x01, 0x8D] -> note "detach" 16 >> sceneRemove (snd (objectOf (itemAt 16)))
    _ -> pure ()

-- | The object that an item is when it is on us: id and local id, made from the item's id.
objectOf :: LLUUID -> (LLUUID, Word32)
objectOf (LLUUID item) =
  (LLUUID (B.cons 9 (B.drop 1 item)), 10000 + B.foldl' (\n b -> n * 256 + fromIntegral b) 0 (B.drop 13 item))

-- | A real object is in the scene from now on: local id, id, kind (9 = a thing, 47 = a person). All else is zero.
arrives :: Word32 -> LLUUID -> Word8 -> IO ()
arrives = arrivesOn 0

-- | The same, and it hangs on the object with the first local id.
arrivesOn :: Word32 -> Word32 -> LLUUID -> Word8 -> IO ()
arrivesOn above lid full kind = do
  blank <- allocaBytes cSceneObjectSize (\p -> fillBytes p 0 cSceneObjectSize >> cToSceneObject <$> peek p)
  sceneInsert blank { soLocalID = lid, soFullID = full, soPCode = kind, soParentID = above }

-- ---------------------------------------------------------------------------
-- Runs and what must come out
-- ---------------------------------------------------------------------------

-- | Wear or Add "Summer" in that world: the line for the person, and the world afterwards.
run :: Site -> BatchMode -> World -> IO (String, World)
run site mode w0 = begin site w0 >> wearNow site mode (ServerOutfit (uuidToString summer) "Summer" Nothing)

begin :: Site -> World -> IO ()
begin site w0 = writeIORef (siWorld site) w0 >> writeIORef (invNodes (siInv site)) (tree w0)

wearNow :: Site -> BatchMode -> ServerOutfit -> IO (String, World)
wearNow site mode outfit = do
  done <- newEmptyMVar
  wearServerOutfitNow (error "the GUI state is not used") (siUdp site) me (siInv site) mode outfit (putMVar done)
  line <- fromMaybe "no line after 30 seconds" <$> timeout 30000000 (takeMVar done)
  -- The packets went out before the line. Behind them on the same way goes one more: when it is there, they all are.
  void (NSB.send (siOurs site) "end")
  arrived <- timeout 5000000 (takeMVar (siEnd site))
  w <- readIORef (siWorld site)
  pure (line, if isNothing arrived then w { wPuzzles = "the last packet never came" : wPuzzles w } else w)

data Want = Want
  { wtLine    :: String
  , wtWorn    :: [InventoryItem]
  , wtPackets :: [(String, InventoryItem)]
  , wtWrites  :: [String]
  , wtNames   :: [LLUUID]
  }

-- | All that is wrong after a run.
wrongs :: World -> Want -> (String, World) -> [String]
wrongs w0 want (line, w) =
  [ "it says: " ++ line | line /= wtLine want ]
  ++ [ "worn are " ++ names (worn w) | worn w /= sort (map iiItemId (wtWorn want)) ]
  ++ [ "the Current Outfit names " ++ unwords [ maybe (uuidToString f) (\(_, name, _) -> show name) (Map.lookup f (wFolders w)) | f <- named w ]
     | named w /= sort (wtNames want) ]
  ++ [ "the packets were " ++ unwords [ what ++ " " ++ names [i] | (what, i) <- reverse (wPackets w) ]
     | sort (wPackets w) /= sort [ (what, iiItemId it) | (what, it) <- wtPackets want ] ]
  ++ [ "the writes were: " ++ unwords (reverse (wWrites w)) | reverse (wWrites w) /= wtWrites want ]
  ++ [ "something beside the Current Outfit has changed" | rest w /= rest w0 ]
  ++ [ "the new link to " ++ iiName l ++ " says " ++ show (iiDesc l) ++ ", not " ++ show d
     | l <- Map.elems (wItems w), iiParentId l == cof, Map.notMember (iiItemId l) (wItems w0)
     , d <- take 1 [ iiDesc s | s <- Map.elems (wItems w0), iiParentId s == summer, iiAssetId s == iiAssetId l ], d /= iiDesc l ]
  ++ wPuzzles w
  where
    rest = fmap (\it -> (iiParentId it, invItemEntry it)) . Map.filter ((/= cof) . iiParentId) . wItems
    names ids = unwords [ maybe (uuidToString i) (show . iiName) (Map.lookup i (wItems w)) | i <- ids ]

-- | The world at the start, but this outfit holds what it holds at the end: a Save has written it.
filledAs :: World -> LLUUID -> World -> World
filledAs w outfit w0 = w0 { wItems = Map.union (inIt w) (Map.difference (wItems w0) (inIt w0)) }
  where inIt = Map.filter ((== outfit) . iiParentId) . wItems

-- | Wear on the things of 'before': the kept body parts, the new things, nothing else, and the outfit's name.
worked :: Want
worked = Want
  { wtLine = "[Outfit] Loaded: Summer", wtWorn = [shape, hair, eyes] ++ summerThings
  , wtPackets = [("detach", hat), ("attach", glasses)], wtWrites = exchanged ++ ["outfit link", "bake"], wtNames = [summer] }

-- | The new things in, the old ones out.
exchanged :: [String]
exchanged = ["link 4", "unlink", "unlink", "unlink", "unlink"]

nothing :: String -> Want
nothing why = Want { wtLine = "[Outfit] Not loaded: Summer: " ++ why, wtWorn = before, wtPackets = [], wtWrites = [], wtNames = [] }

-- | What a plan for the names in the Current Outfit gets wrong on reads made by hand, for a Wear of "Summer". The right
-- answers are written out: whether a name is missing, the links that go, the links that stay.
planWrongs :: (LLUUID -> (LLUUID -> Bool) -> LLUUID -> [InventoryItem] -> OutfitLinkPlan) -> [String]
planWrongs plan =
  [ what ++ ": " ++ show got
  | (what, links, want) <-
      [ ("no name", [], OutfitLinkPlan True [] [])
      , ("another outfit", [outfitLink 250 winter], OutfitLinkPlan True [u 250] [])
      , ("only this outfit", [outfitLink 250 summer], OutfitLinkPlan False [] [])
      , ("this one twice, and another", [outfitLink 250 summer, outfitLink 251 winter, outfitLink 252 summer]
        , OutfitLinkPlan False [u 252, u 251] [])
      , ("a folder that is no outfit, and another outfit", [outfitLink 250 clothes, outfitLink 251 winter], OutfitLinkPlan True [u 251] [u 250])
      , ("a link that lies in another folder", [(outfitLink 250 winter) { iiParentId = summer }], OutfitLinkPlan True [] []) ]
  , let got = plan cof (`elem` [summer, winter, spring]) summer (shape : linkIn cof 200 shape : links)
  , got /= want ]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  fails <- newIORef (0 :: Int)
  count <- newIORef (0 :: Int)
  site <- newSite
  let check name ok = do
        putStrLn ((if ok then "PASS  " else "FAIL  ") ++ name)
        modifyIORef' count (+ 1)
        unless ok (modifyIORef' fails (+ 1))
      row name mode w0 want = do
        bad <- wrongs w0 want <$> run site mode w0
        check (name ++ concatMap ("\n      " ++) bad) (null bad)
      wear name = row name BatchReplace
      home = world before summerThings
      -- The fifth link of the outfit has the number 304. Its item is gone.
      dead = world before (summerThings ++ [scarf])
      withoutScarf = worked { wtLine = "[Outfit] Loaded: Summer; left out, because it is no longer in your inventory: Red Scarf" }
      says i a w = w { wSays = Map.insert i a (wSays w) }

  wear "1. an outfit with a gesture" home worked
  wear "1. a picture, a link to a folder and the same shirt twice change nothing about it"
    (let w = world before (summerThings ++ [photo, newShirt])
     in w { wItems = Map.insert (u 400) (linkIn summer 400 photo) { iiType = 25, iiAssetId = clothes } (wItems w) }) worked

  wear "2. a dead link: 410" dead withoutScarf
  wear "2. a dead link: 404, and the same address shows another item" (says (iiItemId scarf) (404, "") dead) withoutScarf
  wear "2. an item that is there and did not come with the reply" home { wHides = [iiItemId newShirt] } worked

  let unread = "couldn't read the whole outfit from the server. Nothing changed; try again."
      unknown = "the server didn't say whether \"Red Scarf\" is still in your inventory. Nothing changed; try again."
      unsure = nothing unknown
      noneLeft = nothing "none of its items is in your inventory any more; nothing changed"
      blue = scarf { iiItemId = u 116, iiName = "Blue Scarf" }
  wear "3. the reply lacks one of the outfit's links" home { wHides = [u 301] } (nothing unread)
  forM_ [("fails", (500, "")), ("hangs up", (0, "")), ("says something else", (200, "<html>Sorry</html>"))] $ \(how, a) -> do
    wear ("3. asked for the outfit's folder, the server " ++ how) (says summer a home) (nothing unread)
    wear ("3. asked for an item that did not come with the reply, the server " ++ how) (says (iiItemId scarf) a dead) unsure
    wear ("3. asked for the things that are worn, the server " ++ how) (says cof a home)
      (nothing "the server didn't answer when we checked what you're wearing. Nothing changed; try again.")
  wear "3. 404 for a dead link, and for every other item, too"
    (foldr (\i -> says i (404, "")) dead (iiItemId scarf : Map.keys (wItems dead))) unsure
  wear "3. every link is dead: 410" (world before [scarf, blue]) noneLeft
  wear "3. every link is dead: 404, and the same address shows the links themselves"
    (says (iiItemId scarf) (404, "") (says (iiItemId blue) (404, "") (world before [scarf, blue]))) noneLeft
  wear "3. nothing but gestures" (world before [bow]) (nothing "there is nothing in it to wear; nothing changed")
  wear "3. an empty outfit" (world before []) (nothing "the outfit has no items; nothing changed")

  row "4. Add" BatchAdd home worked
    { wtLine = "[Outfit] Added: Summer", wtWorn = [shape, hair, eyes, shirt, hat, wave] ++ summerThings
    , wtPackets = [("attach", glasses)], wtWrites = ["link 4", "unlink", "bake"], wtNames = [] }
  wear "4. only the gesture is another one: no bake" (world [shape, hair, eyes, wave, newSkin, newShirt, glasses] summerThings)
    worked { wtPackets = [], wtWrites = ["link 1", "unlink", "outfit link"] }
  -- A script or the server took the glasses off: their link is there, their object is not.
  sceneRemove (snd (objectOf (iiItemId glasses)))
  wear "4. the same, and the glasses are linked but not on us: they get their attach message again"
    (world [shape, hair, eyes, wave, newSkin, newShirt, glasses] summerThings)
    worked { wtPackets = [("attach", glasses)], wtWrites = ["link 1", "unlink", "outfit link"] }
  rlv <- newRLVStateData
  rlvAddRestriction rlv "remoutfit" "shirt" (T.pack (uuidToString (u 50))) "collar" 0 Nothing
  writeIORef (invRlvGate (siInv site)) (Just RLVGate { rgState = rlv, rgWorn = pure [], rgItemRoot = \_ -> pure Nothing
                                                     , rgRootOf = \_ -> pure Nothing, rgNotice = \_ -> pure () })
  wear "4. a lock on shirts" home
    worked { wtWorn = shirt : wtWorn worked, wtWrites = ["link 4", "unlink", "unlink", "unlink", "outfit link", "bake"] }
  writeIORef (invRlvGate (siInv site)) Nothing

  let neg name mode w0 want = do
        bad <- wrongs w0 want <$> run site mode w0
        check ("5. NEG " ++ name ++ " is found out: " ++ concat (take 1 (filter ("worn are" `isPrefixOf`) bad))) (any ("worn are" `isPrefixOf`) bad)
  neg "Wear that adds" BatchAdd home worked
  neg "an item that nobody knows about, taken as gone" BatchReplace dead unsure

  let again w = w { wWrites = [], wPackets = [], wPuzzles = [], wAnswer = Answers, wNames = Answers, wUnnames = Answers }
      -- The same Wear a second time, on what the first one left.
      twice name w0 want1 want2 = do
        (line, w1) <- run site BatchReplace w0
        let bad = wrongs w0 want1 (line, w1)
        check (name ++ concatMap ("\n      " ++) bad) (null bad)
        wear (name ++ "; Wear again") (again w1) want2
      partly = "[Outfit] Partly loaded: Summer: wore 4 of 4 items; the server stopped answering partway, try again"
      unsaid = "[Outfit] Not loaded: Summer: the server didn't confirm the new things. You keep what you have on; try again."
      withGloves = [newSkin, newShirt, gloves, bow]
  wear "6. the new things are linked, the answer is lost" home { wAnswer = DoesItAndHangsUp } worked
  wear "6. the new links come 2 seconds late" home { wLate = 1 } worked
  wear "6. the server refuses the new links" home { wAnswer = Refuses 500 }
    worked { wtLine = unsaid, wtWorn = before, wtPackets = [], wtWrites = [], wtNames = [] }
  twice "6. the last unlink fails" home { wRefuse = 4 }
    worked { wtLine = partly, wtWorn = wave : wtWorn worked, wtWrites = ["link 4", "unlink", "unlink", "unlink", "bake"], wtNames = [] }
    worked { wtPackets = [], wtWrites = ["unlink", "outfit link"] }
  twice "6. the first unlink fails" home { wRefuse = 1 }
    worked { wtLine = partly, wtWorn = before ++ summerThings, wtPackets = [("attach", glasses)], wtWrites = ["link 4", "bake"], wtNames = [] }
    worked { wtPackets = [("detach", hat)], wtWrites = ["unlink", "unlink", "unlink", "unlink", "outfit link", "bake"] }
  twice "6. the new links don't come into three reads" (world before withGloves) { wLate = 3 }
    worked { wtLine = unsaid, wtWorn = before ++ withGloves, wtPackets = [], wtWrites = ["link 4"], wtNames = [] }
    worked { wtWorn = [shape, hair, eyes] ++ withGloves, wtPackets = [("detach", hat), ("attach", gloves)]
           , wtWrites = ["unlink", "unlink", "unlink", "unlink", "outfit link", "bake"] }

  -- The links of what is worn have the numbers 200 (the shape) to 206 (the gesture).
  let gone = map (map u)
      half1 = [203 .. 206]
      half2 = [200 .. 202]
  wear "7. the first read of what is worn brings one half" home { wGaps = gone [half1] } worked
  wear "7. every read lacks the same link: that is all there is" home { wGaps = repeat [u 205] }
    worked { wtWorn = hat : wtWorn worked, wtPackets = [("attach", glasses)]
           , wtWrites = ["link 4", "unlink", "unlink", "unlink", "outfit link", "bake"] }
  wear "7. two reads bring two different halves" home { wGaps = gone [half1, half2] }
    (nothing "the server didn't answer when we checked what you're wearing. Nothing changed; try again.")
  let update name gaps want wantLinks wantWrites = do
        writeIORef (siWorld site) home { wGaps = gone gaps }
        fetchCap <- readIORef (invFetchCapUrl (siInv site))
        ais <- readIORef (invAisCapUrl (siInv site))
        got <- saveOutfitToServer fetchCap ais me cof myOutfits (`elem` [summer, winter, spring]) "Summer" (SaveInto summer)
        w <- readIORef (siWorld site)
        let links = sort [ iiAssetId l | l <- Map.elems (wItems w), iiParentId l == summer ]
            wrong = [ "it says: " ++ show got | not (want got) ]
                    ++ [ "the outfit has " ++ show (length links) ++ " links, or others" | links /= sort (map iiItemId wantLinks) ]
                    ++ [ "the writes were: " ++ unwords (reverse (wWrites w)) | reverse (wWrites w) /= wantWrites ]
                    ++ [ "the Current Outfit names something else" | named w /= [ summer | "outfit link" `elem` wantWrites ] ]
                    ++ [ "what is worn has changed" | worn w /= worn home ] ++ wPuzzles w
        check (name ++ concatMap ("\n      " ++) wrong) (null wrong)
      refused r = case r of { SaveRefused _ -> True; _ -> False }
  update "7. Update" [] (== SaveDone summer 7) before ["replace 7", "outfit link"]
  update "7. Update, and the first read of what is worn brings one half" [half1] (== SaveDone summer 7) before ["replace 7", "outfit link"]
  update "7. Update, and two reads bring two different halves" [half1, half2] refused summerThings []

  -- One item, clicked in the inventory. What our own list says is worn can be old: the server decides.
  sights <- newIORef ([] :: [[RLVWornAtt]])   -- what is seen on us, one look after the other; the last one stays
  rlv8 <- newRLVStateData
  writeIORef (invRlvGate (siInv site)) (Just RLVGate
    { rgState = rlv8, rgItemRoot = \_ -> pure Nothing, rgRootOf = \_ -> pure Nothing, rgNotice = \_ -> pure ()
    , rgWorn = atomicModifyIORef' sights (\l -> case l of { a : more@(_ : _) -> (more, a); _ -> (l, concat l) }) })
  let on p it = RLVWornAtt { rwaItem = T.pack (uuidToString (iiItemId it)), rwaRoot = "", rwaPoint = Just p }
      click how it = wearEntryAs "test" (siUdp site) me (siInv site) how (invItemEntry it)
      seconds s = threadDelay (round (s * 1000000 :: Double))
      single name seen listed w0 wantWorn wantPackets wantWrites act = do
        -- Our list comes from a server on which this was worn ..
        writeIORef (siWorld site) (world listed [])
        writeIORef (invNodes (siInv site)) (tree w0)
        cofResync (siInv site) me cof
        -- .. and this is what the server has now.
        writeIORef (siWorld site) w0
        writeIORef sights seen
        () <- act
        let enough = do
              w <- readIORef (siWorld site)
              unless (length (wWrites w) >= length wantWrites) (seconds 0.05 >> enough)
        void (timeout 10000000 enough)
        seconds 1   -- for one write too many
        bad <- wrongs w0 (Want "" wantWorn wantPackets wantWrites (named w0)) . (,) "" <$> readIORef (siWorld site)
        check (name ++ concatMap ("\n      " ++) bad) (null bad)
      alone = world before []
      without it = filter ((/= iiItemId it) . iiItemId)
  single "8. a shirt that only our own list says is worn" [] (before ++ [newShirt]) alone
    (before ++ [newShirt]) [] ["link 1", "bake"] (click WearWearable newShirt)
  single "8. a skin that only our own list says is worn" [] (newSkin : without skin before) alone
    (newSkin : without skin before) [] ["link 1", "unlink", "bake"] (click WearWearable newSkin)
  single "8. a shirt that is worn: nothing is written" [] before alone before [] [] (click WearWearable shirt >> seconds 1)
  single "8. Add gloves that only our own list says are worn; the hat goes by itself, its link stays"
    [[on 5 hat], [on 5 gloves]] (before ++ [gloves]) alone
    (before ++ [gloves]) [("attach", gloves)] ["link 1"] (click (WearObject True) gloves >> seconds 3)
  single "8. Wear gloves in the place of the hat: the link of the hat goes, that of the glasses stays"
    [[on 5 hat, on 2 glasses], [on 5 hat], [on 5 gloves]] (before ++ [glasses]) (world (before ++ [glasses]) [])
    (without hat before ++ [glasses, gloves]) [("attach", gloves)] ["link 1", "unlink"] (click (WearObject False) gloves)
  single "8. Wear gloves, and the hat again before two seconds are over: the hat keeps its link"
    [[on 5 hat], [on 5 gloves]] before alone
    before [("attach", gloves), ("attach", hat)] ["link 1", "unlink"]
    (click (WearObject False) gloves >> seconds 1.4 >> click (WearObject False) hat >> seconds 1.2 >> writeIORef sights [[on 5 hat]])
  -- The objects of the next region come through its own socket, seconds before we have its addresses.
  single "8. Wear gloves, and a teleport begins before two looks say the same: the hat keeps its link"
    [[on 5 hat], [on 5 gloves]] before alone
    (before ++ [gloves]) [("attach", gloves)] ["link 1"]
    (click (WearObject False) gloves >> seconds 0.5
      >> NS.socket NS.AF_INET NS.Datagram NS.defaultProtocol >>= writeIORef (ucSocketRef (siUdp site)) >> seconds 3)
  writeIORef (ucSocketRef (siUdp site)) (siOurs site)
  -- Another write has the lock from 1.5 to 3.5 seconds, the delete waits for it, and a script puts the hat on again.
  single "8. Wear gloves, and the hat is on us again while the delete waits: the hat keeps its link"
    [[on 5 hat], [on 5 gloves]] before alone
    (before ++ [gloves]) [("attach", gloves)] ["link 1"]
    (click (WearObject False) gloves >> seconds 1.5 >> void (forkIO (withCofWrite (seconds 2)))
      >> seconds 1 >> writeIORef sights [[on 5 gloves, on 6 hat]] >> seconds 2.5)
  -- Whose link goes, worked out from what was seen before and what is on us now.
  let item = rwaItem . on 5
      gives name now want = check ("8. " ++ name)
        (pushedOff (item gloves) (Map.fromList [(item hat, 5), (item glasses, 2), (item bow, 0)]) now == want)
  gives "the point of the hat is taken: its link goes" [on 5 gloves, on 2 glasses] (Just ([item hat], False))
  gives "and another thing is still on that point: known, for the longer wait" [on 5 gloves, on 5 photo] (Just ([item hat], True))
  gives "a thing is on that point and we do not know its item: nothing goes" [on 5 gloves, (on 5 hat) { rwaItem = T.empty }] Nothing
  gives "the point of the gloves is not known: nothing goes" [on 0 gloves] Nothing
  gives "the gloves are not on us: nothing goes" [on 2 glasses] Nothing
  -- This Wear goes on looking for 20 seconds, so nothing after it puts the gloves on.
  single "8. Wear gloves that never come: the hat keeps its link" [[on 5 hat], []] before alone
    (before ++ [gloves]) [("attach", gloves)] ["link 1"] (click (WearObject False) gloves >> seconds 4)

  -- The names that are there have the numbers from 250 on. The new one gets 2460: six writes come before it.
  writeIORef (invRlvGate (siInv site)) Nothing
  -- What goes between the new things and the first old one, and what comes after the last old one.
  let exchangedAnd first more = take 1 exchanged ++ first ++ drop 1 exchanged ++ more ++ ["bake"]
      renamed = exchangedAnd ["outfit unlink"] ["outfit link"]
      twoOff = exchangedAnd ["outfit unlink", "outfit unlink"] ["outfit link"]
      readsNow = wReads <$> readIORef (siWorld site)
  wear "9. another outfit was named" (naming [winter] home) worked { wtWrites = renamed }
  readsRenamed <- readsNow
  wear "9. it was named already" (naming [summer] home) worked { wtWrites = exchangedAnd [] [] }
  readsRight <- readsNow
  -- One before the writes, one after the new things, two for the bake, one for our own list.
  check ("9. a right name costs no read of the Current Outfit (5), another one costs one (6): " ++ show [readsRight, readsRenamed])
    ([readsRight, readsRenamed] == [5, 6])
  wear "9. another outfit was named, and the first read of what is worn lacks one thing" (naming [winter] home) { wGaps = gone [[205]] }
    worked { wtWrites = renamed }
  wear "9. it was named twice" (naming [summer, summer] home) worked { wtWrites = exchangedAnd ["outfit unlink"] [] }
  wear "9. two others were named, one of them lies in the Trash" (naming [winter, spring] home)
    worked { wtWrites = twoOff }
  wear "9. a link to a folder that is no outfit stays, one to a folder that we don't know goes" (naming [clothes, nowhere, winter] home)
    worked { wtWrites = twoOff, wtNames = [clothes, summer] }
  forM_ [("refuses", 500), ("hangs up over", 0)] $ \(how, status) ->
    wear ("9. the server " ++ how ++ " the new name: the old one goes") (naming [winter] home) { wNames = Refuses status }
      worked { wtWrites = exchangedAnd ["outfit unlink"] [], wtNames = [] }
  wear "9. the new name is in, the answer is lost" (naming [winter] home) { wNames = DoesItAndHangsUp } worked { wtWrites = renamed }
  wear "9. the new name is in, the next reads lack it" (naming [winter] home) { wGaps = gone [[], [], [2460], [2460]] } worked { wtWrites = renamed }
  let halfway = worked { wtWrites = exchangedAnd [] ["outfit link"], wtNames = [summer, winter] }
      theRest = worked { wtPackets = [], wtWrites = ["outfit unlink"] }
  wear "9. what is worn can't be read after the new name: the old one is gone already" (naming [winter] home) { wGaps = gone [[], [], [10]] }
    worked { wtWrites = renamed }
  twice "9. the server refuses to take the old name away" (naming [winter] home) { wUnnames = Refuses 500 } halfway theRest
  wear "9. the old name is gone, the answer is lost" (naming [winter] home) { wUnnames = DoesItAndHangsUp } worked { wtWrites = renamed }

  row "9. Add leaves the name alone" BatchAdd (naming [winter] home) worked
    { wtLine = "[Outfit] Added: Summer", wtWorn = [shape, hair, eyes, shirt, hat, wave] ++ summerThings
    , wtPackets = [("attach", glasses)], wtWrites = ["link 4", "unlink", "bake"], wtNames = [winter] }
  single "9. Wear on one item leaves the name alone" [] before (naming [winter] alone)
    (before ++ [newShirt]) [] ["link 1", "bake"] (click WearWearable newShirt)

  wear "9. nothing was sent, because what is worn can't be read: the name stays" (says cof (500, "") (naming [winter] home))
    (nothing "the server didn't answer when we checked what you're wearing. Nothing changed; try again.") { wtNames = [winter] }
  let keptOn = worked { wtLine = unsaid, wtWorn = before, wtPackets = [], wtWrites = [], wtNames = [winter] }
  wear "9. the server refuses the new things (400), nothing was written: the name stays" (naming [winter] home) { wAnswer = Refuses 400 } keptOn
  forM_ [("breaks down (500)", 500), ("hangs up", 0)] $ \(how, status) ->
    wear ("9. nobody knows if the new things are in, the server " ++ how ++ ": the name goes") (naming [winter] home) { wAnswer = Refuses status }
      keptOn { wtWrites = ["outfit unlink"], wtNames = [] }
  let stopped = worked { wtLine = partly, wtWorn = wave : wtWorn worked
                       , wtWrites = ["link 4", "outfit unlink", "unlink", "unlink", "unlink", "bake"] }
  wear "9. it stops partway: the old name goes, no new one comes" (naming [winter] home) { wRefuse = 4 } stopped { wtNames = [] }
  wear "9. it stops partway and was named before: only the other name goes" (naming [summer, winter] home) { wRefuse = 4 } stopped
  wear "9. it does not stop, but one thing of the outfit is not worn: as if it had stopped" (naming [winter] (world before (summerThings ++ [skin])))
    worked { wtLine = "[Outfit] Partly loaded: Summer: wore 4 of 5 items; 1 left out (not in your inventory, or a second one "
                      ++ "of what you can wear only once)"
           , wtWrites = exchangedAnd ["outfit unlink"] [], wtNames = [] }

  gs <- newGUIStateWith Map.empty
  let save name w0 target label outfit holds want = do
        begin site w0
        writeIORef (gsConsoleLog gs) mempty
        saveServerOutfit gs me (siInv site) target label
        w <- readIORef (siWorld site)
        line <- concatMap (T.unpack . leMessage) <$> readIORef (gsConsoleLog gs)
        let held = sort [ iiAssetId l | l <- Map.elems (wItems w), iiParentId l == outfit ]
            wrong = [ "the outfit has " ++ show (length held) ++ " links, or others" | held /= sort (map iiItemId holds) ]
                    ++ wrongs (filledAs w outfit w0) want (line, w)
        check (name ++ concatMap ("\n      " ++) wrong) (null wrong)
      intoSummer = Right (uuidToString summer)
      updated = Want { wtLine = "[Outfit] Updated: Summer (7 items)", wtWorn = before, wtPackets = []
                     , wtWrites = ["replace 7", "outfit link", "outfit unlink"], wtNames = [summer] }
  save "9. Save as a new outfit" (naming [winter] home) (Left "Autumn") "Autumn" autumn before
    updated { wtLine = "[Outfit] Saved: Autumn (7 items)", wtWrites = ["new outfit", "fill 7", "outfit link", "outfit unlink"], wtNames = [autumn] }
  save "9. Save into another outfit than the one that is named" (naming [winter] home) intoSummer "Summer" summer before updated
  save "9. Save into the outfit that is named" (naming [summer] home) intoSummer "Summer" summer before updated { wtWrites = ["replace 7"] }
  readsSaved <- readsNow
  check ("9. .. and that reads the Current Outfit once: " ++ show readsSaved) (readsSaved == 1)
  save "9. Save, and the server refuses the new name" (naming [winter] home) { wNames = Refuses 500 } intoSummer "Summer" summer before
    updated { wtWrites = ["replace 7", "outfit unlink"], wtNames = [] }
  save "9. a Save that fails leaves the name alone" (naming [winter] home) { wAnswer = Refuses 500 } intoSummer "Summer" summer summerThings
    updated { wtLine = "[Outfit] Not saved: Summer: the server refused it (HTTP 500). Check My Outfits before you try again"
            , wtWrites = [], wtNames = [winter] }
  -- A slow Save, and Wear is clicked on another outfit before the server has answered: the outfit put on last has the name.
  let slow = home { wItems = Map.insert (u 350) (linkIn winter 350 newShirt) (wItems home), wSlow = 2 }
      filled = do
        w <- readIORef (siWorld site)
        unless ("replace 7" `elem` wWrites w) (seconds 0.01 >> filled)
  begin site slow
  saved <- newEmptyMVar
  void (forkIO (saveServerOutfit gs me (siInv site) intoSummer "Summer" >> putMVar saved ()))
  void (timeout 10000000 filled)
  (lastLine, end) <- wearNow site BatchReplace (ServerOutfit (uuidToString winter) "Winter" Nothing)
  void (timeout 10000000 (takeMVar saved))
  let late = wrongs (filledAs end summer slow)
        Want { wtLine = "[Outfit] Loaded: Winter", wtWorn = [shape, skin, hair, eyes, newShirt], wtPackets = [("detach", hat)]
             , wtWrites = ["replace 7", "outfit link", "link 1", "outfit unlink", "unlink", "unlink", "unlink", "outfit link", "bake"]
             , wtNames = [winter] } (lastLine, end)
  check ("9. Wear on another outfit while a Save is running" ++ concatMap ("\n      " ++) late) (null late)

  check ("9. the plan" ++ concatMap ("\n      " ++) (planWrongs outfitLinkPlan)) (null (planWrongs outfitLinkPlan))
  let greedy c isOutfit outfit items = (outfitLinkPlan c isOutfit outfit items)
        { olDeletes = [ iiItemId l | l <- items, iiType l == 25, iiParentId l == c, isOutfit (iiAssetId l) ] }
      crossed c isOutfit outfit items =
        let p = outfitLinkPlan c isOutfit outfit items
        in p { olDeletes = [ iiAssetId l | l <- items, iiItemId l `elem` olDeletes p ] }
  forM_ [("takes the only link to the worn outfit, too", greedy), ("takes the outfit in place of its link", crossed)] $ \(how, plan) ->
    check ("9. NEG a plan that " ++ how ++ " is found out: " ++ concat (take 1 (planWrongs plan))) (not (null (planWrongs plan)))
  writeIORef (siWorld site) home
  (status, _) <- webAnswer site "DELETE" ["ais", "category", uuidToString summer] ""
  puzzles <- wPuzzles <$> readIORef (siWorld site)
  check "9. NEG a DELETE of the outfit itself is found out" (status == 400 && length puzzles == 1)

  -- Dropped and attached again from the ground, a thing is the same object and a new item. The old item is gone, so
  -- Detach has to find the new one.
  recordAttachItem (siUdp site) 1 (u 19000) (u 9010)
  recordAttachItem (siUdp site) 1 (u 19001) (u 9010)
  second <- lookupAttachItemByObject (u 9010)
  check ("10. attached again from the ground, a thing has its new item: " ++ show (fmap uuidToString second)) (second == Just (u 19001))
  -- A detach message can get lost: while the object still hangs there, a second click has to find its item.
  arrives 9010 (u 9010) 9
  expireDetachedAttachment (siUdp site) (u 19001)
  hangs <- lookupAttachItemByObject (u 9010)
  sceneRemove 9010
  expireDetachedAttachment (siUdp site) (u 19001)
  left <- lookupAttachItemByObject (u 9010)
  check ("10. a thing keeps its item until its object has left: " ++ show (map (fmap uuidToString) [hangs, left]))
    (hangs == Just (u 19001) && isNothing left)

  -- A part of somebody's thing can carry an item of ours, from the time when it was worn alone. That is not our thing on
  -- us: Wear has to send its message all the same.
  arrives 1 me 47
  arrives 9020 (u 9020) 9
  arrivesOn 9020 9021 (u 9021) 9
  recordAttachItem (siUdp site) 9020 (u 19002) (u 9021)
  partCounts <- wornObjectHere (u 19002)
  arrivesOn 1 9022 (u 9022) 9
  recordAttachItem (siUdp site) 1 (u 19002) (u 9022)
  oursCounts <- wornObjectHere (u 19002)
  check ("10. a part of another thing with our item is not our thing on us: " ++ show (partCounts, oursCounts)) (not partCounts && oursCounts)

  -- A crowd has filled the list of worn things. Without its item, Detach on our new thing would do nothing.
  forM_ [1 .. 8192] $ \n -> recordAttachItem (siUdp site) 2 (u (20000 + n)) (u (40000 + n))
  recordAttachItem (siUdp site) 2 (u 19998) (u 9002)
  recordAttachItem (siUdp site) 1 (u 19999) (u 9003)
  theirs <- lookupAttachItemByObject (u 9002)
  ours <- lookupAttachItemByObject (u 9003)
  check ("10. the list of worn things is full: one more of the crowd stays out, ours goes in: "
         ++ show (map (fmap uuidToString) [theirs, ours])) (isNothing theirs && ours == Just (u 19999))

  bad <- readIORef fails
  n <- readIORef count
  if bad == 0
    then putStrLn ("outfit-wear-selftest: ALL PASS (" ++ show n ++ " checks)") >> exitSuccess
    else putStrLn ("outfit-wear-selftest: " ++ show bad ++ " of " ++ show n ++ " FAIL") >> exitFailure
