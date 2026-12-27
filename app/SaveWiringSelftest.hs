{-# LANGUAGE OverloadedStrings #-}
-- | save-wiring-selftest (lane-AVATAR, 2026-12-22): a save of "My avatar" as it runs in a login, against a small Second
-- Life on 127.0.0.1. save-shape-selftest plays Viewer.Avatar.SaveShape against a server in memory. Here everything
-- between it and the wire is real: Viewer.Avatar.SaveWiring, the upload, Viewer.CofWriter, the wear and the bake in
-- Viewer.InventoryHandler, the packets of Viewer.UdpCircuit. The server keeps one inventory. It has a web side (folders,
-- items, bake, assets) and a UDP side (upload, copy), and it refuses what it does not know.
--
-- 1. A new shape, and the worn shape: afterwards the whole inventory is the one before with exactly the wished change,
--    the writes came in the one right order, and the server shows the numbers. The old text of the worn shape is in a
--    file on this computer before anything is sent, and the end names that file.
-- 2. The same with a teleport in the middle: the old addresses are dead, the save goes on with the new ones.
-- 3. An RLV lock on the shape: the new shape is there, the outfit is as it was.
-- 4. The session ends in the middle: nothing is written after that.
-- 5. Without a secure session id there is no save, and without a file for its old text the worn shape is not touched.
--    The waits are in seconds.
-- 6. NEG: four broken routines that the checks of 1 must reject.
-- 7. One request goes wrong, once, while the new shape is put on: the answer to the new link is lost, the outfit can't be
--    read after it, the old link is not taken out. Even so, the outfit links the new shape and no other in the end.
--    NEG: a save that does not ask a second time.
--
-- No grid, no GPU. The waits of a save run ten times faster than in the viewer; the ones inside a wear are the real ones.
module Main (main) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (finally)
import Control.Monad (forM, forM_, forever, unless, void, when)
import Data.Bits ((.&.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as B8
import Data.Char (toLower)
import Data.Foldable (toList)
import Data.IORef
import qualified Data.IntMap.Strict as IM
import Data.List (isInfixOf, sort, stripPrefix)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import qualified Data.Text as T
import Data.Word (Word8)
import GHC.Clock (getMonotonicTime)
import qualified Network.Socket as NS
import qualified Network.Socket.ByteString as NSB
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, getTemporaryDirectory, listDirectory, removePathForcibly)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath (takeDirectory, (</>))
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

import LLCommon.LLSD (LLSD (..), llsdArray, llsdMap)
import LLCommon.LLSDSerialize (deserialize, serializeXML)
import LLCommon.UUID (LLUUID (..), nullUUID, uuidFromString, uuidToString)
import LLMessage.ZeroCoding (zeroCodeDecode)
import Viewer.Avatar.AssetUpload (assetIdFor)
import Viewer.Avatar.Live (ownShownRef, saveHookRef)
import Viewer.Avatar.SaveShape
import Viewer.Avatar.SaveWiring (liveSave)
import Viewer.Avatar.ShapeTable (shapeParam, toWireByte)
import Viewer.Avatar.Wearable (parseWearable, wearableParams)
import Viewer.CofWriter (aisAddLink)
import Viewer.GUI.PanelState (InventoryState (..), newInventoryState)
import Viewer.Inventory (InventoryItem (..), parseItem, stripXmlDecl)
import Viewer.InventoryHandler (cofRebake)
import Viewer.RLVLocks (RLVGate (..))
import Viewer.RLVState (newRLVStateData, rlvAddRestriction)
import Viewer.Terrain (newTerrainState)
import Viewer.UdpCircuit (UdpConfig, handlePacket, newUdpConfig)
import Viewer.VisualParamData (VisualParamDef (..), wireVisualParams)

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

data Tally = Tally { tFails :: !(IORef Int), tAll :: !(IORef Int) }

check :: Tally -> String -> Bool -> IO ()
check t name ok = do
  putStrLn ((if ok then "PASS  " else "FAIL  ") ++ name)
  modifyIORef' (tAll t) (+ 1)
  unless ok (modifyIORef' (tFails t) (+ 1))

-- | PASS when nothing is wrong; else the first things that are.
clean :: Tally -> String -> [String] -> IO ()
clean t name bad = check t (name ++ concatMap ("\n      " ++) (take 6 bad)) (null bad)

-- ---------------------------------------------------------------------------
-- The inventory before a save
-- ---------------------------------------------------------------------------

u :: Int -> LLUUID
u n = LLUUID (B.pack (replicate 13 0 ++ [ fromIntegral (n `div` d `mod` 256) | d <- [65536, 256, 1] ]))

me, secure, cof, bodyParts, clothes :: LLUUID
me        = u 1
secure    = u 3
cof       = u 10
bodyParts = u 11
clothes   = u 12

-- | An item with all rights. Its asset has the item's own number plus 200.
thing :: String -> Int -> LLUUID -> Int -> Int -> InventoryItem
thing name k folder kind flags = InventoryItem
  { iiName = name, iiItemId = u k, iiAssetId = u (k + 200), iiParentId = folder
  , iiType = kind, iiInvType = 18, iiFlags = flags, iiDesc = ""
  , iiCreatorId = u 2, iiOwnerId = me, iiGroupId = nullUUID, iiCreatedAt = 1700000000
  , iiPermBase = 0x7FFFFFFF, iiPermOwner = 0x7FFFFFFF, iiPermGroup = 0, iiPermEvery = 0, iiPermNext = 0
  , iiSaleType = 0, iiSalePrice = 0, iiLastOwnerId = nullUUID }

anna :: InventoryItem
anna = thing "Anna" 100 bodyParts 13 0

linkTo :: Int -> InventoryItem -> InventoryItem
linkTo k it = it { iiItemId = u k, iiAssetId = iiItemId it, iiParentId = cof, iiType = 24 }

isLink :: InventoryItem -> Bool
isLink it = iiType it == 24

-- | The text of a shape: name, Height (33) and Head Size (682) as given, everything else always the same.
shapeText :: String -> String -> String -> B.ByteString
shapeText name height headSize = B8.pack (unlines
  [ "LLWearable version 22", name, "worn every day"
  , "\tpermissions 0", "\t{"
  , "\t\tbase_mask\t7fffffff", "\t\towner_mask\t7fffffff", "\t\tgroup_mask\t00000000"
  , "\t\teveryone_mask\t00000000", "\t\tnext_owner_mask\t00082000"
  , "\t\tcreator_id\t3d1f0a52-7c11-4e0e-9a35-6b1f5a0c2d77", "\t\towner_id\t3d1f0a52-7c11-4e0e-9a35-6b1f5a0c2d77"
  , "\t\tlast_owner_id\t3d1f0a52-7c11-4e0e-9a35-6b1f5a0c2d77", "\t\tgroup_id\t00000000-0000-0000-0000-000000000000"
  , "\t}"
  , "\tsale_info\t0", "\t{", "\t\tsale_type\tnot", "\t\tsale_price\t10", "\t}"
  , "type 0", "parameters 6"
  , "33 " ++ height, "38 -.2", "105 .36", "682 " ++ headSize, "795 .25", "1105 0"
  , "textures 0" ])

-- | The slider bytes the server makes of a text. A number that is not in it counts as 128 here.
bytesOf :: B.ByteString -> [Word8]
bytesOf text = [ fromMaybe 128 (toWireByte <$> shapeParam k <*> IM.lookup k numbers) | k <- sort (map vpId wireVisualParams) ]
  where numbers = either (const IM.empty) wearableParams (parseWearable text)

data World = World
  { wItems   :: !(Map.Map LLUUID InventoryItem)   -- the whole inventory, the links of the outfit too
  , wTexts   :: !(Map.Map LLUUID B.ByteString)    -- the assets
  , wVersion :: !Int                              -- the version of the outfit folder
  , wPlace   :: !String                           -- the first part of every address; a teleport changes it
  , wWrites  :: ![String]                         -- newest first
  , wPuzzles :: ![String]                         -- requests that must not be
  , wTrouble :: !(Maybe Trouble)                  -- what goes wrong next, once
  }

-- | What can go wrong while the new shape is put on. When it has happened, its name stands among the writes.
data Trouble
  = AnswerLost     -- ^ The new link is made, and the server hangs up without an answer.
  | OutfitUnread   -- ^ Asked for the outfit's folder, the server says 500.
  | UnlinkFails    -- ^ Asked to take a link out, the server says 500, and the link stays.
  deriving (Eq, Show)

home :: World
home = World
  { wItems = Map.fromList [ (iiItemId it, it) | it <- outfit ++ zipWith linkTo [200 ..] outfit ]
  , wTexts = Map.fromList [(iiAssetId anna, shapeText "Anna" ".1" ".5")]
  , wVersion = 40, wPlace = "a", wWrites = [], wPuzzles = [], wTrouble = Nothing }
  where outfit = [ anna, thing "Skin" 101 bodyParts 13 1, thing "Hair" 102 bodyParts 13 2, thing "Eyes" 103 bodyParts 13 3
                 , thing "Shirt" 104 clothes 5 4 ]

-- | A number no item has yet.
fresh :: World -> Int
fresh w = 1000 + Map.size (wItems w) + length (wWrites w)

-- | Every item that is no link: its id, its name, its folder and what it says.
things :: World -> [(LLUUID, String, LLUUID, Maybe B.ByteString)]
things w = [ (iiItemId it, iiName it, iiParentId it, Map.lookup (iiAssetId it) (wTexts w)) | it <- Map.elems (wItems w), not (isLink it) ]

-- | What the outfit links.
linked :: World -> [LLUUID]
linked w = sort [ iiAssetId it | it <- Map.elems (wItems w), isLink it, iiParentId it == cof ]

-- ---------------------------------------------------------------------------
-- The server
-- ---------------------------------------------------------------------------

data Site = Site
  { siWorld    :: !(IORef World)
  , siInv      :: !InventoryState
  , siAssetCap :: !(IORef String)
  , siUdp      :: !UdpConfig
  , siPort     :: !NS.PortNumber
  , siKeep     :: !FilePath                    -- the folder for old numbers
  , siThen     :: !(IORef (String -> IO ()))   -- what happens right after a write of that name
  , siNumber   :: !(IORef Word8)               -- of the last packet of the region
  }

newSite :: IO Site
newSite = do
  web <- onLoopback NS.Stream
  NS.listen web 16
  region <- onLoopback NS.Datagram
  ours <- NS.socket NS.AF_INET NS.Datagram NS.defaultProtocol
  NS.getSocketName region >>= NS.connect ours
  port <- NS.socketPort web
  temp <- getTemporaryDirectory
  site <- Site <$> newIORef home <*> newInventoryState <*> newIORef "" <*> (newTerrainState >>= newUdpConfig ours me (u 2) 0)
               <*> pure port <*> pure (temp </> ("opengirl-save-wiring-" ++ show port)) <*> newIORef (\_ -> pure ()) <*> newIORef 0
  writeIORef (invCofFolderId (siInv site)) (Just (uuidToString cof))
  void (forkIO (webSide site web))
  void (forkIO (udpSide site region))
  pure site
  where
    onLoopback kind = do
      s <- NS.socket NS.AF_INET kind NS.defaultProtocol
      NS.bind s (NS.SockAddrInet 0 (NS.tupleToHostAddress (127, 0, 0, 1)))
      pure s

-- | We are in another region: we have its addresses, and only they are answered from now on.
moveTo :: Site -> String -> IO ()
moveTo site place = do
  atomicModifyIORef' (siWorld site) (\w -> (w { wPlace = place }, ()))
  forM_ [ (invFetchCapUrl inv, "fetch"), (invAisCapUrl inv, "ais"), (invAppearanceCapUrl inv, "bake"), (siAssetCap site, "asset") ] $
    \(ref, name) -> writeIORef ref ("http://127.0.0.1:" ++ show (siPort site) ++ "/" ++ place ++ "/" ++ name)
  where inv = siInv site

write :: Site -> String -> (World -> World) -> IO ()
write site name act = do
  atomicModifyIORef' (siWorld site) (\w -> ((act w) { wWrites = name : wWrites w }, ()))
  readIORef (siThen site) >>= ($ name)

puzzle :: Site -> String -> IO ()
puzzle site what = atomicModifyIORef' (siWorld site) (\w -> (w { wPuzzles = what : wPuzzles w }, ()))

-- | The trouble happens, and is over with that.
happens :: Site -> Trouble -> IO ()
happens site trouble = write site (show trouble) (\w -> w { wTrouble = Nothing })

-- | One request per connection. Status 0: it hangs up without an answer.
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

webAnswer :: Site -> String -> [String] -> B.ByteString -> IO (Int, B.ByteString)
webAnswer site method path body = do
  w <- readIORef (siWorld site)
  let said = either (const LLSDUndefined) id (deserialize (stripXmlDecl body))
      asked = [ f | LLSDMap m <- listIn "folders" said, Just f <- [Map.lookup "folder_id" m >>= asUuid] ]
      itemOf k = uuidFromString k >>= (`Map.lookup` wItems w)
      new = [ it | LLSDMap m <- listIn "links" said, Just (LLSDInteger 24) <- [Map.lookup "type" m]
                 , Just it <- [Map.lookup "linked_id" m >>= asUuid >>= (`Map.lookup` wItems w)], not (isLink it) ]
  case (method, path) of
    (_, place : _) | place /= wPlace w -> pure (404, "")
    ("POST", [_, "fetch"])
      | wTrouble w == Just OutfitUnread, asked == [cof] -> happens site OutfitUnread >> pure (500, "")
      | otherwise -> pure (xml [("folders", llsdArray (map (folderOf w) asked))])
    ("GET", [_, "asset", ask])
      | Just text <- stripPrefix "bodypart_id=" ask >>= uuidFromString >>= (`Map.lookup` wTexts w) -> pure (200, text)
    ("POST", [_, "ais", "category", folder, _])
      | folder == uuidToString cof, [it] <- new -> do
          write site "link" (\v -> v { wItems = Map.insert (u (fresh v)) (linkTo (fresh v) it) (wItems v), wVersion = wVersion v + 1 })
          if wTrouble w == Just AnswerLost
            then happens site AnswerLost >> pure (0, "")
            else pure (xml [("_updated_category_versions", llsdMap [(folder, int (wVersion w + 1))])])
    ("DELETE", [_, "ais", "item", _]) | wTrouble w == Just UnlinkFails -> happens site UnlinkFails >> pure (500, "")
    ("DELETE", [_, "ais", "item", k])
      | Just it <- itemOf k, isLink it -> do
          write site "unlink" (\v -> v { wItems = Map.delete (iiItemId it) (wItems v), wVersion = wVersion v + 1 })
          pure (xml [])
    ("PATCH", [_, "ais", "item", k])
      | Just it <- itemOf k, LLSDMap m <- said, [("hash_id", v)] <- Map.toList m, Just upload <- asUuid v
      , asset <- assetIdFor upload secure, Map.member asset (wTexts w) -> do
          write site "numbers" (\x -> x { wItems = Map.insert (iiItemId it) it { iiAssetId = asset } (wItems x) })
          pure (xml [])
    ("POST", [_, "bake"])
      | LLSDMap m <- said, Just (LLSDInteger v) <- Map.lookup "cof_version" m ->
          if fromIntegral v /= wVersion w then pure (xml [("success", LLSDBool False), ("expected", int (wVersion w))]) else do
            write site "bake" id
            void (forkIO (threadDelay 100000 >> paint w))
            pure (xml [("success", LLSDBool True)])
    _ -> puzzle site ("the server doesn't know " ++ unwords (method : path)) >> pure (400, "")
  where
    xml rows = (200, serializeXML (llsdMap rows))
    -- What everyone sees from now on: the shape of the newest link.
    paint w = forM_ (listToMaybe (reverse [ it | l <- Map.elems (wItems w), isLink l, Just it <- [Map.lookup (iiAssetId l) (wItems w)]
                                               , iiType it == 13, iiFlags it == 0 ])) $ \it ->
      forM_ (Map.lookup (iiAssetId it) (wTexts w)) $ \text -> writeIORef ownShownRef (Just (Shown (wVersion w) (bytesOf text)))

int :: Int -> LLSD
int = LLSDInteger . fromIntegral

asUuid :: LLSD -> Maybe LLUUID
asUuid (LLSDUUID k)   = Just k
asUuid (LLSDString s) = uuidFromString s
asUuid _              = Nothing

listIn :: String -> LLSD -> [LLSD]
listIn key (LLSDMap m) | Just (LLSDArray rows) <- Map.lookup key m = toList rows
listIn _ _ = []

-- | A folder and what is in it; beside a link the item it points at, too.
folderOf :: World -> LLUUID -> LLSD
folderOf w f = llsdMap
  [ ("folder_id", LLSDUUID f), ("version", int (if f == cof then wVersion w else 1)), ("categories", llsdArray [])
  , ("items", llsdArray (map row (own ++ [ it | l <- own, isLink l, Just it <- [Map.lookup (iiAssetId l) (wItems w)] ]))) ]
  where
    own = [ it | it <- Map.elems (wItems w), iiParentId it == f ]
    row it = llsdMap
      [ ("item_id", LLSDUUID (iiItemId it)), ("asset_id", LLSDUUID (iiAssetId it)), ("parent_id", LLSDUUID (iiParentId it))
      , ("name", LLSDString (iiName it)), ("desc", LLSDString ""), ("type", int (iiType it)), ("inv_type", int (iiInvType it))
      , ("flags", int (iiFlags it)), ("permissions", llsdMap [("owner_id", LLSDUUID me), ("owner_mask", LLSDInteger 0x7FFFFFFF)]) ]

-- | The region: AssetUploadRequest (Low 333) and CopyInventoryItem (Low 269). Both are read by hand from the layout in the
-- public message template.
udpSide :: Site -> NS.Socket -> IO ()
udpSide site region = forever $ do
  packet <- NSB.recv region 65536
  let plain = if B.head packet .&. 0x80 /= 0 then zeroCodeDecode packet else packet
      body = B.drop 10 plain
      uuidAt n = LLUUID (B.take 16 (B.drop n body))
  case B.unpack (B.take 4 (B.drop 6 plain)) of
    [0xFF, 0xFF, 0x01, 0x4D] -> do
      let size = fromIntegral (B.index body 19) + 256 * fromIntegral (B.index body 20)
          asset = assetIdFor (uuidAt 0) secure
      when (B.index body 16 /= 13) $ puzzle site "an upload that is no body part"
      write site "upload" (\w -> w { wTexts = Map.insert asset (B.take size (B.drop 21 body)) (wTexts w) })
      -- AssetUploadComplete (Low 334): the asset, its type, success.
      number <- atomicModifyIORef' (siNumber site) (\n -> (n + 1, n + 1))
      handlePacket (siUdp site) (B.concat [B.pack [0, 0, 0, 0, number, 0, 0xFF, 0xFF, 0x01, 0x4E], uuidBytes asset, B.pack [13, 1]])
    [0xFF, 0xFF, 0x01, 0x0D] -> do
      source <- Map.lookup (uuidAt 53) . wItems <$> readIORef (siWorld site)
      case source of
        Just it | uuidAt 0 == me, B.index body 32 == 1, uuidAt 37 == me -> write site "copy" $ \w ->
          let new = it { iiItemId = u (fresh w), iiParentId = uuidAt 69, iiName = B8.unpack (B.takeWhile (/= 0) (B.drop 86 body)) }
          in w { wItems = Map.insert (iiItemId new) new (wItems w) }
        _ -> puzzle site "a copy of something that is not there"
    _ -> pure ()

-- ---------------------------------------------------------------------------
-- Saves
-- ---------------------------------------------------------------------------

asNew :: SaveKind
asNew = SaveAsNew "Anna, tall"

-- | Save, from the start. The second argument breaks a routine, the third is what happens right after a write.
save :: Site -> (SaveEffects -> SaveEffects) -> (String -> IO ()) -> SaveKind -> IO (SaveEnd, World)
save site bend meanwhile kind = do
  writeIORef (siWorld site) home
  removePathForcibly (siKeep site)
  moveTo site "a"
  writeIORef ownShownRef (Just (Shown (wVersion home) (bytesOf (shapeText "Anna" ".1" ".5"))))
  writeIORef (siThen site) meanwhile
  fx <- maybe (ioError (userError "liveSave gave nothing")) pure (effects site)
  writeIORef saveHookRef (Just fx)
  end <- saveShape (bend fx { fxSleep = fxSleep fx . (/ 10), fxKeepOld = \it text -> fxKeepOld fx it text <* write site "file" id })
                   SaveJob { jobKind = kind, jobShape = Just (iiItemId anna), jobNumbers = IM.fromList [(33, 0.8), (682, 0.3)] }
  w <- readIORef (siWorld site)
  pure (end, w)

effects :: Site -> Maybe SaveEffects
effects site = liveSave (siKeep site) (siUdp site) (siInv site) (siAssetCap site) secure

-- | The files with old numbers, and what they say.
keptFiles :: Site -> IO [(FilePath, B.ByteString)]
keptFiles site = do
  there <- doesDirectoryExist (siKeep site)
  names <- if there then listDirectory (siKeep site) else pure []
  forM [ siKeep site </> name | name <- names ] (\file -> (,) file <$> B.readFile file)

-- | All that is wrong after a save that should have gone well.
wrongs :: Site -> SaveKind -> (SaveEnd, World) -> IO [String]
wrongs site kind = wrongsWith site kind $ case kind of
  SaveAsNew _ -> ["upload", "copy", "numbers", "link", "unlink", "bake"]
  SaveInWorn  -> ["file", "upload", "numbers", "link", "unlink", "bake"]

-- | The same for a save that makes these writes.
wrongsWith :: Site -> SaveKind -> [String] -> (SaveEnd, World) -> IO [String]
wrongsWith site kind writes (end, w) = do
  shown <- readIORef ownShownRef
  files <- keptFiles site
  pure $ [ "it ends with " ++ show (endResult end) ++ ": " ++ endText end | endResult end /= SavedAndShown ]
    ++ wPuzzles w
    ++ [ "the writes were: " ++ unwords (reverse (wWrites w)) | reverse (wWrites w) /= writes ]
    ++ [ "the files with old numbers say " ++ show (map snd files) | map snd files /= oldTexts ]
    ++ [ "the end does not name the file: " ++ endText end | not (all ((`isInfixOf` endText end) . fst) files) ]
    ++ [ "the inventory holds " ++ show (things w) | sort (things w) /= sort wishedThings ]
    ++ [ "the outfit links " ++ show (linked w) | linked w /= wishedLinks ]
    ++ [ "the link to the shape is the old one" | Map.member (u 200) (wItems w) ]
    ++ [ "the server shows something else" | shown /= Just (Shown (wVersion w) (bytesOf wishedText)) ]
  where
    made = maybe nullUUID ssItem (endShape end)
    oldTexts = case kind of { SaveAsNew _ -> []; SaveInWorn -> [shapeText "Anna" ".1" ".5"] }
    wishedText = shapeText (case kind of { SaveAsNew name -> name; SaveInWorn -> "Anna" }) ".8" ".3"
    (wishedThings, wishedLinks) = case kind of
      SaveAsNew name -> ( (made, name, bodyParts, Just wishedText) : things home
                        , sort (made : filter (/= iiItemId anna) (linked home)) )
      SaveInWorn     -> ( [ if k == iiItemId anna then (k, n, f, Just wishedText) else row | row@(k, n, f, _) <- things home ]
                        , linked home )

kinds :: [(String, SaveKind)]
kinds = [("a new shape", asNew), ("the worn shape", SaveInWorn)]

nothing :: String -> IO ()
nothing _ = pure ()

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  t <- Tally <$> newIORef 0 <*> newIORef 0
  site <- newSite
  let inv = siInv site

  forM_ kinds $ \(name, kind) -> save site id nothing kind >>= wrongs site kind >>= clean t ("1. " ++ name)
  forM_ (effects site) $ \fx -> do
    kept <- fxKeepOld fx anna { iiName = "..\\up/a:*?\"<b>|" } "text"
    check t "1. a shape's name with signs that no file name may have: the file is in its folder"
      (either (const False) ((== siKeep site) . takeDirectory) kept)

  forM_ kinds $ \(name, kind) -> forM_ ["upload", "numbers"] $ \moment ->
    save site id (\what -> when (what == moment) (moveTo site "b")) kind >>= wrongs site kind
      >>= clean t ("2. " ++ name ++ ", a teleport right after the " ++ moment)

  rlv <- newRLVStateData
  rlvAddRestriction rlv "remoutfit" "shape" (T.pack (uuidToString (u 50))) "collar" 0 Nothing
  writeIORef (invRlvGate inv) (Just RLVGate { rgState = rlv, rgWorn = pure [], rgItemRoot = \_ -> pure Nothing
                                            , rgRootOf = \_ -> pure Nothing, rgNotice = \_ -> pure () })
  (lockedEnd, lockedWorld) <- save site id nothing asNew
  writeIORef (invRlvGate inv) Nothing
  clean t "3. an RLV lock on the shape: the new one is made and not worn, the outfit is as it was" $
    [ "it ends with " ++ show lockedEnd | endResult lockedEnd /= SavedNotWorn ]
      ++ [ "the writes were: " ++ unwords (reverse (wWrites lockedWorld)) | reverse (wWrites lockedWorld) /= ["upload", "copy", "numbers"] ]
      ++ [ "the outfit links " ++ show (linked lockedWorld) | linked lockedWorld /= linked home ]

  forM_ kinds $ \(name, kind) -> forM_ ["upload", "numbers"] $ \moment -> do
    (end, w) <- save site id (\what -> when (what == moment) (writeIORef saveHookRef Nothing)) kind
    check t ("4. " ++ name ++ ", the session ends right after the " ++ moment ++ ": that is the last write")
      (take 1 (wWrites w) == [moment] && linked w == linked home && endResult end `notElem` [SavedAndShown, SavedNotShown])

  check t "5. no secure session id, no save" (isNothing (liveSave (siKeep site) (siUdp site) inv (siAssetCap site) nullUUID))
  -- The folder for the old numbers can't be made, because a file has its place.
  forM_ (liveSave (siKeep site </> "file" </> "shapes") (siUdp site) inv (siAssetCap site) secure) $ \bad -> do
    let blocked it text = do
          createDirectoryIfMissing True (siKeep site)
          B.writeFile (siKeep site </> "file") "x"
          fxKeepOld bad it text
    (end, w) <- save site (\fx -> fx { fxKeepOld = blocked }) nothing SaveInWorn
    clean t "5. no file for the old numbers, no save" $
      [ "it ends with " ++ show end
      | end /= SaveEnd NotSaved "Not saved: OpenGirl couldn't write the old numbers into a file on this computer. Nothing was changed." Nothing ]
        ++ [ "the writes were: " ++ unwords (reverse (wWrites w)) | not (null (wWrites w)) ]
        ++ [ "something has changed" | sort (things w) /= sort (things home) || linked w /= linked home ]
  forM_ (effects site) $ \fx -> do
    began <- getMonotonicTime
    fxSleep fx 0.3
    ended <- getMonotonicTime
    check t "5. the waits are in seconds" (ended - began >= 0.29 && ended - began < 3)

  let broken name kind bend = do
        bad <- save site bend nothing kind >>= wrongs site kind
        check t ("6. NEG " ++ name ++ " is found out: " ++ concat (take 1 bad)) (not (null bad))
  broken "the numbers never go into the item" asNew (\fx -> fx { fxSetAsset = \_ _ -> pure (Right ()) })
  broken "the old numbers are kept nowhere" SaveInWorn (\fx -> fx { fxKeepOld = \_ _ -> pure (Right "nowhere.txt") })
  broken "a bake without a new link" SaveInWorn (\fx -> fx { fxBakeAgain = \_ -> Right () <$ cofRebake inv me cof Nothing })
  broken "the old shape stays linked" asNew $ \fx -> fx
    { fxWear = \it -> do
        ais <- readIORef (invAisCapUrl inv)
        () <$ aisAddLink ais cof (iiItemId it) 18 (iiName it)
        Right () <$ cofRebake inv me cof Nothing }

  -- The trouble is set right after the write that stands beside it here, and the next request of its kind goes wrong.
  let goesWrong moment trouble what =
        when (what == moment) $ atomicModifyIORef' (siWorld site) (\w -> (w { wTrouble = Just trouble }, ()))
      upTo trouble rest = ["upload", "copy", "numbers", "link", show trouble] ++ rest
  forM_ [ ("the new link is made and its answer is lost", "numbers", AnswerLost, ["unlink", "bake"])
        , ("the outfit can't be read after the new link", "link", OutfitUnread, ["unlink", "bake"])
        , ("the old link is not taken out", "link", UnlinkFails, ["bake", "unlink", "bake"]) ] $ \(name, moment, trouble, rest) ->
    save site id (goesWrong moment trouble) asNew >>= wrongsWith site asNew (upTo trouble rest) >>= clean t ("7. " ++ name)
  asks <- newIORef (0 :: Int)
  let once fx = fx { fxWear = \it -> do
        before <- atomicModifyIORef' asks (\k -> (k + 1, k))
        if before == 0 then fxWear fx it else pure (Right ()) }
  left <- save site once (goesWrong "link" UnlinkFails) asNew >>= wrongsWith site asNew (upTo UnlinkFails ["bake", "unlink", "bake"])
  check t ("7. NEG a save that does not ask a second time is found out: " ++ concat (take 1 left))
    (any ("the outfit links" `isInfixOf`) left)

  -- An item without full rights can come with a hidden asset id. The pair of ids is worked out by hand.
  let assetOf ids = uuidToString (iiAssetId (parseItem (llsdMap [ (key, LLSDString v) | (key, v) <- ids ])))
      plain  = "5748decc-f629-461c-9a36-a35a221fe21f"
      hidden = "6b59809d-f2dd-1420-0590-3bf5d31ca52f"
      none   = uuidToString nullUUID
  check t "8. the hidden asset id of an item without full rights is read"
    (map assetOf [[("shadow_id", hidden)], [("asset_id", none), ("shadow_id", hidden)], [("asset_id", plain)], [("shadow_id", none)], []]
      == [plain, plain, plain, none, none])

  removePathForcibly (siKeep site)
  bad <- readIORef (tFails t)
  n <- readIORef (tAll t)
  if bad == 0
    then putStrLn ("save-wiring-selftest: ALL PASS (" ++ show n ++ " checks)") >> exitSuccess
    else putStrLn ("save-wiring-selftest: " ++ show bad ++ " of " ++ show n ++ " FAIL") >> exitFailure
