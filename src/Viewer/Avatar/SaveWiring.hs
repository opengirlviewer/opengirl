{-# LANGUAGE OverloadedStrings, PatternSynonyms, ScopedTypeVariables #-}
-- | Viewer.Avatar.SaveWiring (lane-AVATAR, 2026-12-22): what a save of "My avatar" (Viewer.Avatar.SaveShape) needs of
-- the login: the outfit folder, the text of a shape, an upload, a copy of an item, and the server's bake.
--
-- Each of these reads its capability address when it is called, because a teleport changes them. None of them decides
-- how a save goes on: a failed call is a Left for the log, and the save reads the server's records to see what became
-- of it.
--
-- PIN class: FREE. It runs on the threads of the save and touches nothing of the scene.
module Viewer.Avatar.SaveWiring (keptShapes, liveSave) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (foldM)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isAlphaNum)
import Data.IORef (IORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Time (defaultTimeLocale, formatTime, getZonedTime)
import qualified Network.HTTP.Client.TLS as TLS
import qualified Network.HTTP.Types.Status as HT
import System.FilePath ((</>))
import System.IO (hFlush, stdout)

import LLCommon.AssetType (pattern AT_BODYPART)
import LLCommon.LLSD (LLSD(..))
import LLCommon.UUID (LLUUID, generateUUID, isNull, uuidFromString, uuidToString)
import Viewer.Avatar.AssetUpload (UploadSpec(..), runUpload)
import Viewer.Avatar.Live (ownShownRef, saveHookRef)
import Viewer.Avatar.SaveShape (Outfit(..), SaveEffects(..))
import Viewer.CofWriter
import Viewer.DevRoot (userBaseDir)
import Viewer.GUI.PanelState (InventoryState(..))
import Viewer.Inventory (InventoryItem(..), fetchInventoryFolderR)
import Viewer.InventoryHandler (bodyPartWearLocked, cofRebake, cofResync)
import Viewer.LaunchManifest (maskUserPath)
import Viewer.Library (libNextCallbackId)
import Viewer.RLVLocks (RLVOrigin(..), rlvGateOutfit, rlvItemLayer)
import qualified Viewer.ReplayHttpClient as HC
import qualified Viewer.SafeFile as SafeFile
import Viewer.UdpCircuit (UdpConfig(..), assetUploadLink, sendCopyInventoryItem)

-- | Where the old numbers of a changed shape are kept.
keptShapes :: FilePath
keptShapes = userBaseDir </> "shapes"

-- | The effects of a save in this login. The first argument is the folder for the old numbers ('keptShapes'), the fourth
-- holds the address of the ViewerAsset capability, the fifth is the secure session id. Nothing without one: the server works out the id of an upload from it, and only a login
-- gives it, so a replay and a viewer that went on after a teleport can't save.
liveSave :: FilePath -> UdpConfig -> InventoryState -> IORef String -> LLUUID -> Maybe SaveEffects
liveSave folder udp inv assetCapRef secure
  | isNull secure = Nothing
  | otherwise     = Just SaveEffects
      { fxReadOutfit = readOutfit
      , fxReadFolder = \f -> withFetch (`readFolder` f)
      , fxReadText   = \asset -> withCap "ViewerAsset" assetCapRef (`readText` asset)
      , fxKeepOld    = keepFile folder
      , fxNewId      = generateUUID
      , fxUpload     = \upload text -> runUpload (assetUploadLink udp) UploadSpec
          { usTransaction = upload, usSecureSession = secure, usAssetType = AT_BODYPART, usData = text }
      , fxCopyItem   = copyItem
      , fxSetAsset   = \item upload -> withAis (setAsset item upload)
      , fxWear       = wear
      , fxBakeAgain  = \it -> writeOutfit (linkAnew it)
      , fxShown      = readIORef ownShownRef
      , fxSameLogin  = isJust <$> readIORef saveHookRef     -- it is emptied when the session ends
      , fxSleep      = \secs -> threadDelay (round (secs * 1000000))
      , fxStep       = \_ -> pure ()
      , fxLog        = \line -> putStrLn ("[AVSAVE] " ++ maskUserPath line) >> hFlush stdout
      }
  where
    agent = ucAgentId udp

    withCap :: String -> IORef String -> (String -> IO (Either String a)) -> IO (Either String a)
    withCap name ref use = readIORef ref >>= \url ->
      if null url then pure (Left ("this region gave no " ++ name)) else use url

    withFetch, withAis :: (String -> IO (Either String a)) -> IO (Either String a)
    withFetch = withCap "FetchInventoryDescendents2" (invFetchCapUrl inv)
    withAis   = withCap "InventoryAPIv3" (invAisCapUrl inv)

    withCof :: (LLUUID -> IO (Either String a)) -> IO (Either String a)
    withCof use = readIORef (invCofFolderId inv) >>= maybe (pure (Left "the outfit folder is not known yet")) use . (>>= uuidFromString)

    -- One write of the outfit, alone. The addresses are read inside the lock, because waiting for it can take a while.
    writeOutfit :: (String -> String -> LLUUID -> IO (Either String a)) -> IO (Either String a)
    writeOutfit use = withCofWrite (withAis (\ais -> withFetch (\fetchCap -> withCof (use ais fetchCap))))

    readFolder :: String -> LLUUID -> IO (Either String [InventoryItem])
    readFolder fetchCap f = fmap snd <$> fetchInventoryFolderR fetchCap agent f agent True

    readOutfit :: IO (Either String Outfit)
    readOutfit = withFetch $ \fetchCap -> withCof $ \cof -> do
      items <- readFolder fetchCap cof
      case items of
        Left why   -> pure (Left why)
        Right rows -> Right . Outfit cof rows <$> cofVersionViaFetch fetchCap agent cof

    -- The copy goes into the folder of the original, under the new name. It arrives in a message of its own.
    copyItem :: InventoryItem -> String -> IO (Either String ())
    copyItem it name = do
      callback <- libNextCallbackId (invLib inv)
      let owner = if isNull (iiOwnerId it) then agent else iiOwnerId it
      sendCopyInventoryItem udp callback owner (iiItemId it) (iiParentId it) name
      pure (Right ())

    -- "hash_id" names the upload; the server puts the asset it made of it into the item (Linden's viewer, commit
    -- 7cf7086a, llviewerinventory.cpp, update_inventory_item). Whatever is not named here stays as it is.
    setAsset :: LLUUID -> LLUUID -> String -> IO (Either String ())
    setAsset item upload ais = done <$> llsdRequest "PATCH" (aisUrl ais ("/item/" ++ uuidToString item))
                                                    (Just (LLSDMap (Map.singleton "hash_id" (LLSDUUID upload))))
      where
        done (Left why) = Left why
        done (Right (status, _, body)) | ok2xx status = Right ()
                                       | otherwise    = Left ("HTTP " ++ show status ++ " " ++ body)

    -- A body part takes the place of the old one, so an RLV lock on either half stops it.
    wear :: InventoryItem -> IO (Either String ())
    wear it = do
      gate <- readIORef (invRlvGate inv)
      let may adding = rlvGateOutfit gate RLVUser "My avatar" adding (rlvItemLayer (fromIntegral AT_BODYPART) (iiFlags it))
      on <- may True
      off <- if on then may False else pure False
      if off
        then writeOutfit (\ais fetchCap cof -> bodyPartWearLocked inv agent ais fetchCap cof it (iiName it))
        else pure (Left "an RLV lock keeps the shape you wear")

    -- The outfit gets a new link to the shape it links already, and then the old link goes. Its version goes up by
    -- that, and only then does the server look at the shape again.
    linkAnew :: InventoryItem -> String -> String -> LLUUID -> IO (Either String ())
    linkAnew it ais fetchCap cof = do
      rows <- readFolder fetchCap cof
      case filter ((== iiItemId it) . crTarget) . cofRecords cof <$> rows of
        Left why  -> pure (Left why)
        Right []  -> pure (Right ())     -- somebody took it off in the meantime
        Right old -> do
          added <- aisAddLink ais cof (iiItemId it) (if iiInvType it > 0 then iiInvType it else 18) (iiName it)
          case added of
            Left why -> pure (Left why)
            Right (_, version) -> do
              newest <- foldM (dropLink ais fetchCap cof) version (map crLink old)
              cofRebake inv agent cof newest
              cofResync inv agent cof
              pure (Right ())

    dropLink :: String -> String -> LLUUID -> Maybe Int -> LLUUID -> IO (Maybe Int)
    dropLink ais fetchCap cof version link = do
      gone <- aisRemoveCofLink ais fetchCap agent cof link
      pure (case gone of { DelOk (Just v) -> Just v; _ -> version })

-- | Write this text into a new file in the folder. Its name is the shape's name, the time here and the beginning of the
-- asset id. It is read back before anything is said; what goes wrong is thrown.
keepFile :: FilePath -> InventoryItem -> ByteString -> IO (Either String FilePath)
keepFile folder it text = do
  SafeFile.createDirectoryIfMissing folder
  now <- getZonedTime
  let file = folder </> (name ++ formatTime defaultTimeLocale " %Y-%m-%d %H-%M-%S " now ++ take 8 (uuidToString (iiAssetId it)) ++ ".txt")
  SafeFile.writeStrict "kept shape" file text
  back <- B.readFile file
  pure (if back == text then Right file else Left "the file does not hold what was written")
  where
    name = case words (map plain (take 40 (iiName it))) of { [] -> "Shape"; ws -> unwords ws }
    plain c = if isAlphaNum c || c `elem` ("-_()" :: String) then c else ' '

-- | The text of a body part. An error is not shown as it is, because it holds the address.
readText :: String -> LLUUID -> IO (Either String ByteString)
readText cap asset = do
  answer <- try $ do
    manager <- TLS.newTlsManager
    request <- HC.parseRequest (aisUrl cap ("/?bodypart_id=" ++ uuidToString asset))
    HC.httpLbs request { HC.responseTimeout = HC.responseTimeoutMicro 30000000 } manager
  pure $ case answer of
    Left (_ :: SomeException) -> Left "no answer"
    Right reply
      | HT.statusCode (HC.responseStatus reply) == 200 -> Right (LBS.toStrict (HC.responseBody reply))
      | otherwise -> Left ("HTTP " ++ show (HT.statusCode (HC.responseStatus reply)))
