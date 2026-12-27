{-# LANGUAGE OverloadedStrings #-}
-- B1 §10.1: duplicate literal widget-ID patterns are a hard error here.
{-# OPTIONS_GHC -Werror=overlapping-patterns #-}
-- | Inventory UI event handling: folder navigation, wear/detach, rename, give, outfits.
module Viewer.InventoryHandler
  ( handleInventoryEvents
  , InvActions(..)
  , hashStr'
  , saveNamedOutfit
  , wearEntryAs, WearAs(..), pushedOff
  , wearServerOutfit
  , cofWornSync   -- login-time Current-Outfit-Folder worn-state sync
  , cofResync     -- the same read after a write (Viewer.Avatar.SaveWiring and outfit-wear-selftest call it)
  , outfitsSync   -- login-time "My Outfits" pull + witness line
  , importLocalOutfits  -- once-per-account outfits.txt -> My Outfits (after [INVPRE])
    -- the outfit and W4 bodies on the calling thread (the [OFTEST] driver calls
    -- these product functions; the GUI runs them forked)
  , saveServerOutfit, renameServerOutfit, deleteServerOutfit, wearServerOutfitNow
  , isOutfitFolder   -- Viewer.LiveScript saves outfits with it, too
  , MoveTo(..), moveInvEntriesNow, renameInvEntryNow, askEmptyTrashNow, emptyTrashNow
  , fetchFolderReplace, takeOffWornId, takeOffWornIdAs
  , preloadPauseS
  , startInventoryPreload  -- [INVPRE] background whole-inventory load after login
  , outfitsWitness
    -- RLV force attach/detach (v2) — scoped to the shared "#RLV" folder.
  , rlvForceAttach
  , rlvForceDetach
  , rlvComputeInvWorn
  , rlvRemOutfitAll
  , rlvComputeGetInv, rlvComputeItemPaths  -- RLV B1 @getinv / @getpath[new]
  , rlvFilterBatch                       -- RLV B1 lock filter of an outfit batch
  , rlvComputeWornLayers, rlvComputeFindFolder, rlvFindFolderPath  -- RLV B2 @getoutfit / @findfolder
  , invEntryFlags, rlvTargetFlags        -- RLV B2 item flags of a wear target
    -- HUD context-menu "Detach" (object root fullID → bridge → silent detach)
  , detachByObjectFullId
    -- the CAS publish of invNodes + whole-entry forcing, shared with the Low 267 reply (CallbackWiring)
  , publishNodes, invEntryChars
  , insertNodesStrict, invKeyChars       -- RLV B2 sole-forcer: strict invNodes writes
  , casIORefExactInv                     -- exported for rlv-b2-selftest's concurrent case
  , bodyPartWearLocked, cofRebake   -- a save in "My avatar" writes the outfit with them (Viewer.Avatar.SaveWiring)
  ) where

import qualified Viewer.NetworkReplay as NetReplay
import Data.IORef
import Data.Word (Word8, Word32)
import Data.Bits (shiftR, (.|.), (.&.))
import Data.Char (toLower)
import Data.List (foldl', sortBy, nub, intercalate, find, isInfixOf)
import Data.Maybe (fromMaybe, listToMaybe, isJust, isNothing)
import Data.Either (isLeft)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Ord (comparing)
import Control.Monad (when, unless, void, forM_, forM, foldM, filterM)
import System.IO (hFlush, stdout)
import Control.Concurrent (forkIO, threadDelay, newEmptyMVar, tryPutMVar, takeMVar, myThreadId, isCurrentThreadBound)
import Control.Concurrent.QSem (newQSem, waitQSem, signalQSem)
import Control.Exception (SomeException, try, finally, evaluate)
import System.Timeout (timeout)
import GHC.Clock (getMonotonicTime)
import Viewer.StrictPublish (casIORefExact)
import Numeric (showFFloat)
import qualified Network.HTTP.Client.TLS as TLS
import Viewer.HttpErrorText (showHttpError)
import Viewer.InventoryDirty (installInventoryHooks, notifyInventoryDirty, noteNoCopyOffer)
import qualified Viewer.Library as Lib
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Sequence as Seq
import qualified Data.ByteString as BS
import qualified Viewer.ReplaySocketByteString as NSB

import LLCommon.UUID (LLUUID, uuidToString, uuidFromString, uuidBytes, nullUUID, isNull)
import LLMessage.ZeroCoding (zeroCodeEncode, setZeroCodingFlag)
import LLMessage.Circuit (pattern LL_RELIABLE_FLAG)
import Viewer.UdpCircuit (UdpConfig(..), sendInstantMessageBucket, nextSeq, sendUpdateInventoryFolder, sendRemoveInventoryItem, sendMoveInventoryItem, expireDetachedAttachment, udpSendSafe, lookupAttachItemByObject)
import Viewer.UdpCircuit (wornObjectHere, sendCreateInventoryItem, landmarkCreateBegin, landmarkCreateExpired, sendCopyInventoryItem)
import Viewer.UITypes (UIEvent(..))
import Viewer.UIFFI (getLastInputText, getInputBuf, setInputBuf)
import Viewer.GUI.FilterBox (readFilterBox)
import Viewer.Win32 (c_GetCursorPos)
import Foreign (allocaBytes, peekByteOff)
import Data.Int (Int32)
import Viewer.GUI.PanelState
import qualified Viewer.GUI.WidgetIds as W
import Viewer.InventoryModel
-- NOTE (W4, lane-OUTFIT 11-04): the MoveInventoryItem, UpdateInventoryItem and
-- PurgeInventoryDescendents caps are never granted by the sim (measured 10-21),
-- so none is read any more. Moves go over UDP (sendMoveInventoryItem /
-- sendUpdateInventoryFolder), renames and Empty Trash over AISv3
-- (Viewer.OutfitStore).
import Viewer.Inventory (fetchInventoryFolder, fetchInventoryFolderR, onFolderRead, createInventoryCategory)
import qualified Viewer.Inventory as Inv
import Viewer.RLVState (RLVWornAtt(..))
import Viewer.RLVLocks (RLVGate(rgWorn), rlvUuidText, RLVOrigin(..), RLVLayer(..), RLVBatchStep(..), rlvGateDetach, rlvGateAttach, rlvGateAttachAt, rlvGateOutfit, rlvGateBatch, rlvItemLayer, rlvItemPoint)
import Viewer.CofWriter (withCofWrite, aisAddLink, aisRemoveCofLink, CofDel(..), AddPlan(..), cofAddPlan, cofVersionViaFetch, requestRebake, cofwLog, planBodyPartWear, bodyPartOldLinks, slotName, cofOutfitMissing, CofRec(..), TargetKind(..), cofRecords, BatchMode(..), BatchKind(..), BatchTarget(..), BatchPlan(..), TreeRec(..), resolveBatchIds, planOutfitBatch, aisAddLinks, aisRemoveCofLinksOnRead, ItemAnswer(..), aisAskItem)
import Viewer.CofWriter (batchLink, bodyPartSlot, aisNameOutfit, aisUnnameOthers, refusedWrite)
import Viewer.OutfitStore (SaveTo(..), SaveResult(..), pickSaveTarget, saveResultFolder, saveOutfitToServer,
                           aisCreateCategory, aisRenameCategory, aisRenameItem, aisPurgeChildren,
                           importCandidates, ofLog, invwLog, protectedFolderType,
                           OutfitLink(..), outfitLinks, OutfitWear(..), outfitWear, leftOutLine,
                           MoveCtx(..), moveRefusal, underRoot, parentMap, subtreeFolders)

-- ================================================================
-- Inventory event handling
-- ================================================================

{-# INLINE hashStr' #-}
-- | Simple hash for generating button IDs from UUID strings.
hashStr' :: String -> Int
hashStr' = foldl' (\h c -> h * 31 + fromEnum c) 0

-- ================================================================
-- Server outfits (lane-OUTFIT O1-O4): an outfit is a type-47 folder of item
-- links in My Outfits ('serverOutfitRows'); OpenGirl keeps no outfit list of
-- its own. Every action below is forked (blocking HTTP), works from a fresh
-- server read, writes, re-reads, and ends with ONE "[Outfit]" line saying what
-- the server holds. A failed read writes nothing.
-- ================================================================

-- | Run one outfit action off the render thread; an exception is reported.
outfitWorker :: GUIState -> String -> IO () -> IO ()
outfitWorker gs what act = void $ forkIO $ do
  r <- try act
  case r :: Either SomeException () of
    Left e -> guiLogWarn gs ("[Outfit] " ++ what ++ ": " ++ take 200 (showHttpError e))
    Right () -> pure ()

-- | What every outfit write needs: the AISv3 cap, the fetch cap, My Outfits.
data OutfitCtx = OutfitCtx
  { ocAis       :: String
  , ocFetch     :: String
  , ocMyOutfits :: (String, LLUUID)
  }

outfitCtx :: InventoryState -> IO (Either String OutfitCtx)
outfitCtx inv = do
  ais <- readIORef (invAisCapUrl inv)
  cap <- readIORef (invFetchCapUrl inv)
  nodes <- readIORef (invNodes inv)
  pure $ case findMyOutfitsFolder nodes >>= \f -> (,) f <$> uuidFromString f of
    _ | null ais -> Left "this region has no server outfit support"
      | null cap -> Left "this region's inventory server isn't available"
    Nothing -> Left "your My Outfits folder hasn't loaded yet"
    Just myo -> Right (OutfitCtx ais cap myo)

-- | One fresh read of My Outfits (its bucket replaced by the reply), then the
-- outfit rows our tree now holds.
freshOutfitRows :: InventoryState -> LLUUID -> OutfitCtx -> IO (Either String [ServerOutfit])
freshOutfitRows inv agentId oc = do
  let (myoStr, myo) = ocMyOutfits oc
  r <- fetchFolderReplace inv (ocFetch oc) agentId myoStr myo
  case r of
    Left why -> pure (Left ("couldn't read My Outfits from the server (" ++ why ++ ")"))
    Right _ -> do
      nodes <- readIORef (invNodes inv)
      fetched <- readIORef (invFetched inv)
      pure (Right (serverOutfitRows nodes fetched))

-- | True while our tree holds this folder as an outfit (type 47) in My Outfits.
isOutfitRow :: Map.Map String [InvEntry] -> String -> Bool
isOutfitRow nodes fid = case findMyOutfitsFolder nodes of
  Nothing -> False
  Just myo -> or [ f == fid | InvEntryFolder _ f 47 <- Map.findWithDefault [] myo nodes ]

-- | Is this folder an outfit (type 47), wherever it lies in our tree? The Current Outfit can link one that is in the
-- Trash by now ('aisNameOutfit'). A folder that our tree does not know counts as one: it can be an outfit made in this
-- session, when My Outfits could not be read after the Save. Otherwise it is most likely gone, and its link is dead.
isOutfitFolder :: InventoryIndex -> LLUUID -> Bool
isOutfitFolder ix f = case Map.lookup (uuidToString f) (iiFolders ix) of
  Just (InvEntryFolder _ _ kind) -> kind == 47
  _ -> True

-- | O2 Save: what is worn now, as a server outfit. No outfit has exactly this
-- name: a new one; exactly one: that one is updated; two or more: refused.
-- The work is forked; the "[Outfit]" line at its end says what the server
-- holds. False = the name was empty (nothing happens).
{-# INLINE saveNamedOutfit #-}
saveNamedOutfit :: GUIState -> LLUUID -> InventoryState -> T.Text -> IO Bool
saveNamedOutfit gs agentId inv outfitName
  | T.null name = do
      guiLog gs "[Outfit] Enter a name first"
      pure False
  | otherwise = do
      writeIORef (gsOutfitNameInput gs) T.empty
      outfitWorker gs ("Not saved: " ++ T.unpack name) $
        saveServerOutfit gs agentId inv (Left (T.unpack name)) (T.unpack name)
      pure True
  where name = T.strip outfitName

-- | The outfit name box (32002) as it shows now (review F1). The engine reports
-- the box only on Enter and then blanks it (TextChanged 32002 puts the name
-- back), so Save and row Rename read this live text, never a name held unseen.
outfitNameBoxText :: IO T.Text
outfitNameBoxText = T.strip . T.pack <$> getInputBuf 32002

-- | Empty the outfit name box once Save or Rename has taken its name.
clearOutfitNameBox :: GUIState -> IO ()
clearOutfitNameBox gs = setInputBuf 32002 "" >> writeIORef (gsOutfitNameInput gs) T.empty

-- | O2 Save (Left name) or Update (Right folder id, from a row button): one
-- fresh read of My Outfits picks the folder ('pickSaveTarget'),
-- 'saveOutfitToServer' writes it from a fresh COF read and makes the COF name
-- it, and a re-read of My Outfits and of the outfit folder puts the server's
-- state in the tree. @label@ = the outfit's name.
saveServerOutfit :: GUIState -> LLUUID -> InventoryState -> Either String String -> String -> IO ()
saveServerOutfit gs agentId inv target label = do
  let say = guiLog gs . ("[Outfit] " ++)
      notSaved why = say ("Not saved: " ++ label ++ ": " ++ why ++ "; nothing changed")
  ctx <- outfitCtx inv
  mCof <- readIORef (invCofFolderId inv)
  case (ctx, mCof >>= uuidFromString) of
    (Left why, _) -> notSaved why
    (_, Nothing) -> notSaved "your Current Outfit folder hasn't loaded yet"
    (Right oc, Just cof) -> do
      rows <- freshOutfitRows inv agentId oc
      case rows >>= pickSaveTarget target . map (\o -> (srvFolderId o, T.unpack (srvName o))) of
        Left why -> notSaved why
        Right to -> do
          ix <- readIORef (invNodes inv) >>= inventoryIndexOf inv
          res <- saveOutfitToServer (ocFetch oc) (ocAis oc) agentId cof (snd (ocMyOutfits oc)) (isOutfitFolder ix) label to
          _ <- freshOutfitRows inv agentId oc
          forM_ (saveResultFolder res) $ \fid ->
            void (fetchFolderReplace inv (ocFetch oc) agentId (uuidToString fid) fid)
          let verb = case to of SaveNew _ -> "Saved"; SaveInto _ -> "Updated"
          say $ case res of
            SaveRefused why -> "Not saved: " ++ label ++ ": " ++ why ++ "; nothing changed"
            SaveFailed why -> "Not saved: " ++ label ++ ": the server refused it (" ++ why
                              ++ "). Check My Outfits before you try again"
            SaveDone _ k -> verb ++ ": " ++ label ++ " (" ++ show k ++ " items)"
            SaveMismatch _ k n -> "Partly saved: " ++ label ++ ": the server holds " ++ show k
                                  ++ " of " ++ show n ++ " items"

-- | O2 Rename: AISv3 PATCH of the folder's name; when the server refuses it,
-- the UDP folder update (the tree's folder-rename route). Then a fresh read of
-- My Outfits, and the line says what it shows.
renameServerOutfit :: GUIState -> UdpConfig -> LLUUID -> InventoryState -> ServerOutfit -> String -> IO ()
renameServerOutfit gs udpCfg agentId inv row newName = do
  let old = T.unpack (srvName row)
      notDone why = guiLog gs ("[Outfit] Not renamed: " ++ old ++ ": " ++ why ++ "; nothing changed")
  ctx <- outfitCtx inv
  case ctx of
    Left why -> notDone why
    Right oc -> do
      rows <- freshOutfitRows inv agentId oc
      case (rows, uuidFromString (srvFolderId row)) of
        (Left why, _) -> notDone why
        (_, Nothing) -> notDone "its folder id is bad"
        (Right rs, Just fid)
          | srvFolderId row `notElem` map srvFolderId rs -> notDone "it is no longer in My Outfits"
          | any ((== newName) . T.unpack . srvName) rs -> notDone ("an outfit is already named " ++ newName)
          | otherwise -> do
              r <- aisRenameCategory (ocAis oc) fid newName
              when (isLeft r) $ do
                sendUpdateInventoryFolder udpCfg fid (snd (ocMyOutfits oc)) 47 newName
                threadDelay 1500000   -- the UDP route has no reply; give its update a moment
              after <- freshOutfitRows inv agentId oc
              guiLog gs $ case after of
                Right rs' | any (\o -> srvFolderId o == srvFolderId row && T.unpack (srvName o) == newName) rs' ->
                  "[Outfit] Renamed: " ++ old ++ " -> " ++ newName
                _ -> "[Outfit] Rename sent: " ++ old ++ " -> " ++ newName ++ "; My Outfits doesn't show it yet"

-- | O2 Delete = move the outfit folder to Trash (UDP UpdateInventoryFolder with
-- the Trash as the parent: the tree's folder-delete route). Trash keeps any real
-- item someone put in the folder; only Empty Trash deletes for good.
deleteServerOutfit :: GUIState -> UdpConfig -> LLUUID -> InventoryState -> ServerOutfit -> IO ()
deleteServerOutfit gs udpCfg agentId inv row = do
  let name = T.unpack (srvName row)
      notDone why = guiLog gs ("[Outfit] Not deleted: " ++ name ++ ": " ++ why ++ "; nothing changed")
  ctx <- outfitCtx inv
  trashId <- readIORef (invTrashFolderId inv)
  nodes <- readIORef (invNodes inv)
  case (ctx, uuidFromString (srvFolderId row)) of
    (Left why, _) -> notDone why
    (_, Nothing) -> notDone "its folder id is bad"
    (Right oc, Just fid)
      | isNull trashId -> notDone "the Trash folder isn't known"
      | not (isOutfitRow nodes (srvFolderId row)) -> notDone "it is no longer in My Outfits"
      | otherwise -> do
          sendUpdateInventoryFolder udpCfg fid trashId 47 name
          ofLog ("delete " ++ take 8 (srvFolderId row) ++ " " ++ show name ++ " -> Trash (UDP)")
          threadDelay 1500000   -- the UDP route has no reply; give its update a moment
          after <- freshOutfitRows inv agentId oc
          void (fetchFolderReplace inv (ocFetch oc) agentId (uuidToString trashId) trashId)
          guiLog gs $ case after of
            Right rs | srvFolderId row `notElem` map srvFolderId rs -> "[Outfit] Deleted: " ++ name ++ " (moved to Trash)"
            _ -> "[Outfit] Delete sent: " ++ name ++ "; My Outfits still lists it"

-- | O3 Wear (REPLACE) or Add (ADD) a server outfit: one fresh checked read of
-- its folder, then the items its links point at go to the W3 batch. Wear takes
-- off what the outfit lacks, so it has to know what every link stands for:
--   * a gesture is part of the outfit; the COF gets its link ('planOutfitBatch').
--   * a link whose item came with no reply is asked for ('askForItems'). When the
--     server says the item is gone, the link is left out by name and the rest is
--     worn as if it had never been there.
--   * a read that fails or holds only a part of the folder, an item the server
--     says nothing about, an outfit with nothing to put on: nothing is changed.
-- After a Wear the Current Outfit names this outfit ('outfitBatch', step 5).
-- Until 12-22 one gesture or one dead link turned Wear into Add: the old clothes
-- stayed on. The result line comes from the batch, at its end.
{-# INLINE wearServerOutfit #-}
wearServerOutfit :: GUIState -> UdpConfig -> LLUUID -> InventoryState -> BatchMode -> ServerOutfit -> IO ()
wearServerOutfit gs udpCfg agentId inv mode row =
  outfitWorker gs ("Not loaded: " ++ T.unpack (srvName row))
    (wearServerOutfitNow gs udpCfg agentId inv mode row (guiLog gs))

-- | 'wearServerOutfit' on the calling thread. @finish@ gets the one "[Outfit]"
-- result line (from the batch's own thread when a batch runs).
wearServerOutfitNow :: GUIState -> UdpConfig -> LLUUID -> InventoryState -> BatchMode -> ServerOutfit
                    -> (String -> IO ()) -> IO ()
wearServerOutfitNow _gs udpCfg agentId inv mode row finish = do
  cap <- readIORef (invFetchCapUrl inv)
  nodes <- readIORef (invNodes inv)
  case uuidFromString (srvFolderId row) of
    _ | null cap -> notLoaded "this region's inventory server isn't available"
    Nothing -> notLoaded "its folder id is bad"
    Just fidU
      | not (isOutfitRow nodes (srvFolderId row)) -> notLoaded "it is no longer in My Outfits"
      | otherwise -> do
          -- 'fetchFolderReplace' with the whole reply: the items of the links, too.
          r <- Inv.fetchWholeFolderR cap agentId fidU >>=
                 onFolderRead (folderReadFailed (srvFolderId row))
                   (\(folders, items) -> items <$ mergeFetchResultWith True True inv (srvFolderId row) folders items)
          case r of
            Left _ -> stop "couldn't read the whole outfit from the server. Nothing changed; try again."
            Right items -> do
              let links = outfitLinks fidU items
                  -- What came with this reply exists: an item if it brought one, else a link.
                  known = fromMaybe fidU (listToMaybe ([ Inv.iiItemId it | it <- items, Inv.iiType it `notElem` [24, 25] ]
                                                       ++ map Inv.iiItemId items))
              answers <- askForItems inv known [ i | LinkUnknown i _ _ <- links ]
              case outfitWear links answers of
                Left why -> stop why
                Right wear -> do
                  unless (null (owGone wear) && null (owOther wear)) $
                    cofwLog ("outfit " ++ name ++ ": " ++ show (length (owTargets wear)) ++ " of " ++ show (length links)
                             ++ " entries go on, gone " ++ show (owGone wear) ++ ", not wearable " ++ show (owOther wear))
                  wearOutfitItems udpCfg agentId inv finish fidU name mode wear
  where
    name = T.unpack (srvName row)
    notLoaded why = stop (why ++ "; nothing changed")
    stop end = finish ("[Outfit] Not loaded: " ++ name ++ ": " ++ end)

-- | What became of the items that came with no reply, in order, up to the first
-- the server says nothing about ('outfitWear' stops at that one anyway). @known@
-- is an item that exists: 'aisAskItem' tests a 404 with it. Without the
-- InventoryAPIv3 cap (replay, another grid) nobody can be asked and nothing
-- gets taken off ('wearOutfitItems'): our tree has the item or it counts as gone.
askForItems :: InventoryState -> LLUUID -> [LLUUID] -> IO [(LLUUID, ItemAnswer)]
askForItems inv known ids = do
  ais <- readIORef (invAisCapUrl inv)
  nodes <- readIORef (invNodes inv)
  let inTree i = pure (maybe ItemGone ItemThere (treeRecs nodes (uuidToString i)))
      go [] = pure []
      go (i : rest) = (if null ais then inTree i else aisAskItem ais known i) >>= \a -> case a of
        ItemNoAnswer _ -> pure [(i, a)]
        _              -> ((i, a) :) <$> go rest
  go ids

-- | W3: wear an outfit's items as ONE batch through the COF writer
-- ('outfitBatch'). REPLACE: what the outfit lacks comes off (a body-part slot
-- the outfit does not fill keeps its part). The "[Outfit]" line comes at the END
-- of the batch, says what happened and names what was left out. Without the
-- InventoryAPIv3 cap (replay, another grid): the attach message, as before.
wearOutfitItems :: UdpConfig -> LLUUID -> InventoryState -> (String -> IO ()) -> LLUUID -> String -> BatchMode -> OutfitWear -> IO ()
wearOutfitItems udpCfg agentId inv finish folder name mode wear = do
  let targets = owTargets wear
      n = length targets
      done = if mode == BatchAdd then "Added" else "Loaded"
      leftOut = leftOutLine (owGone wear)
      report o = finish $ case o of
        BatchRefused _ -> "[Outfit] Not loaded: " ++ name
                          ++ ": the server didn't answer when we checked what you're wearing. Nothing changed; try again."
        BatchRan k skipped stopped
          | k == n && not stopped -> "[Outfit] " ++ done ++ ": " ++ name ++ leftOut
          -- Nothing comes off before all the new things are in ('outfitBatch').
          | k == 0 && stopped -> "[Outfit] Not loaded: " ++ name
                                 ++ ": the server didn't confirm the new things. You keep what you have on; try again."
          | otherwise -> "[Outfit] Partly loaded: " ++ name ++ ": wore " ++ show k ++ " of " ++ show n ++ " items"
                         ++ (if skipped > 0 then "; " ++ show skipped ++ " left out (not in your inventory, or a second one of what you can wear only once)" else "")
                         ++ (if stopped then "; the server stopped answering partway, try again" else "")
                         ++ leftOut
  ran <- outfitBatch (if mode == BatchAdd then "C2/C3-add" else "C1/C3/C7-replace") udpCfg agentId inv mode targets
                     (if mode == BatchAdd then Nothing else Just (folder, name)) report
  unless ran $ do
    -- No caps (C4): one attach message per target, each behind the RLV
    -- B1 lock check (a refused target is not sent and not marked worn).
    gate <- readIORef (invRlvGate inv)
    ix <- readIORef (invNodes inv) >>= inventoryIndexOf inv   -- [INV46] shared index
    forM_ targets $ \t -> do
      -- B2: the target item's flags name its point / layer
      let fl = invEntryFlags (lookupInventoryItem ix (uuidToString (btId t)))
          withPt0 = fmap (\r -> (r, 0))
      how <- case btKind t of
        BkObject   -> rlvGateAttachAt gate RLVUser "C4" (rlvItemPoint fl) True
        BkClothing -> withPt0 . okAs <$> rlvGateOutfit gate RLVUser "C4" True (rlvItemLayer 5 fl)
        BkBodyPart -> do
          a <- rlvGateOutfit gate RLVUser "C4" True (rlvItemLayer 13 fl)
          b <- if a then rlvGateOutfit gate RLVUser "C4" False (rlvItemLayer 13 fl) else pure False
          pure (withPt0 (okAs b))
        BkGesture  -> pure Nothing
      case how of
        Nothing  -> pure ()
        Just (rep, pt) -> do
          silentWearPt udpCfg agentId (btId t) (fromIntegral pt .|. (if rep then 0 else 0x80))
          guiMarkWorn inv (uuidToString (btId t))
    finish $ "[Outfit] " ++ done ++ ": " ++ name ++ " (" ++ show n ++ " items)" ++ leftOut

-- | O4: the once-per-account copy of the old local outfits.txt to My Outfits.
-- Runs when the [INVPRE] preload first completes (the whole tree is in, so the
-- file's ids can resolve). An outfit is copied when the server has no outfit of
-- that name, this account has not imported it before (outfits_imported.txt),
-- and at least one of its ids resolves in THIS account's tree (the file mixes
-- every account on the machine). Its record line is written after its create
-- and before the next one; a failed create writes no line (the next login
-- tries again, and the name check stops a double copy). outfits.txt is never
-- written or deleted. One visible line says how many were copied.
importLocalOutfits :: GUIState -> LLUUID -> InventoryState -> IO ()
importLocalOutfits gs agentId inv = outfitWorker gs "Import of saved outfits stopped" $ do
  locals <- readIORef (gsOutfits gs)
  unless (null locals) $ do
    ctx <- outfitCtx inv
    case ctx of
      Left why -> ofLog ("import skipped: " ++ why)
      Right oc -> do
        rows <- freshOutfitRows inv agentId oc
        done <- loadImportedOutfits agentStr
        nodes <- readIORef (invNodes inv)
        case rows of
          Left why -> ofLog ("import skipped: " ++ why)
          Right rs -> do
            let plan = importCandidates (treeRecs nodes) (Set.fromList (map (T.unpack . srvName) rs)) done
                         [ (T.unpack (soName o), [ i | (i, _, _) <- soItems o ]) | o <- locals ]
            ofLog ("import: local=" ++ show (length locals) ++ " server=" ++ show (length rs)
                   ++ " imported=" ++ show (Set.size done) ++ " planned=" ++ show (length plan))
            copied <- copyAll oc plan 0
            unless (null plan) $ do
              _ <- freshOutfitRows inv agentId oc
              let notice = "Copied " ++ show copied ++ " saved outfit" ++ (if copied == 1 then "" else "s")
                           ++ " to My Outfits"
                           ++ (if copied < length plan
                                 then " (" ++ show (length plan - copied) ++ " could not be copied; OpenGirl will try them again at your next login)"
                                 else "")
              guiLog gs ("[Outfit] " ++ notice)
              guiAddChat gs "[System]" notice 0
  where
    agentStr = uuidToString agentId
    copyAll _ [] k = pure k
    copyAll oc ((name, targets) : rest) k = do
      let (myoStr, myo) = ocMyOutfits oc
      mf <- aisCreateCategory (ocAis oc) myo name 47
      r <- case mf of
        Left err -> pure (Left err)
        Right fid -> noteNotComing inv [uuidToString fid] >> fmap (const fid) <$> aisAddLinks (ocAis oc) fid (map batchLink targets)
      case r of
        Left err -> ofLog ("import " ++ show name ++ " FAILED " ++ err) >> copyAll oc rest k
        Right fid -> do
          ok <- appendImportedOutfit agentStr name
          ofLog ("import " ++ show name ++ " -> " ++ take 8 (uuidToString fid) ++ " links=" ++ show (length targets)
                 ++ " under " ++ take 8 myoStr ++ " recorded=" ++ show ok)
          if ok then copyAll oc rest (k + 1)
          else ofLog "import stopped: outfits_imported.txt is not writable" >> pure (k + 1)

-- | Re-read one folder and REPLACE its bucket with the reply: after a write,
-- records that moved away or were removed must go (a merge would keep them).
-- A failed read changes nothing and leaves the folder unfetched, as
-- 'fetchFolderMerge' does.
fetchFolderReplace :: InventoryState -> String -> LLUUID -> String -> LLUUID
                   -> IO (Either String [InvEntry])
fetchFolderReplace inv cap agId fid fu =
  fetchInventoryFolderR cap agId fu agId True
    >>= onFolderRead (folderReadFailed fid) (\(folders, items) -> mergeFetchResultWith True True inv fid folders items)

folderReadFailed :: String -> String -> IO ()
folderReadFailed fid why =
  putStrLn ("[Inventory] folder " ++ take 8 fid ++ " re-read failed: " ++ why ++ " (tree left as it was)") >> hFlush stdout

-- ================================================================
-- W4 inventory writes (lane-OUTFIT): Delete (= move to Trash), Cut / Paste
-- here (move), rename, Empty Trash. Each is forked, guarded ('moveRefusal'),
-- and ends with a re-read of the folders it touched, their buckets replaced:
-- the tree shows what the server holds, never a guess, and the line says what
-- that read saw.
-- ================================================================

-- | Run one inventory write off the render thread; an exception is reported.
invWorker :: GUIState -> String -> IO () -> IO ()
invWorker gs what act = void $ forkIO $ do
  r <- try act
  case r :: Either SomeException () of
    Left e -> guiLogWarn gs ("[Inventory] " ++ what ++ ": " ++ take 200 (showHttpError e))
    Right () -> pure ()

-- | "Not given", with the reason: a toast (the inventory window has no message line) and the Console.
notGiven :: GUIState -> String -> String -> IO ()
notGiven gs name why = do
  guiLog gs ("[Inventory] Not given: " ++ name ++ ": " ++ why)
  void (guiAddToast gs "Not given" (T.pack (name ++ ": " ++ why ++ ".")) [] BS.empty 10)

-- | Where a move goes: Trash (a Delete) or a folder (Paste here; its name for the line).
data MoveTo = ToTrash | ToFolder String

-- | Move entries into one of our folders: items by UDP MoveInventoryItem,
-- folders by UDP UpdateInventoryFolder with the new parent (AISv3 has no
-- move). Each entry passes 'moveRefusal' first; a refused one gets a line and
-- is not sent. The folders the entries left and the target are re-read.
moveInvEntries :: GUIState -> UdpConfig -> LLUUID -> InventoryState -> MoveTo -> [InvEntry] -> String -> IO ()
moveInvEntries gs udpCfg agentId inv to entries target =
  invWorker gs "Not moved" (moveInvEntriesNow gs udpCfg agentId inv to entries target)

-- | 'moveInvEntries' on the calling thread (blocks about 2 s plus the re-reads).
moveInvEntriesNow :: GUIState -> UdpConfig -> LLUUID -> InventoryState -> MoveTo -> [InvEntry] -> String -> IO ()
moveInvEntriesNow gs udpCfg agentId inv to entries target = do
  cap0 <- readIORef (invFetchCapUrl inv)
  loadFolderSubtrees inv cap0 agentId [ f | InvEntryFolder{ieFolderId = f} <- entries ]
  nodes <- readIORef (invNodes inv)
  root <- uuidToString <$> readIORef (invRootFolderId inv)
  cof <- readIORef (invCofFolderId inv)
  worn <- wornStateBaseIds <$> readIORef (invWornState inv)
  fetched <- readIORef (invFetched inv)
  cap <- readIORef (invFetchCapUrl inv)
  let mc = MoveCtx nodes root cof worn fetched
      parents = parentMap nodes
      checked = [ (e, moveRefusal mc e target) | e <- entries ]
      ok = [ e | (e, Nothing) <- checked ]
  forM_ [ (e, why) | (e, Just why) <- checked ] $ \(e, why) ->
    guiLog gs ("[Inventory] Not " ++ notVerb ++ ": " ++ ieName e ++ ": " ++ why)
  case uuidFromString target of
    Nothing -> unless (null ok) $ guiLogWarn gs ("[Inventory] Not " ++ notVerb ++ ": bad folder id " ++ take 8 target)
    Just targetU -> unless (null ok) $ do
      sendMoveInventoryItem udpCfg
        [ (u, targetU, n) | InvEntryItem{ieItemId = i, ieName = n} <- ok, Just u <- [uuidFromString i] ]
      forM_ [ (u, t, n) | InvEntryFolder n f t <- ok, Just u <- [uuidFromString f] ] $ \(u, t, n) ->
        sendUpdateInventoryFolder udpCfg u targetU t n
      invwLog ("move n=" ++ show (length ok) ++ " -> " ++ take 8 target)
      threadDelay 1500000   -- UDP has no reply to wait on; the server's update lands in about a second
      let touched = nub (target : [ p | e <- ok, Just p <- [Map.lookup (invEntryId e) parents] ])
      forM_ touched $ \f -> forM_ (uuidFromString f) (void . fetchFolderReplace inv cap agentId f)
      nodes' <- readIORef (invNodes inv)
      let landed = Set.fromList (map invEntryId (Map.findWithDefault [] target nodes'))
      forM_ ok $ \e -> guiLog gs $
        if Set.member (invEntryId e) landed
          then "[Inventory] " ++ doneVerb ++ ": " ++ ieName e
          else "[Inventory] " ++ sentVerb ++ ": " ++ ieName e ++ "; the server hasn't confirmed it yet"
  where
    (notVerb, doneVerb, sentVerb) = case to of
      ToTrash -> ("deleted", "Moved to Trash", "Delete sent")
      ToFolder name -> ("moved", "Moved to " ++ name, "Move sent")

-- | Review F3: read every folder under these folders that hasn't loaded yet (a
-- folder made after login, or one the preload hasn't reached), at most 64
-- reads, so 'moveRefusal' sees what is in them. A failed read leaves the
-- folder unloaded and the guard refuses the move.
loadFolderSubtrees :: InventoryState -> String -> LLUUID -> [String] -> IO ()
loadFolderSubtrees inv cap agentId roots = unless (null cap || null roots) (go (64 :: Int))
  where
    go budget = do
      nodes <- readIORef (invNodes inv)
      fetched <- readIORef (invFetched inv)
      let missing = take budget (nub [ f | r <- roots, f <- subtreeFolders nodes r, Set.notMember f fetched ])
      unless (null missing) $ do
        oks <- forM missing $ \f -> case uuidFromString f of
          Nothing -> pure False
          Just u -> either (const False) (const True) <$> fetchFolderMerge inv cap agentId f u
        invwLog ("move pre-load: read " ++ show (length (filter id oks)) ++ "/" ++ show (length missing) ++ " folders")
        when (or oks && budget > length missing) (go (budget - length missing))

-- | Rename an item (AISv3 PATCH /item; the UpdateInventoryItem cap is never
-- granted) or a folder (AISv3 PATCH /category, else the UDP folder update).
-- System folders keep their names; only our own entries are renamed. Then the
-- parent folder is re-read and the line says what it shows.
renameInvEntry :: GUIState -> UdpConfig -> LLUUID -> InventoryState -> String -> Bool -> String -> IO ()
renameInvEntry gs udpCfg agentId inv uuid isFolder newName =
  invWorker gs ("Not renamed: " ++ newName) (renameInvEntryNow gs udpCfg agentId inv uuid isFolder newName)

-- | 'renameInvEntry' on the calling thread.
renameInvEntryNow :: GUIState -> UdpConfig -> LLUUID -> InventoryState -> String -> Bool -> String -> IO ()
renameInvEntryNow gs udpCfg agentId inv uuid isFolder newName = do
  ais <- readIORef (invAisCapUrl inv)
  cap <- readIORef (invFetchCapUrl inv)
  nodes <- readIORef (invNodes inv)
  root <- uuidToString <$> readIORef (invRootFolderId inv)
  let parents = parentMap nodes
      notDone why = guiLog gs ("[Inventory] Not renamed to " ++ newName ++ ": " ++ why ++ "; nothing changed")
      folderType = listToMaybe [ t | es <- Map.elems nodes, InvEntryFolder _ f t <- es, f == uuid ]
  case (uuidFromString uuid, Map.lookup uuid parents >>= \p -> (,) p <$> uuidFromString p) of
    (Nothing, _) -> notDone "bad id"
    (_, Nothing) -> notDone "it isn't in a folder we know"
    (Just u, Just (pStr, pU))
      | not (underRoot nodes root uuid) -> notDone "it isn't in your inventory"
      | isFolder && maybe True protectedFolderType folderType -> notDone "system folders keep their names"
      | not isFolder && null ais -> notDone "this region has no inventory server support for renaming items"
      | otherwise -> do
          r <- if isFolder
                 then if null ais then pure (Left "no InventoryAPIv3 cap") else aisRenameCategory ais u newName
                 else aisRenameItem ais u newName
          when (isFolder && isLeft r) $ do
            sendUpdateInventoryFolder udpCfg u pU (maybe (-1) id folderType) newName
            threadDelay 1500000   -- the UDP route has no reply; give its update a moment
          _ <- fetchFolderReplace inv cap agentId pStr pU
          nodes' <- readIORef (invNodes inv)
          let nameNow = listToMaybe [ ieName e | e <- Map.findWithDefault [] pStr nodes', invEntryId e == uuid ]
          guiLog gs $ case (r, nameNow) of
            (_, Just n) | n == newName -> "[Inventory] Renamed to: " ++ newName
            (Left err, _) | not isFolder -> "[Inventory] Not renamed to " ++ newName ++ ": the server refused it (" ++ err ++ ")"
            _ -> "[Inventory] Rename sent: " ++ newName ++ "; the server hasn't confirmed it yet"

-- | Empty Trash, step 1: a fresh read of Trash; the confirm then shows how
-- many entries a purge would delete for good. Nothing is deleted here.
askEmptyTrash :: GUIState -> LLUUID -> InventoryState -> IO ()
askEmptyTrash gs agentId inv = invWorker gs "Trash not read" (askEmptyTrashNow gs agentId inv)

-- | 'askEmptyTrash' on the calling thread.
askEmptyTrashNow :: GUIState -> LLUUID -> InventoryState -> IO ()
askEmptyTrashNow gs agentId inv = do
  trash <- readIORef (invTrashFolderId inv)
  cap <- readIORef (invFetchCapUrl inv)
  if isNull trash
    then guiLog gs "[Inventory] Not emptied: the Trash folder isn't known; nothing changed"
    else do
      r <- fetchFolderReplace inv cap agentId (uuidToString trash) trash
      nodes <- readIORef (invNodes inv)
      let n = length (Map.findWithDefault [] (uuidToString trash) nodes)
      case r of
        Left _ -> guiLog gs "[Inventory] Not emptied: couldn't read the Trash from the server; nothing changed"
        Right _
          | n == 0 -> guiLog gs "[Inventory] Trash is already empty"
          | otherwise -> do
              w <- wornUnderTrash inv cap agentId trash
              case w of
                Right [] -> writeIORef (invTrashConfirm inv) (Just n)
                _ -> guiLog gs (wornInTrashLine w)

-- | Empty Trash, step 2 (the confirm's Empty): AISv3 DELETE
-- /category/{trash}/children, the ONLY permanent delete, then a re-read.
emptyTrash :: GUIState -> LLUUID -> InventoryState -> IO ()
emptyTrash gs agentId inv = invWorker gs "Trash not emptied" (emptyTrashNow gs agentId inv)

-- | 'emptyTrash' on the calling thread.
emptyTrashNow :: GUIState -> LLUUID -> InventoryState -> IO ()
emptyTrashNow gs agentId inv = do
  writeIORef (invTrashConfirm inv) Nothing
  trash <- readIORef (invTrashFolderId inv)
  ais <- readIORef (invAisCapUrl inv)
  cap <- readIORef (invFetchCapUrl inv)
  case () of
    _ | isNull trash -> guiLog gs "[Inventory] Not emptied: the Trash folder isn't known; nothing changed"
      | null ais -> guiLog gs "[Inventory] Not emptied: this region has no inventory server support for it; nothing changed"
      | otherwise -> do
          -- review F3: what is worn is checked again right before the purge
          w <- wornUnderTrash inv cap agentId trash
          case w of
            Right [] -> do
              r <- aisPurgeChildren ais trash
              _ <- fetchFolderReplace inv cap agentId (uuidToString trash) trash
              nodes <- readIORef (invNodes inv)
              let left = length (Map.findWithDefault [] (uuidToString trash) nodes)
              guiLog gs $ case r of
                Left err -> "[Inventory] Not emptied: the server refused it (" ++ err ++ "); nothing changed"
                Right _
                  | left == 0 -> "[Inventory] Trash emptied"
                  | otherwise -> "[Inventory] Trash purge sent; " ++ show left ++ " entries are still there"
            _ -> guiLog gs (wornInTrashLine w)

-- | Review F3: Empty Trash's own worn check, before the confirm and again
-- before the purge (a folder that went to Trash before its contents loaded, or
-- by another viewer, can hold a worn item). FRESH server reads only, never our
-- tree (its buckets can be stale after a move made elsewhere): what Current
-- Outfit links to, and every item under Trash at any depth (at most 400
-- folders). Right = the names of worn items under Trash (empty = the purge may
-- run); Left = a read failed or Trash is too big to check (no purge).
wornUnderTrash :: InventoryState -> String -> LLUUID -> LLUUID -> IO (Either String [String])
wornUnderTrash inv cap agentId trash = do
  mCof <- readIORef (invCofFolderId inv)
  case mCof >>= uuidFromString of
    Nothing -> pure (Left "what you're wearing isn't known yet")
    Just cofU -> do
      rc <- fetchInventoryFolderR cap agentId cofU agentId True
      case rc of
        Left _ -> pure (Left "couldn't read what you're wearing from the server")
        Right (_, cofItems) -> do
          let worn = Set.fromList [ uuidToString (Inv.iiAssetId it) | it <- cofItems
                                  , Inv.iiParentId it == cofU, Inv.iiType it == 24 ]
          rt <- trashItems (400 :: Int) [trash] Set.empty []
          case rt of
            Left why -> pure (Left why)
            Right under -> do
              let hits = [ n | (i, n) <- under, Set.member i worn ]
              invwLog ("empty-trash worn check: worn=" ++ show (Set.size worn) ++ " underTrash=" ++ show (length under)
                       ++ " wornUnderTrash=" ++ show (length hits))
              pure (Right hits)
  where
    -- (item id, name) of every item filed under Trash, breadth-first over fresh reads
    trashItems _ [] _ acc = pure (Right acc)
    trashItems budget (f : rest) seen acc
      | Set.member (uuidToString f) seen = trashItems budget rest seen acc
      | budget <= 0 = pure (Left "the Trash holds too many folders to check")
      | otherwise = do
          r <- fetchInventoryFolderR cap agentId f agentId True
          case r of
            Left _ -> pure (Left "couldn't read all of the Trash from the server")
            Right (folders, items) ->
              trashItems (budget - 1)
                         (rest ++ [ Inv.ifFolderId s | s <- folders, not (isNull (Inv.ifFolderId s)) ])
                         (Set.insert (uuidToString f) seen)
                         (acc ++ [ (uuidToString (Inv.iiItemId it), Inv.iiName it) | it <- items, Inv.iiParentId it == f ])

-- | The Empty Trash refusal line for 'wornUnderTrash'.
wornInTrashLine :: Either String [String] -> String
wornInTrashLine (Left why) = "[Inventory] Not emptied: " ++ why ++ "; nothing changed"
wornInTrashLine (Right names) =
  "[Inventory] Not emptied: you're wearing " ++ show (length names) ++ " thing(s) that are in the Trash ("
  ++ intercalate ", " (take 3 names) ++ "); take them off or move them out of the Trash first; nothing changed"

-- | Our tree's item records by id, for 'resolveBatchIds'.
treeRecs :: Map.Map String [InvEntry] -> String -> Maybe TreeRec
treeRecs nodes = \i -> Map.lookup i recs
  where
    recs = Map.fromList [ (ieItemId e, TreeRec (ieAssetType e) (ieInvType e) (ieAssetId e) (ieName e))
                        | es <- Map.elems nodes, e@InvEntryItem{} <- es ]

-- | True for item entries (not folders) — used to decide whether a folder's own
-- loose items have actually been fetched (vs only skeleton subfolders present).
isInvItemEntry :: InvEntry -> Bool
isInvItemEntry InvEntryItem{} = True
isInvItemEntry _              = False

-- | The id of an inventory entry (folder UUID or item UUID) — for merge-by-id.
invEntryId :: InvEntry -> String
invEntryId InvEntryFolder{ieFolderId = f} = f
invEntryId InvEntryItem{ieItemId = i}     = i

-- | Fetch the Current Outfit Folder and populate invNodes + the worn set from it.
-- Call this at LOGIN so the Worn panel is populated and take-off can resolve worn
-- items without the user first clicking the Worn tab. (The login attachment-rez COF
-- fetch discards worn data, so nothing seeded canonical worn state before.) Empty capUrl -> no-op.
-- Also every re-read after a COF write ('cofResync'). FU4 (10-23): a FAILED read
-- (transport, HTTP, parse, no entry for the COF) is not an empty COF: the worn
-- state is kept and the read is tried ONCE more after 5 s (the cap re-read from
-- the inventory state), never a third time.
cofWornSync :: InventoryState -> String -> LLUUID -> LLUUID -> IO ()
cofWornSync inv fetchCapUrl agentId cofUUID
  | null fetchCapUrl = pure ()
  | otherwise = do
      -- the COF id is known whether or not the read works (COF writes need it)
      writeIORef (invCofFolderId inv) (Just cofIdStr)
      attempt fetchCapUrl True
  where
    cofIdStr = uuidToString cofUUID
    attempt cap retry = do
      r <- fetchInventoryFolderR cap agentId cofUUID agentId True
      case r of
        Left why -> do
          putStrLn ("[Inventory] COF worn-sync skipped: " ++ why ++ " (worn state kept; "
                    ++ (if retry then "one retry in 5 s)" else "no further retry)")) >> hFlush stdout
          when retry $ do
            threadDelay 5000000
            cap' <- readIORef (invFetchCapUrl inv)
            attempt (if null cap' then cap else cap') False
        Right (folders, items) -> do
          itemEntries <- mergeFetchResult inv cofIdStr folders items
          (_, canonicalCount) <- guiApplyCofSnapshot inv itemEntries
          putStrLn ("[Inventory] Login COF worn-sync: " ++ show canonicalCount
                    ++ " canonical worn items from " ++ show (length itemEntries) ++ " COF records") >> hFlush stdout

-- | Read one folder for the Inventory panel and merge it ('mergeFolderRead').
-- Every panel folder uses the checked read ('fetchInventoryFolderR'): a failed
-- read is neither an empty COF (FU4) nor an empty folder.
fetchFolderMerge :: InventoryState -> String -> LLUUID -> String -> LLUUID
                 -> IO (Either String [InvEntry])
fetchFolderMerge inv cap agId fid fu =
  fetchInventoryFolderR cap agId fu agId True >>= mergeFolderRead inv fid

-- | Merge one panel folder read ('onFolderRead'). A good read (an empty folder
-- too) merges as 'mergeFetchResult' does, which marks the folder fetched. A
-- FAILED read merges nothing and leaves the folder out of invFetched, so the next
-- open, the open-folder auto-fetch, the preload or Refresh reads it again.
mergeFolderRead :: InventoryState -> String
                -> Either String ([Inv.InventoryFolder], [Inv.InventoryItem])
                -> IO (Either String [InvEntry])
mergeFolderRead inv fid = onFolderRead failed (\(folders, items) -> mergeFetchResult inv fid folders items)
  where
    failed why = putStrLn ("[Inventory] folder " ++ take 8 fid ++ " read failed: " ++ why
                           ++ " (left unfetched; the next open retries)") >> hFlush stdout

-- | The panel's COF snapshot: applied from a good read; a failed read keeps the
-- worn state and says why (FU4).
applyCofSync :: GUIState -> InventoryState -> String -> Either String [InvEntry] -> IO ()
applyCofSync gs inv fid r = do
  writeIORef (invCofFolderId inv) (Just fid)
  case r of
    Left why -> guiLog gs $ "[Inventory] COF worn-sync skipped: " ++ why ++ " (worn state kept)"
    Right itemEntries -> do
      (_, canonicalCount) <- guiApplyCofSnapshot inv itemEntries
      guiLog gs $ "[Inventory] Synced " ++ show canonicalCount
        ++ " canonical worn items from " ++ show (length itemEntries) ++ " COF records"

-- ================================================================
-- Outfits: the "My Outfits" system folder (type 48) holds one folder per saved
-- outfit (type 47); each of those holds inventory LINK records (asset type 24 =
-- item link, 25 = folder link) pointing at the real wearables. Current Outfit is
-- type 46 and is handled by cofWornSync above. 'findMyOutfitsFolder' (My
-- Outfits in the node map) lives in PanelState, beside 'serverOutfitRows', so
-- the Outfits panel and the commands read the same rows.
-- ================================================================

-- | True for an inventory link record (24 = item link, 25 = folder link).
isLinkEntry :: InvEntry -> Bool
isLinkEntry InvEntryItem{ieAssetType = t} = t == 24 || t == 25
isLinkEntry _                             = False

-- | One line that answers "are we getting outfits from the server?".
-- children = entries known directly under My Outfits (the saved outfits);
-- links    = link records known anywhere in that subtree (the outfit CONTENTS).
{-# INLINE outfitsWitness #-}
outfitsWitness :: InventoryState -> IO ()
outfitsWitness inv = do
  nodes <- readIORef (invNodes inv)
  case findMyOutfitsFolder nodes of
    Nothing  -> say "none" 0 0
    Just fid ->
      let children     = Map.findWithDefault [] fid nodes
          childFolders = [ cf | InvEntryFolder _ cf _ <- children ]
          subtree      = children ++ concat [ Map.findWithDefault [] cf nodes | cf <- childFolders ]
      in say fid (length children) (length (filter isLinkEntry subtree))
  where
    say fid nChildren nLinks =
      putStrLn ("[Inventory] outfits: myOutfitsFolder=" ++ fid
                ++ " children=" ++ show nChildren
                ++ " links=" ++ show nLinks) >> hFlush stdout

-- | Re-print the witness after a fetch that touched the outfits subtree.
outfitsWitnessFor :: InventoryState -> String -> IO ()
outfitsWitnessFor inv fid = do
  nodes <- readIORef (invNodes inv)
  case findMyOutfitsFolder nodes of
    Just myo
      | myo == fid
        || any (\e -> case e of InvEntryFolder _ c _ -> c == fid; _ -> False)
               (Map.findWithDefault [] myo nodes) -> outfitsWitness inv
    _ -> pure ()

-- | Login-time outfits pull: fetch the "My Outfits" folder, then EVERY outfit
-- folder in it (O1: the Outfits panel lists each with its item count, and Wear
-- reads it fresh anyway), then print the witness. The login skeleton is a
-- snapshot, so anything created after it (an outfit saved by another viewer)
-- only appears through this fetch. Runs on its own worker, one read at a time.
{-# INLINE outfitsSync #-}
outfitsSync :: InventoryState -> String -> LLUUID -> IO ()
outfitsSync inv fetchCapUrl agentId
  | null fetchCapUrl = outfitsWitness inv
  | otherwise = do
      nodes0 <- readIORef (invNodes inv)
      case findMyOutfitsFolder nodes0 >>= \f -> fmap ((,) f) (uuidFromString f) of
        Nothing -> outfitsWitness inv
        Just (fidStr, fidUUID) -> do
          _ <- fetchFolderMerge inv fetchCapUrl agentId fidStr fidUUID
          nodes1 <- readIORef (invNodes inv)
          let kids = [ (cf, u)
                     | InvEntryFolder _ cf 47 <- Map.findWithDefault [] fidStr nodes1
                     , Just u <- [uuidFromString cf] ]
          forM_ kids $ \(cf, u) -> void $ fetchFolderMerge inv fetchCapUrl agentId cf u
          outfitsWitness inv

-- | Merge one fetch result into invNodes, non-destructively, filing every item
-- under the folder it actually belongs to. Returns the ITEM entries that belong
-- to the requested folder.
--
-- The sim inlines a link's TARGET item in the same reply, with its own
-- parent_id (witnessed on a live FetchInventoryDescendents2 response). Filing
-- those under the folder we asked for listed every linked item twice inside an
-- outfit and stole items from their real folder via the render's record-home
-- dedup. Filing them under their own parent is also what lets a link resolve to
-- its target's name and type.
mergeFetchResult :: InventoryState -> String
                 -> [Inv.InventoryFolder] -> [Inv.InventoryItem] -> IO [InvEntry]
mergeFetchResult = mergeFetchResultWith False True

-- | 'mergeFetchResult' with two knobs for the [INVPRE] preload worker. @replace@: the fetched
-- folder's OWN bucket is replaced by the reply instead of merged (a refresh after
-- BulkUpdateInventory must drop children that moved away; buckets of inlined link targets filed
-- under their own parent still merge). @verbose@: the per-folder [INV-FETCH] line (the preload logs
-- progress and a summary instead). Every new entry is fully evaluated BEFORE it is published, so the
-- render thread never forces a thunk this thread also forces.
mergeFetchResultWith :: Bool -> Bool -> InventoryState -> String
                     -> [Inv.InventoryFolder] -> [Inv.InventoryItem] -> IO [InvEntry]
mergeFetchResultWith replace verbose inv fid folders items = do
  m0 <- readIORef (invNodes inv)
  -- Review F4: a reply's folder record with type -1 keeps the system type our
  -- tree already holds for that id (the login skeleton's), so the system-folder
  -- guards and My Outfits never lose it to a later read.
  let known = Map.fromList [ (k, t) | InvEntryFolder _ k t <- Map.findWithDefault [] fid m0, t /= (-1) ]
      keepType e@(InvEntryFolder n k (-1)) = maybe e (InvEntryFolder n k) (Map.lookup k known)
      keepType e = e
      folderEntries = [ keepType (InvEntryFolder (Inv.ifName f) (uuidToString (Inv.ifFolderId f)) (Inv.ifType f))
                      | f <- folders, not (isNull (Inv.ifFolderId f)) ]
      toEntry = invItemEntry
      itemHome it = let p = Inv.iiParentId it in if isNull p then fid else uuidToString p
      byParent = Map.unionWith (++) (Map.singleton fid folderEntries)
                   (Map.fromListWith (++)
                      [ (itemHome it, [toEntry it])
                      | it <- items, not (isNull (Inv.iiItemId it)) ])
  _ <- evaluate (Map.foldl' (\a es -> foldl' (\b e -> b + invEntryChars e) a es) (0 :: Int) byParent)
  publishNodes inv (Map.keys byParent) $ \m ->
    Map.foldlWithKey' mergeBucket (if replace then Map.insert fid [] m else m) byParent
  atomicMod (invFetched inv) (Set.insert fid)
  -- Same thread, same strict insert as invFetched; never emptied (the Received tab's "still loading"
  -- count). The length forces the id whole here, so the render thread only ever reads it evaluated.
  length fid `seq` atomicMod (invEverRead inv) (Set.insert fid)
  -- Received tab: ask for the names of the last owners this reply names, here, when the fetch lands
  -- (never from the frame). Only items young enough for the tab's widest window; invAskNames asks
  -- each id once per session (MessageWiring.wireInventoryNames).
  nowS <- (floor <$> getPOSIXTime) :: IO Int
  invAskNames inv [ lo | it <- items, Inv.iiCreatedAt it >= nowS - receivedMaxDays * 86400
                       , let lo = Inv.iiLastOwnerId it, not (isNull lo) ]
  -- [INV-FETCH] what the server sent for this folder, so a run log can be checked against the panel.
  when verbose $
    putStrLn ("[INV-FETCH] folder=" ++ fid ++ " subfolders=" ++ show (length folderEntries)
              ++ " items=" ++ show (length items)
              ++ " filedHere=" ++ show (length (filter isInvItemEntry (Map.findWithDefault [] fid byParent))))
      >> hFlush stdout
  pure (filter isInvItemEntry (Map.findWithDefault [] fid byParent))
  where
    mergeBucket acc k new =
      let existing = Map.findWithDefault [] k acc
          newIds   = Set.fromList (map invEntryId new)
          kept     = filter (\e -> invEntryId e `Set.notMember` newIds) existing
      in Map.insert k (kept ++ new) acc

-- | [INVPRE] Publish a new invNodes map that THIS thread computed and forced: build it from a
-- snapshot, force it and the spines of the buckets it touched, then swap it in only if nobody replaced
-- the map in the meantime (else recompute from the newer map). No thunk of the merge is ever
-- reachable from the IORef, so the render thread (the map's only other forcer) never races a fetch
-- worker on one. PIN class: PIN_SOLE_FORCER(inventory-reply merge).
publishNodes :: InventoryState -> [String]
             -> (Map.Map String [InvEntry] -> Map.Map String [InvEntry]) -> IO ()
publishNodes inv touched f = loop
  where
    loop = do
      old <- readIORef (invNodes inv)
      new <- evaluate (f old)
      -- B2: the touched keys' characters too (a key built by uuidToString is otherwise
      -- left part-unevaluated past the first compare). Cost = the touched buckets only.
      _ <- evaluate (sum [ invKeyChars k + length es | k <- touched, Just es <- [Map.lookup k new] ])
      -- B2: a true CAS, so the IORef holds @new@ itself (atomicModifyIORef' stored a
      -- selector thunk over the swap result, which the next reader forced).
      ok <- casIORefExactInv (invNodes inv) old new
      unless ok loop

-- | RLV B2: a true compare-and-swap (casMutVar#): stores exactly @new@ iff the IORef
-- still holds the pointer @old@. Now the one definition in Viewer.StrictPublish
-- (selector-thunk sweep T0); this name stays for rlv-b2-selftest's imports.
{-# INLINE casIORefExactInv #-}
casIORefExactInv :: IORef a -> a -> a -> IO Bool
casIORefExactInv = casIORefExact

-- | Characters of an invNodes key, forcing every one (RLV B2 sole-forcer).
invKeyChars :: String -> Int
invKeyChars = foldl' (\acc ch -> ch `seq` acc + 1) 0

-- | RLV B2 sole-forcer: add entries at the FRONT of one folder's bucket as evaluated
-- data. The new entries are forced whole (every string) and the key too, on this
-- thread, then 'publishNodes' forces that bucket's spine and swaps the map in. Cost =
-- the new entries + one bucket's spine, never the whole map. Every invNodes writer
-- outside the fetch merge goes through here (or forces the same way: the login
-- skeleton in OpenGirl). PIN class: PIN_SOLE_FORCER(inventory-map): no reader of
-- the published map (render thread, RLV queries, forkIO forced detaches) is left
-- a thunk of a writer's.
insertNodesStrict :: InventoryState -> String -> [InvEntry] -> IO ()
insertNodesStrict inv k es = do
  _ <- evaluate (invKeyChars k + sum (map invEntryChars es))
  publishNodes inv [k] (Map.insertWith (++) k es)

-- | Characters in an entry's strings, forcing every one of them (the RAM estimate counts these).
invEntryChars :: InvEntry -> Int
invEntryChars e = case e of
  InvEntryFolder n f _ -> dl n + dl f
  InvEntryItem n i _ _ a d c _ _ _ lo _ -> dl n + dl i + dl a + dl d + dl c + dl lo
  where dl = foldl' (\acc ch -> ch `seq` acc + 1) 0

{-# INLINE atomicMod #-}
-- | B2 M30: CAS-atomic in-place modify for IORefs shared between the main UI
-- thread and the forkIO inventory-fetch workers (invNodes / invFetched /
-- invLoading). Same shape + WHNF-strictness as modifyIORef', so it is a pure
-- prefix swap at every call site, but atomic — a worker's update can no longer
-- be lost by an interleaved main-thread read-modify-write (or vice-versa).
atomicMod :: IORef a -> (a -> a) -> IO ()
atomicMod r f = atomicModifyIORef' r (\x -> (f x, ()))

-- | Folders nobody waits for ('invNotComing'). The ids are forced whole on this thread, so the
-- render thread only ever reads them evaluated.
noteNotComing :: InventoryState -> [String] -> IO ()
noteNotComing inv ids = do
  mapM_ (mapM_ evaluate) ids
  atomicMod (invNotComing inv) (Set.union (Set.fromList ids))

-- | Fetch ONE folder's contents and merge them into the node map (non-
-- destructive, same shape as the folder-open path). Skips folders already
-- fetched or in flight. Used by the full-inventory background load for search
-- and by the open-folder auto-fetch ([INVROOT], the login root included). A
-- failed read leaves the folder unfetched ('mergeFolderRead').
fetchFolderInto :: InventoryState -> String -> LLUUID -> String -> IO ()
fetchFolderInto inv fetchCapUrl agentId fid = do
  fetched <- readIORef (invFetched inv)
  loading <- readIORef (invLoading inv)
  when (not (Set.member fid fetched) && not (Set.member fid loading)) $
    case uuidFromString fid of
      Nothing -> pure ()
      Just fidUUID -> do
        atomicMod (invLoading inv) (Set.insert fid)
        r <- try (fetchFolderMerge inv fetchCapUrl agentId fid fidUUID)
        case r :: Either SomeException (Either String [InvEntry]) of
          Left e -> putStrLn ("[Inventory] Fetch exception (folder " ++ fid ++ "): " ++ showHttpError e) >> hFlush stdout
          Right _ -> pure ()
        atomicMod (invLoading inv) (Set.delete fid)

-- | Background-fetch EVERY folder so search covers the whole inventory, not
-- just the folders the user has opened. The login skeleton already lists every
-- folder; we just pull their contents. Runs once per session
-- (invFullLoadStarted). Fetched with BOUNDED concurrency (QSem, 5 in flight) so
-- the load is fast. (An earlier version was serialized out of caution when the
-- freeze was mis-diagnosed as a fetch/render race; the real freeze was an
-- exponential cycle in the search render, fixed by the visited-set in
-- Panels.hs, so concurrency here is safe again.) Opt-out: OPENGIRL_INV_FULLLOAD=0.
loadAllFolders :: InventoryState -> String -> LLUUID -> IO ()
loadAllFolders inv fetchCapUrl agentId
  | null fetchCapUrl = pure ()
  | otherwise = do
      already <- atomicModifyIORef' (invFullLoadStarted inv) (\b -> (True, b))
      killed  <- lookupEnv "OPENGIRL_INV_FULLLOAD"
      unless (already || killed == Just "0") $ do
        nodes   <- readIORef (invNodes inv)
        fetched <- readIORef (invFetched inv)
        -- [INVSEARCH F4] The same skeleton set INVPRE reads: never the null key (the synthetic
        -- root bucket). Before, this list kept it, so once INVPRE had read everything else the
        -- first search asked the server for folder 00000000-... (hlscout1, stdout:6538).
        let toFetch = fullLoadTargets nodes fetched
        putStrLn ("[Inventory] Search full-load: fetching " ++ show (length toFetch)
                  ++ " folders (bounded x5)") >> hFlush stdout
        sem <- newQSem 5
        forM_ toFetch $ \fid -> do
          waitQSem sem
          void $ forkIO (fetchFolderInto inv fetchCapUrl agentId fid `finally` signalQSem sem)
        putStrLn "[Inventory] Search full-load: dispatched" >> hFlush stdout

-- | [INV-ASIDE] Seconds before the next request, after so many failures in a row: none after the first, then 30 at most.
-- Not longer for a folder that is asked alone: after an outage all of them are, and the server is back.
preloadPauseS :: Int -> Int
preloadPauseS fails = if fails <= 1 then 0 else min 30 (2 ^ min 5 fails)

-- | [INVPRE] Background whole-inventory preload (owner 09-27 15:41: "it should load when the game
-- launches and stay ready for use"). ONE worker thread, never the render thread, fetches every folder
-- the login skeleton lists, plus any subfolder a reply reveals, 'preloadBatch' folders per
-- FetchInventoryDescendents2 request on one reused HTTP manager, ONE request in flight and
-- 'preloadGapMs' between requests: a steady trickle, no burst on the circuit or the sim. The fetch cap
-- is re-read from invFetchCapUrl on every batch, so a TP moves it to the new region; the folders
-- of a failed batch step aside and are asked again one by one after all others ([INV-ASIDE]); from the second
-- failure in a row on the worker backs off until the cap changes (TP wake) or the backoff expires. Once
-- complete it sleeps on an MVar and re-fetches, replacing their contents, the folders a
-- BulkUpdateInventory reports as changed (Viewer.InventoryDirty). Never started under replay (no
-- network there). Default ON; OPENGIRL_INV_PRELOAD=0 opts out. @onFirstComplete@ runs once, the first
-- time the whole tree is in (the outfits.txt import needs the whole tree to resolve ids); it must not
-- block (it forks its own work).
startInventoryPreload :: InventoryState -> LLUUID -> IO () -> IO ()
startInventoryPreload inv agentId onFirstComplete = do
  replayOn <- NetReplay.isReplayActive
  optOut <- lookupEnv "OPENGIRL_INV_PRELOAD"
  if replayOn then putStrLn "[INVPRE] off: replay (no network)" >> hFlush stdout
  else if optOut == Just "0" then putStrLn "[INVPRE] off: OPENGIRL_INV_PRELOAD=0" >> hFlush stdout
  else do
    wake <- newEmptyMVar
    pending <- newIORef Set.empty   -- initial load: folders never fetched
    stale <- newIORef Set.empty     -- refresh: folders the server says changed
    let poke = void (tryPutMVar wake ())
    installInventoryHooks
      (\fids -> atomicModifyIORef' stale (\s -> (foldr Set.insert s fids, ())) >> poke)
      poke
    nodes0 <- readIORef (invNodes inv)
    let skeleton = skeletonFolderIds nodes0   -- [INVSEARCH F4] shared with loadAllFolders
    writeIORef pending skeleton
    mgr <- TLS.newTlsManager
    tStart <- getMonotonicTime
    putStrLn ("[INVPRE] start: " ++ show (Set.size skeleton) ++ " skeleton folders, batch="
              ++ show preloadBatch ++ " gap=" ++ show preloadGapMs ++ "ms, 1 request in flight")
    hFlush stdout
    void $ forkIO $ do
      -- Witness: the render thread (hs-render) is the BOUND main thread; this worker is not.
      tid <- myThreadId
      bound <- isCurrentThreadBound
      putStrLn ("[INVPRE] worker " ++ show tid ++ " bound=" ++ show bound ++ " (not the render thread)")
      hFlush stdout
      preloadLoop mgr wake pending stale tStart (PreStats 0 0 0 0 0 0 0 False [])
  where
    takeUpTo n ref = atomicModifyIORef' ref $ \s ->
      let (a, b) = Set.splitAt n s in (b, Set.toList a)
    requeue ref fids = atomicModifyIORef' ref (\s -> (foldr Set.insert s fids, ()))
    preloadLoop mgr wake pending stale tStart st0 = do
      refresh <- takeUpTo preloadBatch stale
      (batch0, isRefresh0) <- if not (null refresh) then pure (refresh, True) else do
        fetched <- readIORef (invFetched inv)
        loading <- readIORef (invLoading inv)
        b <- takeUpTo preloadBatch pending
        pure ([ f | f <- b, Set.notMember f fetched, Set.notMember f loading ], False)
      morePending <- (not . Set.null) <$> readIORef pending
      -- [INV-ASIDE] Nothing else to ask for: the next folder of a request that failed, alone.
      let nothingElse = null batch0 && not morePending
      waiting <- if not nothingElse then pure (psAside st0) else do
        got <- readIORef (invFetched inv)
        pure [ a | a@(f, again) <- psAside st0, again || Set.notMember f got ]
      let (alone, later) = if nothingElse then splitAt 1 waiting else ([], waiting)
          batch = batch0 ++ map fst alone
          isRefresh = isRefresh0 || any snd alone
          st = st0 { psAside = later }
      if null batch && morePending
        then preloadLoop mgr wake pending stale tStart st   -- this slice was all fetched already
        else if null batch then do
          st' <- if psDone st then pure st else do
            t <- getMonotonicTime
            nodes <- readIORef (invNodes inv)
            let entries = concat (Map.elems nodes)
                nItems = length (filter isInvItemEntry entries)
                chars = sum (map invEntryChars entries)
                -- Heap estimate: 24 B per String cons cell, ~96 B per entry constructor, ~72 B per
                -- map key / bucket cons (key strings are shared with the folder entries).
                estMB = fromIntegral (24 * chars + 96 * length entries + 72 * Map.size nodes + 24 * length entries)
                        / (1024 * 1024) :: Double
            putStrLn ("[INVPRE] complete: folders=" ++ show (psFolders st) ++ " items=" ++ show (psItems st)
                      ++ " requests=" ++ show (psRequests st) ++ " failed=" ++ show (psFailed st)
                      ++ " bad=" ++ show (psBad st) ++ " replyKB=" ++ show (psBytes st `div` 1024)
                      ++ " ms=" ++ show (round ((t - tStart) * 1000) :: Int)
                      ++ " | tree: entries=" ++ show (length entries) ++ " items=" ++ show nItems
                      ++ " chars=" ++ show chars ++ " estHeapMB=" ++ showFFloat (Just 2) estMB "")
            hFlush stdout
            onFirstComplete
            pure st { psDone = True }
          takeMVar wake
          preloadLoop mgr wake pending stale tStart st'
        else do
          cap <- readIORef (invFetchCapUrl inv)
          replayNow <- NetReplay.isReplayActive
          let back = when (null alone) (requeue (if isRefresh then stale else pending) batch)
              uuids = [ u | f <- batch, Just u <- [uuidFromString f] ]
          if replayNow then putStrLn "[INVPRE] stopped: replay became active (no network)" >> hFlush stdout
          else if null cap then back >> void (timeout 5000000 (takeMVar wake))
                           >> preloadLoop mgr wake pending stale tStart st0
          else do
            atomicMod (invLoading inv) (\s -> foldr Set.insert s batch)
            r <- Inv.fetchInventoryFolders mgr cap agentId uuids
            atomicMod (invLoading inv) (\s -> foldr Set.delete s batch)
            case r of
              Left err -> do
                -- [INV-ASIDE] One folder can break every request it is in.  The queues are ordered by id, so the same
                -- eight were asked for again and again and the rest of the inventory never came.  Now they step aside.
                -- The next request goes out at once; only when that fails too is the server taken to be away.
                let fails = psFailStreak st + 1
                    waitS = preloadPauseS fails
                unless (null alone) $ do
                  nodes <- readIORef (invNodes inv)
                  atomicMod (invNoAnswer inv) $ \m -> foldr (\(f, n) -> Map.insert f n) m
                    [ (f, n) | InvEntryFolder n f _ <- concat (Map.elems nodes), f `elem` batch ]
                putStrLn ("[INVPRE] batch of " ++ show (length batch) ++ " failed (" ++ err ++ ") on "
                          ++ takeWhile (/= '/') (drop 8 cap) ++ "; asked again one by one after the others; next request in <="
                          ++ show waitS ++ "s or on a new cap")
                hFlush stdout
                if waitS == 0 then threadDelay (preloadGapMs * 1000) else void (timeout (waitS * 1000000) (takeMVar wake))
                preloadLoop mgr wake pending stale tStart
                  st { psFailed = psFailed st + 1, psFailStreak = fails
                                  , psAside = [ a | a <- psAside st, fst a `notElem` batch ] ++ [ (f, isRefresh) | f <- batch ] }
              Right (answered, bad, bytes) -> do
                unless (null alone) $ atomicMod (invNoAnswer inv) (\m -> foldr Map.delete m batch)
                fetchedNow <- readIORef (invFetched inv)
                pend <- readIORef pending
                newFolders <- fmap concat $ forM answered $ \(fidU, folders, items) -> do
                  let fid = uuidToString fidU
                  _ <- mergeFetchResultWith isRefresh False inv fid folders items
                  pure [ c | f <- folders, let c = uuidToString (Inv.ifFolderId f)
                           , Set.notMember c fetchedNow, Set.notMember c pend ]
                unless (null newFolders) $ requeue pending newFolders
                unless (null bad) $
                  putStrLn ("[INVPRE] server refused " ++ show (length bad) ++ " folder(s): "
                            ++ unwords (map (take 8 . uuidToString) bad)) >> hFlush stdout
                let seen = Set.fromList ([ uuidToString f | (f, _, _) <- answered ] ++ map uuidToString bad)
                    missing = filter (`Set.notMember` seen) batch
                -- a reply that names no folder at all is no answer: those still count as unread
                noteNotComing inv (map uuidToString bad ++ (if Set.null seen then [] else missing))
                unless (null missing) $
                  putStrLn ("[INVPRE] reply omitted " ++ show (length missing) ++ " requested folder(s): "
                            ++ unwords (map (take 8) missing)) >> hFlush stdout
                when isRefresh $
                  putStrLn ("[INVPRE] refreshed " ++ show (length answered) ++ " changed folder(s)") >> hFlush stdout
                let st' = st { psRequests = psRequests st + 1
                             , psFolders = psFolders st + length answered
                             , psItems = psItems st + sum [ length is | (_, _, is) <- answered ]
                             , psBytes = psBytes st + bytes
                             , psBad = psBad st + length bad
                             , psFailStreak = 0 }
                when (psRequests st' `mod` 10 == 0) $ do
                  t <- getMonotonicTime
                  left <- Set.size <$> readIORef pending
                  putStrLn ("[INVPRE] progress: requests=" ++ show (psRequests st') ++ " folders="
                            ++ show (psFolders st') ++ " items=" ++ show (psItems st') ++ " queued=" ++ show left
                            ++ " ms=" ++ show (round ((t - tStart) * 1000) :: Int))
                  hFlush stdout
                threadDelay (preloadGapMs * 1000)
                preloadLoop mgr wake pending stale tStart st'

-- | Folders per preload request, and the pause between requests.
preloadBatch, preloadGapMs :: Int
preloadBatch = 8
preloadGapMs = 150

data PreStats = PreStats
  { psRequests :: !Int, psFolders :: !Int, psItems :: !Int, psBytes :: !Int
  , psFailed :: !Int, psBad :: !Int, psFailStreak :: !Int, psDone :: !Bool
  , psAside :: ![(String, Bool)] }   -- [INV-ASIDE] the folders of failed requests, and whether each was a refresh

-- | The item menu's Teleport / Play / Stop (lane-OUTFIT A1), wired in OpenGirl.hs to the
-- same routes the rest of the viewer uses (vaTeleportLandmark, vaPlayAnimation, the sound cache).
data InvActions = InvActions
  { iaTeleportLandmark :: LLUUID -> IO ()          -- ^ the landmark's ASSET id, never null
  , iaPlayAnimation    :: LLUUID -> Bool -> IO ()  -- ^ animation asset id, True = start
  , iaPlaySound        :: LLUUID -> IO ()          -- ^ sound asset id, played only for us
  }

{-# INLINE handleInventoryEvents #-}
-- | Handle inventory UI events in the frame loop.
handleInventoryEvents :: GUIState -> InventoryState -> UdpConfig -> InvActions -> Map.Map String String -> LLUUID -> String -> String -> [UIEvent] -> IO ()
handleInventoryEvents gs inv udpCfg acts caps agentId firstName lastN events = do
  -- PIN class: PIN_RENDER. This consumes the exact registry published for the
  -- submitted command frame; dispatch no longer scans UUID hash buckets.
  actionFrame <- readIORef (invActionFrame inv)
  -- Auto-dismiss context menu if user clicks anything that isn't a ctx menu button
  ctx <- readIORef (invContextMenu inv)
  case ctx of
    Just _ -> do
      let nonCtxClick = [ eid | ButtonClicked eid <- events
                        , not (eid >= 13010 && eid <= 13035), eid /= 13038 ]  -- 13033 = object "Add", 13034/13035 = Cut / Paste here, 13038 = animation Stop
      unless (null nonCtxClick) $
        closeCtxMenu
    Nothing -> pure ()
  -- [LIB] The Library item menu closes on a click that is none of its own buttons or Library rows.
  libCtx0 <- readIORef (Lib.lsCtx (invLib inv))
  case libCtx0 of
    Just _ | any (not . libOwnClick) [ eid | ButtonClicked eid <- events ] ->
      writeIORef (Lib.lsCtx (invLib inv)) Nothing
    _ -> pure ()
  -- [INVCAP] FetchInventoryDescendents2 is a REGION capability. invFetchCapUrl is the TP-refreshed
  -- URL (applyAllCaps in OpenGirl.hs rewrites it on every region change), so it comes FIRST; the
  -- `caps` map is only a fallback. This used to read the map first and then WRITE it back over
  -- invFetchCapUrl every frame. When that map was the login snapshot, every folder fetch after a
  -- cross-region TP went to the old sim's revoked cap and failed: the inventory showed no items and
  -- folders would not open (owner bug list 09-26).
  refCap <- readIORef (invFetchCapUrl inv)
  let fetchCapUrl
        | not (null refCap) = refCap
        | otherwise = case Map.lookup "FetchInventoryDescendents2" caps of
                        Just url -> url
                        Nothing  -> ""
  -- [INVROOT] no network under replay: the replay egress guard VOIDs a leg on any live HTTP request,
  -- and a replay has no login inventory to complete anyway (login-skip). Live behaviour unchanged.
  replayOn <- NetReplay.isReplayActive
  unless replayOn $ autoFetchOpenFolders fetchCapUrl
  -- Landmarks C1: the Landmarks panel's rows are derived from the inventory tree (memoised on the
  -- published map), and each OPEN of the panel reads the Landmarks folder once if it is not loaded.
  refreshServerLandmarks gs inv
  landmarksFetchOnOpen replayOn fetchCapUrl
  -- c4 (lane-BUG 2026-11-23): a landmark row removed to Trash hides at the click (gsLandmarkHidden,
  -- PIN_RENDER: written here and by the Remove / Undo clauses, read by renderLandmarks, all on the render
  -- thread). After landmarkHideSecs a row the server list still holds comes back with a visible line,
  -- and an Undo naming it is dropped (the item did not move); ids the list dropped are pruned.
  lmHidden <- readIORef (gsLandmarkHidden gs)
  unless (Map.null lmHidden) $ do
    nowH <- getMonotonicTime
    lmRowsNow <- slmRows <$> readIORef (gsServerLandmarks gs)
    let (lmKept, lmBack) = landmarkHiddenStep nowH lmHidden lmRowsNow
    writeIORef (gsLandmarkHidden gs) lmKept
    unless (null lmBack) $ do
      modifyIORef' (gsLandmarkUndo gs) (clearUndoFor undoItemId (map slItemId lmBack))
      forM_ lmBack $ \r -> do
        putStrLn ("[Landmarks] remove not seen in 60 s; row back id=" ++ T.unpack (slItemId r)) >> hFlush stdout
        guiAddChat gs "[Landmarks]" (landmarkComebackLine r) 0
  -- Landmarks S3: send the queued "save a landmark HERE" creates into the account's Landmarks folder,
  -- and name every create with no reply after 30 s, in the log AND in a visible line (never silent).
  -- PIN class: PIN_RENDER (handleInventoryEvents); the registry is UdpCircuit's forced CallbackID map.
  lmReqs <- atomicModifyIORef' (gsLandmarkCreateReq gs) (\q -> ([], q))
  unless (null lmReqs) $ do
    lmFolder <- (>>= uuidFromString) . slmFolder <$> readIORef (gsServerLandmarks gs)
    case lmFolder of
      Nothing -> guiAddChat gs "[Landmarks]"
        "Couldn't save the landmark: your Landmarks folder hasn't loaded yet. Try again in a moment." 0
      Just lmFid -> forM_ lmReqs $ \lmName -> do
        cbId <- landmarkCreateBegin lmName
        -- NextOwnerMask 0x7FFFFFFF = full perm (Envy Q2: no in-tree create value exists at 3da48c332;
        -- a landmark carries only a location). Type and InvType 3 = landmark.
        sendCreateInventoryItem udpCfg cbId lmFid 0x7FFFFFFF landmarksFolderType landmarksFolderType lmName
        putStrLn ("[Landmarks] create sent cb=" ++ show cbId ++ " name=" ++ lmName) >> hFlush stdout
  lmLate <- landmarkCreateExpired 30
  forM_ lmLate $ \(cbId, lmName) -> do
    putStrLn ("[Landmarks] create timeout cb=" ++ show cbId) >> hFlush stdout
    guiAddChat gs "[Landmarks]" ("Couldn't confirm the landmark \"" ++ lmName
      ++ "\" was saved (no answer in 30 s). Check your Landmarks in a moment.") 0
  mapM_ (handleInvEvent actionFrame fetchCapUrl) events
  where
    enh = gsInvEnhanced gs
    -- [LIB] Library v1 (lane-GUI 12-18): the Library's state, its own clicks, its menu, the copy.
    lib = invLib inv
    inLibRows i = i >= W.libRowBase && i < W.libRowBase + W.libRowSpan
    libOwnClick eid = let i = fromIntegral eid :: Int
                      in inLibRows i || (i >= W.libMenuBase && i < W.libMenuBase + W.libMenuSpan)
    -- One menu at a time: opening the Library item menu closes the user's item / folder menu.
    openLibMenu e pos = do
      closeCtxMenu
      writeIORef (Lib.lsCtx lib) (Just e)
      writeIORef (invCtxMenuPos inv) pos
    -- ONE sink for every line the person who started a Library copy sees (Envy 12-18): Chat, where
    -- they are looking, AND the Console, which keeps the record. The copy worker calls it off the
    -- render thread: guiAddChat's writes are atomic (PanelState), like guiLog's. The line is forced
    -- whole here, so neither sink (nor the chat-log writer) is handed a thunk the other could force.
    libSay s = do
      _ <- evaluate (sum (map fromEnum s))
      guiAddChat gs "[Library]" s 0
      guiLog gs ("[Library] " ++ s)
    -- Copy ONE Library item into one of OUR folders: Lib.libCopyConfirm on a worker says "Copying",
    -- reads the destination, sends CopyInventoryItem over UDP, reads the destination back until the
    -- server lists the copy, says "Copied" or "Couldn't confirm" (start and outcome both through
    -- libSay), and marks the destination stale (the sim's BulkUpdateInventory answer marks it too).
    -- The copy-bit gate is checked here as well as in the menu. The CallbackID is taken here (render
    -- thread). Every string the worker gets is forced whole here first (the fetch cap comes from the
    -- same two places as the frame's fetchCapUrl above: the TP-refreshed ref, else the caps map).
    libCopyInto e destFid destName
      | not (Lib.libCopyable e) = libSay ("Not copied: " ++ ieName e ++ " can't be copied")
      | otherwise = do
          owner <- readIORef (Lib.lsOwner lib)
          refCap <- readIORef (invFetchCapUrl inv)
          let cap | not (null refCap) = refCap
                  | otherwise = Map.findWithDefault "" "FetchInventoryDescendents2" caps
          case (uuidFromString (ieItemId e), uuidFromString destFid) of
            (Just itemU, Just destU) | not (isNull owner) && not (isNull destU) -> do
              cb <- Lib.libNextCallbackId lib
              _ <- evaluate (sum (map fromEnum (cap ++ destFid ++ destName ++ ieItemId e ++ ieName e)))
              void $ forkIO $
                Lib.libCopyConfirm libSay (sendCopyInventoryItem udpCfg cb owner itemU destU (ieName e))
                                   notifyInventoryDirty cap agentId destFid destU destName (ieItemId e) (ieName e)
            _ -> libSay ("Not copied: " ++ ieName e ++ " (the Library or the folder id is unknown)")
    -- The item id of a landmark Remove / Undo entry (always an item; total for safety).
    undoItemId e = case e of
      InvEntryItem{ieItemId = i} -> T.pack i
      _ -> T.empty
    -- Apply the pending rename: the OK button (13027) AND Enter in the rename box (TextChanged 13058).
    -- c4 (lane-BUG 2026-11-23): Enter used to only store the text, so no rename went out. The same popup
    -- serves the Inventory and Landmarks panels, so Enter = OK in both.
    -- The rename InputText (13058) uses EnterReturnsTrue, so the
    -- TextChanged handler (and thus invRenaming's name) only updates on
    -- Enter. Clicking OK without pressing Enter would otherwise apply the
    -- STALE original name (a visible no-op). Read the LIVE per-widget input
    -- buffer at apply time and prefer it; fall back to the IORef name when
    -- the live buffer is empty (the Enter path clears g_input_bufs).
    -- NOTE: id 13058 -> engine buffer slot 2 (13058 % 16), which is FREE.
    -- 13056 -> slot 0 collided with the always-on Chat search box (3008)
    -- and Quick Find (22000); 3009 -> slot 1 collided with Console search.
    -- Slot 2 has no other InputText (the outfit name box 32002 has its own
    -- engine buffer since review F2), so this buffer is uncontaminated.
    commitRename = do
      renaming <- readIORef (invRenaming inv)
      liveBuf <- getInputBuf 13058
      case renameToSend (T.pack liveBuf) renaming of
        Just (uuid, isFolder, newName) -> do
          -- W4 (d): items over AISv3 PATCH /item (the UpdateInventoryItem cap is
          -- never granted, so the old path only edited our local copy); folders
          -- over AISv3 PATCH /category, else the UDP UpdateInventoryFolder. No
          -- local edit: the re-read of the parent folder shows the server's name.
          renameInvEntry gs udpCfg agentId inv uuid isFolder (T.unpack newName)
          writeIORef (invRenaming inv) Nothing
          setInputBuf 13058 ""  -- clear so the next rename starts fresh
        Nothing -> writeIORef (invRenaming inv) Nothing
    -- Landmarks C1 (Envy: one FetchInventoryDescendents2 per open, an in-flight flag, never per
    -- frame). On the frame the panel goes closed -> open, the Landmarks folder and its known
    -- sub-folders that are neither fetched nor in flight go out in ONE batched request, marked
    -- in flight (invLoading) while it runs and merged as the preload merges. A failed read
    -- leaves them unfetched; nothing else is sent until the next open.
    landmarksFetchOnOpen replayOn capUrl = do
      panels <- readIORef (gsPanelOpen gs)
      wasOpen <- readIORef (gsLandmarksWasOpen gs)
      let isOpen = Map.findWithDefault False "Landmarks" panels
          ready = not replayOn && not (null capUrl)
      -- An open is used up only when it can be acted on: a panel restored open at login, before
      -- the fetch cap is known, reads (and logs its one line) on the first frame the cap is there.
      when (ready || not isOpen) $ writeIORef (gsLandmarksWasOpen gs) isOpen
      when (isOpen && not wasOpen && ready) $ do
        server <- readIORef (gsServerLandmarks gs)
        fetched <- readIORef (invFetched inv)
        loading <- readIORef (invLoading inv)
        let want = [ f | f <- maybe [] (: slmSubfolders server) (slmFolder server)
                       , Set.notMember f fetched, Set.notMember f loading ]
            uuids = [ u | f <- want, Just u <- [uuidFromString f] ]
        -- Exactly one "read N of M ... on open" line per open: 0 of 0 when nothing needs reading.
        if null uuids
          then putStrLn "[Landmarks] read 0 of 0 landmark folder(s) on open (all loaded)" >> hFlush stdout
          else do
          atomicMod (invLoading inv) (\s -> foldr Set.insert s want)
          void $ forkIO $ do
            r <- try $ do
              mgr <- TLS.newTlsManager
              Inv.fetchInventoryFolders mgr capUrl agentId uuids
            case r :: Either SomeException (Either String ([(LLUUID, [Inv.InventoryFolder], [Inv.InventoryItem])], [LLUUID], Int)) of
              Left e -> putStrLn ("[Landmarks] folder read failed: " ++ take 160 (show e)) >> hFlush stdout
              Right (Left why) -> putStrLn ("[Landmarks] folder read failed: " ++ why ++ " (reopen to retry)") >> hFlush stdout
              Right (Right (answered, _, _)) -> do
                forM_ answered $ \(fidU, folders, items) ->
                  void (mergeFetchResultWith False True inv (uuidToString fidU) folders items)
                putStrLn ("[Landmarks] read " ++ show (length answered) ++ " of " ++ show (length uuids)
                          ++ " landmark folder(s) on open") >> hFlush stdout
            atomicMod (invLoading inv) (\s -> foldr Set.delete s want)
    -- [INVROOT] Every OPEN folder whose contents were never fetched gets ONE background fetch per
    -- fetch-cap URL. The login marks the root open, but nothing ever fetched its contents, so
    -- root-level items stayed missing until a manual Refresh. A TP to a new region, which means a new
    -- cap URL, re-arms the set. A fetch that fails is not retried in a hot loop.
    autoFetchOpenFolders capUrl = unless (null capUrl) $ do
      (triedCap, tried0) <- readIORef (invAutoFetchTried inv)
      when (triedCap /= capUrl) $
        putStrLn ("[INVCAP] inventory fetch cap now " ++ capHost capUrl
                  ++ (if null triedCap then "" else " (was " ++ capHost triedCap ++ ")")) >> hFlush stdout
      let tried = if triedCap == capUrl then tried0 else Set.empty
      openFolders <- readIORef (invOpenFolders inv)
      fetched <- readIORef (invFetched inv)
      loading <- readIORef (invLoading inv)
      let todo = [ f | f <- Set.toList openFolders
                     , Set.notMember f fetched, Set.notMember f loading, Set.notMember f tried ]
      writeIORef (invAutoFetchTried inv) (capUrl, foldr Set.insert tried todo)
      forM_ todo $ \fid -> void $ forkIO (fetchFolderInto inv capUrl agentId fid)
    capHost u = takeWhile (/= '/') (drop 8 u)
    closeCtxMenu = do
      -- C1 fix (Wave A): drop the infinite self-call that froze the frame loop,
      -- and clear BOTH ctx refs — the auto-dismiss above reads invContextMenu inv
      -- (InventoryState), so clearing only gsInvContextMenu left the menu sticky.
      writeIORef (gsInvContextMenu gs) Nothing
      writeIORef (invContextMenu inv) Nothing
    -- [INVSEARCH] 3007 is a live filter box (Viewer.GUI.FilterBox): this fires on every edit, and the
    -- filter is what the box shows now, so emptying the box brings the whole tree back.
    handleInvEvent _ fetchCapUrl (TextChanged 3007) = do
      text <- readFilterBox 3007
      writeIORef (invSearchText inv) text
      -- First non-empty search pulls in the WHOLE inventory (background, once) so
      -- search covers folders the user has not opened yet. Forked once, not per keystroke
      -- (loadAllFolders' own guard stays the authority).
      started <- readIORef (invFullLoadStarted inv)
      unless (T.null text || started) $ void $ forkIO $ loadAllFolders inv fetchCapUrl agentId
    -- Landmarks panel: per-row Rename / Remove (to Trash) and the one-step Undo. The row index
    -- resolves against the rows drawn last frame (gsLandmarkRowsDrawn); the item is looked up by
    -- its full id in invNodes and goes through the SAME rename / move-to-Trash routes as the
    -- Inventory panel (renameInvEntry via the shared 13027 OK, moveInvEntries).
    handleInvEvent _ _ (ButtonClicked eid)
      | eid >= fromIntegral W.landmarkRenameBase && eid < fromIntegral (W.landmarkRenameBase + W.landmarkRowSpan) = do
          rows <- readIORef (gsLandmarkRowsDrawn gs)
          nodes <- readIORef (invNodes inv)
          let idx = fromIntegral eid - W.landmarkRenameBase
          case [ e | idx < length rows, e@InvEntryItem{} <- concat (Map.elems nodes)
                   , ieItemId e == T.unpack (slItemId (rows !! idx)) ] of
            (InvEntryItem{ieName = name, ieItemId = iid} : _) -> do
              writeIORef (invRenaming inv) (Just (iid, T.pack name, False))
              setInputBuf 13058 name
              getCursorPosF >>= writeIORef (invCtxMenuPos inv)
            _ -> pure ()
      | eid >= fromIntegral W.landmarkRemoveBase && eid < fromIntegral (W.landmarkRemoveBase + W.landmarkRowSpan) = do
          rows <- readIORef (gsLandmarkRowsDrawn gs)
          nodes <- readIORef (invNodes inv)
          trashId <- readIORef (invTrashFolderId inv)
          let idx = fromIntegral eid - W.landmarkRemoveBase
              parents = parentMap nodes
          case [ e | idx < length rows, e@InvEntryItem{} <- concat (Map.elems nodes)
                   , ieItemId e == T.unpack (slItemId (rows !! idx)) ] of
            (entry : _)
              | isNull trashId -> guiLog gs "[Landmarks] Not removed: the Trash folder isn't known; nothing changed"
              | otherwise -> do
                  forM_ (Map.lookup (ieItemId entry) parents) $ \p ->
                    writeIORef (gsLandmarkUndo gs) (Just (entry, p))
                  -- c4: the row hides at the click (landmarkHideSecs cap), not when the server list drops it.
                  nowH <- getMonotonicTime
                  modifyIORef' (gsLandmarkHidden gs) (Map.insert (undoItemId entry) nowH)
                  moveInvEntries gs udpCfg agentId inv ToTrash [entry] (uuidToString trashId)
            [] -> pure ()
      | eid == fromIntegral W.landmarkUndo = do
          undo <- readIORef (gsLandmarkUndo gs)
          case undo of
            Just (entry, parent) -> do
              writeIORef (gsLandmarkUndo gs) Nothing
              modifyIORef' (gsLandmarkHidden gs) (Map.delete (undoItemId entry))  -- c4: Undo shows the row again
              moveInvEntries gs udpCfg agentId inv (ToFolder "Landmarks") [entry] parent
            Nothing -> pure ()
    -- [LIB] Library rows (W.libRow idx = position in the rows drawn last frame, Lib.lsRows): a folder
    -- row opens / closes it (the first open reads it); an item row opens the Library item menu. The
    -- menu: Copy to My Inventory, Copy (the clipboard: Paste here on one of OUR folders copies),
    -- Properties (the read-only properties panel), Close. PIN_RENDER (render thread).
    handleInvEvent _ _ (ButtonClicked eid)
      | inLibRows eidI = do
          rows <- readIORef (Lib.lsRows lib)
          case Map.lookup (eidI - W.libRowBase) rows of
            Just InvEntryFolder{ieFolderId = fid} -> Lib.libToggleFolder lib fid
            Just e@InvEntryItem{} -> getCursorPosF >>= openLibMenu e
            Nothing -> pure ()
      | eidI == W.libMenuCopyToInv = do
          ctx <- readIORef (Lib.lsCtx lib)
          writeIORef (Lib.lsCtx lib) Nothing
          rootId <- readIORef (invRootFolderId inv)
          nodes <- readIORef (invNodes inv)
          case ctx of
            Just e@InvEntryItem{}
              | isNull rootId -> libSay "Not copied: your inventory hasn't loaded yet"
              | otherwise -> do
                  let rootKey = uuidToString rootId
                      dest = Lib.libDestFolder rootKey nodes e
                      destName = case [ n | InvEntryFolder n f _ <- Map.findWithDefault [] rootKey nodes, f == dest ] of
                        (n : _) -> n
                        [] -> "My Inventory"
                  libCopyInto e dest destName
            _ -> pure ()
      | eidI == W.libMenuCopy = do
          ctx <- readIORef (Lib.lsCtx lib)
          writeIORef (Lib.lsCtx lib) Nothing
          case ctx of
            Just e@InvEntryItem{ieItemId = iid} | Lib.libCopyable e -> do
              writeIORef (invEClipboard enh) (Just (iid, False))
              -- Nothing is copied yet (Paste here runs libCopyInto), so the hint says "ready", not "Copied".
              libSay ("Ready to paste: " ++ ieName e ++ ". Right-click one of your folders and choose Paste here")
            _ -> pure ()
      | eidI == W.libMenuProperties = do
          ctx <- readIORef (Lib.lsCtx lib)
          writeIORef (Lib.lsCtx lib) Nothing
          writeIORef (invSelectedItem inv) ctx
      | eidI == W.libMenuClose = writeIORef (Lib.lsCtx lib) Nothing
      where eidI = fromIntegral eid :: Int
    handleInvEvent actionFrame' fetchCapUrl (ButtonClicked eid)
      | Just (InventoryFolderAction fid) <- lookupInventoryAction actionFrame' eid = do
          -- Exact folder toggle: the full UUID came from this command frame.
          openFolders <- readIORef (invOpenFolders inv)
          let isOpen = Set.member fid openFolders
          if isOpen
            then modifyIORef' (invOpenFolders inv) (Set.delete fid)
            else do
                  modifyIORef' (invOpenFolders inv) (Set.insert fid)
                  -- NO "has an item child => already loaded" heuristic here.
                  -- invFetched is set by mergeFetchResult and is the only truth:
                  -- a reply now files the link TARGETS it inlines under THEIR own
                  -- folder, so a folder we never asked for can hold a few items
                  -- already. The old heuristic would read that as "fully loaded"
                  -- and the folder would never fetch the rest of its contents.
                  -- Fetch folder contents if not already fetched
                  fetched <- readIORef (invFetched inv)
                  unless (Set.member fid fetched || null fetchCapUrl) $ do
                    loading <- readIORef (invLoading inv)
                    unless (Set.member fid loading) $ do
                      atomicMod (invLoading inv) (Set.insert fid)
                      case uuidFromString fid of
                        Just fidUUID -> do
                          -- Check if this folder is the COF (type 46) for worn tracking
                          nodes0 <- readIORef (invNodes inv)
                          let isCOF = any (\e -> case e of
                                InvEntryFolder _ ef 46 -> ef == fid
                                _ -> False) (concatMap id (Map.elems nodes0))
                          _ <- forkIO $ do
                            result <- try $ do
                              -- Non-destructive merge: keeps existing entries (e.g.
                              -- skeleton subfolders) the fetch didn't return, and files
                              -- inlined link targets under their own parent folder.
                              -- A failed read merges nothing and stays unfetched.
                              r <- fetchFolderMerge inv fetchCapUrl agentId fid fidUUID
                              -- Witness the outfits subtree whenever this fetch touched it.
                              outfitsWitnessFor inv fid
                              -- If this was the COF, reconcile the authoritative
                              -- snapshot instead of appending record IDs forever.
                              when isCOF $ applyCofSync gs inv fid r
                            case (result :: Either SomeException ()) of
                              Left e -> putStrLn $ "[Inventory] Fetch exception: " ++ showHttpError e
                              Right _ -> pure ()
                            -- Always clear loading flag, even on exception
                            atomicMod (invLoading inv) (Set.delete fid)
                          pure ()
                        Nothing -> atomicMod (invLoading inv) (Set.delete fid)
      | Just (InventoryItemAction iid) <- lookupInventoryAction actionFrame' eid = do
          -- Exact item click: find only the full UUID registered for this row.
          nodes <- readIORef (invNodes inv)
          index <- inventoryIndexOf inv nodes   -- [INV46] shared index
          case lookupInventoryItem index iid of
            Just entry -> do
              guiAddRecentItem inv entry
              writeIORef (invContextMenu inv) (Just entry)
              writeIORef (gsInvContextMenu gs) (Just entry)
              (mx, my) <- getCursorPosF
              writeIORef (invCtxMenuPos inv) (mx, my)
            Nothing -> guiLogWarn gs $ "[InventoryIdentity] registered item vanished before dispatch: " ++ iid
      | eid == 13002 = do
          -- Close properties panel
          writeIORef (invSelectedItem inv) Nothing
      | eid == 13010 = do
          -- Properties (from context menu)
          ctx <- readIORef (invContextMenu inv)
          writeIORef (invSelectedItem inv) ctx
          closeCtxMenu
      | eid == 13011 = do
          -- Wear clothing/bodypart: wearEntry (clothing = COF link + rebake;
          -- body part = replace its slot's link, one of each)
          ctx <- readIORef (invContextMenu inv)
          case ctx of
            Just entry@(InvEntryItem {}) -> do
              wearEntryAs "D1/D2" udpCfg agentId inv WearWearable entry
              guiLog gs $ "[Inventory] Wearing " ++ ieName entry
            _ -> pure ()
          closeCtxMenu
      | eid == 13012 || eid == 13033 = do
          -- Object: 13012 "Wear" REPLACES whatever is on its attachment point;
          -- 13033 "Add" keeps it (the Add flag). Both link it into the COF.
          ctx <- readIORef (invContextMenu inv)
          case ctx of
            Just entry@(InvEntryItem {}) -> do
              let addMode = eid == 13033
              wearEntryAs (if addMode then "B2" else "B1") udpCfg agentId inv (WearObject addMode) entry
              guiLog gs $ "[Inventory] " ++ (if addMode then "Adding " else "Wearing ") ++ ieName entry
            _ -> pure ()
          closeCtxMenu
      | eid == 13013 || eid == 13038 = do
          -- A1 (lane-OUTFIT): 13013 = Teleport (landmark) / Play (animation, sound), 13038 = Stop
          -- (animation). The action comes from the RESOLVED asset type (itemPlayAction). A null id
          -- is never sent: a TeleportLandmarkRequest with a null id means "go home".
          ctx <- readIORef (invContextMenu inv)
          nodes <- readIORef (invNodes inv)
          case ctx of
            Just entry@(InvEntryItem {}) -> do
              let stop = eid == 13038
                  -- kind = the [INVACT] tag; done / refused = the console words.
                  act kind done refused aid run = case sendableAssetId aid of
                    Just u -> do
                      run u
                      putStrLn ("[INVACT] " ++ kind ++ " id=" ++ take 8 aid ++ " name=" ++ ieName entry)
                      hFlush stdout
                      guiLog gs ("[Inventory] " ++ done ++ " " ++ ieName entry)
                    _ -> guiLog gs ("[Inventory] " ++ refused ++ " " ++ ieName entry
                                    ++ ": the server didn't send what it needs; nothing was sent")
              index <- inventoryIndexOf inv nodes   -- [INV46] shared index
              case itemPlayAction index entry of
                Just (PlayTeleport aid) | not stop ->
                  act "teleport" "Teleporting to" "Can't teleport to" aid (iaTeleportLandmark acts)
                Just (PlayAnimation aid)
                  | stop -> act "stop" "Stopped" "Can't stop" aid (\u -> iaPlayAnimation acts u False)
                  | otherwise -> act "play" "Playing" "Can't play" aid (\u -> iaPlayAnimation acts u True)
                Just (PlaySound aid) | not stop -> act "sound" "Playing" "Can't play" aid (iaPlaySound acts)
                _ -> pure ()
            _ -> pure ()
          closeCtxMenu
      | eid == 13032 = do
          -- Give (INV-4 / A6): a link gives its target; what can't be given is refused here, with the
          -- reason. The people near us (without us) are fixed by id now: see 'GivePending'.
          ctx <- readIORef (invContextMenu inv)
          nodes <- readIORef (invNodes inv)
          index <- inventoryIndexOf inv nodes   -- [INV46] shared index
          worn <- readIORef (invWornState inv)
          forM_ ctx $ \entry -> case itemGive index worn entry of
            GiveRefuse why -> notGiven gs (ieName entry) why
            GiveUnread item -> do
              notGiven gs (ieName item) "its permissions haven't loaded yet; try again in a few seconds"
              forM_ (Map.lookup (ieItemId item) (parentMap nodes)) $ \home -> forM_ (uuidFromString home) $ \homeU ->
                invWorker gs "Folder not read" (void (fetchFolderMerge inv fetchCapUrl agentId home homeU))
            GiveAsk item noCopy -> do
              avatars <- readIORef (gsNearby gs)
              youIdx <- readIORef (gsNearbyYouIdx gs)
              writeIORef (invGivePending inv) $ Just GivePending
                { gpItem = item, gpNoCopy = noCopy, gpChosen = Nothing
                , gpPeople = take 99 [ (T.unpack (naUUID av), T.unpack (naName av))
                                     | (i, av) <- zip [0 ..] avatars, i /= youIdx ] }
              guiLog gs $ "[Inventory] Select a nearby avatar to give: " ++ ieName item
          closeCtxMenu
      | eid == 13015 = do
          -- Delete = move to Trash (W4: UDP MoveInventoryItem; the move cap is never
          -- granted). Guarded: not worn, not in the COF, not the Library.
          ctx <- readIORef (invContextMenu inv)
          trashId <- readIORef (invTrashFolderId inv)
          case ctx of
            Just entry@(InvEntryItem {})
              | isNull trashId -> guiLog gs "[Inventory] Not deleted: the Trash folder isn't known; nothing changed"
              | otherwise -> moveInvEntries gs udpCfg agentId inv ToTrash [entry] (uuidToString trashId)
            _ -> pure ()
          closeCtxMenu
      | eid == 13014 || eid == 13018 = do
          -- Outfit folder ([FIT], type 47) menu: 13014 Wear outfit (REPLACE), 13018 Add
          -- to outfit (ADD). The same route as the Outfits panel's Wear / Add.
          ctx <- readIORef (invContextMenu inv)
          nodes <- readIORef (invNodes inv)
          fetched <- readIORef (invFetched inv)
          case ctx of
            Just (InvEntryFolder _ fid 47) ->
              case [ o | o <- serverOutfitRows nodes fetched, srvFolderId o == fid ] of
                (row : _) -> wearServerOutfit gs udpCfg agentId inv (if eid == 13014 then BatchReplace else BatchAdd) row
                [] -> guiLog gs "[Outfit] Not loaded: that folder is not an outfit in My Outfits; nothing changed"
            _ -> pure ()
          closeCtxMenu
      | eid == 13016 = do
          -- Take Off: clothing wearable -> remove its COF link (rebake off);
          -- object -> silentDetach. takeOffEntry routes by type + is delete-safe.
          ctx <- readIORef (invContextMenu inv)
          case ctx of
            Just entry@(InvEntryItem {}) -> do
              takeOffEntryAs RLVUser "A1/D3" udpCfg inv entry
              guiLog gs $ "[Inventory] Taking off " ++ ieName entry
            _ -> pure ()
          closeCtxMenu
      | eid == 13017 = do
          -- Detach object: the same route as Take Off (takeOffEntry) — detach,
          -- expire any post-TP synthetic, AND remove the Current-Outfit-Folder
          -- link. Detach alone left the link and the sim re-attached the item on
          -- the next login (lane-ALPHA 10-21 scout).
          ctx <- readIORef (invContextMenu inv)
          case ctx of
            Just entry@(InvEntryItem {}) -> do
              takeOffEntryAs RLVUser "A2" udpCfg inv entry
              guiLog gs $ "[Inventory] Detaching " ++ ieName entry
            _ -> pure ()
          closeCtxMenu
      | eid == 13019 = do
          -- Close context menu
          closeCtxMenu
      | eid == 13020 = do
          -- New Folder
          openFolders <- readIORef (invOpenFolders inv)
          rootId <- readIORef (invRootFolderId inv)
          let parentId = rootId  -- create in root for now
          case Map.lookup "CreateInventoryCategory" caps of
            Just createCapUrl -> do
              _ <- forkIO $ do
                result <- createInventoryCategory createCapUrl agentId parentId "New Folder" (-1)
                case result of
                  Just newFid -> do
                    let fidStr = uuidToString newFid
                    noteNotComing inv [fidStr]
                    insertNodesStrict inv (uuidToString parentId)   -- B2: strict on write
                      [InvEntryFolder "New Folder" fidStr (-1)]
                    guiLog gs $ "[Inventory] Created folder: " ++ fidStr
                  Nothing -> guiLogWarn gs "[Inventory] Failed to create folder"
              pure ()
            Nothing -> guiLogWarn gs "[Inventory] Could not make the folder: this region does not offer that right now"
      | eid == 13021 = askEmptyTrash gs agentId inv   -- W4 (e): read Trash, then the confirm shows
      | eid == 13036 = emptyTrash gs agentId inv      -- the confirm's Empty: AISv3 purge (permanent)
      | eid == 13037 = writeIORef (invTrashConfirm inv) Nothing  -- the confirm's Cancel
      | eid == 13022 = do
          -- Refresh: clear fetched set, re-fetch all open folders + COF for worn sync
          writeIORef (invFetched inv) Set.empty
          openFolders <- readIORef (invOpenFolders inv)
          -- Find COF folder (type 46) and ensure it's in the fetch set
          nodes <- readIORef (invNodes inv)
          let cofFids = [ efid | entries <- Map.elems nodes
                        , InvEntryFolder _ efid 46 <- entries ]
              allFetchFids = Set.toList openFolders ++ cofFids
              uniqueFids = nub allFetchFids
          unless (null fetchCapUrl) $
            mapM_ (\fid -> do
              atomicMod (invLoading inv) (Set.insert fid)
              case uuidFromString fid of
                Just fidUUID -> do
                  let isCOFFid = fid `elem` cofFids
                  _ <- forkIO $ do
                    -- Non-destructive, same as the folder-open path. The old
                    -- Map.insert REPLACED the bucket, so a Refresh with the root
                    -- open wiped every login-skeleton subfolder (including My
                    -- Outfits) and left the tree holding only loose items.
                    -- A failed read merges nothing and stays unfetched.
                    r <- fetchFolderMerge inv fetchCapUrl agentId fid fidUUID
                    atomicMod (invLoading inv) (Set.delete fid)
                    outfitsWitnessFor inv fid
                    -- Reconcile the authoritative COF snapshot.
                    when isCOFFid $ applyCofSync gs inv fid r
                  pure ()
                Nothing -> atomicMod (invLoading inv) (Set.delete fid)
            ) uniqueFids
      | eid == 13023 = do
          -- Cycle sort mode: 0 (Name) → 1 (Date) → 2 (Type) → 0
          modifyIORef' (invSortMode inv) (\m -> (m + 1) `mod` 3)
      | eid == 13025 = do
          -- Toggle sort direction
          modifyIORef' (invSortAsc inv) not
      | eid == 13024 = do
          -- Cycle type filter: All → Clothing → Objects → Textures → Scripts → Landmarks → Sounds → Animations → Bodyparts → All
          cur <- readIORef (invTypeFilter inv)
          let next = case cur of
                (-1) -> 5   -- Clothing
                5    -> 6   -- Objects
                6    -> 0   -- Textures
                0    -> 10  -- Scripts
                10   -> 3   -- Landmarks
                3    -> 1   -- Sounds
                1    -> 20  -- Animations
                20   -> 13  -- Bodyparts
                _    -> -1  -- All
          writeIORef (invTypeFilter inv) next
      -- Worn panel "Detach" buttons (10600-10699)
      | eid >= 10600 && eid < 10700 = do
          let idx = fromIntegral (eid - 10600) :: Int
          wornState <- readIORef (invWornState inv)
          nodes <- readIORef (invNodes inv)
          index <- inventoryIndexOf inv nodes   -- [INV46] shared index (the one renderWorn drew from)
          let sorted = projectWornRows index wornState
          when (idx < length sorted) $ do
            let row = sorted !! idx
            -- Route by type: clothing -> COF-link removal, object -> silentDetach.
            takeOffWornIdAs RLVUser "A3" udpCfg inv (wrBaseItemId row)
            guiLog gs $ "[Worn] Detached " ++ wrName row
      -- Save outfit button (B1: 23000 -> 32000, WidgetIds.outfitSave; off Unified Search).
      -- The name is the box's live text (review F1): typed without Enter works.
      | eid == 32000 = do
          outfitName <- outfitNameBoxText
          saved <- saveNamedOutfit gs agentId inv outfitName
          when saved (clearOutfitNameBox gs)
      -- Open outfits panel (B1: 23001 -> 32001, WidgetIds.outfitOpen; was double-firing Unified Search search)
      | eid == 32001 = guiTogglePanel gs "Outfits"
      -- Outfit name input (B1: 23002 -> 32002, WidgetIds.outfitName)
      | eid == 32002 = pure ()  -- handled by TextChanged below
      -- Server outfit row buttons (WidgetIds): 32100+i Wear (REPLACE), 32200+i Delete
      -- (to Trash), 32300+i Add (ADD), 32400+i Update (save what is worn into it),
      -- 32500+i Rename (to the name box's text). i = the row's position in
      -- gsOutfitRowIds, which renderOutfits wrote for the frame that drew the button.
      | eid >= 32100 && eid < 32600 = do
          rows <- readIORef (gsOutfitRowIds gs)
          let (band, idx) = (fromIntegral (eid - 32100) :: Int) `divMod` 100
          case drop idx rows of
            [] -> guiLogWarn gs ("[Outfit] button " ++ show eid ++ ": no outfit row " ++ show idx ++ " this frame")
            (row : _) -> case band of
              0 -> wearServerOutfit gs udpCfg agentId inv BatchReplace row
              1 -> outfitWorker gs ("Not deleted: " ++ T.unpack (srvName row)) $
                     deleteServerOutfit gs udpCfg agentId inv row
              2 -> wearServerOutfit gs udpCfg agentId inv BatchAdd row
              3 -> outfitWorker gs ("Not saved: " ++ T.unpack (srvName row)) $
                     saveServerOutfit gs agentId inv (Right (srvFolderId row)) (T.unpack (srvName row))
              _ -> do
                newName <- outfitNameBoxText
                if T.null newName
                  then guiLog gs "[Outfit] Type the new name in the box at the top first"
                  else do
                    clearOutfitNameBox gs
                    outfitWorker gs ("Not renamed: " ++ T.unpack (srvName row)) $
                      renameServerOutfit gs udpCfg agentId inv row (T.unpack newName)
      -- (W4 c: the old folder-menu trigger 13100-13199 matched folders by
      -- "13100 + hash mod 100", so two folders could share an id. Nothing emits it;
      -- the folder menu opens from the exact-id right-click below.)
      -- Rename (from item or folder context menu)
      | eid == 13026 = do
          ctx <- readIORef (invContextMenu inv)
          case ctx of
            Just (InvEntryItem {ieName = name, ieItemId = iid}) -> do
              writeIORef (invRenaming inv) (Just (iid, T.pack name, False))
              -- Seed the engine-side persistent buffer (13058 % 16) so the
              -- InputText renders pre-populated with the current name. The
              -- InputText UICmd's text payload is only a label; the engine
              -- ignores it for the persistent buffer (see the landmark rename,
              -- EventHandlers.hs:1238). Without this the box shows stale/empty
              -- text and the apply read can miss the name.
              setInputBuf 13058 name
              closeCtxMenu
            Just (InvEntryFolder {ieName = name, ieFolderId = fid}) -> do
              writeIORef (invRenaming inv) (Just (fid, T.pack name, True))
              setInputBuf 13058 name
              closeCtxMenu
            _ -> pure ()
      -- Confirm rename (OK). Enter in the rename box applies it the same way (c4, commitRename).
      | eid == 13027 = commitRename
      -- Cancel rename
      | eid == 13028 = do
          writeIORef (invRenaming inv) Nothing
          setInputBuf 13058 ""
      -- Delete folder
      | eid == 13029 = do
          ctx <- readIORef (invContextMenu inv)
          trashId <- readIORef (invTrashFolderId inv)
          case ctx of
            Just entry@(InvEntryFolder {})
              -- Delete = move the folder to Trash: the UDP UpdateInventoryFolder with
              -- ParentID = Trash (no move cap is granted), keeping its name and type.
              -- W4: guarded (system folders, worn contents, the Library) and no
              -- local edit; the re-read of both folders shows where it is.
              | isNull trashId -> guiLog gs "[Inventory] Not deleted: the Trash folder isn't known; nothing changed"
              | otherwise -> moveInvEntries gs udpCfg agentId inv ToTrash [entry] (uuidToString trashId)
            _ -> pure ()
          closeCtxMenu
      -- W4 Move, step 1: Cut (item or folder menu) remembers the entry.
      | eid == 13034 = do
          ctx <- readIORef (invContextMenu inv)
          case ctx of
            Just entry -> do
              writeIORef (invEClipboard enh) (Just (invEntryId entry, True))
              guiLog gs ("[Inventory] Cut: " ++ ieName entry ++ ". Right-click a folder and choose Paste here")
            Nothing -> pure ()
          closeCtxMenu
      -- W4 Move, step 2: Paste here (folder menu) moves the cut entry into that folder.
      | eid == 13035 = do
          ctx <- readIORef (invContextMenu inv)
          clip <- readIORef (invEClipboard enh)
          nodes <- readIORef (invNodes inv)
          -- [LIB] a Library item on the clipboard (its Copy) is COPIED into this folder, never moved.
          libClip <- maybe (pure Nothing) (Lib.libFindItem lib . fst) clip
          case (ctx, clip) of
            (Just (InvEntryFolder fName fid ftype), Just _) | Just libE <- libClip ->
              if ftype == 46 || ftype == 14
                then libSay "Not copied: pick one of your own folders (not Current Outfit or Trash)"
                else do
                  writeIORef (invEClipboard enh) Nothing
                  libCopyInto libE fid fName
            (Just (InvEntryFolder fName fid _), Just (uuid, _)) ->
              case [ e | es <- Map.elems nodes, e <- es, invEntryId e == uuid ] of
                (entry : _) -> do
                  writeIORef (invEClipboard enh) Nothing
                  moveInvEntries gs udpCfg agentId inv (ToFolder fName) [entry] fid
                [] -> do
                  writeIORef (invEClipboard enh) Nothing
                  guiLog gs "[Inventory] Not moved: what you cut is no longer in your inventory"
            _ -> pure ()
          closeCtxMenu
      -- New subfolder in selected folder
      | eid == 13031 = do
          ctx <- readIORef (invFolderCtx inv)
          case ctx of
            Just parentEntry -> do
              let parentFolderId = ieFolderId parentEntry
              case uuidFromString parentFolderId of
                Just parentUUID -> do
                  case Map.lookup "CreateInventoryCategory" caps of
                    Just capUrl -> do
                      _ <- forkIO $ do
                        result <- createInventoryCategory capUrl agentId parentUUID "New Folder" (-1)
                        case result of
                          Just newFolderId -> do
                            let newEntry = InvEntryFolder "New Folder" (uuidToString newFolderId) (-1)
                            noteNotComing inv [uuidToString newFolderId]
                            insertNodesStrict inv parentFolderId [newEntry]  -- B2: strict on write
                            guiLog gs "[Inventory] Created new folder"
                          Nothing -> guiLogWarn gs "[Inventory] Failed to create folder"
                      pure ()
                    Nothing -> guiLogWarn gs "[Inventory] Could not make the folder: this region does not offer that right now"
                Nothing -> pure ()
            _ -> pure ()
          writeIORef (invFolderCtx inv) Nothing
      -- Close folder context menu
      | eid == 13030 = closeCtxMenu
      -- Give window: Cancel
      | eid == 13040 = writeIORef (invGivePending inv) Nothing
      -- Give window: a person (13041-13139). Picks them for the question; nothing is sent.
      | eid >= 13041 && eid <= 13139 =
          modifyIORef' (invGivePending inv) (fmap (givePick (fromIntegral (eid - 13041))))
      -- Give window: "Give", the answer to the question. The item and the person it named, both by id;
      -- the item is looked up again first (it may have moved, been given or put on in the meantime).
      | eid == 13039 = do
          pending <- readIORef (invGivePending inv)
          names <- readIORef (gsNameCache gs)
          nodes <- readIORef (invNodes inv)
          index <- inventoryIndexOf inv nodes   -- [INV46] shared index
          worn <- readIORef (invWornState inv)
          case pending of
            Just gp | Just who <- gpChosen gp, Just person <- giveName names who -> do
              writeIORef (invGivePending inv) Nothing
              let asked = gpItem gp
              case itemGive index worn <$> lookupInventoryItem index (ieItemId asked) of
                Just (GiveAsk item noCopy)
                  | noCopy == gpNoCopy gp
                  , Just targetUUID <- uuidFromString (fst who)
                  , Just itemUUID <- uuidFromString (ieItemId item) -> do
                      -- Send inventory offer (IM dialog 4 = IM_INVENTORY_OFFERED, ID = itemUUID).
                      -- A6 (alpha 11-10): the bucket is the asset type byte + the item's 16-byte id
                      -- (public protocol); it carried the type byte only. It is an OFFER: the
                      -- other person still has to accept, so the log says "Offered".
                      sendInstantMessageBucket udpCfg targetUUID itemUUID (firstName ++ " " ++ lastN) (ieName item) 4
                        (fromIntegral (ieAssetType item) : BS.unpack (uuidBytes itemUUID))
                      guiLog gs $ "[Inventory] Offered '" ++ ieName item ++ "' to " ++ person
                      -- A no-copy item leaves the list only when the server's own listing says so: its
                      -- folder, Trash and Lost and Found (type 16) are read again now and at the answer.
                      when noCopy $ do
                        trashId <- readIORef (invTrashFolderId inv)
                        noteNoCopyOffer (uuidToString targetUUID)
                          (maybe id (:) (Map.lookup (ieItemId item) (parentMap nodes))
                             ([ uuidToString trashId | not (isNull trashId) ]
                              ++ [ f | es <- Map.elems nodes, InvEntryFolder _ f 16 <- es ]))
                Just (GiveRefuse why) -> notGiven gs (ieName asked) why
                _ -> notGiven gs (ieName asked) "it changed since you picked it, or it isn't in your inventory any more"
            _ -> pure ()   -- nobody picked, or their name isn't known yet: the window shows no "Give" then
      -- View switcher buttons (14302-14304)
      | eid == 14302 = invEnhSetActiveTab enh 0  -- Browse
      | eid == 14303 = invEnhSetActiveTab enh 1  -- Recent
      | eid == 14304 = do
          -- Switch to Worn tab and auto-fetch COF to populate worn items
          invEnhSetActiveTab enh 2
          wornState <- readIORef (invWornState inv)
          when (wornStateNull wornState && not (null fetchCapUrl)) $ do
            nodes <- readIORef (invNodes inv)
            let cofFids = [ efid | entries <- Map.elems nodes
                          , InvEntryFolder _ efid 46 <- entries ]
            mapM_ (\fid -> do
              fetched <- readIORef (invFetched inv)
              unless (Set.member fid fetched) $ do
                loading <- readIORef (invLoading inv)
                unless (Set.member fid loading) $ do
                  atomicMod (invLoading inv) (Set.insert fid)
                  case uuidFromString fid of
                    Just fidUUID -> do
                      _ <- forkIO $ do
                        r <- fetchFolderMerge inv fetchCapUrl agentId fid fidUUID
                        atomicMod (invLoading inv) (Set.delete fid)
                        applyCofSync gs inv fid r
                      pure ()
                    Nothing -> atomicMod (invLoading inv) (Set.delete fid)
              ) cofFids
      | eid == 14305 = invEnhSetActiveTab enh 3  -- Search
      -- Received tab (14306), its window cycle 3 -> 14 -> 30 d (14307) and "include mine" (14308)
      | eid == 14306 = invEnhSetActiveTab enh 4
      | eid == 14307 = modifyIORef' (invEReceivedDays enh) (\d -> if d == 3 then 14 else if d == 14 then 30 else 3)
      | eid == 14308 = modifyIORef' (invEReceivedMine enh) not
      -- (W4 c: the old multi-select 14000-14099, drag 14100-14199 and drop
      -- 14200-14299 handlers matched entries by "base + hash mod 100": two entries
      -- could share an id, and nothing in the GUI emits these ids. 14000-14099 also
      -- caught the Mesh Upload panel's own buttons (14002 Load, 14003 Browse) and
      -- multi-selected a random inventory item. They are gone; Move is Cut +
      -- Paste here on the context menus, by exact entry.)
      -- Cancel drag (14300)
      | eid == 14300 = invEnhCancelDrag enh
      -- Clear multi-select (14301)
      | eid == 14301 = invEnhClearMultiSel enh
      -- (W4: the selection bar's Copy / Cut / Paste 14310-14312 are gone with the
      -- bar's only feed, the hash handlers above; Cut / Paste here 13034 / 13035 on
      -- the context menus replace them.)
      -- Batch delete multi-selected (14320): each entry through the guarded move
      -- to Trash (items and folders split inside 'moveInvEntries').
      | eid == 14320 = do
          sel <- readIORef (invEMultiSelected enh)
          trashId <- readIORef (invTrashFolderId inv)
          nodes <- readIORef (invNodes inv)
          let entries = Map.elems (Map.fromList [ (invEntryId e, e) | es <- Map.elems nodes, e <- es
                                                                    , Set.member (invEntryId e) sel ])
          unless (isNull trashId || null entries) $
            moveInvEntries gs udpCfg agentId inv ToTrash entries (uuidToString trashId)
          invEnhClearMultiSel enh
      -- Batch wear multi-selected (14321)
      | eid == 14321 = do
          sel <- readIORef (invEMultiSelected enh)
          nodes <- readIORef (invNodes inv)
          let selItems = [ e
                         | children <- Map.elems nodes
                         , e@InvEntryItem {ieItemId = iid} <- children
                         , Set.member iid sel ]
          unless (null selItems) $ do
            wearSelected udpCfg agentId inv selItems
            guiLog gs $ "[Inventory] Wearing " ++ show (length selItems) ++ " items"
          invEnhClearMultiSel enh
      -- Batch detach multi-selected (14322)
      | eid == 14322 = do
          sel <- readIORef (invEMultiSelected enh)
          let uuids = Set.toList sel
          -- Route each by type: clothing -> COF-link removal, object -> silentDetach.
          mapM_ (takeOffWornIdAs RLVUser "A4" udpCfg inv) uuids
          guiLog gs $ "[Inventory] Detached " ++ show (length uuids) ++ " items"
          invEnhClearMultiSel enh
      -- B1: "Clear recent items" — relocated here as a guard. It was a dead
      -- standalone `ButtonClicked 10800` clause below, shadowed by this otherwise
      -- (which matches every ButtonClicked), so the button never fired.
      | eid == 10800 = writeIORef (invRecentItems inv) Seq.empty
      | otherwise = pure ()
    -- Rename text input (13058 — dedicated id; 3009 was shared with the Console
    -- search box and clobbered the rename buffer when the Console was open).
    handleInvEvent _ _ (TextChanged 13058) = do
      text <- getLastInputText
      modifyIORef' (invRenaming inv) $ fmap (\(uuid, _, isF) -> (uuid, T.pack text, isF))
      -- c4: Enter fires this (EnterReturnsTrue): apply the rename, as OK does.
      commitRename
    -- Outfit name text input (B1: 23002 -> 32002, WidgetIds.outfitName). The
    -- engine blanks the box on Enter: put the name back (review F1), so the box
    -- shows what Save / Rename will use.
    handleInvEvent _ _ (TextChanged 32002) = do
      text <- getLastInputText
      setInputBuf 32002 text
      writeIORef (gsOutfitNameInput gs) (T.pack text)
    -- Right-click on inventory items: open context menu at mouse position
    handleInvEvent actionFrame' _ (ButtonRightClicked eid mx my)
      | Just (InventoryItemAction iid) <- lookupInventoryAction actionFrame' eid = do
          nodes <- readIORef (invNodes inv)
          index <- inventoryIndexOf inv nodes   -- [INV46] shared index
          case lookupInventoryItem index iid of
            Just entry -> do
              writeIORef (invContextMenu inv) (Just entry)
              writeIORef (gsInvContextMenu gs) (Just entry)  -- INV-1: right-click must set the GUIState ref too, else render wipes the menu next frame
              writeIORef (invCtxMenuPos inv) (mx, my)
            Nothing -> guiLogWarn gs $ "[InventoryIdentity] registered item vanished before right-click: " ++ iid
      | Just (InventoryFolderAction fid) <- lookupInventoryAction actionFrame' eid = do
          -- Exact right-click on folder: open folder context menu at mouse position.
          nodes <- readIORef (invNodes inv)
          let folderMatches =
                [ entry
                | entries <- Map.elems nodes
                , entry@InvEntryFolder{ieFolderId = candidate} <- entries
                , candidate == fid
                ]
          case folderMatches of
            (entry:_) -> do
              writeIORef (invContextMenu inv) (Just entry)
              writeIORef (gsInvContextMenu gs) (Just entry)  -- INV-1: folder right-click must set the GUIState ref too
              writeIORef (invFolderCtx inv) (Just entry)  -- INV-4: "New Folder" (13031) reads invFolderCtx; set it on folder right-click
              writeIORef (invCtxMenuPos inv) (mx, my)
            [] -> guiLogWarn gs $ "[InventoryIdentity] registered folder vanished before right-click: " ++ fid
      -- [LIB] right-click on a Library item row: its menu at the mouse (v1 has no Library folder menu).
      | inLibRows (fromIntegral eid) = do
          rows <- readIORef (Lib.lsRows lib)
          case Map.lookup (fromIntegral eid - W.libRowBase) rows of
            Just e@InvEntryItem{} -> openLibMenu e (mx, my)
            _ -> pure ()
      | otherwise = pure ()
    handleInvEvent _ _ _ = pure ()
    -- (W4: findParentOf / findEntry' / findFolderEntry' went with the optimistic
    -- local edits; every write now re-reads the folders it touched.)

-- | Send DetachAttachmentIntoInv without touching stdout (avoids pipe deadlock).
{-# INLINE silentDetach #-}
silentDetach :: UdpConfig -> LLUUID -> IO ()
silentDetach cfg itemId = do
  s <- nextSeq cfg  -- B2 H1: atomic seq bump (was racy readIORef+writeIORef)
  let body = [0xFF, 0xFF, 0x01, 0x8D]  -- Low #397
          ++ BS.unpack (uuidBytes (ucAgentId cfg))
          ++ BS.unpack (uuidBytes itemId)
      raw = BS.pack $ [LL_RELIABLE_FLAG]
          ++ packU32BE' s ++ [0] ++ body
      encoded = setZeroCodingFlag (zeroCodeEncode raw)
  sock_ <- readIORef (ucSocketRef cfg)
  -- udpSendSafe stays silent on success; only the throttled error path logs.
  _ <- udpSendSafe "silentDetach" sock_ encoded
  pure ()

-- | Detach a worn attachment by its OBJECT root fullID (HUD context menu
-- "Detach"): reverse the item→object bridge, then take it off through
-- 'takeOffWornId' — detach + synthetic expiry + COF-link removal, so the detach
-- survives relog (detach-only came back on the next login). False = no bridge
-- entry for that root (the AttachItemID NameValue never arrived for it) —
-- caller should surface that, not silently no-op.
detachByObjectFullId :: UdpConfig -> InventoryState -> LLUUID -> IO Bool
detachByObjectFullId cfg inv objId = do
  mItem <- lookupAttachItemByObject objId
  case mItem of
    Nothing -> pure False
    Just itemId -> do
      takeOffWornIdAs RLVUser "A5" cfg inv (uuidToString itemId)
      pure True

-- | Send RezMultipleAttachmentsFromInv without touching stdout. AttachmentPt 0
-- (the object's default point) with no Add flag: it REPLACES what is there.
{-# INLINE silentWear #-}
silentWear :: UdpConfig -> LLUUID -> LLUUID -> IO ()
silentWear cfg agId itemId = silentWearPt cfg agId itemId 0

-- | 'silentWear' with the Add flag (0x80) on the default point: the object joins
-- whatever is already attached there instead of knocking it off — the same flag
-- the login COF re-rez sets (AttachmentRez.hs).
{-# INLINE silentWearAdd #-}
silentWearAdd :: UdpConfig -> LLUUID -> LLUUID -> IO ()
silentWearAdd cfg agId itemId = silentWearPt cfg agId itemId 0x80

{-# INLINE silentWearPt #-}
silentWearPt :: UdpConfig -> LLUUID -> LLUUID -> Word8 -> IO ()
silentWearPt cfg agId itemId attachPt = do
  s <- nextSeq cfg  -- B2 H1: atomic seq bump (was racy readIORef+writeIORef)
  let nameB = [0 :: Word8]  -- empty name (null terminator)
      descB = [0 :: Word8]  -- empty desc
      body = [0xFF, 0xFF, 0x01, 0x8C]  -- Low #396
          ++ BS.unpack (uuidBytes (ucAgentId cfg))
          ++ BS.unpack (uuidBytes (ucSessionId cfg))
          ++ BS.unpack (uuidBytes nullUUID)  -- CompoundMsgID
          ++ [1]   -- TotalObjects
          ++ [0]   -- FirstDetachAll = FALSE
          ++ [1]   -- ObjectData block count = 1
          ++ BS.unpack (uuidBytes itemId)
          ++ BS.unpack (uuidBytes agId)
          ++ [attachPt]   -- AttachmentPt (0 = default point; | 0x80 = Add)
          ++ packU32LE' 0 ++ packU32LE' 0 ++ packU32LE' 0 ++ packU32LE' 0  -- flags/masks
          ++ [fromIntegral (length nameB)] ++ nameB
          ++ [fromIntegral (length descB)] ++ descB
      raw = BS.pack $ [LL_RELIABLE_FLAG]
          ++ packU32BE' s ++ [0] ++ body
      encoded = setZeroCodingFlag (zeroCodeEncode raw)
  sock_ <- readIORef (ucSocketRef cfg)
  _ <- udpSendSafe "silentWear" sock_ encoded
  pure ()

-- ================================================================
-- Outfits W1: the COF writer. Wearing writes a Current-Outfit-Folder LINK over
-- InventoryAPIv3 (Viewer.CofWriter); a wearable change then asks the server to
-- rebake. Measured 10-21/10-22: none of our wear paths reached the COF and the
-- sim adds no link by itself, so clothing never reached the bake and worn items
-- were missing from the COF (and our Worn panel) after relog. Without the
-- InventoryAPIv3 cap (replay, another grid) behaviour is what it was.
-- ================================================================

-- | How an inventory Wear action asked for the item.
data WearAs = WearWearable | WearObject !Bool  -- ^ object; True = Add (keep what is on the point)

-- | Wear one inventory entry (an item, or a link row pointing at one: the COF
-- link then targets the BASE item, never the link).
--   clothing  -> COF link + rebake. No attach message: it does nothing for
--                clothing (T1 10-21 and 10-22: no link, nothing changed).
--   object    -> the attach message (Wear replaces the point, Add keeps it) + COF link.
--   body part -> REPLACES its slot's COF link (one of each) + rebake ('bodyPartWear').
-- Only an object is marked worn here (its attach message went out). A wearable
-- reaches the worn state from the server's COF ('cofResync' after the write), so
-- a refused, failed or skipped wear leaves the GUI as it was (nit 3: a refused
-- body part showed 2 worn in one slot).
-- RLV B1: every branch asks the lock gate first (@label@ = the entry point).
-- B2: the item flags name the layer / the object's stored point; where they
-- name none, a replace that could knock off a locked attachment still goes
-- out as an ADD ('rlvGateAttachAt').
-- What our own list says is worn decides nothing here. It can be old, for one after a
-- read that failed, and then Wear did nothing. The read of the COF right before the
-- write decides ('cofAddPlan', 'planBodyPartWear').
wearEntryAs :: T.Text -> UdpConfig -> LLUUID -> InventoryState -> WearAs -> InvEntry -> IO ()
wearEntryAs label cfg agId inv how entry@InvEntryItem{ ieItemId = iid, ieAssetType = at, ieAssetId = aid } = do
  nodes <- readIORef (invNodes inv)
  gate <- readIORef (invRlvGate inv)
  index <- inventoryIndexOf inv nodes   -- [INV46] shared index
  let isLink = at == 24 && not (null aid)
      wearId = wearTargetId entry
      target = if isLink then lookupInventoryItem index aid else Just entry
      name = maybe (ieName entry) ieName target
  case uuidFromString wearId of
    Nothing -> pure ()
    Just u -> case how of
      WearObject addMode -> do
        -- B2: the item flags name the stored point; it is sent only while an
        -- attachment lock is live ('rlvGateAttachAt'), else 0 as before.
        how' <- rlvGateAttachAt gate RLVUser label (rlvItemPoint (invEntryFlags target)) (not addMode)
        case how' of
          Nothing -> pure ()
          Just (rep, pt) -> do
            wish <- wishFor [u]
            silentWearPt cfg agId u (fromIntegral pt .|. (if rep then 0 else 0x80))
            cofLinkAsync inv agId u (maybe 6 ieInvType target) name False
            guiMarkWorn inv iid
            when rep $ forM_ gate $ \g -> unlinkPushedOff cfg inv agId u wish (rgWorn g)
      WearWearable -> case ieAssetType <$> target of
        Just 5 -> do
              ok <- rlvGateOutfit gate RLVUser label True (rlvItemLayer 5 (invEntryFlags target))
              when ok $ cofLinkAsync inv agId u (maybe 18 ieInvType target) name True
        Just 13 -> do
          -- a body part REPLACES its slot (the same type): a take-off and a wear. Also when it is linked already:
          -- another part can still be linked beside it.
          let layer = rlvItemLayer 13 (invEntryFlags target)
          okAdd <- rlvGateOutfit gate RLVUser label True layer
          ok <- if okAdd then rlvGateOutfit gate RLVUser label False layer else pure False
          when ok $ bodyPartWear cfg agId inv u name
        _ -> cofwLog ("wear " ++ take 8 wearId ++ ": target type unknown, not linked")
wearEntryAs _ _ _ _ _ _ = pure ()  -- folder entry: nothing to wear

-- | What was seen on us in this session and what was asked for ('unlinkPushedOff'): the number of
-- wishes, the last wish for each item, and the point each item was last seen on.
data WearMemory = WearMemory { wmWishes :: !Int, wmWished :: !(Map.Map T.Text Int), wmSeen :: !(Map.Map T.Text Int) }

{-# NOINLINE wearMemory #-}
wearMemory :: IORef WearMemory
wearMemory = unsafePerformIO (newIORef (WearMemory 0 Map.empty Map.empty))

itemText :: LLUUID -> T.Text
itemText = rlvUuidText . T.pack . uuidToString

-- | Somebody wants these items on. The answer is the number of this wish.
wishFor :: [LLUUID] -> IO Int
wishFor items = atomicModifyIORef' wearMemory $ \m ->
  let n = wmWishes m + 1
  in (m { wmWishes = n, wmWished = foldl' (\w i -> Map.insert (itemText i) n w) (wmWished m) items }, n)

-- | The new object, the points things were seen on, what is on us now: the items that were on the
-- point of the new object and are on us no more, and whether another thing is still on that point.
-- Nothing as long as the new object is not on us, its point is not known (0), or an object is on
-- that point of which we do not know the item: that can be one of those that seem to be gone.
pushedOff :: T.Text -> Map.Map T.Text Int -> [RLVWornAtt] -> Maybe ([T.Text], Bool)
pushedOff new seen now = case [ p | RLVWornAtt{ rwaItem = i, rwaPoint = Just p } <- now, i == new, p > 0 ] of
  p : _ | not (any (\a -> rwaPoint a == Just p && T.null (rwaItem a)) now) ->
    Just ( [ i | (i, q) <- Map.toList seen, q == p, i /= new, i `notElem` map rwaItem now ]
         , any (\a -> rwaPoint a == Just p && rwaItem a /= new) now )
  _ -> Nothing

-- | Wear puts an object in the place of what is on its point. The simulator takes the old object off
-- us, but nobody took its link out of the Current Outfit, and the login puts on everything that is
-- linked there: the old hair came back beside the new one. So look once a second until the new object
-- is on us and two looks say the same. Then the links go of what was seen on that point before, is on
-- us no more, and was not asked for again since this click (@wish@). When the new object is not seen
-- within 20 seconds, or after a teleport (what is missing then may only be late), every link stays.
unlinkPushedOff :: UdpConfig -> InventoryState -> LLUUID -> LLUUID -> Int -> IO [RLVWornAtt] -> IO ()
unlinkPushedOff cfg inv agId new wish onUs = void $ forkIO $ do
  region <- readIORef (invAisCapUrl inv)
  sock <- readIORef (ucSocketRef cfg)
  let -- Asked after every look. The objects of the next region come through its own socket. That is
      -- put in before the first of them ('resetForTeleport'), the new addresses only seconds later.
      moved = (\s r -> s /= sock || r /= region) <$> readIORef (ucSocketRef cfg) <*> readIORef (invAisCapUrl inv)
      look = do
        now <- onUs
        seen <- atomicModifyIORef' wearMemory $ \m ->
          let s = Map.union (Map.fromList [ (i, p) | RLVWornAtt{ rwaItem = i, rwaPoint = Just p } <- now, p > 0, not (T.null i) ]) (wmSeen m)
          in (m { wmSeen = s }, s)
        pure (pushedOff (itemText new) seen now)
      wait :: Int -> Maybe [T.Text] -> IO ()
      wait n earlier = do
        threadDelay 1000000
        found <- look
        away <- moved
        case found of
          _ | away -> said "a teleport came between, every link stays"
          Just (gone, more) | Just gone == earlier, not more || n >= 20 -> unless (null gone) (unlink gone)
          _ | n >= 20 -> said "not seen on us within 20 s, every link stays"
            | otherwise -> wait (n + 1) (fst <$> found)
      -- One hold of the lock: a Wear of the same item that comes later finds its link gone and makes a new one.
      -- The wait for the lock can be long, so look once more: what is on us again (a script can do that, and it leaves
      -- no wish) keeps its link.
      unlink gone = withCofWrite $ do
        still <- maybe [] fst <$> look
        away <- moved
        fetchCap <- readIORef (invFetchCapUrl inv)
        mCof <- readIORef (invCofFolderId inv)
        wished <- wmWished <$> readIORef wearMemory
        let goes i = not away && i `elem` gone && i `elem` still && maybe True (<= wish) (Map.lookup i wished)
        forM_ (mCof >>= uuidFromString) $ \cof -> do
          fresh <- fetchInventoryFolderR fetchCap agId cof agId True
          let links = [ crLink c | Right (_, items) <- [fresh], c <- cofRecords cof items, goes (itemText (crTarget c)) ]
          forM_ links $ \l -> do
            said ("it took the place of another object, the link " ++ take 8 (uuidToString l) ++ " goes")
            aisRemoveCofLink region fetchCap agId cof l
          unless (null links) $ cofResync inv agId cof
      said what = cofwLog ("wear " ++ take 8 (uuidToString new) ++ ": " ++ what)
  unless (null region) $ look >> wait 1 Nothing

-- | The id a Wear acts on: a link row (asset type 24) wears its BASE item, so
-- the COF never holds a link to a link; anything else wears itself.
wearTargetId :: InvEntry -> String
wearTargetId InvEntryItem{ ieItemId = iid, ieAssetType = at, ieAssetId = aid }
  | at == 24 && not (null aid) = aid
  | otherwise = iid
wearTargetId InvEntryFolder{ ieFolderId = f } = f

-- | RLV B2: an entry's item flags (0 = none known: a folder, or no entry). The
-- lock checks read the layer / stored point from them ('rlvItemLayer',
-- 'rlvItemPoint'); 0 keeps the B1 conservative path.
invEntryFlags :: Maybe InvEntry -> Int
invEntryFlags (Just InvEntryItem{ ieFlags = f }) = f
invEntryFlags _                                  = 0

-- | RLV B2: the flags of the item a Wear of this id acts on (a link row reads
-- its BASE item, as 'wearTargetId' wears it). 0 when either is not in the index.
rlvTargetFlags :: InventoryIndex -> String -> Int -> String -> Int
rlvTargetFlags index iid at aid
  | at == 24 && not (null aid) = invEntryFlags (lookupInventoryItem index aid)
  | otherwise                  = invEntryFlags (lookupInventoryItem index iid)

-- | Fork: link one item into the COF, rebake when asked, then re-read the COF
-- into the worn state (the new link's id is what Take Off removes later).
-- FU3: under the lock, the COF is read fresh first ('cofAddPlan'), as every
-- delete already does. Two quick Wears of one item added two links: the click
-- checked our worn state, which lags the server. A target the COF already links
-- is not added again; a failed read writes nothing.
cofLinkAsync :: InventoryState -> LLUUID -> LLUUID -> Int -> String -> Bool -> IO ()
cofLinkAsync inv agId target invT name rebake = do
  ais <- readIORef (invAisCapUrl inv)
  mCof <- readIORef (invCofFolderId inv)
  case mCof >>= uuidFromString of
    Just cof | not (null ais) -> void $ forkIO $ withCofWrite $ do
      fetchCap <- readIORef (invFetchCapUrl inv)
      fresh <- if null fetchCap then pure (Left "no fetch cap")
               else fetchInventoryFolderR fetchCap agId cof agId True
      case cofAddPlan cof target (snd <$> fresh) of
        RefuseUnread why -> cofwLog ("refuse add " ++ tid ++ ": the COF could not be read (" ++ why ++ ")")
        SkipLinked -> do
          cofwLog ("add " ++ tid ++ ": already linked in the COF (fresh read)")
          cofResync inv agId cof
        AddLink -> do
          r <- aisAddLink ais cof target invT name
          case r of
            Left _ -> pure ()
            Right (_, ver) -> do
              when rebake $ cofRebake inv agId cof ver
              cofResync inv agId cof
    _ -> cofwLog ("add " ++ tid ++ " skipped: no InventoryAPIv3 cap or COF id yet")
  where
    tid = take 8 (uuidToString target)

-- | Outfits W2: wear a body part = REPLACE its slot (shape, skin, hair, eyes are
-- one of each). Forked, under the COF lock: read the item and the COF fresh
-- (the slot comes from the server's records, not our tree), link the new part
-- FIRST, re-read, then delete the slot's old link(s) through the guarded
-- delete, then one rebake. The COF can hold two links of the slot for a moment,
-- never none. Without the InventoryAPIv3 cap: the attach message, as before.
bodyPartWear :: UdpConfig -> LLUUID -> InventoryState -> LLUUID -> String -> IO ()
bodyPartWear cfg agId inv target name = do
  ais <- readIORef (invAisCapUrl inv)
  fetchCap <- readIORef (invFetchCapUrl inv)
  mCof <- readIORef (invCofFolderId inv)
  nodes <- readIORef (invNodes inv)
  let tid = uuidToString target
      homes = [ p | (p, es) <- Map.toList nodes
                  , InvEntryItem{ieItemId = i, ieAssetType = at} <- es, i == tid, at /= 24 ]
  case mCof >>= uuidFromString of
    Just cof | not (null ais), not (null fetchCap) -> void $ forkIO $ withCofWrite $ do
      mItem <- freshItem fetchCap agId target homes
      case mItem of
        Nothing -> cofwLog ("refuse wear " ++ take 8 tid ++ ": not found by a fresh read of its folder ("
                            ++ show (length homes) ++ " known)")
        Just it -> void $ bodyPartWearLocked inv agId ais fetchCap cof it name
    _ -> do
      silentWear cfg agId target
      guiMarkWorn inv tid
      cofwLog ("wear " ++ take 8 tid ++ ": body part, attach message only (no InventoryAPIv3 cap or COF id yet)")

-- | The part of 'bodyPartWear' under the COF lock, on the calling thread, for an item whose own record was just read.
-- A shape saved in "My avatar" is put on with it too. Left = nothing was linked, and why. A failed read of the COF
-- writes nothing, as in 'cofLinkAsync'. "Already worn" is only true when the slot has no other link: a part that an
-- earlier try left there comes off now. Until 12-22 one lost answer left two shapes in the outfit, and no Wear and no
-- save got out of that again.
bodyPartWearLocked :: InventoryState -> LLUUID -> String -> String -> LLUUID -> Inv.InventoryItem -> String -> IO (Either String ())
bodyPartWearLocked inv agId ais fetchCap cof it name = do
  fresh <- fetchInventoryFolderR fetchCap agId cof agId True
  case fresh >>= \(_, recs) -> planBodyPartWear cof recs it of
    Left why
      | why == "already worn", Just slot <- bodyPartSlot it, let recs = either (const []) snd fresh
      , Right (_ : _) <- bodyPartOldLinks cof recs target slot -> alone slot recs Nothing
      | why == "already worn" -> do
          -- the server has it and our worn state did not: catch up
          cofwLog ("wear " ++ tid ++ ": already linked in the COF")
          cofResync inv agId cof
          pure (Right ())
      | otherwise -> cofwLog ("refuse wear " ++ tid ++ ": " ++ why) >> pure (Left why)
    Right (slot, missing) -> do
      forM_ missing $ \m ->
        cofwLog ("warn missing slot " ++ slotName m ++ " (wearing " ++ slotName slot ++ " " ++ tid ++ ")")
      r <- aisAddLink ais cof target (if Inv.iiInvType it > 0 then Inv.iiInvType it else 18) name
      -- The answer can be lost although the link is there: the COF decides.
      (missed, recs2) <- readUntilLinked fetchCap agId cof [target] (either (const [0, 4]) (const [0, 2, 4]) r)
                                         (either (const []) snd fresh)
      case r of
        Left why | isJust missed -> pure (Left why)
        _ -> alone slot recs2 (either (const Nothing) snd r)
  where
    -- The slot's other links come off once this read of the COF shows the new one; then one bake.
    alone slot recs addVer = do
      ver <- case bodyPartOldLinks cof recs target slot of
        Left why -> cofwLog (slotName slot ++ ": old link kept, " ++ why) >> pure addVer
        Right olds -> do
          cofwLog (slotName slot ++ " replace " ++ tid ++ ": " ++ show (length olds) ++ " old link(s) "
                   ++ unwords (map (take 8 . uuidToString) olds))
          foldM (\v o -> do
                   d <- aisRemoveCofLink ais fetchCap agId cof o
                   pure (case d of { DelOk v' -> maybe v Just v'; _ -> v }))
                addVer olds
      cofRebake inv agId cof ver
      cofResync inv agId cof
      pure (Right ())
    target = Inv.iiItemId it
    tid = take 8 (uuidToString target)

-- | One item's own record, read fresh (FetchInventoryDescendents2) from the
-- folder(s) our tree has it in. Nothing when no fresh read lists it there.
freshItem :: String -> LLUUID -> LLUUID -> [String] -> IO (Maybe Inv.InventoryItem)
freshItem fetchCap agId itemId = go
  where
    go [] = pure Nothing
    go (h : hs) = case uuidFromString h of
      Nothing -> go hs
      Just hu -> do
        (_, items) <- fetchInventoryFolder fetchCap agId hu agId True
        case [ it | it <- items, Inv.iiItemId it == itemId, Inv.iiParentId it == hu ] of
          (it : _) -> pure (Just it)
          [] -> go hs

-- | Remove one COF link: the guarded AISv3 delete when the cap is granted (then a
-- rebake for a wearable, then a COF re-read). A refused id is never sent by any
-- route. The UDP RemoveInventoryItem stays the route without the cap, and the
-- fallback when a guard-passed AIS delete fails.
removeCofLink :: UdpConfig -> InventoryState -> LLUUID -> Bool -> IO ()
removeCofLink cfg inv linkU rebake = do
  ais <- readIORef (invAisCapUrl inv)
  mCof <- readIORef (invCofFolderId inv)
  case mCof >>= uuidFromString of
    Just cof | not (null ais) -> void $ forkIO $ withCofWrite $ do
      fetchCap <- readIORef (invFetchCapUrl inv)
      r <- aisRemoveCofLink ais fetchCap (ucAgentId cfg) cof linkU
      case r of
        DelRefused -> pure ()
        DelFailed -> do
          cofwLog ("del " ++ take 8 (uuidToString linkU) ++ ": AIS failed, UDP remove instead")
          sendRemoveInventoryItem cfg [linkU]
        DelOk ver -> do
          when rebake $ cofRebake inv (ucAgentId cfg) cof ver
          cofResync inv (ucAgentId cfg) cof
    _ -> sendRemoveInventoryItem cfg [linkU]

-- | Ask the server to rebake from the COF. The version comes from a fresh
-- FetchInventoryDescendents2 of the COF (the server's view right now), else from
-- the AIS reply. One retry 2 s later when the server refuses it (the docs warn
-- the inventory and appearance services can briefly disagree).
-- W2: HELD (no appearance request at all) while the COF lacks a link for any
-- body-part slot ('cofOutfitMissing'); the link write that led here stands.
-- No FetchInventoryDescendents2 cap = no fresh read = held too, logged as such.
cofRebake :: InventoryState -> LLUUID -> LLUUID -> Maybe Int -> IO ()
cofRebake inv agId cof aisVer = do
  appCap <- readIORef (invAppearanceCapUrl inv)
  fetchCap <- readIORef (invFetchCapUrl inv)
  let fetchVer = if null fetchCap then pure Nothing else cofVersionViaFetch fetchCap agId cof
  (_, cofItems) <- if null fetchCap || null appCap then pure ([], []) else fetchInventoryFolder fetchCap agId cof agId True
  let missing = cofOutfitMissing cof cofItems
  if null appCap then cofwLog "rebake skipped: no UpdateAvatarAppearance cap"
  else if null fetchCap then cofwLog "rebake held: no fetch cap (the COF cannot be read)"
  else if not (null missing) then cofwLog ("rebake held: outfit missing " ++ unwords (map slotName missing))
  else do
    fetched <- fetchVer
    cofwLog ("version ais=" ++ maybe "?" show aisVer ++ " fetch=" ++ maybe "?" show fetched)
    case maybe aisVer Just fetched of
      Nothing -> cofwLog "rebake skipped: COF version unknown"
      Just v -> do
        r <- requestRebake appCap v
        case r of
          Right (False, expected) -> do
            threadDelay 2000000
            again <- fetchVer
            case maybe again Just expected of
              Just v' -> void (requestRebake appCap v')
              Nothing -> pure ()
          _ -> pure ()

-- | Re-read the server's COF into the worn state (FetchInventoryDescendents2).
cofResync :: InventoryState -> LLUUID -> LLUUID -> IO ()
cofResync inv agId cof = do
  fetchCap <- readIORef (invFetchCapUrl inv)
  cofWornSync inv fetchCap agId cof

-- ================================================================
-- W3: an outfit Load, or a multi-select Wear, as ONE batch: one COF read, one
-- POST for every new link, one rebake. Load wrote no COF link at all (its
-- clothing never reached the bake; its objects attached unlinked) and a
-- multi-select of N items made N rebakes.
-- ================================================================

-- | What a batch did, handed to the caller at its END (the Load result line).
data BatchOutcome
  = BatchRefused String      -- ^ a read failed: nothing was sent
  | BatchRan !Int !Int !Bool -- ^ (items the batch wears that the COF links at the end, items the plan
                             --   skipped, a write or the re-read failed partway: the rest was not sent)

-- | W3: wear BASE items as ONE batch. Forked; ONE COF lock hold:
--   1. one checked COF read + fresh reads of the body parts' folders (once each),
--   2. the pure plan ('planOutfitBatch'),
--   3. ONE POST with every new link, the COF read again until it shows them all
--      ('readUntilLinked'), the links to other outfits off ('aisUnnameOthers', for
--      an @outfit@, see 5), the deletes guarded on that read,
--   4. the detach / attach messages (only now: after the reads and the writes),
--   5. the link to the outfit itself ('aisNameOutfit'), when these are the things
--      of an @outfit@ (its folder and name) that is worn in place of all others,
--   6. ONE rebake if a wearable link changed, ONE resync.
-- A failed first read sends nothing at all, no attach or detach message either.
-- As long as one new link is missing nothing old comes off: what the person has
-- on stays whole. A write that fails stops the writes after it. The messages go
-- out for what was surely linked and unlinked, also then: a second try plans
-- only what is still missing, so they would never come (until 12-22 hair or a
-- mesh body stayed away until the next login). The rebake and the resync still
-- run, so the GUI shows the server's COF. Nothing is marked worn
-- here: the worn state comes from the resync. False = no InventoryAPIv3 cap,
-- fetch cap or COF id: nothing was done (the caller falls back).
outfitBatch :: T.Text -> UdpConfig -> LLUUID -> InventoryState -> BatchMode -> [BatchTarget] -> Maybe (LLUUID, String)
            -> (BatchOutcome -> IO ()) -> IO Bool
outfitBatch label cfg agId inv mode targets outfit done = do
  ais <- readIORef (invAisCapUrl inv)
  fetchCap <- readIORef (invFetchCapUrl inv)
  mCof <- readIORef (invCofFolderId inv)
  nodes <- readIORef (invNodes inv)
  let partIds = Set.fromList [ uuidToString (btId t) | t <- targets, btKind t == BkBodyPart ]
      homes = nub [ p | (p, es) <- Map.toList nodes
                      , InvEntryItem{ieItemId = i, ieAssetType = at} <- es, Set.member i partIds, at /= 24 ]
  case mCof >>= uuidFromString of
    Just cof | not (null ais), not (null fetchCap) -> do
      tCall <- getMonotonicTime
      void (wishFor (map btId targets))   -- an older Wear must not take the link of any of these ('unlinkPushedOff')
      void $ forkIO $ withCofWrite $ do
        tLock <- getMonotonicTime
        r1 <- Inv.fetchSettledFolderR fetchCap agId cof
        partsR <- either (pure . Left) (const (readFoldersR fetchCap agId homes)) r1
        case planOutfitBatch mode cof (snd <$> r1) partsR targets of
          Left why -> do
            cofwLog ("batch " ++ modeName ++ " refused: " ++ why ++ " (nothing sent)")
            held tCall tLock "refused, 0 writes, 0 messages, rebake 0"
            done (BatchRefused why)
          Right plan0 -> do
            let items1 = either (const []) snd r1
            -- RLV B1: drop every step a lock forbids before anything is written.
            gate <- readIORef (invRlvGate inv)
            ixB <- readIORef (invNodes inv) >>= inventoryIndexOf inv   -- [INV46] shared index
            let flagsOf u = invEntryFlags (lookupInventoryItem ixB (uuidToString u))
            plan1 <- rlvFilterBatch gate label cof flagsOf items1 (either (const []) id partsR) plan0
            -- An object that is linked already gets its attach message, too, when no object of it was seen on us: an
            -- earlier try can have ended between the link and the message.
            unseen <- filterM (fmap not . wornObjectHere)
                        [ i | i <- nub [ btId t | t <- targets, btKind t == BkObject ], i `elem` bpWanted plan0
                            , i `notElem` map btId (bpAdds plan0) ]
            (mayAttach, _) <- rlvGateBatch gate label (RLVStepAttach <$ unseen) []
            let plan = plan1 { bpAttach = bpAttach plan1 ++ [ i | (i, True) <- zip unseen mayAttach ] }
                adds = bpAdds plan
            cofwLog ("batch " ++ modeName ++ " plan: " ++ show (length targets) ++ " targets, adds "
                     ++ show (length adds) ++ ", deletes " ++ show (length (bpDeletes plan)) ++ ", attach "
                     ++ show (length (bpAttach plan)) ++ ", detach " ++ show (length (bpDetach plan))
                     ++ ", skipped " ++ show (length (bpSkipped plan)) ++ ", kept (not clothing/object/gesture) "
                     ++ show (length (bpKeptOther plan)))
            forM_ (bpSkipped plan) $ \(t, why) -> cofwLog ("batch skip " ++ short t ++ ": " ++ why)
            -- 3. adds (one POST) and the read the delete guard decides on. The answer to the POST proves nothing
            -- alone: it can be lost although the links are there, and they can come into the read late.
            (failure, postOk, wrote, items2, addVer) <-
              if null adds then pure (Nothing, False, False, items1, Nothing) else do
                ra <- aisAddLinks ais cof (map batchLink adds)
                (why, it2) <- readUntilLinked fetchCap agId cof (map btId adds) (either (const [0, 4]) (const [0, 2, 4]) ra) items1
                pure $ case ra of
                  Left e  -> ((("add failed: " ++ e ++ ", ") ++) <$> why, False, not (refusedWrite e), it2, Nothing)
                  Right v -> (why, True, True, it2, v)
            items3 <- case outfit of
              Just (folder, _) | isNothing failure, wrote || not (null (bpDeletes plan)) ->
                aisUnnameOthers ais cof (isOutfitFolder ixB) folder items2
              _ -> pure items2
            (deleted, delVer, delFailed) <-
              if isJust failure || null (bpDeletes plan) then pure ([], Nothing, False)
              else aisRemoveCofLinksOnRead ais cof items2 plan
            let stopped = isJust failure || delFailed
                linkedNow t = any ((== t) . crTarget) (cofRecords cof items2)
                detaches = [ o | (l, o) <- bpDetach plan, l `elem` deleted ]
                attaches = [ o | o <- bpAttach plan, linkedNow o ]
            -- 4. messages: for what surely happened, also when the batch stopped partway
            forM_ detaches $ \o -> silentDetach cfg o >> expireDetachedAttachment cfg o
            mapM_ (silentWearAdd cfg agId) attaches
            -- 5. the link to the outfit itself. Worn whole = what 'wearOutfitItems' calls "Loaded". Otherwise the old link
            -- is wrong as soon as something was written, or can have been: a refused POST writes nothing, and the read
            -- shows none of the new things then.
            let wornNow = length (filter linkedNow (bpWanted plan))
                whole = wornNow == length targets && not stopped
                changed = wrote || any (linkedNow . btId) adds || not (null deleted) || delFailed
            forM_ outfit $ \(folder, name) -> when (whole || changed) $
              aisNameOutfit ais fetchCap agId cof (isOutfitFolder ixB) folder (if whole then Just name else Nothing) items3
            -- 6. ONE rebake if a wearable link changed, ONE resync
            let wearableAdded = or [ linkedNow (btId t) | t <- adds, btKind t `notElem` [BkObject, BkGesture] ]
                wearableDeleted = any (`notElem` (map fst (bpDetach plan) ++ bpGestures plan)) deleted
                rebake = wearableAdded || wearableDeleted
            when rebake $ cofRebake inv agId cof (maybe addVer Just delVer)
            cofResync inv agId cof
            held tCall tLock (show (length adds) ++ " adds (POST " ++ (if postOk then "ok" else if null adds then "none" else "FAILED")
                              ++ "), " ++ show (length deleted) ++ " of " ++ show (length (bpDeletes plan)) ++ " deletes, "
                              ++ show (length attaches) ++ " attach, " ++ show (length detaches) ++ " detach, rebake "
                              ++ (if rebake then "1" else "0")
                              ++ maybe (if delFailed then ", STOPPED: a delete failed" else "") (", STOPPED: " ++) failure)
            done (BatchRan wornNow (length (bpSkipped plan)) stopped)
      pure True
    _ -> pure False
  where
    modeName = case mode of { BatchReplace -> "replace"; BatchAdd -> "add" }
    short = take 8 . uuidToString
    held tCall tLock what = do
      tEnd <- getMonotonicTime
      cofwLog ("batch " ++ modeName ++ " done: " ++ what ++ "; lock wait " ++ show (msOf (tLock - tCall))
               ++ " ms, hold " ++ show (msOf (tEnd - tLock)) ++ " ms")
    msOf :: Double -> Int
    msOf s = round (s * 1000)

-- | W3: multi-select Wear = ONE batch in ADD mode ('outfitBatch': one POST, one
-- rebake): nothing comes off, a body part replaces its slot, objects attach
-- with the Add flag. Without the caps: each through wearEntry, as before (a
-- link row wears its target; objects replace on their point).
wearSelected :: UdpConfig -> LLUUID -> InventoryState -> [InvEntry] -> IO ()
wearSelected cfg agId inv selItems = do
  nodes <- readIORef (invNodes inv)
  index <- inventoryIndexOf inv nodes   -- [INV46] shared index
  let targetOf e
        | ieAssetType e == 24 && not (null (ieAssetId e)) = lookupInventoryItem index (ieAssetId e)
        | otherwise = Just e
      wearAs e = if maybe False ((== 6) . ieInvType) (targetOf e) then WearObject False else WearWearable
      (targets, unres) = resolveBatchIds (treeRecs nodes) (nub [ ieItemId e | e@InvEntryItem{} <- selItems ])
  forM_ unres $ \(i, why) -> cofwLog ("wear " ++ take 8 i ++ ": skip: " ++ why)
  ran <- if null targets then pure True
         else outfitBatch "B3" cfg agId inv BatchAdd targets Nothing (const (pure ()))
  unless ran $ mapM_ (\e -> wearEntryAs "B4" cfg agId inv (wearAs e) e) selItems

-- | The COF, read again after each of these waits (seconds) until it links all
-- the new ids. Nothing = it does; Just = why not, with the last read that came
-- (@had@ when none did).
readUntilLinked :: String -> LLUUID -> LLUUID -> [LLUUID] -> [Int] -> [Inv.InventoryItem] -> IO (Maybe String, [Inv.InventoryItem])
readUntilLinked fetchCap agId cof new waits had = go waits ("not read again", had)
  where
    go [] (why, items) = pure (Just why, items)
    go (secs : later) (_, items) = do
      when (secs > 0) $ threadDelay (secs * 1000000)
      r <- fetchInventoryFolderR fetchCap agId cof agId True
      case r of
        Left why -> go later ("re-read failed: " ++ why, items)
        Right (_, now)
          | null missing -> pure (Nothing, now)
          | otherwise -> go later (show (length missing) ++ " of " ++ show (length new) ++ " new links are not in the COF", now)
          where missing = filter (`notElem` map crTarget (cofRecords cof now)) new

-- | Read each folder once (checked). The first failed read fails them all.
readFoldersR :: String -> LLUUID -> [String] -> IO (Either String [Inv.InventoryItem])
readFoldersR cap agId = go []
  where
    go acc [] = pure (Right (concat (reverse acc)))
    go acc (h : hs) = case uuidFromString h of
      Nothing -> go acc hs
      Just hu -> do
        r <- fetchInventoryFolderR cap agId hu agId True
        case r of
          Left why -> pure (Left (take 8 h ++ ": " ++ why))
          Right (_, items) -> go ([ it | it <- items, Inv.iiParentId it == hu ] : acc) hs

-- ================================================================
-- Take-off routing: CLOTHING wearables are removed by deleting their
-- Current-Outfit-Folder LINK (removeCofLink: AISv3 delete + rebake, UDP #270
-- without the cap); ATTACHMENTS (objects) are detached (#397) and lose their
-- link the same way. Body parts are never removed (wearing another one
-- replaces its slot: 'bodyPartWear'). (Clothing removal via
-- silentDetach was silently ineffective server-side — the wearable reappeared
-- on relog.)
--
-- SAFETY (load-bearing): removal is only ever sent for a source link recorded
-- by an authoritative COF snapshot in canonical worn state. Base garment UUIDs
-- and arbitrary ordinary-folder/outfit links can never enter the removal list.
-- ================================================================

-- | Take off the worn item a given inventory ENTRY refers to. The entry may be
-- the COF link itself, or a real Clothing/Body-Parts item a COF link points at.
-- RLV B1: asks the lock gate first (an object: its attachment locks; clothing:
-- @remoutfit). @origin@ / @label@ name the entry point in the [RLV-LOCK] line;
-- a user refusal is shown to the user, a forced one is discarded silently.
takeOffEntryAs :: RLVOrigin -> T.Text -> UdpConfig -> InventoryState -> InvEntry -> IO ()
takeOffEntryAs origin label cfg inv entry@InvEntryItem{ ieItemId = iid, ieInvType = invT, ieAssetType = at, ieAssetId = aid } = do
  gate <- readIORef (invRlvGate inv)
  ok <- if invT == 6
          then rlvGateDetach gate origin label (T.pack (if at == 24 && not (null aid) then aid else iid))
          else do
            -- B2: the layer from the worn item's flags (a link reads its base)
            ix <- readIORef (invNodes inv) >>= inventoryIndexOf inv   -- [INV46] shared index
            let tgt = if at == 24 && not (null aid) then lookupInventoryItem ix aid else Just entry
                kind = case tgt of { Just InvEntryItem{ ieAssetType = k } -> k; _ -> 5 }
            rlvGateOutfit gate origin label False (rlvItemLayer kind (invEntryFlags tgt))
  when ok $ takeOffEntryRaw cfg inv entry
takeOffEntryAs _ _ _ _ _ = pure ()  -- folder entry: nothing to take off

-- | The take-off itself, no RLV check (only 'takeOffEntryAs' calls it).
takeOffEntryRaw :: UdpConfig -> InventoryState -> InvEntry -> IO ()
takeOffEntryRaw cfg inv entry@InvEntryItem{ ieItemId = iid, ieInvType = invT, ieAssetType = at, ieAssetId = aid }
  | invT == 6 = do
      -- Object / attachment (mesh clothing is worn this way): detach the rezzed
      -- object for instant feedback AND remove its Current-Outfit-Folder LINK so
      -- the removal PERSISTS. Detach alone (#397) leaves the COF link behind, and
      -- the sim re-attaches from the COF on next login — the "shirt came back
      -- after relog" bug. Objects are never body parts, so link removal is safe.
      let did = if at == 24 && not (null aid) then aid else iid
      nodes <- readIORef (invNodes inv)
      wornState <- readIORef (invWornState inv)
      index <- inventoryIndexOf inv nodes   -- [INV46] shared index
      let baseId = pirBaseId (projectInventoryEntry index entry)
          sources = wornSourceLinks wornState baseId
          mLink
            | at == 24 && Set.member iid sources = Just iid
            | otherwise = Set.lookupMin sources
      case uuidFromString did of
        Just u  -> do silentDetach cfg u
                      -- Expire any post-TP synthetic snapshot of this object
                      -- (no-op for resident/pre-TP attachments).
                      expireDetachedAttachment cfg u
        Nothing -> pure ()
      case mLink >>= uuidFromString of
        Just lu -> do removeCofLink cfg inv lu False
                      maybe (pure ()) (guiMarkUnworn inv) mLink
        Nothing -> rlvInvLog ("take-off(obj): detach-only, no COF link for " ++ take 8 iid)
      guiMarkUnworn inv iid
  | otherwise = do
      -- Wearable: remove the COF LINK (rebake off), NEVER a real garment id.
      nodes <- readIORef (invNodes inv)
      wornState <- readIORef (invWornState inv)
      index <- inventoryIndexOf inv nodes   -- [INV46] shared index
      let baseId = pirBaseId (projectInventoryEntry index entry)
          sources = wornSourceLinks wornState baseId
          -- COF link to remove: this entry only when the snapshot named it;
          -- otherwise use a deterministic source COF link for the base item.
          mLink | at == 24 && Set.member iid sources = Just iid
                | otherwise = Set.lookupMin sources
          -- Real garment asset type, for the body-part gate.
          mAsset | at == 24 && not (null aid) =
                     ieAssetType <$> lookupInventoryItem index aid
                 | otherwise = Just at
      -- Fail CLOSED on an unknown target asset type (body-part folder not fetched):
      -- only proceed on a POSITIVELY-confirmed non-body-part (clothing). Removing a
      -- body part's COF link would rebake the avatar to a default body — never do it
      -- on a guess.
      case mAsset of
        Just a | a /= 13 ->
          case mLink of
            Just lid | Set.member lid sources ->
              case uuidFromString lid of
                Just u  -> do removeCofLink cfg inv u True
                              guiMarkUnworn inv lid
                              guiMarkUnworn inv iid  -- also clear a real-id worn marker
                Nothing -> pure ()
            _ -> rlvInvLog $ "take-off: no worn COF link for item (" ++ take 8 iid ++ ")"
        Just 13 -> cofwLog ("refuse take-off " ++ take 8 iid ++ ": body part (one of each; wear another to replace it)")
        _ -> rlvInvLog $ "take-off: refusing (body part or unresolved target) (" ++ take 8 iid ++ ")"
takeOffEntryRaw _ _ _ = pure ()  -- folder entry: nothing to take off

-- | Take off by canonical base ID (Worn panel / multi-select). Prefer the base
-- record, then a source COF link when the target folder is not loaded.
takeOffWornId :: UdpConfig -> InventoryState -> String -> IO ()
takeOffWornId = takeOffWornIdAs RLVUser "A3"

-- | 'takeOffWornId' with the RLV B1 entry-point label (see 'takeOffEntryAs').
-- The no-inventory-entry fallback (entry point A6) is checked here too.
takeOffWornIdAs :: RLVOrigin -> T.Text -> UdpConfig -> InventoryState -> String -> IO ()
takeOffWornIdAs origin label cfg inv wornId = do
  nodes <- readIORef (invNodes inv)
  wornState <- readIORef (invWornState inv)
  index <- inventoryIndexOf inv nodes   -- [INV46] shared index
  let sourceEntry = listToMaybe
        [ source
        | sourceId <- Set.toAscList (wornSourceLinks wornState wornId)
        , Just source <- [lookupInventoryItem index sourceId]
        ]
      resolvedEntry = case lookupInventoryItem index wornId of
        Just baseEntry -> Just baseEntry
        Nothing -> sourceEntry
  case resolvedEntry of
    Just e  -> takeOffEntryAs origin label cfg inv e
    Nothing -> case uuidFromString wornId of
      Just u  -> do
        gate <- readIORef (invRlvGate inv)
        ok <- rlvGateDetach gate origin (label <> "/A6") (T.pack wornId)
        when ok $ do
          silentDetach cfg u
          expireDetachedAttachment cfg u
          guiMarkUnworn inv wornId
      Nothing -> pure ()

-- ================================================================
-- RLV force attach/detach (v2) — inventory mutation scoped to the shared
-- "#RLV" folder. Gated at the call site by the OPENGIRL_RLV_INV kill-switch.
--
-- SECURITY (load-bearing): path resolution is ROOTED at #RLV and cannot
-- escape it ('..'/'.'/empty segments are dropped), and ONLY object items
-- (ieInvType == 6 = attachments) are ever worn/detached. Body parts and
-- clothing are never touched, so a hostile @attach/@detach can neither
-- strip an avatar's body nor reach anything the user did not place under
-- #RLV. Detach additionally only removes items that are currently WORN.
-- ================================================================

-- | Find an immediate subfolder by case-insensitive name.
rlvFindSubfolder :: Map.Map String [InvEntry] -> String -> String -> Maybe String
rlvFindSubfolder nodes fkey name =
  case [ fid | InvEntryFolder{ieName = n, ieFolderId = fid} <- Map.findWithDefault [] fkey nodes
             , map toLower n == lname ] of
    (fid:_) -> Just fid
    []      -> Nothing
  where lname = map toLower name

-- | Resolve a '/'-separated path relative to the shared "#RLV" root. '..'/'.'
-- and empty segments are dropped, so the result is ALWAYS inside the #RLV
-- subtree. Nothing if there is no #RLV folder or a segment is missing.
rlvResolveSharedPath :: Map.Map String [InvEntry] -> String -> T.Text -> Maybe String
rlvResolveSharedPath nodes rootKey pathT
  -- SECURITY: a pathless / dotted / slash-only option ('', '..', '/', '//',
  -- '../.') reduces to zero real segments. NEVER resolve that to the #RLV root
  -- (would mass attach/detach the whole subtree) — fail closed to a no-op.
  | null segs = Nothing
  | otherwise = case rlvFindSubfolder nodes rootKey "#RLV" of
      Nothing     -> Nothing
      Just rlvKey -> go rlvKey segs
  where
    segs = [ u | s <- T.splitOn "/" pathT, let u = T.unpack s
               , not (null u), u /= "..", u /= "." ]
    go fkey []     = Just fkey
    go fkey (s:ss) = case rlvFindSubfolder nodes fkey s of
                       Just sub -> go sub ss
                       Nothing  -> Nothing

-- | Object entries (ieItemId, ieAssetType, ieAssetId) directly in a folder.
-- Only ieInvType == 6 (object) — never wearables/bodyparts/clothing. The
-- asset fields are kept so links can be resolved to their target on wear.
rlvFolderObjects :: Map.Map String [InvEntry] -> String -> [(String, Int, String)]
rlvFolderObjects nodes fkey =
  [ (iid, at, aid)
  | InvEntryItem{ieItemId = iid, ieInvType = it, ieAssetType = at, ieAssetId = aid}
      <- Map.findWithDefault [] fkey nodes
  , it == 6 ]

-- | Object entries in a folder's whole subtree (depth-bounded to guard against
-- any pathological cycle in the node map).
rlvSubtreeObjects :: Map.Map String [InvEntry] -> Int -> String -> [(String, Int, String)]
rlvSubtreeObjects _     0     _    = []
rlvSubtreeObjects nodes depth fkey =
  let children = Map.findWithDefault [] fkey nodes
      here = [ (iid, at, aid)
             | InvEntryItem{ieItemId = iid, ieInvType = it, ieAssetType = at, ieAssetId = aid}
                 <- children, it == 6 ]
      subs = concat [ rlvSubtreeObjects nodes (depth - 1) sfid
                    | InvEntryFolder{ieFolderId = sfid} <- children ]
  in here ++ subs

-- | The UUID the sim should actually wear/detach for an object entry: a link
-- (assetType 24) resolves to its TARGET (ieAssetId); a real item is itself.
-- Mirrors the inventory context-menu wear/attach/detach handlers so RLV and
-- the GUI agree. Worn-state is still tracked by the entry's own ieItemId.
rlvWearTargetId :: String -> Int -> String -> String
rlvWearTargetId iid at aid = if at == 24 && not (null aid) then aid else iid

-- | @attach[all][over][:path]=force — wear every OBJECT in the #RLV folder at
-- <path> (recurse when True). No-op (logged) if #RLV / the path is absent.
rlvForceAttach :: UdpConfig -> LLUUID -> InventoryState -> Bool -> T.Text -> IO ()
rlvForceAttach cfg agId inv recurse pathT = do
  nodes  <- readIORef (invNodes inv)
  rootId <- readIORef (invRootFolderId inv)
  case rlvResolveSharedPath nodes (uuidToString rootId) pathT of
    Nothing   -> rlvInvLog $ "@attach: no #RLV folder path '" ++ T.unpack pathT ++ "'"
    Just fkey -> do
      let objs  = if recurse then rlvSubtreeObjects nodes 32 fkey else rlvFolderObjects nodes fkey
          -- wear the link TARGET, but track worn-state by the entry's own id.
          pairs = [ (iid, u) | (iid, at, aid) <- objs
                             , Just u <- [uuidFromString (rlvWearTargetId iid at aid)] ]
      -- RLV B1 (E1): each object behind the lock check; a refused one is
      -- discarded (spec), a replace that could knock off a locked one goes as ADD.
      -- B2: the wear target's flags name its stored point.
      gate <- readIORef (invRlvGate inv)
      index <- inventoryIndexOf inv nodes   -- [INV46] shared index
      let pointOf = Map.fromList [ (iid, rlvItemPoint (rlvTargetFlags index iid at aid)) | (iid, at, aid) <- objs ]
      sent <- forM pairs $ \(iid, u) -> do
        how <- rlvGateAttachAt gate RLVForced "E1" (Map.findWithDefault Nothing iid pointOf) True
        case how of
          Nothing  -> pure False
          Just (rep, pt) -> do
            silentWearPt cfg agId u (fromIntegral pt .|. (if rep then 0 else 0x80))
            guiMarkWorn inv iid
            pure True
      rlvInvLog $ "@attach: wore " ++ show (length (filter id sent)) ++ " of " ++ show (length pairs)
                  ++ " object(s) from #RLV/" ++ T.unpack pathT

-- | @detach[all]/@remattach[:path]=force — detach every currently-WORN OBJECT
-- in the #RLV folder at <path> (recurse when True). Never touches unworn
-- items, clothing, or body parts.
rlvForceDetach :: UdpConfig -> InventoryState -> Bool -> T.Text -> IO ()
rlvForceDetach cfg inv recurse pathT = do
  nodes   <- readIORef (invNodes inv)
  rootId  <- readIORef (invRootFolderId inv)
  wornState <- readIORef (invWornState inv)
  index <- inventoryIndexOf inv nodes   -- [INV46] shared index
  case rlvResolveSharedPath nodes (uuidToString rootId) pathT of
    Nothing   -> rlvInvLog $ "@detach: no #RLV folder path '" ++ T.unpack pathT ++ "'"
    Just fkey -> do
      let objs = if recurse then rlvSubtreeObjects nodes 32 fkey else rlvFolderObjects nodes fkey
          -- worn-check by the entry's own id (how it was marked worn); detach
          -- the resolved link target.
          worn = [ (iid, u) | (iid, at, aid) <- objs
                            , inventoryIdWorn index wornState iid
                            , Just u <- [uuidFromString (rlvWearTargetId iid at aid)] ]
      -- RLV B1 (E2): a locked object is discarded (spec), the rest detach.
      gate <- readIORef (invRlvGate inv)
      sent <- forM worn $ \(iid, u) -> do
        ok <- rlvGateDetach gate RLVForced "E2" (T.pack (uuidToString u))
        when ok $ silentDetach cfg u >> guiMarkUnworn inv iid
        pure ok
      rlvInvLog $ "@detach: removed " ++ show (length (filter id sent)) ++ " of " ++ show (length worn)
                  ++ " worn object(s) from #RLV/" ++ T.unpack pathT

-- | Console log for RLV inventory actions.
rlvInvLog :: String -> IO ()
rlvInvLog msg = putStrLn ("[RLV] " ++ msg) >> hFlush stdout

-- | Just True when allowed (a wearable's attach message is always the plain one).
okAs :: Bool -> Maybe Bool
okAs b = if b then Just True else Nothing

-- | RLV B1: drop from a planned outfit batch every step an RLV lock forbids,
-- before anything is written: a locked object's link delete + detach, a locked
-- layer's link delete, an add the locks refuse. Deleted clothing / body-part
-- links have their exact layer here (the COF read lists each link's target
-- record inline, with its flags; body-part adds come from the fresh reads).
-- Body parts move together: if any body-part add is refused, no body-part link
-- is added or deleted, so a slot is never emptied. Nothing = no gate: unchanged.
-- B2: @flagsOf@ = an item's flags from the GUI inventory (0 = not known), so a
-- clothing add is checked against its own layer. An object add stays
-- point-unknown here: a batch attach always goes with point 0, so a point
-- read from flags could be stale (the conservative B1 check stays).
rlvFilterBatch :: Maybe RLVGate -> T.Text -> LLUUID -> (LLUUID -> Int) -> [Inv.InventoryItem] -> [Inv.InventoryItem] -> BatchPlan -> IO BatchPlan
rlvFilterBatch Nothing _ _ _ _ _ plan = pure plan
rlvFilterBatch gate label cof flagsOf cofItems partItems plan = do
  let recs = cofRecords cof cofItems
      recOf l = find ((== l) . crLink) recs
      layerIn items isBody i = maybe (RLVLayerUnknown isBody) (\it -> RLVLayerType (Inv.iiFlags it .&. 0xFF))
                                     (find ((== i) . Inv.iiItemId) items)
      detachLinks = Set.fromList (map fst (bpDetach plan))
      addStep t = case btKind t of
        BkObject   -> RLVStepAttach
        BkClothing -> RLVStepAddClothingAs (rlvItemLayer 5 (flagsOf (btId t)))
        BkBodyPart -> RLVStepAddBodyPart (layerIn partItems True (btId t))
        BkGesture  -> RLVStepGesture
      delStep l = case recOf l of
        _ | l `elem` bpGestures plan    -> RLVStepGesture
        Just r
          | Set.member l detachLinks    -> RLVStepDetach (T.toLower (T.pack (uuidToString (crTarget r))))
          | TkBodyPart slot <- crKind r -> RLVStepRemoveBodyPart (RLVLayerType (fromEnum slot))
          | otherwise                   -> RLVStepRemoveClothing (layerIn cofItems False (crTarget r))
        Nothing                         -> RLVStepRemoveClothing (RLVLayerUnknown False)
  (addOk, delOk) <- rlvGateBatch gate label (map addStep (bpAdds plan)) (map delStep (bpDeletes plan))
  let addsKept = [ t | (t, ok) <- zip (bpAdds plan) addOk, ok ]
      refusedIds = Set.fromList [ btId t | (t, ok) <- zip (bpAdds plan) addOk, not ok ]
      delsKept = [ l | (l, ok) <- zip (bpDeletes plan) delOk, ok ]
      keptSet = Set.fromList delsKept
      bodyRefused = or [ not ok | (t, ok) <- zip (bpAdds plan) addOk, btKind t == BkBodyPart ]
      dropped = length (bpAdds plan) - length addsKept + length (bpDeletes plan) - length delsKept
  when (dropped > 0) $
    rlvInvLog ("[RLV-LOCK] " ++ T.unpack label ++ " outfit batch: " ++ show dropped ++ " step(s) dropped by RLV locks")
  pure plan
    { bpAdds    = addsKept
    , bpDeletes = delsKept
    , bpDetach  = [ p | p@(l, _) <- bpDetach plan, Set.member l keptSet ]
    , bpAttach  = [ o | o <- bpAttach plan, not (Set.member o refusedIds) ]
    , bpFills   = if bodyRefused then [] else bpFills plan
    }

-- | RLV B1 @getinv[:path]: the names of the sub-folders of that #RLV folder,
-- comma-separated; folders whose name starts with '.' are left out (spec).
-- "" when there is no #RLV folder or no such path.
rlvComputeGetInv :: InventoryState -> T.Text -> IO T.Text
rlvComputeGetInv inv pathT = do
  nodes  <- readIORef (invNodes inv)
  rootId <- readIORef (invRootFolderId inv)
  pure $ case rlvResolveSharedRO nodes (uuidToString rootId) pathT of
    Nothing   -> T.empty
    Just fkey -> T.intercalate "," [ T.pack n | InvEntryFolder{ieName = n} <- Map.findWithDefault [] fkey nodes
                                               , take 1 n /= "." ]

-- | RLV B1 @getpath / @getpathnew: for each item id, the '/'-separated path of
-- the folder holding it, relative to #RLV. Items not under #RLV are left out.
rlvComputeItemPaths :: InventoryState -> [T.Text] -> IO [T.Text]
rlvComputeItemPaths inv items = do
  nodes  <- readIORef (invNodes inv)
  rootId <- readIORef (invRootFolderId inv)
  let wanted = Set.fromList (map (T.unpack . T.toLower) items)
      parentOf = Map.fromList [ (map toLower c, (p, n)) | (p, es) <- Map.toList nodes
                                                        , InvEntryFolder{ieFolderId = c, ieName = n} <- es ]
      homes = nub [ p | (p, es) <- Map.toList nodes
                      , InvEntryItem{ieItemId = i} <- es, Set.member (map toLower i) wanted ]
      rlvKey = rlvFindSubfolder nodes (uuidToString rootId) "#RLV"
      -- walk up from a folder to #RLV, collecting names (bounded depth)
      pathOf :: Int -> String -> [String] -> Maybe [String]
      pathOf 0 _ _ = Nothing
      pathOf d k acc
        | Just (map toLower k) == fmap (map toLower) rlvKey = Just acc
        | otherwise = case Map.lookup (map toLower k) parentOf of
            Nothing     -> Nothing
            Just (p, n) -> pathOf (d - 1) p (n : acc)
  pure [ T.pack (intercalate "/" segs) | h <- homes, Just segs <- [pathOf 64 h []], not (null segs) ]

-- | RLV B2 @getoutfit / @getpath:<layer>: the worn wearables as (base item id,
-- wearable type), from the canonical worn state and each base item's flags.
-- Nothing = not known: the COF has not been read this session, or a worn
-- wearable's base item is not loaded or its flags name no layer (no reply beats
-- a wrong digit). Read-only.
rlvComputeWornLayers :: InventoryState -> IO (Maybe [(T.Text, Int)])
rlvComputeWornLayers inv = do
  nodes     <- readIORef (invNodes inv)
  wornState <- readIORef (invWornState inv)
  mcof      <- readIORef (invCofFolderId inv)
  everRead  <- readIORef (invEverRead inv)
  index <- inventoryIndexOf inv nodes   -- [INV46] shared index
  let cofRead = case mcof of
        Just c  -> Set.member c everRead || any ((== map toLower c) . map toLower) (Set.toList everRead)
        Nothing -> False
      wearable k = k `elem` [WornClothing, WornBodyPart, WornWearable]
      layerOf w = case lookupInventoryItem index (wisBaseItemId w) of
        Just b@InvEntryItem{} | RLVLayerType t <- rlvItemLayer (ieAssetType b) (ieFlags b)
          -> Just (T.toLower (T.pack (wisBaseItemId w)), t)
        _ -> Nothing
      ls = map layerOf [ w | w <- wornStateEntries wornState, wearable (wisKind w) ]
  pure $ if cofRead && all isJust ls then Just [ x | Just x <- ls ] else Nothing

-- | RLV B2 @findfolder (IO wrapper over 'rlvFindFolderPath').
rlvComputeFindFolder :: InventoryState -> T.Text -> IO T.Text
rlvComputeFindFolder inv opt = do
  nodes  <- readIORef (invNodes inv)
  rootId <- readIORef (invRootFolderId inv)
  pure (rlvFindFolderPath nodes (uuidToString rootId) opt)

-- | RLV B2 @findfolder:a&&b (pure): the '/'-path, relative to #RLV, of the
-- first folder of a depth-first walk (pre-order, sub-folders in name order)
-- whose name contains every part ("&&" = and; case as given). Folders whose
-- name starts with '.' or '~' are skipped with their subtrees. "" = none, no
-- #RLV, or no part. Depth-bounded (the node map is a graph, not a tree).
rlvFindFolderPath :: Map.Map String [InvEntry] -> String -> T.Text -> T.Text
rlvFindFolderPath nodes rootKey opt =
  case rlvFindSubfolder nodes rootKey "#RLV" of
    Just rk | not (null parts) -> maybe T.empty (T.pack . intercalate "/") (go (64 :: Int) rk [])
    _ -> T.empty
  where
    parts = filter (not . null) (map T.unpack (T.splitOn "&&" opt))
    go 0 _ _ = Nothing
    go d k acc = listToMaybe
      [ r | (n, sfid) <- sortBy (comparing fst)
                           [ (n, f) | InvEntryFolder{ieName = n, ieFolderId = f} <- Map.findWithDefault [] k nodes ]
          , take 1 n /= ".", take 1 n /= "~"
          , Just r <- [ if all (`isInfixOf` n) parts then Just (reverse (n : acc))
                        else go (d - 1) sfid (n : acc) ] ]

-- ----------------------------------------------------------------
-- RLV getinvworn (read-only query) — worn-status tri-state over the
-- shared "#RLV" tree. No mutation, so (unlike the attach/detach resolver)
-- an empty/pathless option legitimately resolves to the #RLV root.
-- ----------------------------------------------------------------

-- | Read-only #RLV path resolver: like rlvResolveSharedPath but a pathless
-- option resolves to the #RLV root itself (safe — queries never mutate).
rlvResolveSharedRO :: Map.Map String [InvEntry] -> String -> T.Text -> Maybe String
rlvResolveSharedRO nodes rootKey pathT =
  case rlvFindSubfolder nodes rootKey "#RLV" of
    Nothing     -> Nothing
    Just rlvKey -> go rlvKey segs
  where
    segs = [ u | s <- T.splitOn "/" pathT, let u = T.unpack s
               , not (null u), u /= "..", u /= "." ]
    go fkey []     = Just fkey
    go fkey (s:ss) = case rlvFindSubfolder nodes fkey s of
                       Just sub -> go sub ss
                       Nothing  -> Nothing

-- | Worn-able item ids (objects + wearables) directly in a folder.
rlvFolderWearableIds :: Map.Map String [InvEntry] -> String -> [String]
rlvFolderWearableIds nodes fkey =
  [ iid | InvEntryItem{ieItemId = iid, ieInvType = it} <- Map.findWithDefault [] fkey nodes
        , it == 6 || it == 18 ]

-- | Worn-able item ids in a folder's whole subtree (depth-bounded).
rlvSubtreeWearableIds :: Map.Map String [InvEntry] -> Int -> String -> [String]
rlvSubtreeWearableIds _     0     _    = []
rlvSubtreeWearableIds nodes depth fkey =
  let children = Map.findWithDefault [] fkey nodes
      here = [ iid | InvEntryItem{ieItemId = iid, ieInvType = it} <- children, it == 6 || it == 18 ]
      subs = concat [ rlvSubtreeWearableIds nodes (depth - 1) sfid
                    | InvEntryFolder{ieFolderId = sfid} <- children ]
  in here ++ subs

-- | RLV getinvworn worn-status digit for a set of item ids: 0=no items,
-- 1=none worn, 2=some worn, 3=all worn.
rlvWornDigit :: InventoryIndex -> WornState -> [String] -> Char
rlvWornDigit index wornState iids
  | n == 0    = '0'
  | w == 0    = '1'
  | w == n    = '3'
  | otherwise = '2'
  where n = length iids
        w = length (filter (inventoryIdWorn index wornState) iids)

-- | Compute an @getinvworn[:path] reply over the #RLV tree. Format: comma-
-- separated; first element is the queried folder itself as "|<c1><c2>", then
-- "<subfolder>|<c1><c2>" for each immediate subfolder (name-sorted). c1 =
-- direct worn-ratio digit, c2 = whole-subtree worn-ratio digit. "" if no #RLV.
rlvComputeInvWorn :: InventoryState -> T.Text -> IO T.Text
rlvComputeInvWorn inv pathT = do
  nodes   <- readIORef (invNodes inv)
  rootId  <- readIORef (invRootFolderId inv)
  wornState <- readIORef (invWornState inv)
  index <- inventoryIndexOf inv nodes   -- [INV46] shared index
  case rlvResolveSharedRO nodes (uuidToString rootId) pathT of
    Nothing   -> pure ""
    Just fkey -> do
      let digits k = [ rlvWornDigit index wornState (rlvFolderWearableIds nodes k)
                     , rlvWornDigit index wornState (rlvSubtreeWearableIds nodes 32 k) ]
          selfEntry = T.pack ('|' : digits fkey)
          subs = sortBy (comparing fst)
                   [ (n, sfid) | InvEntryFolder{ieName = n, ieFolderId = sfid}
                                   <- Map.findWithDefault [] fkey nodes ]
          subEntry (n, sfid) = T.pack (n ++ ('|' : digits sfid))
      pure (T.intercalate "," (selfEntry : map subEntry subs))

-- | @remoutfit=force (bare) — remove ALL worn CLOTHING. BODYPART-SAFE (the
-- load-bearing invariant): an item is removed ONLY if it is definitely clothing
-- — ieAssetType==5 directly, OR an item link (assetType 24) whose RESOLVED
-- target is assetType==5. Body parts (13), bodypart links, objects, and
-- unresolvable links are ALL skipped, so this can NEVER strip shape/skin/hair/
-- eyes. Detaches the resolved target, unmarks by the worn entry's own id
-- (mirrors the inventory Take-Off handler). Per-layer @remoutfit:<layer> is not
-- handled here (needs wearable-subtype tracking) — the caller stubs it.
rlvRemOutfitAll :: UdpConfig -> InventoryState -> IO ()
rlvRemOutfitAll cfg inv = do
  nodes   <- readIORef (invNodes inv)
  wornState <- readIORef (invWornState inv)
  index <- inventoryIndexOf inv nodes   -- [INV46] shared index
  -- Worn WEARABLES (ieInvType 18 — excludes objects/attachments). takeOffEntry
  -- removes each clothing item's COF link (delete-safe: only ever a link id) and
  -- refuses body parts, so this strips all worn clothing without touching a body
  -- part or a real garment item id. (Was a silentDetach on the target, which the
  -- sim ignored for wearables.)
  let wornWearables = [ e | es <- Map.elems nodes, e@InvEntryItem{} <- es
                          , inventoryEntryWorn index wornState e, ieInvType e == 18 ]
  mapM_ (takeOffEntryAs RLVForced "E3" cfg inv) wornWearables
  rlvInvLog $ "@remoutfit: processed " ++ show (length wornWearables)
            ++ " worn wearable(s) (clothing removed via COF-link, body parts kept)"

-- | Pack Word32 as big-endian bytes.
{-# INLINE packU32BE' #-}
packU32BE' :: Word32 -> [Word8]
packU32BE' w = [ fromIntegral (w `shiftR` 24)
               , fromIntegral (w `shiftR` 16)
               , fromIntegral (w `shiftR` 8)
               , fromIntegral w ]

-- | Pack Word32 as little-endian bytes.
{-# INLINE packU32LE' #-}
packU32LE' :: Word32 -> [Word8]
packU32LE' w = [ fromIntegral w
               , fromIntegral (w `shiftR` 8)
               , fromIntegral (w `shiftR` 16)
               , fromIntegral (w `shiftR` 24) ]

-- | Get current cursor position as Floats (screen coords).
{-# INLINE getCursorPosF #-}
getCursorPosF :: IO (Float, Float)
getCursorPosF = allocaBytes 8 $ \ptr -> do
  _ <- c_GetCursorPos ptr
  x <- peekByteOff ptr 0 :: IO Int32
  y <- peekByteOff ptr 4 :: IO Int32
  return (fromIntegral x, fromIntegral y)
