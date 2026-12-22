{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -fno-warn-unused-imports #-}
-- B1 §10.1: duplicate literal widget-ID patterns are a hard error here.
{-# OPTIONS_GHC -Werror=overlapping-patterns #-}
-- | Outbound event handling: UIEvent → viewer actions.
-- Extracted from WorldDemo.hs for cross-branch portability.
-- Network actions are abstracted through the ViewerActions record.
module Viewer.GUI.EventHandlers
  ( ViewerActions(..)
  , handleUIEvents
  , handleTypingIndicators
  , teleportHomeAction
  , teleportLandmarkAction
  , teleportRegionAction
  , focusCameraAction
  , toggleFlyAction
  , standUpAction
  , rlvGuardStand
  , rlvGuardSit
  , rlvRefusedNotice
  , hoverHeightAction
  , parseChatCommand
  , parsePayCommand
  , parseTpCoords
  , openPayDialog
  , openPayDialogWith
  , payPriceTick
  ) where

import Viewer.LaunchManifest (maskAvatarId, maskAvatarName)
import qualified Viewer.NameLookup as NL
import qualified Viewer.GUI.PeopleModel as PeopleModel
import qualified Viewer.GUI.ProfileEdit as ProfileEdit
import qualified Viewer.GUI.PeopleController as PeopleController
import Data.IORef
import Data.Word (Word8, Word16, Word32, Word64)
import Data.Char (toLower)
import Data.Foldable (toList)
import Data.List (isInfixOf, isPrefixOf, find, findIndex, sortBy, nub, intercalate)
import qualified Viewer.NetworkReplay as NetReplay
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Data.Ord (comparing)
import Text.Read (readMaybe)
import Control.Monad (when, unless, forM_)
import Numeric (showHex)
import Control.Exception (SomeException, catch)
import Data.Bits ((.&.), (.|.), complement)
import Data.Time (getCurrentTime, addUTCTime, diffUTCTime, formatTime, defaultTimeLocale)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.ByteString as BS
import System.IO (hFlush, stdout)

import LLCommon.UUID (LLUUID(..), uuidFromString, uuidFromBytes, uuidBytes, uuidToString, isNull, generateUUID)
import qualified Viewer.BuildPackets as BP                   -- [STEP-A] DeRez actions + Attach... list
import Viewer.Skeleton (attachmentPointNames)                -- [STEP-A] Attach... point names
import Viewer.StrictPublish (atomicModifyIORefForced_)       -- [STEP-A] menu toggle publish
import Viewer.UITypes (UIEvent(..))
import Viewer.UIFFI (getLastInputText, getInputBuf, setInputBuf)
import Viewer.GUI.FilterBox (readFilterBox, setFilterBox)
import Viewer.GUI.Emoji (sendEmoji)
import Viewer.PayPrice (payAmountToSend, payCommandAmount, parsePayAmount, PriceWait(..))
import GHC.Clock (getMonotonicTime)
import qualified Viewer.GUI.WorldMap as WM   -- G5: zoom steps + canvas (no cycle: WorldMap imports no handlers)
import LLMessage.RegionHandle (gridToRegionHandle)
import Viewer.GUI.PanelState
import qualified Viewer.SmallFileWriter as SFW
import Viewer.RLVState (RLVStateData, rlvBlocksStand, rlvBlocksSit
                       , RLVChatDecision(..), rlvNoChatRules, rlvReadChatRules, rlvOutgoingChat)
-- 2026-09-19 (dC, R93): the dock choke points.  The undock paths need the same
-- native-placement hand-off the dock paths have had since 09-14, and that lives in
-- Panels (floatNamedPanel / floatAllDockedPanels).  Panels does not import this
-- module, so this adds no cycle.
import Viewer.GUI.Panels (floatNamedPanel, floatAllDockedPanels, extractMsgURLs, openURLInBrowser)
import qualified Viewer.GUI.PanelSpec as PanelSpec
import Viewer.HudLock (hudToggleLock)
import Viewer.SceneFFI (sceneGetAvatars, csoFullId, csoPosX, csoPosY, csoPosZ)
import Renderer.FFI (rendererApplyTheme, rendererSetUiScale, rendererSetUiFrost)
import qualified Viewer.AnnotationTool as Annot
import qualified Viewer.GUI.WidgetIds as W
import qualified Viewer.ScriptPrompts as ScriptPrompts
import qualified Viewer.GroupNoticeBody as GNB
import qualified Viewer.ScriptPermissions as SP
import qualified Viewer.IMDialog as IMD
import qualified Viewer.ParcelMusicCore as PMC
-- 2026-09-13: Ellie's provider roster. Viewer.Ellie itself is unreachable from
-- here (it sits above Viewer.CommandSurface, which imports this module), so
-- provider switching lives in its own capability-free module below both.
import Viewer.Ellie.Providers
  ( clearEllieTurnAuth, kickEllieAuthProbe, launchEllieProviderSetup, refreshEllieProviderMenu
  , switchEllieProvider )
import Viewer.Ellie.Types
  ( EllieProviderEntry(..), ellieActiveProvider
  , ellieProviderMenu, ellieProvidersListing, ellieTurnAuthOverlay, ellieTurnAuthRejected
  , ellieAuthProbes )

-- | Abstract network actions. Each app (WorldDemo, OpenGirl) builds one of these
-- mapping to its own send functions.
data ViewerActions = ViewerActions
  { vaSendChat           :: Int -> Int -> String -> IO ()  -- chatType, channel, message
  , vaSendIM             :: LLUUID -> LLUUID -> String -> String -> Int -> IO ()
                            -- targetUUID, sessionUUID, myName, message, dialog
  , vaTeleportHome       :: IO ()
  , vaTeleportLandmark   :: LLUUID -> IO ()  -- a server landmark item's ASSET id (TeleportLandmarkRequest)
  , vaTeleportLocal      :: Float -> Float -> Float -> IO ()
  , vaTeleportToRegion   :: Word64 -> Float -> Float -> Float -> IO ()  -- regionHandle, x, y, z
  , vaSitOnObject        :: LLUUID -> IO ()  -- fullID
  , vaSendAgentSit       :: IO ()
  , vaStandUp            :: IO ()
  , vaGroundSit          :: IO ()  -- sit cross-legged on the ground (SIT_ON_GROUND)
  , vaToggleFly          :: IO Bool  -- returns new fly state
  , vaSendPay            :: LLUUID -> Bool -> Int -> IO ()  -- fullID, isAvatar, amount
  , vaRequestPayPrice    :: LLUUID -> IO ()  -- object fullID: RequestPayPrice (Low 161), reply fills the Pay window
  , vaRequestProfile     :: LLUUID -> IO ()  -- avatar UUID
  , vaOfferTeleport      :: LLUUID -> String -> IO ()  -- targetUUID, myName
  , vaAcceptTeleportOffer :: LLUUID -> IO ()  -- lure transaction UUID
  , vaOfferFriendship    :: LLUUID -> String -> IO ()  -- targetUUID, myName
  , vaSendTyping         :: LLUUID -> LLUUID -> String -> Int -> IO ()
                            -- targetUUID, sessionUUID, myName, dialog (41/42)
  , vaScriptDialogReply  :: LLUUID -> Int -> Int -> String -> IO ()
                            -- objectUUID, channel, idx, label
  , vaFocusCamera        :: (Float, Float, Float) -> IO ()  -- SL coords
  , vaTouchObject        :: Word32 -> IO ()  -- localID
  , vaSearchEvents       :: String -> Word32 -> Int -> IO ()  -- searchText, category, pageStart
  , vaRequestEventInfo   :: Word32 -> IO ()  -- eventID
  , vaSearchPeople       :: LLUUID -> String -> Int -> IO ()  -- unique queryID, text, pageStart
  , vaSearchPlaces       :: String -> Int -> IO ()  -- searchText, pageStart
  , vaRequestMapBlocks   :: Word16 -> Word16 -> Word16 -> Word16 -> IO ()
                            -- minX, maxX, minY, maxY (grid coords)
  , vaRemoveFriend       :: LLUUID -> IO ()  -- terminate friendship
  , vaActivateGroup     :: LLUUID -> IO ()  -- set active group
  , vaLeaveGroup        :: LLUUID -> IO ()  -- leave a group
  , vaStopAllAnims     :: IO ()            -- stop all playing animations
  , vaPlayAnimation    :: LLUUID -> Bool -> IO ()  -- animUUID, start=True/stop=False
  , vaRequestGroupMembers :: LLUUID -> IO ()  -- request group member list
  , vaRequestGroupProfile :: LLUUID -> IO ()  -- request group profile
  , vaSearchGroups :: LLUUID -> String -> Int -> IO ()  -- queryId, text, pageStart
  , vaJoinGroup :: LLUUID -> IO ()  -- join a group
  , vaGrantScriptPerm :: LLUUID -> LLUUID -> Int -> IO ()  -- taskId, itemId, questions
  , vaUpdateProfile :: ProfileEdit.ProfileFields -> IO ()  -- every field, as read + the edited About
  , vaSetGroupTitle :: LLUUID -> LLUUID -> IO ()  -- groupId, roleId
  , vaSearchMapName :: String -> IO ()  -- search region by name (server-side)
  , vaInviteToGroup :: LLUUID -> LLUUID -> LLUUID -> IO ()  -- groupId, inviteeId, roleId
  , vaEjectUser :: LLUUID -> IO ()   -- kick from estate
  , vaEstBan   :: LLUUID -> IO ()   -- estate ban
  , vaGrantFriendRights :: LLUUID -> Int -> IO ()  -- friendId, rights bitmask
  , vaSetHome :: IO ()                              -- set home location
  , vaFreezeUser :: LLUUID -> Bool -> IO ()         -- targetId, True=freeze/False=unfreeze
  , vaReturnObject :: Word32 -> IO ()               -- localId (return to owner)
  , vaCopyToClipboard :: String -> IO Bool          -- copy text to system clipboard
  , vaSetHoverHeight :: Double -> IO ()             -- set avatar hover height (-2.0 to 2.0)
  , vaRequestGroupNotices :: LLUUID -> IO ()       -- request group notice list
  , vaRequestGroupNoticeBody :: LLUUID -> IO ()    -- notice id → GroupNoticeRequest (text comes back as IM 37)
  , vaGiveInventory :: LLUUID -> LLUUID -> String -> Int -> IO ()  -- targetId, itemId, itemName, assetType
  , vaRequestParcelInfo :: LLUUID -> IO ()  -- parcel UUID → ParcelInfoRequest
  , vaObjectSelect :: [Word32] -> IO ()        -- send ObjectSelect to server
  , vaObjectDeselect :: [Word32] -> IO ()      -- send ObjectDeselect to server
  , vaObjectUpdate :: Word32 -> Word8 -> [Float] -> IO ()  -- localId, updateType, data
  , vaCreateCube :: IO (Either String (Float, Float, Float))  -- Build "Create Cube": ObjectAdd ahead of us; Left = why not sent
  , vaAttachToSkull :: Word32 -> IO ()           -- object menu "Attach to Skull": ObjectAttach, Skull + Add flag
  , vaAttachAt :: Word8 -> Word32 -> IO ()        -- [STEP-A] object menu "Attach...": ObjectAttach at a point byte (Add flag included)
  , vaDeRezMenu :: BP.DeRezAction -> Word32 -> IO (Either String LLUUID)  -- [STEP-A] Take / Take Copy / Delete (Trash)
  , vaDropAttachment :: Word32 -> IO ()           -- [STEP-A] avatar menu "Drop": ObjectDrop (Low 114) for our worn attachment root
  , vaDetachObjectByFullId :: LLUUID -> IO Bool  -- detach worn attachment by object ROOT fullID (HUD ctx menu)
  , vaLogout :: IO ()  -- #5 (2026-09-12): log out — exit the main loop into the normal sessionCleanup path (OpenGirl wires this to `writeIORef runningRef False`)
  }

-- | Shared self-action bodies used by both widget dispatch and the named
-- command registry.  Keeping these wrappers here means the registry closes
-- over 'ViewerActions' without copying a second implementation of an action.
{-# INLINE teleportHomeAction #-}
teleportHomeAction :: ViewerActions -> IO ()
teleportHomeAction = vaTeleportHome

-- | Shared named-region teleport body for UI and typed registry callers. A
-- cached region handle executes immediately; otherwise the existing map-name
-- search owns completion through 'wmsPendingTeleport'.
{-# INLINE teleportRegionAction #-}
teleportRegionAction :: GUIState -> ViewerActions -> T.Text -> Float -> Float -> Float -> IO ()
teleportRegionAction gs va region x y z = do
  let wms = gsWorldMap gs
  regions <- readIORef (wmsRegions wms)
  let matches = [ri | ri <- Map.elems regions,
                 T.toCaseFold (T.strip (mriName ri)) == T.toCaseFold region]
  case matches of
    ri : _ -> do
      let handle = gridToRegionHandle (fromIntegral (mriGridX ri))
                                      (fromIntegral (mriGridY ri))
      vaTeleportToRegion va handle x y z
      guiLogInfo gs $ "[Teleport] Teleporting to " ++ T.unpack (mriName ri)
    [] -> do
      writeIORef (wmsPendingTeleport wms) (Just (region, x, y, z))
      vaSearchMapName va (T.unpack region)
      guiLogInfo gs $ "[Teleport] Searching grid for '" ++ T.unpack region ++ "'..."

-- | Teleport to a landmark from the account's Landmarks folder (Landmarks C1): the
-- panel row, /goto, universal search and Ellie's tp.landmark all come here, and this
-- goes to 'vaTeleportLandmark' with the item's ASSET id (TeleportLandmarkRequest).
{-# INLINE teleportLandmarkAction #-}
teleportLandmarkAction :: GUIState -> ViewerActions -> ServerLandmark -> IO ()
teleportLandmarkAction gs va landmark =
  case uuidFromString (T.unpack (slAssetId landmark)) of
    Just asset | not (isNull asset) -> do
      vaTeleportLandmark va asset
      guiLogInfo gs $ "[Landmarks] Teleporting to " ++ T.unpack (slName landmark)
    _ -> guiLogWarn gs $ "[Landmarks] Can't teleport to " ++ T.unpack (slName landmark)
                      ++ ": the landmark has no asset id"

-- | An entry of the read-only "Old local bookmarks" section: region + position, as before.
{-# INLINE teleportOldBookmarkAction #-}
teleportOldBookmarkAction :: GUIState -> ViewerActions -> Landmark -> IO ()
teleportOldBookmarkAction gs va landmark =
  teleportRegionAction gs va (T.strip (lmRegion landmark))
    (lmX landmark) (lmY landmark) (lmZ landmark)

{-# INLINE focusCameraAction #-}
focusCameraAction :: ViewerActions -> (Float, Float, Float) -> IO ()
focusCameraAction = vaFocusCamera

-- | Answer an object's offer (9) from its payload ('IMD.objectOfferPayload': the offer's sender, then
-- its ID): Accept = 10, Decline = 11, to the offer's sender with the offer's ID ('IMD.taskOfferReply'),
-- over the existing IM send (empty BinaryBucket). The toast and the notification modal both answer
-- here, and an answer clears both (the pending notification by the offer's ID, the toast by its
-- payload), so an offer is answered once. Local chat gets the outcome line. One stdout line per
-- answer: the live legs read what went out.
answerObjectOffer :: GUIState -> ViewerActions -> String -> IMD.TaskOfferAnswer -> BS.ByteString -> IO ()
answerObjectOffer gs va myName answer payload = case IMD.taskOfferReply answer payload of
  Just r -> do
    let toId  = LLUUID (IMD.torToAgent r)
        offId = LLUUID (IMD.torId r)
        dlg   = fromEnum (IMD.torDialog r)
        key   = IMD.objectOfferPayload (IMD.torToAgent r) (IMD.torId r)
        isThisOffer t = T.unpack (tnTitle t) == IMD.objectOfferTitle && tnData t == key
    vaSendIM va toId offId myName "" dlg
    putStrLn $ "[OBJ-OFFER] answer=" ++ show answer ++ " dialog=" ++ show dlg
            ++ " to=" ++ maskAvatarId (uuidToString toId) ++ " id=" ++ uuidToString offId
    hFlush stdout
    pending <- guiTakePendingNotif gs PendingObjectOffer (IMD.torId r)
    atomicModifyIORef' (gsToasts gs) (\ts -> (filter (not . isThisOffer) ts, ()))
    let outcome = case pending of
          Just n  -> IMD.objectOfferOutcome answer (T.unpack (pnSenderName n)) (T.unpack (pnMessage n))
          Nothing -> if answer == IMD.TaskOfferAccept
                       then "Accepted an object's offer."
                       else "Declined an object's offer. " ++ IMD.objectOfferDeclineNote
    guiAddChat gs "[Inventory]" outcome 0
    guiLogInfo gs $ "[Inventory] " ++ outcome
  Nothing -> guiLogInfo gs "[Inventory] Object offer: its details could not be read, nothing sent"

-- | Camera-focus outcomes go to the in-viewer console AND the run log: the
-- owner reports "clicking a name and orbiting seems broken" and the only witness
-- used to be the console he cannot paste (2026-09-13).
camLog :: GUIState -> String -> IO ()
camLog gs msg = guiLogInfo gs msg >> putStrLn msg

-- | 'camLog' for a line that names a resident. The in-viewer console keeps the
-- name (and the key digits, when given) because the user sees those on their own
-- screen; the run log leaves the PC inside a bug report, so its copy carries
-- @name#xxxx@ and @av#xxxx@ only (Envy 2026-12-15). Every camera line with a
-- resident's name goes through here: the privmask gate refuses a 'camLog' call
-- that unpacks a name.
camLogAv :: GUIState -> String -> T.Text -> String -> Maybe (String, String, String) -> IO ()
camLogAv gs pre name post key = do
  let (shownKey, maskedKey) = case key of
        Just (kPre, uuid36, kPost) -> (kPre ++ take 8 uuid36 ++ kPost, kPre ++ maskAvatarId uuid36 ++ kPost)
        Nothing                    -> ("", "")
  guiLogInfo gs (pre ++ T.unpack name ++ post ++ shownKey)
  putStrLn (pre ++ maskAvatarName (T.unpack name) ++ post ++ maskedKey)

{-# INLINE toggleFlyAction #-}
toggleFlyAction :: ViewerActions -> IO Bool
toggleFlyAction = vaToggleFly

{-# INLINE standUpAction #-}
standUpAction :: ViewerActions -> IO ()
standUpAction = vaStandUp

-- | "Get up", the stuck-in-a-seat-or-animation escape (Yeuph B2, 2026-11-09): stand up (RLV-guarded like
-- every user stand), then stop every animation the sim lists on us. One action for the status bar
-- button (7019) and its key; harmless when standing with nothing playing. The stdout line is the
-- BoxName input leg's witness that the action ran.
{-# INLINE getUpAction #-}
getUpAction :: GUIState -> ViewerActions -> IO ()
getUpAction gs va = do
  rlvGuardStand gs (standUpAction va)
  vaStopAllAnims va
  guiLogInfo gs "[Movement] Get up: standing up, stopping all animations"
  putStrLn "[GETUP] stand + stop all animations"
  hFlush stdout

-- | Open the Pay window; for an object, also ask it for its own pay amounts (RequestPayPrice, Low 161). Its
-- PayPriceReply (Low 162) fills the buttons and the default amount ('guiApplyPayPrice'). People keep the standard set.
{-# INLINE openPayDialog #-}
openPayDialog :: GUIState -> ViewerActions -> LLUUID -> T.Text -> Bool -> IO ()
openPayDialog gs va target name isAv = openPayDialogWith gs va target name isAv ""

-- | 'openPayDialog' with @prefill@ in the amount box (/pay N and /pay name N, r2 P4: they open the window, never pay).
{-# INLINE openPayDialogWith #-}
openPayDialogWith :: GUIState -> ViewerActions -> LLUUID -> T.Text -> Bool -> T.Text -> IO ()
openPayDialogWith gs va target name isAv prefill = do
  guiOpenPayDialogWith gs target name isAv prefill
  unless isAv $ do
    vaRequestPayPrice va target
    putStrLn $ "[PAYPRICE] requested for " ++ T.unpack name
    hFlush stdout

-- | r2 P3: an object's Pay window that has no reply after 'payPriceTimeoutSec' asks ONCE more, then gives up to the
-- explicit "didn't send its pay amounts" state. Render thread, every frame (a plain IORef read when nothing waits).
{-# INLINE payPriceTick #-}
payPriceTick :: GUIState -> ViewerActions -> Double -> IO ()
payPriceTick gs va now = do
  step <- guiPayPriceStep gs now
  case step of
    Just (PriceAskAgain, target) -> do
      vaRequestPayPrice va target
      putStrLn "[PAYPRICE] no reply yet; asked once more"
      hFlush stdout
    Just (PriceGiveUp, _) -> do
      putStrLn "[PAYPRICE] no reply after the re-request; the window says the object sent no pay amounts"
      hFlush stdout
    _ -> pure ()

-- | Run a user-initiated stand-up unless an object holds @unsit=n; otherwise
-- tell the user and do nothing. Every user stand path goes through this.
{-# INLINE rlvGuardStand #-}
rlvGuardStand :: GUIState -> IO () -> IO ()
rlvGuardStand gs = rlvGuard gs rlvBlocksStand "Can't stand up: an object holds @unsit=n"

-- | Run a user-initiated sit (object or ground) unless an object holds @sit=n.
{-# INLINE rlvGuardSit #-}
rlvGuardSit :: GUIState -> IO () -> IO ()
rlvGuardSit gs = rlvGuard gs rlvBlocksSit "Can't sit: an object holds @sit=n"

{-# INLINE rlvGuard #-}
rlvGuard :: GUIState -> (RLVStateData -> IO Bool) -> String -> IO () -> IO ()
rlvGuard gs blocks msg act = do
  mst <- readIORef (gsRlvState gs)
  blocked <- maybe (pure False) blocks mst
  if blocked then rlvRefusedNotice gs msg else act

-- | Send one line of the user's own local chat through the RLV chat rules
-- (@sendchat, @chatshout, @chatnormal, @chatwhisper, @redirchat; see
-- 'rlvOutgoingChat'). Every user chat send goes through this. Returns the
-- (chat type, first channel) actually sent, or Nothing when the line was
-- blocked (one [RLV] log line + toast). A changed line logs once, no toast.
{-# INLINE rlvSendLocalChat #-}
rlvSendLocalChat :: GUIState -> ViewerActions -> Int -> Int -> String -> IO (Maybe (Int, Int))
rlvSendLocalChat gs va chatType channel msg = do
  mst <- readIORef (gsRlvState gs)
  rules <- maybe (pure rlvNoChatRules) rlvReadChatRules mst
  case rlvOutgoingChat rules chatType channel msg of
    RLVChatSendAsIs -> do
      vaSendChat va chatType channel msg
      pure (Just (chatType, channel))
    RLVChatSendAs t chans m -> do
      putStrLn ("[RLV] chat type " ++ show chatType ++ " -> " ++ show t ++ ", channel 0 -> " ++ show chans)
      mapM_ (\c -> vaSendChat va t c m) chans
      pure (Just (t, case chans of { (c:_) -> c; [] -> channel }))
    RLVChatBlock why -> do
      rlvRefusedNotice gs why
      pure Nothing

-- | An RLV restriction stopped the user's action: one log line + a short toast.
{-# INLINE rlvRefusedNotice #-}
rlvRefusedNotice :: GUIState -> String -> IO ()
rlvRefusedNotice gs msg = do
  putStrLn ("[RLV] " ++ msg)
  dur <- readIORef (gsToastDuration gs)
  _ <- guiAddToast gs (T.pack "RLV") (T.pack msg) [] BS.empty dur
  pure ()

{-# INLINE hoverHeightAction #-}
hoverHeightAction :: ViewerActions -> Double -> IO ()
hoverHeightAction = vaSetHoverHeight

-- | Point the camera at an avatar's HEAD, using the PRECISE scene position.
--
-- Why not gsNearby's coordinates: those come from CoarseLocationUpdate, whose Z is
-- one byte in units of 4 m. Even correctly scaled that is a 4 m quantum, so the
-- framing was "always wrong" and sometimes underground. The C++ scene store has the
-- real avatar transform, keyed by full UUID, so prefer it and fall back to the
-- coarse value only when the avatar is not in the scene (out of draw distance).
--
-- avatarHeadOffset: the ObjectUpdate position of an avatar sits at its centre, so
-- the head is roughly +0.8 m. Aiming there rather than at the root is what makes
-- the orbit frame the face instead of the chest.
avatarHeadOffset :: Float
avatarHeadOffset = 0.8

focusAvatarHead :: GUIState -> ViewerActions -> NearbyAvatar -> IO ()
focusAvatarHead gs va na = do
  scene <- sceneGetAvatars 256
  let wantBytes = case uuidFromString (T.unpack (naUUID na)) of
        Just uid -> Just (uuidBytes uid)
        Nothing  -> Nothing
      precise = case wantBytes of
        Nothing -> Nothing
        Just wb -> case find (\c -> csoFullId c == wb) scene of
          Just c  -> Just (csoPosX c, csoPosY c, csoPosZ c)
          Nothing -> Nothing
  case precise of
    Just (px, py, pz) -> do
      focusCameraAction va (px, py, pz + avatarHeadOffset)
      camLogAv gs "[Camera] Focused on " (naName na) (" (scene z=" ++ show pz ++ ")") Nothing
    Nothing -> do
      -- Coarse fallback: 4 m quantised, better than nothing but visibly imprecise.
      focusCameraAction va (naX na, naY na, naZ na + avatarHeadOffset)
      camLogAv gs "[Camera] Focused on " (naName na) " (coarse - not in scene)" Nothing

-- | The UUID a chat row was recorded with, if it has a usable one.
--
-- ⚠ 'uuidFromString' maps "" to Just nullUUID -- deliberately, for the wire
-- decoders -- so a plain `case uuidFromString ... of Just uid` would treat EVERY
-- sourceless row (object chat, system lines, replayed history) as a resident
-- whose key is all zeroes, and then report that resident missing. Both the
-- empty string and the null key mean "no speaker here", and both must fall
-- through to the name match.
chatSenderKey :: T.Text -> Maybe LLUUID
chatSenderKey t
  | T.null t  = Nothing
  | otherwise = case uuidFromString (T.unpack t) of
      Just uid | not (isNull uid) -> Just uid
      _                           -> Nothing

-- | Orbit-focus an avatar identified only by UUID bytes (the IM session key).
--
-- Same camera action as clicking a resident in the Nearby list — deliberately so:
-- it calls the same 'focusCameraAction' with the same 'avatarHeadOffset', so the
-- resulting camera state is identical and there is no second "IM camera" mode to
-- keep in sync. The difference from 'focusAvatarHead' is only the INPUT: an IM
-- session carries a UUID and a name, not a radar row.
--
-- "Within sim" is exactly the scene lookup Nearby uses: the UUID must resolve to a
-- live avatar in the C++ scene store. The coarse radar list is the second chance
-- (in-region but beyond draw distance, where CoarseLocationUpdate's 4 m Z quantum
-- is all we have). Neither hit => the resident is not here; say so and move the
-- camera nowhere, rather than flying it to a stale or zeroed position.
focusAvatarByUUID :: GUIState -> ViewerActions -> BS.ByteString -> T.Text -> IO ()
focusAvatarByUUID gs va keyBytes name = do
  scene <- sceneGetAvatars 256
  case find (\c -> csoFullId c == keyBytes) scene of
    Just c -> do
      focusCameraAction va (csoPosX c, csoPosY c, csoPosZ c + avatarHeadOffset)
      camLogAv gs "[Camera] Focused on " name "" Nothing
    Nothing -> do
      avatars <- readIORef (gsNearby gs)
      let sameUuid na = case uuidFromString (T.unpack (naUUID na)) of
            Just u  -> uuidBytes u == keyBytes
            Nothing -> False
      case find sameUuid avatars of
        Just na -> do
          focusCameraAction va (naX na, naY na, naZ na + avatarHeadOffset)
          camLogAv gs "[Camera] Focused on " name " (coarse - not in scene)" Nothing
        Nothing ->
          -- Carry the first 8 hex of the key into the miss line. When a click
          -- does nothing, this is the difference between "we looked for the
          -- wrong person" and "that person really is not here" -- and it is the
          -- only thing in the log that says WHICH resident was looked for when
          -- two of them share a display name (yeuph 2026-09-13).
          camLogAv gs "[Camera] " name " is not in this region"
                       (Just (" (uuid ", uuidToString (LLUUID keyBytes), ")"))

-- | IM surfaces (docked tab + pop-out) address a conversation by its stable
-- key-order slot; resolve that slot back to the partner and orbit-focus them.
-- Group sessions are skipped: there is no single avatar to frame.
focusIMPartnerSlot :: GUIState -> ViewerActions -> Int -> IO ()
focusIMPartnerSlot gs va idx = do
  sessions <- readIORef (gsIMSessions gs)
  when (idx >= 0 && idx < Map.size sessions) $ do
    let (key, sess) = Map.elemAt idx sessions
    if isGroup sess
      then guiLogInfo gs "[Camera] Group chat has no single resident to focus"
      else focusAvatarByUUID gs va key (isPartnerName sess)

{-# INLINE peopleCapabilities #-}
peopleCapabilities :: GUIState -> ViewerActions -> String -> PeopleController.PeopleCapabilities
peopleCapabilities gs va myName = PeopleController.PeopleCapabilities
 { PeopleController.peopleRequest = \qid query offset -> withResident qid $ \requestID -> do
     setInputBuf (fromIntegral W.psSearchText) (T.unpack query)
     vaSearchPeople va requestID (T.unpack query) offset
 , PeopleController.peopleProfile = \uid -> withResident uid (vaRequestProfile va)
 , PeopleController.peopleOpenIM = \uid -> withResident uid $ \target -> do
     name <- peopleDisplayName gs uid
     guiOpenIMSession gs (uuidBytes target) name
 , PeopleController.peopleFriend = \uid -> withResident uid (\target -> vaOfferFriendship va target myName)
 , PeopleController.peopleTeleport = \uid -> withResident uid (\target -> vaOfferTeleport va target myName)
 , PeopleController.peopleOpenPay = \uid -> withResident uid $ \target -> do
     name <- peopleDisplayName gs uid
     guiOpenPayDialog gs target name True
 , PeopleController.peopleBlock = \uid blocked ->
     if blocked then guiMuteAvatar gs (T.unpack uid) else guiUnmuteAvatar gs (T.unpack uid)
 }
 where
  withResident text action=case uuidFromString(T.unpack text) of
   Just uid | not(isNull uid) -> action uid
   _ -> pure()

{-# INLINE peopleDisplayName #-}
peopleDisplayName :: GUIState -> T.Text -> IO T.Text
peopleDisplayName gs uid = do
 names <- readIORef(gsNameCache gs)
 model <- readIORef(pssModel(gsPeopleSearch gs))
 let facts=PeopleModel.emptyPeopleFacts{PeopleModel.pfNames=Map.fromList[(T.pack k,T.pack v)|(k,v)<-Map.toList names]}
 pure $ maybe uid (PeopleModel.peopleName facts) (PeopleModel.lookupPeopleResult uid model)

{-# INLINE startPeopleSearch #-}
startPeopleSearch :: GUIState -> ViewerActions -> String -> IO ()
startPeopleSearch gs va query=startPeoplePage gs va query 0

{-# INLINE startPeoplePage #-}
startPeoplePage :: GUIState -> ViewerActions -> String -> Int -> IO ()
startPeoplePage gs va query offset=do
 now <- getCurrentTime
 qid <- generateUUID
 outcome <- PeopleController.startPeopleQuery (gsPeopleSearch gs) (peopleCapabilities gs va "")
   now (T.pack(uuidToString qid)) (T.pack query) offset
 case outcome of
  Left message -> guiLogWarn gs ("[People] " ++ T.unpack message)
  Right _ -> guiLogInfo gs ("[People] Requested page offset=" ++ show offset ++ " qid=" ++ uuidToString qid)

-- | Start a Group Search (DirFindQuery for groups, page 0). Shared by the Search button and Enter in the field;
-- blank text sends nothing.
startGroupSearch :: GUIState -> ViewerActions -> String -> IO ()
startGroupSearch gs va query = do
  let gss = gsGroupSearchSt gs
  unless (null query) $ do
    writeIORef (gssSearchText gss) (T.pack query)
    writeIORef (gssSearching gss) True
    writeIORef (gssResults gss) Seq.empty
    writeIORef (gssSelectedIdx gss) Nothing
    writeIORef (gssPageOffset gss) 0
    qid <- case uuidFromString "00000000-0000-0000-0000-000000000004" of
             Just uid -> return uid
             Nothing  -> return (LLUUID BS.empty)
    vaSearchGroups va qid query 0

-- | Handle all UI events from the main mapM_ block in the frame loop.
-- This covers button clicks and text inputs that require network actions.
handleUIEvents :: GUIState -> ViewerActions -> String -> String -> [UIEvent] -> IO ()
handleUIEvents gs va firstName lastN events = do
  getMonotonicTime >>= payPriceTick gs va   -- r2 P3: an object's Pay window re-asks once, then gives up
  let myName = firstName ++ " " ++ lastN
      logConsole = guiLog gs
      -- llTextBox Submit (lane-DEVTOOLS 12-05): ScriptDialogReply index 0 with the typed line as the label (the
      -- sender caps it at 254 UTF-8 bytes on a whole char); a no-op unless the open dialog is a text box.
      -- The button reads the line's live buffer; Enter takes the text its TextChanged reported (the engine
      -- empties a line on Enter: the Pay box, TextChanged 17050, puts it back by hand).
      submitTextBox readTyped = do
        maybeDlg <- readIORef (gsScriptDialog gs)
        case maybeDlg of
          Just sd | ScriptPrompts.isTextBoxDialog (sdButtons sd) -> do
            typed <- readTyped
            vaScriptDialogReply va (LLUUID (sdObjectID sd)) (sdChannel sd) 0 typed
            logConsole $ "[Dialog] Text box reply sent (" ++ show (length typed) ++ " chars)"
            guiClearScriptDialog gs
          _ -> pure ()
  mapM_ (\evt -> case evt of
    -- 1001 = Chat panel input (Panels.hs:1182), 1002 = chat overlay input
    -- (Panels.hs:1271, renderChatOverlay). BOTH render from gsChatInput, but
    -- only 1001 was dispatched here, so the overlay's Enter reached nothing and
    -- sent nothing — the overlay looked live only because it *renders* fine.
    -- handleChatInput is the sole send path and this was its sole entry point.
    TextChanged eid | eid == 1001 || eid == 1002 -> do
      text <- getLastInputText
      -- Sending resumes following (yeuph 2026-09-13: "I keep having to scroll
      -- down"). Typing a line is an explicit "I am at the live end of this
      -- conversation", so it clears the scroll lock and re-arms the bottom kick;
      -- the per-frame ScrollFollowBottom keeps it there afterwards.
      writeIORef (gsChatScrollLock gs) False
      writeIORef (gsChatNewSinceLock gs) 0
      writeIORef (gsChatScrollBottom gs) True
      handleChatInput gs va myName text
    ButtonClicked 7010 -> do
      teleportHomeAction va
      guiLogInfo gs "[Teleport] Teleporting home..."
    ButtonClicked 7019 -> getUpAction gs va  -- status bar "Get up" (the key arrives here too)
    -- DJ Mode: Announce now-playing to local chat (opt-in, copyright-gated). (dj-panel 1b)
    ButtonClicked 7060 -> do
      let dj = gsDJ gs
      optIn <- readIORef (djAnnounceOptIn dj)
      title <- readIORef (djNowPlaying dj)
      shout <- readIORef (djAnnounceShout dj)
      if optIn && not (T.null title)
        then do
          let chatType = if shout then 2 else 1   -- 2 = shout (30m), 1 = say (20m)
              msg = "\9834 Now playing: " ++ T.unpack title
          sent <- rlvSendLocalChat gs va chatType 0 msg
          forM_ sent $ \(t, _) -> guiAddChat gs "(me)" msg t
        else guiLogInfo gs "[DJ] Announce skipped: enable the opt-in and wait for a track title."
    -- Minimap: zoom in (7501)
    ButtonClicked 7501 -> do
      z <- readIORef (gsMinimapZoom gs)
      writeIORef (gsMinimapZoom gs) (min 4.0 (z * 1.5))
    -- Minimap: zoom out (7502)
    ButtonClicked 7502 -> do
      z <- readIORef (gsMinimapZoom gs)
      writeIORef (gsMinimapZoom gs) (max 0.5 (z / 1.5))
    -- Minimap: toggle labels (7503)
    ButtonClicked 7503 ->
      modifyIORef' (gsMinimapLabels gs) not
    -- UI theme picker (Preferences > Graphics): apply live + persist to ui_theme.txt (yeuph 2026-07-03)
    SliderChanged 19180 value -> do
      let amount = clampUiFrost value
      writeIORef (gsUiFrost gs) amount
      saveUiFrost amount
      rendererSetUiFrost (realToFrac amount)
    ButtonClicked 19060 -> do
      writeIORef (gsUiTheme gs) 0; saveUiTheme 0; rendererApplyTheme 0
    ButtonClicked 19061 -> do
      writeIORef (gsUiTheme gs) 1; saveUiTheme 1; rendererApplyTheme 1
    ButtonClicked 19062 -> do
      writeIORef (gsUiTheme gs) 2; saveUiTheme 2; rendererApplyTheme 2
    -- UI scale picker (#10, Preferences > Graphics): apply live + persist to ui_scale.txt
    ButtonClicked 19063 -> do
      writeIORef (gsUiScale gs) 0.5;  saveUiScale 0.5;  rendererSetUiScale 0.5
    ButtonClicked 19064 -> do
      writeIORef (gsUiScale gs) 0.75; saveUiScale 0.75; rendererSetUiScale 0.75
    ButtonClicked 19065 -> do
      writeIORef (gsUiScale gs) 1.0;  saveUiScale 1.0;  rendererSetUiScale 1.0
    ButtonClicked 19066 -> do
      writeIORef (gsUiScale gs) 1.5;  saveUiScale 1.5;  rendererSetUiScale 1.5
    ButtonClicked 19067 -> do
      writeIORef (gsUiScale gs) 2.0;  saveUiScale 2.0;  rendererSetUiScale 2.0
    ButtonClicked 4202 -> do  -- Inspector "Touch"
      maybePick <- readIORef (gsPickedObject gs)
      case maybePick of
        Just po -> do
          vaTouchObject va (poLocalID po)
          logConsole $ "[Touch] Touched object #" ++ show (poLocalID po) ++ " (" ++ T.unpack (poName po) ++ ")"
        Nothing -> pure ()
    ButtonClicked 4203 -> do  -- Inspector "Sit"
      maybePick <- readIORef (gsPickedObject gs)
      case maybePick of
        Just po -> rlvGuardSit gs $ do
          vaSitOnObject va (poFullID po)
          vaSendAgentSit va
          logConsole $ "[Sit] Sitting on #" ++ show (poLocalID po)
        Nothing -> pure ()
    ButtonClicked 4204 -> do  -- Inspector "Pay" → open pay dialog
      maybePick <- readIORef (gsPickedObject gs)
      case maybePick of
        Just po -> openPayDialog gs va (poFullID po) (poName po) (poType po == "Avatar")
        Nothing -> pure ()
    ButtonClicked 4205 -> do  -- Inspector "Profile" (avatars only)
      maybePick <- readIORef (gsPickedObject gs)
      case maybePick of
        Just po | poType po == "Avatar" ->
          vaRequestProfile va (poFullID po)
        _ -> pure ()
    ButtonClicked 4206 -> do  -- Inspector "Copy UUID"
      maybePick <- readIORef (gsPickedObject gs)
      case maybePick of
        Just po -> do
          let uuid = uuidToString (poFullID po)
          _ <- vaCopyToClipboard va uuid
          guiAddChat gs "[System]" "Key copied to clipboard" 0
        Nothing -> pure ()
    ButtonClicked btn | btn == 20240 || btn == 20241 -> do  -- About Land "Copy" (Owner / Group UUID)
      pg <- readIORef (gsParcelGeneral gs)
      resolve <- guiPartyResolver gs
      let pl = (if btn == 20240 then NL.ownerLabel else NL.groupLabel) resolve pg
      case NL.plUUID pl of
        Just uuid -> do
          _ <- vaCopyToClipboard va uuid
          guiAddChat gs "[System]" "Key copied to clipboard" 0
        Nothing -> pure ()
    ButtonClicked 4211 -> do  -- Profile "Message"
      prof <- readIORef (gsProfile gs)
      case prof of
        Just p -> case uuidFromString (apAvatarId p) of
          Just uid -> do
            let avKey = uuidBytes uid
            guiOpenIMSession gs avKey (T.pack (apName p))
          Nothing -> pure ()
        Nothing -> pure ()
    ButtonClicked 4214 -> do  -- Profile "TP Offer"
      prof <- readIORef (gsProfile gs)
      case prof of
        Just p -> case uuidFromString (apAvatarId p) of
          Just uid -> do
            vaOfferTeleport va uid myName
            logConsole $ "[TP] Offered teleport to " ++ apName p
          Nothing -> pure ()
        Nothing -> pure ()
    ButtonClicked 4215 -> do  -- Profile "Add Friend"
      prof <- readIORef (gsProfile gs)
      case prof of
        Just p -> case uuidFromString (apAvatarId p) of
          Just uid -> do
            vaOfferFriendship va uid myName
            logConsole $ "[Friends] Offered friendship to " ++ apName p
          Nothing -> pure ()
        Nothing -> pure ()
    ButtonClicked 4213 -> do  -- Profile "Mute/Unmute"
      prof <- readIORef (gsProfile gs)
      case prof of
        Just p -> do
          muted <- guiIsMuted gs (apAvatarId p)
          if muted
            then do
              guiUnmuteAvatar gs (apAvatarId p)
              logConsole $ "[Mute] Unmuted " ++ apName p
            else do
              guiMuteAvatar gs (apAvatarId p)
              logConsole $ "[Mute] Muted " ++ apName p
        Nothing -> pure ()
    ButtonClicked 4212 -> do  -- Profile "Pay" → open pay dialog
      prof <- readIORef (gsProfile gs)
      case prof of
        Just p -> case uuidFromString (apAvatarId p) of
          Just uid -> guiOpenPayDialog gs uid (T.pack (apName p)) True
          Nothing -> pure ()
        Nothing -> pure ()
    ButtonClicked 4216 -> do  -- Profile "Edit Profile"
      guiStartProfileEdit gs
      -- The engine's input box shows only what setInputBuf puts in it, so the About goes in
      -- here (it opened EMPTY until 10-24). An About over 500 B (ProfileEdit.aboutEditByteCap)
      -- does not fit: Panels shows it read-only instead and offers no Save.
      prof <- readIORef (gsProfile gs)
      forM_ prof $ \p ->
        when (ProfileEdit.aboutEditable (T.pack (apAboutText p))) $ do
          setInputBuf 4219 (apAboutText p)
          -- An engine from before 10-26 holds 255 bytes there, not 500: it cuts a longer About and
          -- Save would send the cut text over the server's copy. Read the box back; cut -> no edit.
          back <- getInputBuf 4219
          when (back /= apAboutText p) $ do
            guiCancelProfileEdit gs
            logConsole ("[Profile] Edit refused: the About box kept " ++ show (length back) ++ " of "
                        ++ show (length (apAboutText p)) ++ " characters (engine older than the About cap)")
            _ <- guiAddToast gs "Profile not editable" (T.pack "This engine's About box is too small for your About; nothing was changed.") [] BS.empty 5.0
            pure ()
    ButtonClicked 4217 -> do  -- Profile "Save" (edit mode)
      prof <- readIORef (gsProfile gs)
      ourAgent <- readIORef (gsOurAgentId gs)
      case prof of
        Just p | apAvatarId p == ourAgent, not (null ourAgent) -> do
          -- Read the BOX (what the user sees), not the last Enter. Every other field goes back
          -- exactly as last read: the update sets them all on the server.
          box <- T.pack <$> getInputBuf 4219
          case profileFieldsOf p of
            Nothing -> logConsole "[Profile] Not saved: the profile's picture IDs could not be read"
            Just readBack -> case ProfileEdit.profileSave readBack box of
              Left why -> do
                logConsole ("[Profile] Save refused, nothing sent: " ++ show why)
                _ <- guiAddToast gs "Profile not saved" (ProfileEdit.refusalText why) [] BS.empty 5.0
                pure ()
              Right toSend -> do
                vaUpdateProfile va toSend
                -- Update local profile state with new about text
                writeIORef (gsProfile gs) (Just p { apAboutText = T.unpack (ProfileEdit.pfAbout toSend) })
                guiCancelProfileEdit gs
                logConsole "[Profile] Updated profile"
        _ -> logConsole "[Profile] Save refused: our own profile has not been read"
    ButtonClicked 4218 ->  -- Profile "Cancel" (edit mode)
      guiCancelProfileEdit gs
    TextChanged 4219 -> do  -- Profile about box: Enter (Ctrl+Enter is a new line)
      -- The engine clears the box on Enter; put the text back so the box keeps showing it
      -- and Save (which reads the box) sends it.
      text <- getLastInputText
      writeIORef (gsProfileEditAbout gs) (T.pack text)
      setInputBuf 4219 text
    ButtonClicked 4220 -> do  -- Profile "Copy Key"
      prof <- readIORef (gsProfile gs)
      case prof of
        Just p -> do
          _ <- vaCopyToClipboard va (apAvatarId p)
          guiAddChat gs "[System]" "Key copied to clipboard" 0
        Nothing -> pure ()
    -- [SLURL] URL buttons in local chat AND IM text (bug batch 2, section 1).
    ButtonClicked bid | bid >= fromIntegral W.urlBase && bid < fromIntegral (W.urlBase + W.urlSpan) ->
      urlClicked gs va bid
    -- Profile picks: TP to pick location (4230-4249)
    ButtonClicked bid | bid >= 4230 && bid < 4250 -> do
      picks <- guiGetProfilePicks gs
      let idx = fromIntegral (bid - 4230) :: Int
      when (idx < length picks) $ do
        let pp = picks !! idx
            (px, py, pz) = ppPosGlobal pp
            simName = T.unpack (ppSimName pp)
        if T.null (ppSimName pp)
          then logConsole "[Profile] Pick has no location"
          else do
            -- Search for the region to get its handle, then TP
            vaSearchMapName va simName
            logConsole $ "[Profile] Teleporting to pick: " ++ T.unpack (ppName pp) ++ " @ " ++ simName
    -- Context menu actions (4300-4306)
    ButtonClicked 4300 -> do  -- Context menu "Touch"
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm -> do
          vaTouchObject va (cmLocalID cm)
          logConsole $ "[Touch] " ++ T.unpack (cmName cm)
          guiCloseContextMenu gs
        Nothing -> pure ()
    ButtonClicked 4301 -> do  -- Context menu "Sit"
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm | cmObjType cm == "Avatar" -> do
          -- 2026-06-10 yeuph: Sit on an AVATAR (i.e. right-click self) =
          -- GROUND SIT (cross-legged), not an object-sit at the avatar uuid.
          rlvGuardSit gs $ do
            vaGroundSit va
            logConsole "[Sit] Ground sit"
          guiCloseContextMenu gs
        Just cm -> do
          rlvGuardSit gs $ do
            vaSitOnObject va (cmFullID cm)
            vaSendAgentSit va
            logConsole $ "[Sit] " ++ T.unpack (cmName cm)
          guiCloseContextMenu gs
        Nothing -> pure ()
    ButtonClicked 4319 -> do  -- Context menu "Stand Up" (2026-06-10 yeuph)
      rlvGuardStand gs $ do
        standUpAction va
        logConsole "[Stand] Stand up requested"
      guiCloseContextMenu gs
    ButtonClicked 4302 -> do  -- Context menu "Pay"
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm -> do
          openPayDialog gs va (cmFullID cm) (cmName cm) (cmObjType cm == "Avatar")
          guiCloseContextMenu gs
        Nothing -> pure ()
    ButtonClicked 4303 -> do  -- Context menu "Profile" (avatars)
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm | cmObjType cm == "Avatar" -> do
          vaRequestProfile va (cmFullID cm)
          guiCloseContextMenu gs
        _ -> pure ()
    ButtonClicked 4304 -> do  -- Context menu "IM" (avatars)
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm | cmObjType cm == "Avatar" -> do
          let avKey = uuidBytes (cmFullID cm)
              uid = uuidToString (cmFullID cm)
          -- 2026-09-13: the menu may have been opened before the name reply
          -- landed; resolve again at click time and never title a conversation
          -- "(unknown)" (the UUID is the honest fallback, and the session is
          -- renamed when the name arrives -- see guiOpenIMSession).
          nameCache <- readIORef (gsNameCache gs)
          let known = not (T.null (cmName cm)) && cmName cm /= "(unknown)"
              partner = case Map.lookup uid nameCache of
                Just n | not (null n) -> T.pack n
                _ | known -> cmName cm
                  | otherwise -> T.pack uid
          guiOpenIMSession gs avKey partner
          guiCloseContextMenu gs
        _ -> pure ()
    ButtonClicked 4308 -> do  -- Context menu "TP Offer" (avatars)
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm | cmObjType cm == "Avatar" -> do
          vaOfferTeleport va (cmFullID cm) myName
          guiLogInfo gs $ "[TP] Offered teleport to " ++ T.unpack (cmName cm)
          guiCloseContextMenu gs
        _ -> pure ()
    ButtonClicked 4309 -> do  -- Context menu "Add Friend" (avatars)
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm | cmObjType cm == "Avatar" -> do
          vaOfferFriendship va (cmFullID cm) myName
          guiLogInfo gs $ "[Friends] Offered friendship to " ++ T.unpack (cmName cm)
          guiCloseContextMenu gs
        _ -> pure ()
    ButtonClicked 4311 -> do  -- Context menu "Zoom" (focus camera)
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm -> do
          -- Use the cached position from nearby avatars or scene objects
          avatars <- readIORef (gsNearby gs)
          let avMatch = find (\av -> case uuidFromString (T.unpack (naUUID av)) of
                Just uid -> uid == cmFullID cm
                Nothing -> False) avatars
          case avMatch of
            Just av -> do
              focusCameraAction va (naX av, naY av, naZ av)
              camLogAv gs "[Camera] Zoomed to " (cmName cm) "" Nothing
            Nothing -> camLogAv gs "[Camera] Zoomed to " (cmName cm) "" Nothing
          guiCloseContextMenu gs
        Nothing -> pure ()
    ButtonClicked 4310 -> do  -- Context menu "Mute/Unmute" (avatars)
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm | cmObjType cm == "Avatar" -> do
          let uuidStr = uuidToString (cmFullID cm)
          muted <- guiIsMuted gs uuidStr
          if muted
            then do
              guiUnmuteAvatar gs uuidStr
              guiLogInfo gs $ "[Mute] Unmuted " ++ T.unpack (cmName cm)
            else do
              guiMuteAvatar gs uuidStr
              guiLogInfo gs $ "[Mute] Muted " ++ T.unpack (cmName cm)
          guiCloseContextMenu gs
        _ -> pure ()
    ButtonClicked 4312 -> do  -- Context menu "Eject" (estate management)
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm | cmObjType cm == "Avatar" -> do
          vaEjectUser va (cmFullID cm)
          guiLogInfo gs $ "[Estate] Ejected " ++ T.unpack (cmName cm)
          guiCloseContextMenu gs
        _ -> pure ()
    ButtonClicked 4320 -> do  -- HUD context menu "Detach HUD"
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm | cmObjType cm == "HUD" -> do
          ok <- vaDetachObjectByFullId va (cmFullID cm)
          guiLogInfo gs $ if ok
            then "[HUD] Detached " ++ T.unpack (cmName cm)
            else "[HUD] Detach failed - no inventory bridge entry for " ++ T.unpack (cmName cm)
          guiCloseContextMenu gs
        _ -> pure ()
    ButtonClicked 4321 -> do  -- HUD context menu "Lock/Unlock Position"
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm | cmObjType cm == "HUD" -> do
          nowLocked <- hudToggleLock (cmHudState cm)
          guiLogInfo gs $ (if nowLocked then "[HUD] Locked position of "
                                        else "[HUD] Unlocked position of ")
                          ++ T.unpack (cmName cm)
          guiCloseContextMenu gs
        _ -> pure ()
    ButtonClicked 4313 -> do  -- Context menu "Ban" (estate ban)
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm | cmObjType cm == "Avatar" -> do
          vaEstBan va (cmFullID cm)
          guiLogInfo gs $ "[Estate] Banned " ++ T.unpack (cmName cm)
          guiCloseContextMenu gs
        _ -> pure ()
    ButtonClicked 4314 -> do  -- Context menu "Freeze"
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm | cmObjType cm == "Avatar" -> do
          vaFreezeUser va (cmFullID cm) True
          guiLogInfo gs $ "[Estate] Froze " ++ T.unpack (cmName cm)
          guiCloseContextMenu gs
        _ -> pure ()
    ButtonClicked 4315 -> do  -- Context menu "Unfreeze"
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm | cmObjType cm == "Avatar" -> do
          vaFreezeUser va (cmFullID cm) False
          guiLogInfo gs $ "[Estate] Unfroze " ++ T.unpack (cmName cm)
          guiCloseContextMenu gs
        _ -> pure ()
    ButtonClicked 4316 -> do  -- Context menu "Return" (return object to owner)
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm -> do
          vaReturnObject va (cmLocalID cm)
          guiLogInfo gs $ "[Return] Returned " ++ T.unpack (cmName cm) ++ " to owner"
          guiCloseContextMenu gs
        _ -> pure ()
    ButtonClicked 4322 -> do  -- Context menu "Attach to Skull" (own in-world object; keeps what is worn there)
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm | cmOwnedBySelf cm && cmInWorld cm -> do
          vaAttachToSkull va (cmLocalID cm)
          guiLogInfo gs $ "[Build] Asked to attach " ++ T.unpack (cmName cm) ++ " to Skull"
          guiCloseContextMenu gs
        _ -> pure ()
    -- [STEP-A] Object menu Take (4323) / Take Copy (4324) / Delete (4325): own in-world objects.
    -- While the Destination values are pending, sendDeRezMenu refuses (no packet) and says why.
    ButtonClicked bid | bid >= 4323 && bid <= 4325 -> do
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm | cmOwnedBySelf cm && cmInWorld cm -> do
          let act = case bid of
                4323 -> BP.DeRezTake
                4324 -> BP.DeRezTakeCopy
                _    -> BP.DeRezDelete
          r <- vaDeRezMenu va act (cmLocalID cm)
          case r of
            Right _  -> guiLogInfo gs $ "[Build] " ++ show act ++ ": " ++ T.unpack (cmName cm)
            Left why -> guiLogInfo gs $ "[Build] " ++ show act ++ " not sent: " ++ why
          guiCloseContextMenu gs
        _ -> pure ()
    -- [STEP-A] Avatar menu on one of OUR worn attachments: Detach (4327) goes through the
    -- existing COF-aware detach by the attachment ROOT's full id (Envy ruling 2); Drop (4328)
    -- sends ObjectDrop for the root's local id (Envy ruling 3: the COF is read after it in O6).
    ButtonClicked 4327 -> do
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm | Just (_, full) <- cmSelfAttach cm -> do
          ok <- vaDetachObjectByFullId va full
          guiLogInfo gs $ if ok
            then "[Build] Detached the worn item " ++ uuidToString full
            else "[Build] Detach failed - no inventory bridge entry for " ++ uuidToString full
          guiCloseContextMenu gs
        _ -> pure ()
    ButtonClicked 4328 -> do
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm | Just (lid, _) <- cmSelfAttach cm -> do
          vaDropAttachment va lid
          guiLogInfo gs $ "[Build] Asked to drop the worn item lid=" ++ show lid
          guiCloseContextMenu gs
        _ -> pure ()
    ButtonClicked 4326 ->  -- [STEP-A] "Attach...": show / hide the body-point list
      -- forced publish: the recv thread also swaps this IORef (guiSetContextMenuOwned)
      atomicModifyIORefForced_ (gsContextMenu gs) $ \m -> case m of
        Just cm -> Just $! cm { cmAttachList = not (cmAttachList cm) }
        Nothing -> Nothing
    ButtonClicked bid | fromIntegral bid >= BP.attachMenuFirstId
                      , fromIntegral bid <= BP.attachMenuFirstId + 46 -> do
      maybeCm <- readIORef (gsContextMenu gs)
      case [ p | (i, p, _) <- BP.attachMenuPoints attachmentPointNames, i == fromIntegral bid ] of
        (p:_) | Just cm <- maybeCm, cmOwnedBySelf cm && cmInWorld cm -> do
          vaAttachAt va (p .|. BP.attachAddFlag) (cmLocalID cm)
          guiLogInfo gs $ "[Build] Asked to attach " ++ T.unpack (cmName cm) ++ " at point " ++ show p
          guiCloseContextMenu gs
        _ -> pure ()
    ButtonClicked 4317 -> do  -- Context menu "Copy Key"
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm -> do
          let uuid = uuidToString (cmFullID cm)
          _ <- vaCopyToClipboard va uuid
          guiAddChat gs "[System]" "Key copied to clipboard" 0
          guiCloseContextMenu gs
        Nothing -> pure ()
    ButtonClicked 4318 -> do  -- Context menu "Watch/Unwatch"
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm -> do
          let uuid = uuidToString (cmFullID cm)
          watched <- guiIsWatched gs uuid
          if watched
            then do
              guiRemoveWatch gs uuid
              guiAddChat gs "[Watch]" ("Removed " ++ T.unpack (cmName cm) ++ " from watchlist") 0
            else do
              guiAddWatch gs uuid
              guiAddChat gs "[Watch]" ("Added " ++ T.unpack (cmName cm) ++ " to watchlist") 0
          guiCloseContextMenu gs
        Nothing -> pure ()
    -- Annotation tool (4400-4405) — see Viewer.AnnotationTool
    ButtonClicked 4400 -> do  -- Save annotation
      -- InputTextPersist buffer is ImGui-owned; poll its current content
      -- here (TextChanged does NOT fire reliably for persistent inputs).
      descBuf <- getInputBuf 4404
      Annot.setDescription (gsAnnotation gs) (T.pack descBuf)
      _ <- Annot.saveAnnotation (gsAnnotation gs)
      -- Clear the persistent buffer so next annotation starts fresh
      setInputBuf 4404 ""
    ButtonClicked 4401 -> do  -- Cancel / close annotation panel
      Annot.clearAnnotationDraft (gsAnnotation gs)
      setInputBuf 4404 ""
    SliderChanged 4403 v ->
      Annot.setSeverity (gsAnnotation gs) (round v)
    ComboSelected 4405 idx ->
      Annot.setWrongClassIdx (gsAnnotation gs) idx
    -- Universal search result clicks
    ButtonClicked bid | bid >= 22100 && bid < 22200 -> do
      -- Friend result: open IM
      let idx = fromIntegral (bid - 22100) :: Int
      friends <- readIORef (gsFriends gs)
      query <- readIORef (gsUniversalSearch gs)
      let needle = T.toLower query
          matches = take 5 [ (k, fi) | (k, fi) <- Map.toList friends
                           , T.isInfixOf needle (T.toLower (fiName fi)) ]
      when (idx < length matches) $ do
        let (k, fi) = matches !! idx
        case uuidFromString k of
          Just uid -> do
            guiOpenIMSession gs (uuidBytes uid) (fiName fi)
            guiLogInfo gs $ "[IM] Opened chat with " ++ T.unpack (fiName fi)
          Nothing -> pure ()
    ButtonClicked bid | bid >= 22200 && bid < 22300 -> do
      -- Nearby result: focus camera
      let idx = fromIntegral (bid - 22200) :: Int
      avatars <- readIORef (gsNearby gs)
      query <- readIORef (gsUniversalSearch gs)
      let needle = T.toLower query
          matches = take 5 [ av | av <- avatars
                           , T.isInfixOf needle (T.toLower (naName av)) ]
      when (idx < length matches) $ do
        let av = matches !! idx
        focusCameraAction va (naX av, naY av, naZ av)
        camLogAv gs "[Camera] Focusing on " (naName av) "" Nothing
    ButtonClicked bid | bid >= 22400 && bid < 22500 -> do
      -- Landmark result (the account's Landmarks folder). SEARCH-TP (owner 12-13): a click opens the
      -- Landmarks panel with that landmark SELECTED; its Teleport button goes there.
      let idx = fromIntegral (bid - 22400) :: Int
      landmarks <- slmRows <$> readIORef (gsServerLandmarks gs)
      query <- readIORef (gsUniversalSearch gs)
      let matches = take 5 (filter (serverLandmarkMatches query) landmarks)
      when (idx < length matches) $ do
        let lm = matches !! idx
        writeIORef (gsLandmarkPick gs) (Just (PickServer (slItemId lm)))
        writeIORef (gsOldBookmarksOpen gs) False   -- show the account's landmarks, where it is
        isOpen <- Map.findWithDefault False "Landmarks" <$> readIORef (gsPanelOpen gs)
        unless isOpen $ guiTogglePanel gs "Landmarks"
        guiLogInfo gs $ "[Landmarks] Selected " ++ T.unpack (slName lm)
    -- llTextBox Submit (button or Enter in the line): ScriptDialogReply index 0, the typed text as the label
    -- (lane-DEVTOOLS 12-05). The line's LIVE text: the engine reports typed text only on Enter.
    ButtonClicked bid | bid == fromIntegral W.scriptTextBoxSubmit ->
      submitTextBox (getInputBuf (fromIntegral W.scriptTextBoxInput))
    TextChanged eid | eid == fromIntegral W.scriptTextBoxInput -> submitTextBox getLastInputText
    -- llMapDestination prompt Teleport (lane-VIDEO 12-13): the person's click, never on receive. The same named-region
    -- body as /tp and SLURLs (a known region teleports now, else map-name search + pending teleport). X / Ignore: Panels.
    ButtonClicked bid | bid == fromIntegral W.scriptTpTeleport -> do
      mp <- readIORef (gsScriptTpPrompt gs)
      guiClearScriptTp gs
      case mp of
        Just m | ScriptPrompts.scriptTpGoable m -> do
          logConsole $ "[MapDestination] Teleport: " ++ T.unpack (ScriptPrompts.scriptTpPlace m)
          teleportRegionAction gs va (T.strip (ScriptPrompts.stSimName m))
            (ScriptPrompts.stPosX m) (ScriptPrompts.stPosY m) (ScriptPrompts.stPosZ m)
        _ -> pure ()
    ButtonClicked bid | bid >= fromIntegral W.scriptDialogBase && bid < fromIntegral W.scriptDialogIgnore -> do
      -- Script dialog reply button (B1: 7100-7198 -> WidgetIds band 34000-34098; Ignore 34099 → Panels)
      maybeDlg <- readIORef (gsScriptDialog gs)
      case maybeDlg of
        Just sd -> do
          let idx = fromIntegral (bid - fromIntegral W.scriptDialogBase) :: Int
              btns = sdButtons sd
          when (idx < length btns) $ do
            let label = T.unpack (btns !! idx)
            vaScriptDialogReply va (LLUUID (sdObjectID sd)) (sdChannel sd) idx label
            logConsole $ "[Dialog] Clicked: " ++ label
          guiClearScriptDialog gs
        Nothing -> pure ()
    TextChanged eid | eid >= 1100 && eid < 1200 -> do
      text <- getLastInputText
      unless (null text) $ do
        sessions <- readIORef (gsIMSessions gs)
        let idx = fromIntegral (eid - 1100) :: Int   -- H5: stable key-order slot (inverse of render Map.findIndex)
        when (idx < Map.size sessions) $ do
          let (partnerKey, sess) = Map.elemAt idx sessions
              targetUUID = LLUUID partnerKey
              dialog = if isGroup sess then 17 else 0
          unless (isGroup sess) $ do
            vaSendTyping va targetUUID targetUUID myName 42
            guiSetOurTyping gs partnerKey False
          vaSendIM va targetUUID targetUUID myName text dialog
          if isGroup sess
            then guiAddGroupIMMessage gs partnerKey (isPartnerName sess) (T.pack text) True
            else guiAddIMMessage gs partnerKey (isPartnerName sess) (T.pack text) True
    -- Group Chat panel text input (9300-9309)
    TextChanged eid | eid >= 9300 && eid < 9310 -> do
      text <- getLastInputText
      unless (null text) $ do
        activeKey <- readIORef (gsGroupChatActiveTab gs)
        case activeKey of
          Just key -> do
            sessions <- readIORef (gsIMSessions gs)
            case Map.lookup key sessions of
              Just sess | isGroup sess -> do
                let targetUUID = LLUUID key
                vaSendIM va targetUUID targetUUID myName text 17
                guiAddGroupIMMessage gs key (isPartnerName sess) (T.pack text) True
              _ -> pure ()
          Nothing -> pure ()
    ButtonClicked bid | bid >= 9000 && bid < 9100 -> do
      -- Friend "IM" button. H13: index the SAME filtered list render used.
      friends <- readIORef (gsFriends gs)
      search <- readIORef (gsFriendsSearch gs)
      onlineOnly <- readIORef (gsFriendsOnlineOnly gs)
      let combined = friendsRenderOrder friends search onlineOnly
          idx = fromIntegral (bid - 9000) :: Int
      when (idx < length combined) $ do
        let (uuidStr, fi) = combined !! idx
        case uuidFromString uuidStr of
          Just uid -> do
            let avKey = uuidBytes uid
            guiOpenIMSession gs avKey (fiName fi)
            guiLogInfo gs $ "[IM] Opened conversation with " ++ T.unpack (fiName fi)
          Nothing  -> pure ()
    ButtonClicked bid | bid >= 9400 && bid < 9500 -> do
      -- Groups panel "Chat" button — start group IM session
      groups <- readIORef (gsGroups gs)
      let idx = fromIntegral (bid - 9400) :: Int
      when (idx < length groups) $ do
        let gi = groups !! idx
        case uuidFromString (giGroupId gi) of
          Just gid -> do
            let groupKey = uuidBytes gid
            guiOpenGroupIMSession gs groupKey (T.pack (giName gi))
            -- A4 (alpha 11-10): 15 = IM_SESSION_GROUP_START (LLMessage.InstantMessage); this was 18 =
            -- IM_SESSION_LEAVE, so "Chat" LEFT the group's session.
            vaSendIM va gid gid myName "" 15
            logConsole $ "[GroupIM] Starting chat: " ++ giName gi
          Nothing -> pure ()
    ButtonClicked bid | bid >= 9200 && bid < 9300 -> do
      -- Nearby avatar "IM" button (bid - 9200 = display row, A9)
      mAv <- nearbyAvatarAtRow gs (fromIntegral (bid - 9200))
      forM_ mAv $ \av ->
        case uuidFromString (T.unpack (naUUID av)) of
          Just uid -> do
            let avKey = uuidBytes uid
                avName = naName av
            guiOpenIMSession gs avKey avName
            guiLogInfo gs $ "[IM] Opened conversation with " ++ T.unpack avName
          Nothing  -> pure ()
    ButtonClicked bid | bid >= 9300 && bid < 9400 -> do
      -- Nearby avatar "Profile" button (bid - 9300 = display row, A9)
      mAv <- nearbyAvatarAtRow gs (fromIntegral (bid - 9300))
      forM_ mAv $ \av ->
        case uuidFromString (T.unpack (naUUID av)) of
          Just uid -> vaRequestProfile va uid
          Nothing  -> pure ()
    -- IM tab bar: switch active conversation
    -- bug-im-tabs (2026-05-14): reverse-lookup partner key from the stable
    -- tab-ID map (gsIMTabIdMap), NOT from a fresh sort-by-message-count
    -- index. Previous code re-sorted independently of renderIM's sort, and
    -- any sort-shift between render-frame and event-processing-frame (new
    -- messages arriving in the gap) made tabIdx point at the wrong partner.
    -- Map-based reverse-lookup is sort-race-free.
    TabChanged tabId _ | tabId >= 8500 && tabId < 9000 -> do
      tabIdMap <- readIORef (gsIMTabIdMap gs)
      let mPartner = [k | (k, v) <- Map.toList tabIdMap, v == tabId]
      case mPartner of
        -- ...FromClick: ImGui has ALREADY moved the selection (that is why this
        -- event fired), so do NOT re-arm the one-shot SetSelected. Re-arming bakes
        -- ImGuiTabItemFlags_SetSelected into a command list that PanelSubmit
        -- resubmits for 4 more frames, and a click landing inside that window gets
        -- yanked back — the fast-double-click oscillation. See guiSetActiveIMFromClick.
        (k:_) -> guiSetActiveIMFromClick gs k
        []    -> pure ()  -- stale tabId (partner removed); ignore
    -- X clicked on an IM tab. Same partner-keyed reverse lookup as TabChanged
    -- above, so it is immune to the message-count re-sort between render and click.
    TabClosed tabId | tabId >= 8500 && tabId < 9000 -> do
      tabIdMap <- readIORef (gsIMTabIdMap gs)
      case [k | (k, v) <- Map.toList tabIdMap, v == tabId] of
        -- REMOVE, not "close": guiCloseIMSession only clears isWindowOpen, which
        -- un-pops a floating window and leaves the session in the map -- so the tab
        -- reappeared on the very next submit.
        (k:_) -> guiRemoveIMSession gs k
        []    -> pure ()  -- stale tabId; ignore
    -- IM window: Clear messages (8200-8299)
    ButtonClicked bid | bid >= 8200 && bid < 8300 -> do
      sessions <- readIORef (gsIMSessions gs)
      let idx = fromIntegral (bid - 8200) :: Int   -- H5: stable key-order slot
      when (idx < Map.size sessions) $ do
        let key = fst (Map.elemAt idx sessions)
        modifyIORef' (gsIMSessions gs) $
          Map.adjust (\s -> s { isMessages = Seq.empty }) key
    -- IM window: Close (8300-8399)
    ButtonClicked bid | bid >= 8300 && bid < 8400 -> do
      sessions <- readIORef (gsIMSessions gs)
      let idx = fromIntegral (bid - 8300) :: Int   -- H5: stable key-order slot
      when (idx < Map.size sessions) $
        guiCloseIMSession gs (fst (Map.elemAt idx sessions))
    -- IM "Pop Out" button (8400-8499). Since 2026-09-13 this is the ONLY path
    -- that detaches a conversation into a floating window: opening an IM from
    -- anywhere else docks it in the Messages panel instead.
    ButtonClicked bid | bid >= 8400 && bid < 8500 -> do
      sessions <- readIORef (gsIMSessions gs)
      let idx = fromIntegral (bid - 8400) :: Int   -- H5: stable key-order slot
      when (idx < Map.size sessions) $ do
        let key = fst (Map.elemAt idx sessions)
        guiOpenIMWindow gs key
        guiClearIMUnread gs key
    -- IM: Save chat log to file (8700-8799)
    ButtonClicked bid | bid >= 8700 && bid < 8800 -> do
      sessions <- readIORef (gsIMSessions gs)
      let idx = fromIntegral (bid - 8700) :: Int   -- H5: stable key-order slot
      when (idx < Map.size sessions) $ do
        let (key, _) = Map.elemAt idx sessions
        case Map.lookup key sessions of
          Just sess -> do
            let name = T.unpack (isPartnerName sess)
                safeName = map (\c -> if c == ' ' || c == '/' || c == '\\' then '_' else c) name
                filename = "chat_" ++ safeName ++ ".txt"
                msgs = toList (isMessages sess)
                logLines = map (\m ->
                  "[" ++ T.unpack (imTime m) ++ "] "
                  ++ T.unpack (imFrom m) ++ ": "
                  ++ T.unpack (imText m)) msgs
            -- [SMALLFILE-WRITER]: the same lines (unlines = one putL each), saved by the writer thread
            saveLines filename SFW.EncLocale SFW.NoMkDir $ \putL -> mapM_ putL logLines
            guiLogInfo gs $ "[IM] Saved " ++ show (length msgs) ++ " messages to " ++ filename
          Nothing -> pure ()
    -- IM "Mute/Unmute" button (8900-8999) — toggle per-conversation notifications
    ButtonClicked bid | bid >= 8900 && bid < 9000 -> do
      sessions <- readIORef (gsIMSessions gs)
      let idx = fromIntegral (bid - 8900) :: Int   -- H5: stable key-order slot
      when (idx < Map.size sessions) $ do
        let (key, _) = Map.elemAt idx sessions
        muted <- guiToggleIMMute gs key
        case Map.lookup key sessions of
          Just sess ->
            guiLogInfo gs $ "[IM] " ++ T.unpack (isPartnerName sess)
                        ++ (if muted then " muted" else " unmuted")
          Nothing -> pure ()
    ButtonClicked bid | bid >= 9500 && bid < 9600 -> do
      -- Friend "Profile" button. H13: index the SAME filtered list render used.
      friends <- readIORef (gsFriends gs)
      search <- readIORef (gsFriendsSearch gs)
      onlineOnly <- readIORef (gsFriendsOnlineOnly gs)
      let combined = friendsRenderOrder friends search onlineOnly
          idx = fromIntegral (bid - 9500) :: Int
      when (idx < length combined) $ do
        let (uuidStr, _fi) = combined !! idx
        case uuidFromString uuidStr of
          Just uid -> vaRequestProfile va uid
          Nothing  -> pure ()
    ButtonClicked bid
      | bid >= fromIntegral W.friendTpRequestBase
      && bid < fromIntegral (W.friendTpRequestBase + W.tpRequestSpan) -> do
      -- Friend "Request Teleport" button. Dialog 26 asks the friend to send us
      -- a simulator-minted lure; it is distinct from sending StartLure below.
      friends <- readIORef (gsFriends gs)
      search <- readIORef (gsFriendsSearch gs)
      onlineOnly <- readIORef (gsFriendsOnlineOnly gs)
      let combined = friendsRenderOrder friends search onlineOnly
          idx = fromIntegral bid - W.friendTpRequestBase
      when (idx < length combined) $ do
        let (uuidStr, fi) = combined !! idx
        case uuidFromString uuidStr of
          Just uid -> do
            vaSendIM va uid uid myName "" 26
            guiLogInfo gs $ "[TP] Requested teleport from " ++ T.unpack (fiName fi)
          Nothing -> pure ()
    ButtonClicked bid | bid >= 9700 && bid < 9800 -> do
      -- Friend "Offer Teleport" button. H13: index the SAME filtered list render used.
      friends <- readIORef (gsFriends gs)
      search <- readIORef (gsFriendsSearch gs)
      onlineOnly <- readIORef (gsFriendsOnlineOnly gs)
      let combined = friendsRenderOrder friends search onlineOnly
          idx = fromIntegral (bid - 9700) :: Int
      when (idx < length combined) $ do
        let (uuidStr, fi) = combined !! idx
        case uuidFromString uuidStr of
          Just uid -> do
            vaOfferTeleport va uid myName
            guiLogInfo gs $ "[TP] Offered teleport to " ++ T.unpack (fiName fi)
          Nothing  -> pure ()
    ButtonClicked bid | bid >= 9800 && bid < 9900 -> do
      -- Nearby avatar "TP Offer" button (bid - 9800 = display row, A9)
      mAv <- nearbyAvatarAtRow gs (fromIntegral (bid - 9800))
      forM_ mAv $ \av ->
        case uuidFromString (T.unpack (naUUID av)) of
          Just uid -> do
            vaOfferTeleport va uid myName
            guiLogInfo gs $ "[TP] Offered teleport to " ++ T.unpack (naName av)
          Nothing  -> pure ()
    -- Nearby avatar "Mute/Unmute" button (10100-10199; bid - 10100 = display row, A9)
    ButtonClicked bid | bid >= 10100 && bid < 10200 -> do
      mAv <- nearbyAvatarAtRow gs (fromIntegral (bid - 10100))
      forM_ mAv $ \av -> do
        let uuidStr = T.unpack (naUUID av)
        isMuted <- guiIsMuted gs uuidStr
        if isMuted
          then do
            guiUnmuteAvatar gs uuidStr
            guiLogInfo gs $ "[Mute] Unmuted " ++ T.unpack (naName av)
          else do
            guiMuteAvatar gs uuidStr
            guiLogInfo gs $ "[Mute] Muted " ++ T.unpack (naName av)
    -- Group "Set Active" button (10300-10399)
    ButtonClicked bid | bid >= 10300 && bid < 10400 -> do
      groups <- readIORef (gsGroups gs)
      searchText <- readIORef (gsGroupsSearch gs)
      let needle = T.toLower searchText
          filtered = filter (\gi -> T.null needle
                                 || T.isInfixOf needle (T.toLower (T.pack (giName gi)))
                                 || T.isInfixOf needle (T.toLower (T.pack (giTitle gi))))
                     $ sortBy (comparing giName) groups
          idx = fromIntegral (bid - 10300) :: Int
      when (idx < length filtered) $ do
        let gi = filtered !! idx
        case uuidFromString (giGroupId gi) of
          Just uid -> do
            vaActivateGroup va uid
            guiLogInfo gs $ "[Groups] Activated group: " ++ giName gi
          Nothing -> pure ()
    -- Group "Leave" button (10400-10499)
    ButtonClicked bid | bid >= 10400 && bid < 10500 -> do
      groups <- readIORef (gsGroups gs)
      searchText <- readIORef (gsGroupsSearch gs)
      let needle = T.toLower searchText
          filtered = filter (\gi -> T.null needle
                                 || T.isInfixOf needle (T.toLower (T.pack (giName gi)))
                                 || T.isInfixOf needle (T.toLower (T.pack (giTitle gi))))
                     $ sortBy (comparing giName) groups
          idx = fromIntegral (bid - 10400) :: Int
      -- Owner 09-27: Leave asks first. This only arms the confirm row (Groups panel); 16261 leaves.
      when (idx < length filtered) $
        writeIORef (gsGroupLeaveConfirm gs) (Just (giGroupId (filtered !! idx)))
    ButtonClicked 16262 -> writeIORef (gsGroupLeaveConfirm gs) Nothing   -- Leave confirm: Cancel
    ButtonClicked 16261 -> do                                            -- Leave confirm: Yes, leave
      pending <- readIORef (gsGroupLeaveConfirm gs)
      writeIORef (gsGroupLeaveConfirm gs) Nothing
      groups <- readIORef (gsGroups gs)
      case [ gi | Just gid <- [pending], gi <- groups, giGroupId gi == gid ] of
        (gi:_) -> case uuidFromString (giGroupId gi) of
          Just uid -> do
            vaLeaveGroup va uid
            -- Remove from local list
            modifyIORef' (gsGroups gs) (filter (\g -> giGroupId g /= giGroupId gi))
            guiLogInfo gs $ "[Groups] Left group: " ++ giName gi
          Nothing -> pure ()
        [] -> pure ()
    -- Group "Refresh Notices" button (9454)
    ButtonClicked 9454 -> do
      groups <- readIORef (gsGroups gs)
      -- Clear existing notices and request for all groups
      writeIORef (gsGroupNotices gs) Seq.empty
      mapM_ (\gi -> case uuidFromString (giGroupId gi) of
        Just uid -> vaRequestGroupNotices va uid
        Nothing  -> pure ()
        ) groups
      guiLogInfo gs $ "[Groups] Requesting notices for " ++ show (length groups) ++ " groups"
    -- Profile pick "More"/"Less" (WidgetIds 36400-36499): toggle that pick's full description.
    -- Slot → pick id via the buttons Panels drew this frame.
    ButtonClicked bid
      | bid >= fromIntegral W.pickMoreBase
      && bid < fromIntegral (W.pickMoreBase + W.pickMoreSpan) -> do
      rows <- readIORef (gsPickMoreRowIds gs)
      case drop (fromIntegral bid - W.pickMoreBase) rows of
        (pid : _) -> modifyIORef' (gsPickExpanded gs) $ \(owner, s) ->
          (owner, if Set.member pid s then Set.delete pid s else Set.insert pid s)
        [] -> pure ()
    -- Group notice "Read" (WidgetIds 36200-36399): ask for that notice's text, at most once per
    -- notice per session (GNB.claimNoticeRequest). Slot → id via the rows Panels drew this frame.
    ButtonClicked bid
      | bid >= fromIntegral W.noticeReadBase
      && bid < fromIntegral (W.noticeReadBase + W.noticeReadSpan) -> do
      rows <- readIORef (gsGroupNoticeRowIds gs)
      case drop (fromIntegral bid - W.noticeReadBase) rows of
        ((nid, subj) : _) -> do
          go <- atomicModifyIORef' (gsNoticeBodies gs) $ \nb ->
            let (send, nb') = GNB.claimNoticeRequest nid subj nb in (nb', send)
          when go $ case uuidFromBytes nid of
            Just uid -> do
              vaRequestGroupNoticeBody va uid
              guiLogInfo gs $ "[Groups] Asked for notice text: " ++ T.unpack subj
            Nothing -> pure ()
        [] -> pure ()
    -- Group "Send Notice" button (9455) — open compose dialog
    ButtonClicked 9455 -> do
      writeIORef (gsNoticeSubject gs) T.empty
      writeIORef (gsNoticeBody gs) T.empty
      writeIORef (gsNoticeSending gs) True
    -- Send Notice: cancel (9461)
    ButtonClicked 9461 ->
      writeIORef (gsNoticeSending gs) False
    -- Send Notice: group selection (9470-9569) — send to selected group
    ButtonClicked bid | bid >= 9470 && bid < 9570 -> do
      groups <- readIORef (gsGroups gs)
      subject <- readIORef (gsNoticeSubject gs)
      body <- readIORef (gsNoticeBody gs)
      let idx = fromIntegral (bid - 9470) :: Int
      when (idx < length groups && not (T.null subject)) $ do
        let gi = groups !! idx
        case uuidFromString (giGroupId gi) of
          Just gid -> do
            -- Send group notice via IM dialog 15: "subject|body"
            let noticeMsg = T.unpack subject ++ "|" ++ T.unpack body
            vaSendIM va gid gid myName noticeMsg 15
            writeIORef (gsNoticeSending gs) False
            logConsole $ "[Groups] Sent notice '" ++ T.unpack subject ++ "' to " ++ giName gi
          Nothing -> pure ()
    -- Send Notice: subject text changed (9462)
    TextChanged 9462 -> do
      text <- getLastInputText
      writeIORef (gsNoticeSubject gs) (T.pack text)
    -- Send Notice: body text changed (9463)
    TextChanged 9463 -> do
      text <- getLastInputText
      writeIORef (gsNoticeBody gs) (T.pack text)
    -- Group "Members" button (20000-20099) — request member list
    ButtonClicked bid | bid >= 20000 && bid < 20100 -> do
      groups <- readIORef (gsGroups gs)
      searchText <- readIORef (gsGroupsSearch gs)
      let needle = T.toLower searchText
          filtered = filter (\gi -> T.null needle
                                 || T.isInfixOf needle (T.toLower (T.pack (giName gi)))
                                 || T.isInfixOf needle (T.toLower (T.pack (giTitle gi))))
                     $ sortBy (comparing giName) groups
          idx = fromIntegral (bid - 20000) :: Int
      when (idx < length filtered) $ do
        let gi = filtered !! idx
        case uuidFromString (giGroupId gi) of
          Just uid -> do
            writeIORef (gsGroupMembersLoading gs) (Just (giGroupId gi))
            vaRequestGroupMembers va uid
            guiLogInfo gs $ "[Groups] Requesting members for: " ++ giName gi
          Nothing -> pure ()
    -- Group member "IM" button (20100-20199)
    ButtonClicked bid | bid >= 20100 && bid < 20200 -> do
      flatMembers <- readIORef (gsGroupMembersFlat gs)
      let idx = fromIntegral (bid - 20100) :: Int
      when (idx < length flatMembers) $ do
        let (aidStr, name) = flatMembers !! idx
        case uuidFromString aidStr of
          Just uid -> do
            let sessionKey = uuidBytes uid
            guiOpenIMSession gs sessionKey name
          Nothing -> pure ()
    -- Group member "Profile" button (20200-20299)
    ButtonClicked bid | bid >= 20200 && bid < 20300 -> do
      flatMembers <- readIORef (gsGroupMembersFlat gs)
      let idx = fromIntegral (bid - 20200) :: Int
      when (idx < length flatMembers) $ do
        let (aidStr, _name) = flatMembers !! idx
        case uuidFromString aidStr of
          Just uid -> vaRequestProfile va uid
          Nothing -> pure ()
    -- Group "Info" button (20300-20399) — request group profile
    ButtonClicked bid | bid >= 20300 && bid < 20400 -> do
      groups <- readIORef (gsGroups gs)
      searchText <- readIORef (gsGroupsSearch gs)
      let needle = T.toLower searchText
          filtered = filter (\gi -> T.null needle
                                 || T.isInfixOf needle (T.toLower (T.pack (giName gi)))
                                 || T.isInfixOf needle (T.toLower (T.pack (giTitle gi))))
                     $ sortBy (comparing giName) groups
          idx = fromIntegral (bid - 20300) :: Int
      when (idx < length filtered) $ do
        let gi = filtered !! idx
        case uuidFromString (giGroupId gi) of
          Just uid -> do
            vaRequestGroupProfile va uid
            guiLogInfo gs $ "[Groups] Requesting profile for: " ++ giName gi
          Nothing -> pure ()
    -- Close group profile popup (20400)
    ButtonClicked 20400 -> guiClearGroupProfile gs
    -- Group title selection (20500-20599)
    ButtonClicked bid | bid >= 20500 && bid < 20600 -> do
      let idx = fromIntegral (bid - 20500) :: Int
      maybeGP <- readIORef (gsGroupProfile gs)
      titles <- readIORef (gsGroupTitles gs)
      case maybeGP of
        Just gpd -> case Map.lookup (gpdGroupId gpd) titles of
          Just ts | idx < length ts -> do
            let ti = ts !! idx
            case (uuidFromString (gpdGroupId gpd), uuidFromString (gtiRoleId ti)) of
              (Just gid, Just rid) -> do
                vaSetGroupTitle va gid rid
                -- Update local title selection state
                let ts' = [t { gtiSelected = i == idx } | (i, t) <- zip [0..] ts]
                modifyIORef' (gsGroupTitles gs) (Map.insert (gpdGroupId gpd) ts')
                guiLogInfo gs $ "[Groups] Set title: " ++ T.unpack (gtiTitle ti)
              _ -> pure ()
          _ -> pure ()
        Nothing -> pure ()
    -- Friend "Remove" button (9900-9999)
    ButtonClicked bid | bid >= 9900 && bid < 10000 -> do
      -- Friend "Remove" button. H13: index the SAME filtered list render used —
      -- a search filter must NOT delete the wrong friend.
      friends <- readIORef (gsFriends gs)
      search <- readIORef (gsFriendsSearch gs)
      onlineOnly <- readIORef (gsFriendsOnlineOnly gs)
      let combined = friendsRenderOrder friends search onlineOnly
          idx = fromIntegral (bid - 9900) :: Int
      when (idx < length combined) $ do
        let (uuidStr, fi) = combined !! idx
        -- A8 (alpha triage, Envy-promoted): one mis-click ended a friendship (server-side, the
        -- friend sees it). The first click arms this friend's Remove for 5 s (the button reads
        -- "Sure? Remove"); only a second click on the SAME friend inside that window removes.
        now <- getCurrentTime
        armed <- readIORef (gsFriendRemoveArm gs)
        let confirmed = case armed of
              Just (u, t) -> u == uuidStr && diffUTCTime now t <= 5
              Nothing     -> False
        if not confirmed
          then do
            writeIORef (gsFriendRemoveArm gs) (Just (uuidStr, now))
            putStrLn ("[FRIEND-REMOVE] armed " ++ maskAvatarId uuidStr)
            guiLogInfo gs $ "[Friends] Click Remove again within 5 s to end the friendship with " ++ T.unpack (fiName fi)
          else do
            writeIORef (gsFriendRemoveArm gs) Nothing
            case uuidFromString uuidStr of
              Just uid -> do
                vaRemoveFriend va uid
                -- Remove from local friends list
                modifyIORef' (gsFriends gs) (Map.delete uuidStr)
                putStrLn ("[FRIEND-REMOVE] confirmed " ++ maskAvatarId uuidStr)
                guiLogInfo gs $ "[Friends] Removed " ++ T.unpack (fiName fi)
              Nothing  -> pure ()
    -- Notification modal: Accept (11900)
    ButtonClicked 11900 -> do
      activeId <- readIORef (gsActiveModal gs)
      pending <- readIORef (gsPendingNotifs gs)
      case activeId of
        Just nid -> case filter (\n -> pnId n == nid) pending of
          (n:_) -> do
            let senderUUID = LLUUID (pnSenderData n)
                sessUUID   = LLUUID (pnSessionData n)
            case pnType n of
              PendingTPOffer -> do
                vaAcceptTeleportOffer va sessUUID
                guiLogInfo gs $ "[Teleport] Accepted offer from " ++ T.unpack (pnSenderName n)
              PendingTPRequest -> do
                vaOfferTeleport va senderUUID myName
                guiLogInfo gs $ "[Teleport] Offered teleport to " ++ T.unpack (pnSenderName n)
              PendingFriend -> do
                vaSendIM va senderUUID sessUUID myName "" 39
                guiAddFriend gs (uuidToString senderUUID) (T.unpack (pnSenderName n)) True 0 0
                guiLogInfo gs $ "[Friendship] Accepted from " ++ T.unpack (pnSenderName n)
              PendingGroupInvite -> do
                let groupUUID = LLUUID (pnGroupId n)
                vaJoinGroup va groupUUID
                guiLogInfo gs $ "[Groups] Accepted invitation from " ++ T.unpack (pnSenderName n)
              PendingObjectOffer ->
                answerObjectOffer gs va myName IMD.TaskOfferAccept
                  (IMD.objectOfferPayload (pnSenderData n) (pnSessionData n))
            guiDismissPendingNotif gs nid
          [] -> guiPopNextModal gs
        Nothing -> pure ()

    -- Notification modal: Decline (11901)
    ButtonClicked 11901 -> do
      activeId <- readIORef (gsActiveModal gs)
      pending <- readIORef (gsPendingNotifs gs)
      case activeId of
        Just nid -> case filter (\n -> pnId n == nid) pending of
          (n:_) -> do
            let senderUUID = LLUUID (pnSenderData n)
                sessUUID   = LLUUID (pnSessionData n)
            case pnType n of
              PendingTPOffer -> vaSendIM va senderUUID sessUUID myName "" 24
              PendingTPRequest -> pure ()
              PendingFriend -> vaSendIM va senderUUID sessUUID myName "" 40
              PendingGroupInvite -> pure ()
              PendingObjectOffer ->
                answerObjectOffer gs va myName IMD.TaskOfferDecline
                  (IMD.objectOfferPayload (pnSenderData n) (pnSessionData n))
            guiDismissPendingNotif gs nid
            guiLogInfo gs "[Notification] Declined"
          [] -> guiPopNextModal gs
        Nothing -> pure ()

    -- Notification modal: Show Profile (11903)
    ButtonClicked 11903 -> do
      activeId <- readIORef (gsActiveModal gs)
      pending <- readIORef (gsPendingNotifs gs)
      case activeId of
        Just nid -> case filter (\n -> pnId n == nid) pending of
          (n:_) -> do
            let senderUUID = LLUUID (pnSenderData n)
            vaRequestProfile va senderUUID
          [] -> pure ()
        Nothing -> pure ()

    ButtonClicked bid | bid >= 11600 && bid < 11700 -> do
      -- Toast accept button
      toasts <- readIORef (gsToasts gs)
      let matching = [ t | t <- toasts
                     , any (\a -> taId a == bid) (tnActions t) ]
      case matching of
        (toast:_) -> do
          let d = tnData toast
          if BS.length d >= 32
            then do
              let senderUUID = LLUUID (BS.take 16 d)
                  sessUUID = LLUUID (BS.take 16 (BS.drop 16 d))
                  title = T.unpack (tnTitle toast)
              case title of
                "Teleport Offer" -> do
                  vaAcceptTeleportOffer va sessUUID
                  guiLogInfo gs "[Teleport] Accepted teleport offer"
                "Inventory Offer" -> do
                  vaSendIM va senderUUID sessUUID myName "" 5
                  guiLogInfo gs "[Inventory] Accepted inventory offer"
                "Group Invitation" -> do
                  vaJoinGroup va sessUUID  -- sessUUID = group UUID from IM session
                  guiLogInfo gs "[Groups] Accepted group invitation"
                "Teleport Request" -> do
                  -- Accept: send TP lure (offer to TP them to us)
                  vaOfferTeleport va senderUUID myName
                  guiLogInfo gs "[Teleport] Accepted teleport request"
                -- A short payload must never fall through to the friendship default below.
                "Script Permission" -> case SP.decodeScriptPermPayload d of
                  Just (task, item, q) -> do
                    vaGrantScriptPerm va (LLUUID task) (LLUUID item) (fromIntegral q)
                    guiLogInfo gs $ "[Script] Granted permissions 0x" ++ showHex q ""
                    when (q .&. SP.permissionTriggerAnimation /= 0) $
                      writeIORef (gsAnimGranted gs) True
                  Nothing -> guiLogInfo gs "[Script] Grant: the request's details could not be read, nothing sent"
                -- An object's offer (9): Accept sends 10 to the offer's sender with its ID.
                t | t == IMD.objectOfferTitle -> answerObjectOffer gs va myName IMD.TaskOfferAccept d
                -- Fix #3: a title with no Accept of its own only logs. This default used to send a
                -- friendship accept (IM 39) and add the sender as a friend; an object's give toast
                -- ("Inventory") reached it, so accepting an item befriended the object.
                _ -> guiLogInfo gs $ "[Toast] Accept on \"" ++ title ++ "\": no action for this toast, nothing sent"
            else pure ()
          guiDismissToast gs (tnId toast)
        [] -> pure ()
    ButtonClicked bid | bid >= 11700 && bid < 11800 -> do
      -- Toast decline button
      toasts <- readIORef (gsToasts gs)
      let matching = [ t | t <- toasts
                     , any (\a -> taId a == bid) (tnActions t) ]
      case matching of
        (toast:_) -> do
          let d = tnData toast
          when (BS.length d >= 32) $ do
            let senderUUID = LLUUID (BS.take 16 d)
                sessUUID = LLUUID (BS.take 16 (BS.drop 16 d))
                title = T.unpack (tnTitle toast)
            case title of
              "Friendship Request" -> vaSendIM va senderUUID sessUUID myName "" 40
              "Inventory Offer" -> vaSendIM va senderUUID sessUUID myName "" 6
              "Teleport Offer" -> vaSendIM va senderUUID sessUUID myName "" 24  -- IM_LURE_DECLINED
              "Teleport Request" -> pure ()  -- decline just dismisses
              "Group Invitation" -> pure ()  -- decline just dismisses
              -- Deny answers: ScriptAnswerYes with Questions = 0 (the docs: the reply carries
              -- "the permissions mask to set"; run_time_permissions gets 0 on a refusal).
              "Script Permission" -> case SP.decodeScriptPermPayload d of
                Just (task, item, _) -> do
                  vaGrantScriptPerm va (LLUUID task) (LLUUID item) (fromIntegral SP.scriptPermDenyAnswer)
                  guiLogInfo gs "[Script] Denied permissions (sent ScriptAnswerYes 0)"
                Nothing -> guiLogInfo gs "[Script] Deny: the request's details could not be read, nothing sent"
              -- An object's offer (9): Decline sends 11 (the LSL docs: a refused give is deleted).
              t | t == IMD.objectOfferTitle -> answerObjectOffer gs va myName IMD.TaskOfferDecline d
              _ -> pure ()
          guiDismissToast gs (tnId toast)
          guiLogInfo gs "[Toast] Declined"
        [] -> pure ()
    -- Menu-bar SND button: toggle world sounds. (The MUS button's toggle is
    -- worker-aware and consolidated in UIEventDispatch — handling it here too
    -- caused a split-toggle race: red but music kept playing.)
    ButtonClicked 7011 -> do
      muted <- guiToggleSoundMuted gs
      guiLogInfo gs $ "[Audio] World sounds " ++ (if muted then "OFF" else "ON")
    -- Minimap double-click teleport (pixel coords → region coords)
    MapDoubleClicked 7500 relX relY -> do
      let regionX = relX * (256.0 / 150.0)
          regionY = 256.0 - relY * (256.0 / 150.0)  -- flip Y (north=top)
      vaTeleportLocal va regionX regionY 0
      guiLogInfo gs $ "[Teleport] TP to minimap (" ++ show (round regionX :: Int)
        ++ ", " ++ show (round regionY :: Int) ++ ")"
    -- Menu bar: World > Teleport Home
    MenuItemClicked 7303 -> do
      teleportHomeAction va
      guiLogInfo gs "[Teleport] Teleporting home..."
    -- Menu bar: Avatar > Fly
    MenuItemClicked 7201 -> do
      fly <- toggleFlyAction va
      guiLogInfo gs $ "[Movement] " ++ (if fly then "Flying" else "Walking")
    -- Menu bar: Avatar > Stand
    MenuItemClicked 7202 -> rlvGuardStand gs $ do
      standUpAction va
      guiLogInfo gs "[Movement] Standing up"
    -- Menu bar: Avatar > Sit
    MenuItemClicked 7203 -> do
      maybePick <- readIORef (gsPickedObject gs)
      case maybePick of
        Just po -> rlvGuardSit gs $ do
          vaSitOnObject va (poFullID po)
          vaSendAgentSit va
          guiLogInfo gs $ "[Movement] Sitting on " ++ T.unpack (poName po)
        Nothing ->
          guiLogWarn gs "[Movement] No object selected — right-click an object first"
    -- Nearby panel: avatar name click → focus camera
    ButtonClicked bid | bid >= 9600 && bid < 9700 -> do
      mAv <- nearbyAvatarAtRow gs (fromIntegral (bid - 9600))  -- display row (A9)
      forM_ mAv $ \av -> do
        focusCameraAction va (naX av, naY av, naZ av + 1.0)
        camLogAv gs "[Camera] Focused on " (naName av) "" Nothing
    -- Nearby panel: "Mute/Unmute" button
    ButtonClicked bid | bid >= 10100 && bid < 10200 -> do
      mAv <- nearbyAvatarAtRow gs (fromIntegral (bid - 10100))  -- display row (A9)
      forM_ mAv $ \av -> do
        let uuidStr = T.unpack (naUUID av)
        muted <- guiIsMuted gs uuidStr
        if muted
          then do guiUnmuteAvatar gs uuidStr
                  guiLogInfo gs $ "[Mute] Unmuted " ++ T.unpack (naName av)
          else do guiMuteAvatar gs uuidStr
                  guiLogInfo gs $ "[Mute] Muted " ++ T.unpack (naName av)
    -- Nearby panel: "TP" button → offer teleport
    ButtonClicked bid | bid >= 9800 && bid < 9900 -> do
      mAv <- nearbyAvatarAtRow gs (fromIntegral (bid - 9800))  -- display row (A9)
      forM_ mAv $ \av ->
        case uuidFromString (T.unpack (naUUID av)) of
          Just uid -> do
            vaOfferTeleport va uid (firstName ++ " " ++ lastN)
            guiLogInfo gs $ "[Teleport] Offered TP to " ++ T.unpack (naName av)
          Nothing -> pure ()
    -- Nearby panel: "P" button → request profile
    ButtonClicked bid | bid >= 9300 && bid < 9400 -> do
      mAv <- nearbyAvatarAtRow gs (fromIntegral (bid - 9300))  -- display row (A9)
      forM_ mAv $ \av ->
        case uuidFromString (T.unpack (naUUID av)) of
          Just uid -> vaRequestProfile va uid
          Nothing  -> pure ()
    -- Chat name click → focus camera (B1: names now 10000-10099 via idx mod 100,
    -- disjoint from nearby-mute 10100-10199, which ran first and intercepted the upper half)
    ButtonClicked bid | bid >= 10000 && bid < 10100 -> do
      let chatIdx = fromIntegral (bid - 10000) :: Int
      -- MIS-TARGET FIX (2026-08-02). This used to do
      --   Seq.index <$> readIORef (gsChatMessages gs) <*> pure chatIdx
      -- i.e. index the RAW message Seq with an index that is an offset into the
      -- FILTERED, last-100 RENDER window. Those are different lists, so a click
      -- resolved to some much older message -- usually a name that is no longer
      -- nearby, hence "not nearby" or a camera focus on a stale position (yeuph:
      -- "it showed me underneath the world"). Same defect family as the hunt's
      -- findings #1/#2. Resolve against the list the render actually emitted.
      senders <- readIORef (gsRenderedChatSenders gs)
      when (chatIdx < length senders) $ do
        let (senderName, senderUuid) = senders !! chatIdx
        -- RESOLVE BY KEY, NOT BY NAME (yeuph 2026-09-13). The name match below
        -- is the old path and it MISSES for whole classes of resident: the chat
        -- sender string and naName come from different sources (display name vs
        -- legacy "First Last", " Resident" stripped or not), so clicking
        -- "Resident A" logged "not nearby" four times in his session while
        -- "Resident B" worked. A UUID is the same UUID everywhere.
        -- focusAvatarByUUID does the scene lookup with the coarse-radar fallback
        -- and the same head offset, so this is the same camera move, better aimed.
        case chatSenderKey senderUuid of
          Just uid -> focusAvatarByUUID gs va (uuidBytes uid) senderName
          Nothing -> do
            -- No key on this row (object/relay/system line, or history replayed
            -- from disk). Fall back to what we did before.
            avatars <- readIORef (gsNearby gs)
            case find (\na -> naName na == senderName) avatars of
              Just na -> do
                -- LEFT click = orbit/focus ONLY (profile moved to right-click, yeuph
                -- 2026-08-02). Height comes from the PRECISE scene position, not the
                -- coarse radar byte: CoarseLocationUpdate quantises Z to 4 m steps, so
                -- even correctly scaled it can be metres off, which is why the framing
                -- was "always wrong". Aim at head height above the avatar root.
                focusAvatarHead gs va na
              Nothing ->
                camLogAv gs "[Camera] " senderName " not nearby (no key on this line)" Nothing
    -- RIGHT click on a chat name = open their profile (yeuph: profile on right,
    -- orbit on left). The engine already emits EVT_BUTTON_RIGHT_CLICKED for every
    -- Button, so this needed no engine change.
    ButtonRightClicked bid mx my | bid >= 10000 && bid < 10100 -> do
      -- Spawn the Profile window AT THE CURSOR, bumped back on-screen if it would
      -- overhang (yeuph: "it needs to pop up where the cursor is ... and if it hits
      -- the bottom of the screen it needs to bump up instead of going offscreen").
      -- The right-click event already carries the mouse position, so no engine
      -- change and no one-shot flag that the UI-resubmit could replay.
      (winW, winH) <- readIORef (gsWindowSize gs)
      let pw = 320; ph = 340   -- must match the SetWindowSize in renderProfile
          clampedX = max 0 (min mx (winW - pw))
          clampedY = max 0 (min my (winH - ph))
      writeIORef (gsProfileSpawnAt gs) (Just (clampedX, clampedY))
      let chatIdx = fromIntegral (bid - 10000) :: Int
      senders <- readIORef (gsRenderedChatSenders gs)
      when (chatIdx < length senders) $ do
        let (senderName, senderUuid) = senders !! chatIdx
        -- Same key-first rule as the left click. A profile needs only the UUID,
        -- so when the line carries one the resident does not even have to be in
        -- the region any more for this to work.
        case chatSenderKey senderUuid of
          Just uid -> do
            vaRequestProfile va uid
            guiLogInfo gs $ "[Profile] " ++ T.unpack senderName
          Nothing -> do
            avatars <- readIORef (gsNearby gs)
            case find (\na -> naName na == senderName) avatars of
              Just na -> case uuidFromString (T.unpack (naUUID na)) of
                Just uid -> do
                  vaRequestProfile va uid
                  guiLogInfo gs $ "[Profile] " ++ T.unpack senderName
                Nothing -> pure ()
              Nothing ->
                guiLogInfo gs $ "[Profile] " ++ T.unpack senderName ++ " not nearby"
    -- Quick Actions panel buttons (27000-27099)
    ButtonClicked 27000 -> do  -- Fly toggle
      fly <- toggleFlyAction va
      guiLogInfo gs $ "[Movement] " ++ (if fly then "Flying" else "Walking")
    ButtonClicked 27001 -> rlvGuardStand gs $ do  -- Stand up
      standUpAction va
      guiLogInfo gs "[Movement] Standing up"
    ButtonClicked 27002 -> do  -- TP Home
      teleportHomeAction va
      guiLogInfo gs "[Teleport] Teleporting home..."
    ButtonClicked 27003 -> do  -- Stop all anims
      vaStopAllAnims va
      guiLogInfo gs "[Animation] Stopped all animations"
    ButtonClicked 27010 -> do  -- Reset camera
      focusCameraAction va (128, 128, 30)
      guiLogInfo gs "[Camera] Camera reset"
    ButtonClicked 27011 -> do  -- Set home
      vaSetHome va
      guiLogInfo gs "[Location] Home location set"
    -- Event Search: search button
    ButtonClicked 15100 -> do
      let ess = gsEventSearch gs
      searchText <- readIORef (essSearchText ess)
      catId <- readIORef (essCategory ess)
      writeIORef (essSearching ess) True
      writeIORef (essPageOffset ess) 0
      writeIORef (essResults ess) Seq.empty
      vaSearchEvents va (T.unpack searchText) catId 0
      guiLogInfo gs $ "[Events] Searching: " ++ T.unpack searchText
    -- Event Search: category buttons (15000-15012)
    ButtonClicked bid | bid >= 15000 && bid < 15013 -> do
      let idx = fromIntegral (bid - 15000) :: Int
      when (idx < length eventCategories) $ do
        let (catId, _) = eventCategories !! idx
        writeIORef (essCategory (gsEventSearch gs)) catId
    -- Event Search: next page
    ButtonClicked 15102 -> do
      let ess = gsEventSearch gs
      pageOff <- readIORef (essPageOffset ess)
      let newOff = pageOff + 100
      writeIORef (essPageOffset ess) newOff
      writeIORef (essSearching ess) True
      searchText <- readIORef (essSearchText ess)
      catId <- readIORef (essCategory ess)
      vaSearchEvents va (T.unpack searchText) catId newOff
    -- Event Search: prev page
    ButtonClicked 15103 -> do
      let ess = gsEventSearch gs
      pageOff <- readIORef (essPageOffset ess)
      let newOff = max 0 (pageOff - 100)
      writeIORef (essPageOffset ess) newOff
      writeIORef (essSearching ess) True
      searchText <- readIORef (essSearchText ess)
      catId <- readIORef (essCategory ess)
      vaSearchEvents va (T.unpack searchText) catId newOff
    -- Event Search: result click (15200-15299)
    ButtonClicked bid | bid >= 15200 && bid < 15300 -> do
      let ess = gsEventSearch gs
      results <- readIORef (essResults ess)
      let resultList = foldr (:) [] results
          idx = fromIntegral (bid - 15200) :: Int
      when (idx < length resultList) $ do
        let esr = resultList !! idx
            eid = esrEventID esr
        writeIORef (essSelectedEvent ess) (Just eid)
        writeIORef (essEventDetail ess) Nothing
        vaRequestEventInfo va eid
        guiLogInfo gs $ "[Events] Selected: " ++ T.unpack (esrName esr)
    -- Event Search: teleport to event
    ButtonClicked 15300 -> do
      let ess = gsEventSearch gs
      maybeDetail <- readIORef (essEventDetail ess)
      case maybeDetail of
        Just ed -> do
          let gx = edGlobalX ed
              gy = edGlobalY ed
              gz = edGlobalZ ed
              gridX = floor (gx / 256) :: Int
              gridY = floor (gy / 256) :: Int
              rx = gx - fromIntegral (gridX * 256)
              ry = gy - fromIntegral (gridY * 256)
              handle = gridToRegionHandle (fromIntegral gridX) (fromIntegral gridY)
          vaTeleportToRegion va handle (realToFrac rx) (realToFrac ry) (realToFrac gz)
          guiLogInfo gs $ "[Events] Teleporting to " ++ T.unpack (edSimName ed)
        Nothing -> pure ()
    -- Event Search: close detail
    ButtonClicked 15301 -> do
      let ess = gsEventSearch gs
      writeIORef (essSelectedEvent ess) Nothing
      writeIORef (essEventDetail ess) Nothing
    -- Event Search: search text input
    TextChanged 15050 -> do
      text <- getLastInputText
      writeIORef (essSearchText (gsEventSearch gs)) (T.pack text)
    -- Landmarks (C1): a row of the account's Landmarks folder. SEARCH-TP (owner 12-13): a click
    -- SELECTS it; only Teleport (W.landmarkTeleport) goes there. The index resolves against the
    -- rows drawn last frame (W.landmarkRow band, 36500-37499).
    ButtonClicked bid | bid >= fromIntegral W.landmarkRowBase
                      && bid < fromIntegral (W.landmarkRowBase + W.landmarkRowSpan) -> do
      drawn <- readIORef (gsLandmarkRowsDrawn gs)
      let idx = fromIntegral bid - W.landmarkRowBase
      when (idx < length drawn) $ do
        let lm = drawn !! idx
        writeIORef (gsLandmarkPick gs) (Just (PickServer (slItemId lm)))
        guiLogInfo gs $ "[Landmarks] Selected " ++ T.unpack (slName lm)
    -- Owner 12-17: each landmark row's own Teleport (W.landmarkRowTeleport band, 45000-45999). It
    -- resolves against the rows drawn last frame like the row click, selects that row, and goes by
    -- the landmark's asset (the same route as the top Teleport).
    ButtonClicked bid | bid >= fromIntegral W.landmarkRowTeleportBase
                      && bid < fromIntegral (W.landmarkRowTeleportBase + W.landmarkRowSpan) -> do
      drawn <- readIORef (gsLandmarkRowsDrawn gs)
      let idx = fromIntegral bid - W.landmarkRowTeleportBase
      when (idx < length drawn) $ do
        let lm = drawn !! idx
        writeIORef (gsLandmarkPick gs) (Just (PickServer (slItemId lm)))
        teleportLandmarkAction gs va lm
    -- SEARCH-TP: Teleport to the selected landmark / old bookmark.
    ButtonClicked bid | bid == fromIntegral W.landmarkTeleport -> do
      pick <- readIORef (gsLandmarkPick gs)
      rows <- slmRows <$> readIORef (gsServerLandmarks gs)
      case pick of
        Just (PickServer itemId) -> case filter ((== itemId) . slItemId) rows of
          (lm : _) -> teleportLandmarkAction gs va lm
          [] -> do
            writeIORef (gsLandmarkPick gs) Nothing
            guiLogWarn gs "[Landmarks] That landmark is gone from your Landmarks folder"
        Just (PickOld lm) -> teleportOldBookmarkAction gs va lm
        Nothing -> guiLogInfo gs "[Landmarks] Click a landmark first, then Teleport"
    -- Landmarks: the read-only "Old local bookmarks" section (toggle + rows; region + position).
    ButtonClicked bid | bid == fromIntegral W.oldBookmarksToggle ->
      modifyIORef' (gsOldBookmarksOpen gs) not
    -- G1 (owner 12-13): the Landmarks panel's "Add landmark here" = the status-bar bookmark (7015).
    ButtonClicked bid | bid == fromIntegral W.landmarkAddHere ->
      guiLandmarkCreateHere gs ""
    ButtonClicked bid | bid >= fromIntegral W.oldBookmarkRowBase
                      && bid < fromIntegral (W.oldBookmarkRowBase + W.oldBookmarkRowSpan) -> do
      drawn <- readIORef (gsOldBookmarksDrawn gs)
      let idx = fromIntegral bid - W.oldBookmarkRowBase
      when (idx < length drawn) $ do
        let lm = drawn !! idx
        writeIORef (gsLandmarkPick gs) (Just (PickOld lm))   -- SEARCH-TP: select; Teleport goes
        guiLogInfo gs $ "[Landmarks] Selected " ++ T.unpack (lmName lm)
    -- Teleport history rows (16300-16399). SEARCH-TP: a click SELECTS; W.tpHistTeleport revisits.
    -- The list is drawn most recent first (renderLandmarks' histList); the row is kept by value.
    ButtonClicked bid | bid >= 16300 && bid < 16400 -> do
      tpHistory <- readIORef (gsTeleportHistory gs)
      tpSearch <- readIORef (gsTPHistSearch gs)
      let idx = fromIntegral (bid - 16300) :: Int
          shownHist = tpHistoryShown tpSearch tpHistory
      when (idx < length shownHist) $ do
        let te = shownHist !! idx
        writeIORef (gsTPHistPick gs) (Just te)
        guiLogInfo gs $ "[Teleport] Selected " ++ T.unpack (teRegion te) ++ " (" ++ T.unpack (teTime te) ++ ")"
    ButtonClicked bid | bid == fromIntegral W.tpHistTeleport -> do
      pick <- readIORef (gsTPHistPick gs)
      case pick of
        Just te -> do
          -- Look up region handle for cross-region TP
          regionMap <- readIORef (wmsRegions (gsWorldMap gs))
          let regionMatches = [ ri | ri <- Map.elems regionMap
                              , T.toLower (mriName ri) == T.toLower (teRegion te) ]
          case regionMatches of
            (ri:_) -> do
              let handle = gridToRegionHandle (fromIntegral (mriGridX ri))
                                              (fromIntegral (mriGridY ri))
              vaTeleportToRegion va handle (teX te) (teY te) (teZ te)
              guiLogInfo gs $ "[Teleport] Revisiting " ++ T.unpack (teRegion te)
            [] -> do
              -- Region not in map cache — search grid and defer TP
              vaSearchMapName va (T.unpack (teRegion te))
              writeIORef (wmsPendingTeleport (gsWorldMap gs)) (Just (teRegion te, teX te, teY te, teZ te))
              guiLogInfo gs $ "[Teleport] Searching grid for " ++ T.unpack (teRegion te) ++ "..."
        Nothing -> guiLogInfo gs "[Teleport] Click a teleport-history row first, then Teleport"
    -- Favorites bar: teleport to pinned landmark (24000-24099)
    ButtonClicked bid | bid >= 24000 && bid < 24100 -> do
      favs <- readIORef (gsFavorites gs)
      let idx = fromIntegral (bid - 24000) :: Int
      when (idx < length favs) $ do
        let lm = favs !! idx
        currentRegion <- readIORef (gsRegionNameCache gs)
        if T.toLower (lmRegion lm) == T.toLower currentRegion
          then do
            vaTeleportLocal va (lmX lm) (lmY lm) (lmZ lm)
            guiLogInfo gs $ "[Favorites] Teleporting to " ++ T.unpack (lmName lm)
          else do
            regionMap <- readIORef (wmsRegions (gsWorldMap gs))
            let regionMatches = [ri | ri <- Map.elems regionMap
                                , T.toLower (mriName ri) == T.toLower (lmRegion lm)]
            case regionMatches of
              (ri:_) -> do
                let handle = gridToRegionHandle (fromIntegral (mriGridX ri))
                                                (fromIntegral (mriGridY ri))
                vaTeleportToRegion va handle (lmX lm) (lmY lm) (lmZ lm)
                guiLogInfo gs $ "[Favorites] Teleporting to " ++ T.unpack (lmName lm)
              [] -> do
                vaSearchMapName va (T.unpack (lmRegion lm))
                writeIORef (wmsPendingTeleport (gsWorldMap gs)) (Just (lmRegion lm, lmX lm, lmY lm, lmZ lm))
                guiLogInfo gs $ "[Favorites] Searching grid for " ++ T.unpack (lmRegion lm) ++ "..."
    -- Favorites bar: remove pinned landmark (24100-24199)
    ButtonClicked bid | bid >= 24100 && bid < 24200 -> do
      let idx = fromIntegral (bid - 24100) :: Int
      guiRemoveFavorite gs idx
      guiLogInfo gs "[Favorites] Removed from favorites"
    -- (24200-24299, the Landmarks panel's pin-to-favorites, is not drawn in C1: a favorite
    -- needs a region + position, which a server landmark has only after P4.)
    -- Pay Dialog: confirm pay (custom amount). lane-PAY (owner 11-12, "Payment amounts other than the default ...
    -- still don't register"): the engine reports the box's text only on Enter, so Pay reads the box's LIVE text
    -- (the engine keeps typed text in its buffer). r2 (Envy READ 11-13): the live text ONLY (P2: an empty box sends
    -- nothing), only once the object's reply is in (P3), and only the amount the Pay button showed (P6).
    ButtonClicked 17000 -> do
      live <- getInputBuf 17050
      maybePay <- readIORef (gsPayDialog gs)
      case maybePay of
        Just pd | pdShowAmount pd && not (pdAwaitingPrice pd) && not (pdNoReply pd) ->
          case payAmountToSend live of
            Just amt | Just amt == pdShownPay pd -> do
              vaSendPay va (pdTargetUUID pd) (pdIsAvatar pd) amt
              logConsole $ "[Pay] Paid L$" ++ show amt ++ " to " ++ T.unpack (pdTargetName pd)
              setInputBuf 17050 ""
              guiClosePayDialog gs
            Just _  -> guiLogInfo gs "[Pay] Paid nobody: the amount changed as you clicked. Check the Pay button and click again"
            Nothing -> guiLogInfo gs "[Pay] Type an amount from L$1 to L$2147483647"
        _ -> pure ()
    -- Pay Dialog: cancel
    ButtonClicked 17001 -> guiClosePayDialog gs
    -- Pay Dialog: quick-pay slot (17010 + slot): a person's standard amounts, or the object's own from PayPriceReply
    ButtonClicked bid | bid >= 17010 && bid < 17015 -> do
      maybePay <- readIORef (gsPayDialog gs)
      case maybePay of
        Just pd | not (pdAwaitingPrice pd), (amt:_) <- drop (fromIntegral (bid - 17010)) (pdButtons pd) -> do
          vaSendPay va (pdTargetUUID pd) (pdIsAvatar pd) amt
          logConsole $ "[Pay] Paid L$" ++ show amt ++ " to " ++ T.unpack (pdTargetName pd)
          setInputBuf 17050 ""
          guiClosePayDialog gs
        _ -> pure ()
    -- Pay Dialog: amount text input (Enter). The engine empties the box after Enter; put the text back so the box
    -- still shows the amount Pay will send. Enter never pays, and pdAmount is display only (never sent, r2 P2).
    TextChanged 17050 -> do
      text <- getLastInputText
      setInputBuf 17050 text
      atomicModifyIORef' (gsPayDialog gs) $ \m -> case m of
        Just pd -> (Just pd { pdAmount = T.pack text }, ())
        Nothing -> (Nothing, ())
    -- People uses exact, generation-scoped UUID/action IDs. Selection has no
    -- outbound effect; late clicks never fall back to a current sorted index.
    ButtonClicked bid
      | bid >= fromIntegral W.psActionBase
      && bid < fromIntegral (W.psActionBase+W.psActionSpan) -> do
        let pss=gsPeopleSearch gs
        previous <- PeopleModel.pmSelected <$> readIORef(pssModel pss)
        page <- PeopleController.activatePeopleWidget pss (peopleCapabilities gs va myName) bid
        current <- readIORef(pssModel pss)
        case PeopleModel.pmSelected current of
          Just uid | Just uid/=previous -> do
            let witness="[People] Selection resident="++T.unpack uid++" qid="++maybe "none" T.unpack(PeopleModel.pmQueryID current)
            guiLogInfo gs witness
            putStrLn witness
          _ -> pure()
        case page of
          Nothing -> pure ()
          Just offset -> do
            model <- readIORef(pssModel pss)
            startPeoplePage gs va (T.unpack(PeopleModel.pmQueryText model)) offset
    ButtonClicked 31020 -> do
      let pss=gsPeopleSearch gs
      model <- readIORef(pssModel pss)
      PeopleController.setPeopleFilter pss 0 (not(PeopleModel.pmFiltersOpen model))
    ButtonClicked bid | bid >=31030 && bid<=31033 ->
      PeopleController.setPeopleTab (gsPeopleSearch gs) (fromIntegral bid-31030)
    CheckboxToggled 31021 enabled ->
      PeopleController.setPeopleFilter (gsPeopleSearch gs) 1 enabled
    CheckboxToggled 31022 enabled ->
      PeopleController.setPeopleFilter (gsPeopleSearch gs) 2 enabled
    ComboSelected 31040 choiceIndex ->
      PeopleController.setPeopleSort (gsPeopleSearch gs) choiceIndex
    ButtonClicked bid | bid == fromIntegral W.psSearch -> do
      query <- getInputBuf (fromIntegral W.psSearchText)
      startPeopleSearch gs va query
    TextChanged tid | tid == fromIntegral W.psSearchText -> do
      query <- getLastInputText
      setInputBuf (fromIntegral W.psSearchText) query
      startPeopleSearch gs va query
    -- The retired16450 producer, if replayed, also uses the bounded/correlated path.
    TextChanged 16450 -> getLastInputText >>= startPeopleSearch gs va

    -- Places Search: search button (reads input buffer directly)
    ButtonClicked 16700 -> do
      let pls = gsPlacesSearch gs
      bufText <- getInputBuf 16750
      stored <- T.unpack <$> readIORef (plssSearchText pls)
      let searchText = if null bufText then stored else bufText
      unless (null searchText) $ do
        writeIORef (plssSearchText pls) (T.pack searchText)
        writeIORef (plssSearching pls) True
        writeIORef (plssPageOffset pls) 0
        writeIORef (plssResults pls) Seq.empty
        writeIORef (plssSelectedIdx pls) Nothing
        vaSearchPlaces va searchText 0
        guiLogInfo gs $ "[Places] Searching: " ++ searchText
    -- Places Search: next page
    ButtonClicked 16702 -> do
      let pls = gsPlacesSearch gs
      pageOff <- readIORef (plssPageOffset pls)
      let newOff = pageOff + 100
      writeIORef (plssPageOffset pls) newOff
      writeIORef (plssSearching pls) True
      searchText <- readIORef (plssSearchText pls)
      vaSearchPlaces va (T.unpack searchText) newOff
    -- Places Search: prev page
    ButtonClicked 16703 -> do
      let pls = gsPlacesSearch gs
      pageOff <- readIORef (plssPageOffset pls)
      let newOff = max 0 (pageOff - 100)
      writeIORef (plssPageOffset pls) newOff
      writeIORef (plssSearching pls) True
      searchText <- readIORef (plssSearchText pls)
      vaSearchPlaces va (T.unpack searchText) newOff
    -- Places Search: result click (16800-16899)
    ButtonClicked bid | bid >= 16800 && bid < 16900 -> do
      let pls = gsPlacesSearch gs
          idx = fromIntegral (bid - 16800) :: Int
      results <- readIORef (plssResults pls)
      let resultList = foldr (:) [] results
      when (idx < length resultList) $ do
        writeIORef (plssSelectedIdx pls) (Just idx)
        let psr = resultList !! idx
        guiLogInfo gs $ "[Places] Selected: " ++ T.unpack (plsrName psr)
    -- Places Search: Teleport (no coords from DirPlacesReply, just log)
    ButtonClicked 16900 -> do
      let pls = gsPlacesSearch gs
      selectedIdx <- readIORef (plssSelectedIdx pls)
      case selectedIdx of
        Just idx -> do
          results <- readIORef (plssResults pls)
          let resultList = foldr (:) [] results
          when (idx < length resultList) $ do
            let psr = resultList !! idx
            -- Check if detail already loaded for this parcel
            mDetail <- readIORef (plssPlaceDetail pls)
            case mDetail of
              Just pd | pdParcelID pd == plsrParcelID psr -> do
                let gx = pdGlobalX pd
                    gy = pdGlobalY pd
                    gz = pdGlobalZ pd
                    gridX = floor (gx / 256) :: Int
                    gridY = floor (gy / 256) :: Int
                    rx = gx - fromIntegral (gridX * 256)
                    ry = gy - fromIntegral (gridY * 256)
                    handle = gridToRegionHandle (fromIntegral gridX) (fromIntegral gridY)
                vaTeleportToRegion va handle (realToFrac rx) (realToFrac ry) (realToFrac gz)
                guiLogInfo gs $ "[Places] Teleporting to " ++ T.unpack (pdSimName pd)
              _ -> do
                -- Request parcel info, auto-teleport when it arrives
                writeIORef (plssAutoTeleport pls) True
                case uuidFromString (T.unpack (plsrParcelID psr)) of
                  Just uid -> vaRequestParcelInfo va uid `catch` \(_ :: SomeException) -> pure ()
                  Nothing  -> pure ()
                guiLogInfo gs $ "[Places] Loading parcel info for " ++ T.unpack (plsrName psr)
        Nothing -> pure ()
    -- Places Search: Show on Map
    ButtonClicked 16901 -> do
      let pls = gsPlacesSearch gs
      selectedIdx <- readIORef (plssSelectedIdx pls)
      case selectedIdx of
        Just idx -> do
          results <- readIORef (plssResults pls)
          let resultList = foldr (:) [] results
          when (idx < length resultList) $ do
            let psr = resultList !! idx
            -- If we have detail with global coords, center map there
            mDetail <- readIORef (plssPlaceDetail pls)
            case mDetail of
              Just pd | pdParcelID pd == plsrParcelID psr -> do
                -- G5 M5b: open + centre + gold outline and dot on the parcel (stays in view).
                let (gx, gy, lpos) = WM.mapTargetOf (pdGlobalX pd) (pdGlobalY pd)
                worldMapShowAt gs gx gy (Just lpos)
                guiLogInfo gs $ "[Places] Showing on map: " ++ T.unpack (plsrName psr)
              _ -> do
                -- Request parcel info first
                case uuidFromString (T.unpack (plsrParcelID psr)) of
                  Just uid -> vaRequestParcelInfo va uid `catch` \(_ :: SomeException) -> pure ()
                  Nothing  -> pure ()
                guiLogInfo gs $ "[Places] Loading location for " ++ T.unpack (plsrName psr)
        Nothing -> pure ()
    -- Places Search: Copy UUID
    ButtonClicked 16902 -> do
      let pls = gsPlacesSearch gs
      selectedIdx <- readIORef (plssSelectedIdx pls)
      case selectedIdx of
        Just idx -> do
          results <- readIORef (plssResults pls)
          let resultList = foldr (:) [] results
          when (idx < length resultList) $ do
            let psr = resultList !! idx
            guiLogInfo gs $ "[Places] UUID: " ++ T.unpack (plsrParcelID psr)
        Nothing -> pure ()
    -- Places Search: search text input (Enter pressed → store + search)
    TextChanged 16750 -> do
      text <- getLastInputText
      let pls = gsPlacesSearch gs
      writeIORef (plssSearchText pls) (T.pack text)
      unless (null text) $ do
        writeIORef (plssSearching pls) True
        writeIORef (plssPageOffset pls) 0
        writeIORef (plssResults pls) Seq.empty
        writeIORef (plssSelectedIdx pls) Nothing
        vaSearchPlaces va text 0
        guiLogInfo gs $ "[Places] Searching: " ++ text
    -- Group Search: search button (21000)
    -- Live 09-28: the button searched only the text stored on Enter, so text typed without Enter re-ran the
    -- previous query. It now reads the field (as People Search does), falling back to the stored text.
    ButtonClicked 21000 -> do
      bufText <- getInputBuf 21061
      stored <- T.unpack <$> readIORef (gssSearchText (gsGroupSearchSt gs))
      startGroupSearch gs va (if null bufText then stored else bufText)
    -- Group Search: next page (21002)
    ButtonClicked 21002 -> do
      pageOff <- readIORef (gssPageOffset (gsGroupSearchSt gs))
      let newOff = pageOff + 100
      writeIORef (gssPageOffset (gsGroupSearchSt gs)) newOff
      writeIORef (gssSearching (gsGroupSearchSt gs)) True
      searchText <- readIORef (gssSearchText (gsGroupSearchSt gs))
      qid <- case uuidFromString "00000000-0000-0000-0000-000000000004" of
               Just uid -> return uid
               Nothing  -> return (LLUUID BS.empty)
      vaSearchGroups va qid (T.unpack searchText) newOff
    -- Group Search: prev page (21003)
    ButtonClicked 21003 -> do
      pageOff <- readIORef (gssPageOffset (gsGroupSearchSt gs))
      let newOff = max 0 (pageOff - 100)
      writeIORef (gssPageOffset (gsGroupSearchSt gs)) newOff
      writeIORef (gssSearching (gsGroupSearchSt gs)) True
      searchText <- readIORef (gssSearchText (gsGroupSearchSt gs))
      qid <- case uuidFromString "00000000-0000-0000-0000-000000000004" of
               Just uid -> return uid
               Nothing  -> return (LLUUID BS.empty)
      vaSearchGroups va qid (T.unpack searchText) newOff
    -- Group Search: result click (21100-21199)
    ButtonClicked bid | bid >= 21100 && bid < 21200 -> do
      let idx = fromIntegral (bid - 21100) :: Int
      writeIORef (gssSelectedIdx (gsGroupSearchSt gs)) (Just idx)
    -- Group Search: View Info (21200)
    ButtonClicked 21200 -> do
      selectedIdx <- readIORef (gssSelectedIdx (gsGroupSearchSt gs))
      results <- readIORef (gssResults (gsGroupSearchSt gs))
      let resultList = toList results
      case selectedIdx of
        Just idx | idx < length resultList -> do
          let gsr = resultList !! idx
          case uuidFromString (T.unpack (gsrGroupID gsr)) of
            Just uid -> vaRequestGroupProfile va uid
            Nothing -> pure ()
        _ -> pure ()
    -- Group Search: Join Group (21201)
    ButtonClicked 21201 -> do
      selectedIdx <- readIORef (gssSelectedIdx (gsGroupSearchSt gs))
      results <- readIORef (gssResults (gsGroupSearchSt gs))
      let resultList = toList results
      case selectedIdx of
        Just idx | idx < length resultList -> do
          let gsr = resultList !! idx
          case uuidFromString (T.unpack (gsrGroupID gsr)) of
            Just uid -> do
              vaJoinGroup va uid
              guiLogInfo gs $ "[Groups] Sent join request for: " ++ T.unpack (gsrName gsr)
            Nothing -> pure ()
        _ -> pure ()
    -- Group Search: Copy UUID (21202)
    ButtonClicked 21202 -> do
      selectedIdx <- readIORef (gssSelectedIdx (gsGroupSearchSt gs))
      results <- readIORef (gssResults (gsGroupSearchSt gs))
      let resultList = toList results
      case selectedIdx of
        Just idx | idx < length resultList -> do
          let gsr = resultList !! idx
          guiLogInfo gs $ "[UUID] " ++ T.unpack (gsrGroupID gsr)
        _ -> pure ()
    -- Group Search: search text input. Was 21050 = engine input-buffer slot 10 (id % 16), shared with the chat
    -- input 1002; 21061 = slot 5, which no fixed-id input uses (per-tab IM inputs 1100+i reach it at i = 9).
    -- Enter searches (it used to only store the text) and puts the query back in the field Enter cleared.
    TextChanged 21061 -> do
      text <- getLastInputText
      setInputBuf 21061 text
      startGroupSearch gs va text

    -- ================================================================
    -- Unified Search panel (23000-23999)
    -- ================================================================

    -- Unified Search: search text input (23000) — Enter triggers search
    TextChanged 23000 -> do
      text <- getLastInputText
      let uss = gsUnifiedSearch gs
      activeTab <- readIORef (ussActiveTab uss)
      unless (null text) $ do
        case activeTab of
          SearchPeople -> do
            let pss = gsPeopleSearch gs
            writeIORef (pssSearchText pss) (T.pack text)
            writeIORef (pssSearching pss) True
            writeIORef (pssPageOffset pss) 0
            writeIORef (pssResults pss) Seq.empty
            writeIORef (pssSelectedIdx pss) Nothing
            startPeopleSearch gs va text
          SearchGroups -> do
            let gss = gsGroupSearchSt gs
            writeIORef (gssSearchText gss) (T.pack text)
            writeIORef (gssSearching gss) True
            writeIORef (gssResults gss) Seq.empty
            writeIORef (gssSelectedIdx gss) Nothing
            writeIORef (gssPageOffset gss) 0
            qid <- case uuidFromString "00000000-0000-0000-0000-000000000004" of
                     Just uid -> return uid
                     Nothing  -> return (LLUUID BS.empty)
            vaSearchGroups va qid text 0
          SearchPlaces -> do
            let pls = gsPlacesSearch gs
            writeIORef (plssSearchText pls) (T.pack text)
            writeIORef (plssSearching pls) True
            writeIORef (plssPageOffset pls) 0
            writeIORef (plssResults pls) Seq.empty
            writeIORef (plssSelectedIdx pls) Nothing
            vaSearchPlaces va text 0
          SearchEvents -> do
            let ess = gsEventSearch gs
            writeIORef (essSearchText ess) (T.pack text)
            writeIORef (essSearching ess) True
            writeIORef (essPageOffset ess) 0
            writeIORef (essResults ess) Seq.empty
            catId <- readIORef (essCategory ess)
            vaSearchEvents va text catId 0

    -- Unified Search: search button (23001)
    ButtonClicked 23001 -> do
      let uss = gsUnifiedSearch gs
      activeTab <- readIORef (ussActiveTab uss)
      case activeTab of
        SearchPeople -> do
          bufText <- getInputBuf 23000
          stored <- T.unpack <$> readIORef (pssSearchText (gsPeopleSearch gs))
          let q = if null bufText then stored else bufText
          unless (null q) $ do
            let pss = gsPeopleSearch gs
            writeIORef (pssSearchText pss) (T.pack q)
            writeIORef (pssSearching pss) True
            writeIORef (pssPageOffset pss) 0
            writeIORef (pssResults pss) Seq.empty
            writeIORef (pssSelectedIdx pss) Nothing
            startPeopleSearch gs va q
        SearchGroups -> do
          bufText <- getInputBuf 23000
          stored <- T.unpack <$> readIORef (gssSearchText (gsGroupSearchSt gs))
          let q = if null bufText then stored else bufText
          unless (null q) $ do
            let gss = gsGroupSearchSt gs
            writeIORef (gssSearchText gss) (T.pack q)
            writeIORef (gssSearching gss) True
            writeIORef (gssResults gss) Seq.empty
            writeIORef (gssSelectedIdx gss) Nothing
            writeIORef (gssPageOffset gss) 0
            qid <- case uuidFromString "00000000-0000-0000-0000-000000000004" of
                     Just uid -> return uid
                     Nothing  -> return (LLUUID BS.empty)
            vaSearchGroups va qid q 0
        SearchPlaces -> do
          bufText <- getInputBuf 23000
          stored <- T.unpack <$> readIORef (plssSearchText (gsPlacesSearch gs))
          let q = if null bufText then stored else bufText
          unless (null q) $ do
            let pls = gsPlacesSearch gs
            writeIORef (plssSearchText pls) (T.pack q)
            writeIORef (plssSearching pls) True
            writeIORef (plssPageOffset pls) 0
            writeIORef (plssResults pls) Seq.empty
            writeIORef (plssSelectedIdx pls) Nothing
            vaSearchPlaces va q 0
        SearchEvents -> do
          bufText <- getInputBuf 23000
          stored <- T.unpack <$> readIORef (essSearchText (gsEventSearch gs))
          let q = if null bufText then stored else bufText
          unless (null q) $ do
            let ess = gsEventSearch gs
            writeIORef (essSearchText ess) (T.pack q)
            writeIORef (essSearching ess) True
            writeIORef (essPageOffset ess) 0
            writeIORef (essResults ess) Seq.empty
            catId <- readIORef (essCategory ess)
            vaSearchEvents va q catId 0

    -- Unified Search: maturity filter checkboxes
    CheckboxToggled 23010 _v -> modifyIORef' (ussFilterG (gsUnifiedSearch gs)) not
    CheckboxToggled 23011 _v -> modifyIORef' (ussFilterM (gsUnifiedSearch gs)) not
    CheckboxToggled 23012 _v -> modifyIORef' (ussFilterA (gsUnifiedSearch gs)) not

    -- Unified Search: tab changed (individual tab item IDs)
    TabChanged 23051 _ -> writeIORef (ussActiveTab (gsUnifiedSearch gs)) SearchPeople
    TabChanged 23052 _ -> writeIORef (ussActiveTab (gsUnifiedSearch gs)) SearchGroups
    TabChanged 23053 _ -> writeIORef (ussActiveTab (gsUnifiedSearch gs)) SearchPlaces
    TabChanged 23054 _ -> writeIORef (ussActiveTab (gsUnifiedSearch gs)) SearchEvents
    -- NAMED-2: Preferences tabs — key on the tab ID (the payload is the selected
    -- flag, not a tab index). Drives the body-gating in renderPreferences.
    TabChanged 19001 _ -> writeIORef (gsPrefsActiveTab gs) 0
    TabChanged 19002 _ -> writeIORef (gsPrefsActiveTab gs) 1
    TabChanged 19003 _ -> writeIORef (gsPrefsActiveTab gs) 2
    TabChanged 19004 _ -> writeIORef (gsPrefsActiveTab gs) 3
    TabChanged 19005 _ -> writeIORef (gsPrefsActiveTab gs) 4
    TabChanged 19006 _ -> writeIORef (gsPrefsActiveTab gs) 5
    -- #7 (2026-09-12): centered Preferences overlay tabs use a distinct id base
    -- (19200) to avoid ImGui id collisions with the docked panel, but drive the
    -- SAME gsPrefsActiveTab so the shared tab body gates identically.
    TabChanged 19201 _ -> writeIORef (gsPrefsActiveTab gs) 0
    TabChanged 19202 _ -> writeIORef (gsPrefsActiveTab gs) 1
    TabChanged 19203 _ -> writeIORef (gsPrefsActiveTab gs) 2
    TabChanged 19204 _ -> writeIORef (gsPrefsActiveTab gs) 3
    TabChanged 19205 _ -> writeIORef (gsPrefsActiveTab gs) 4
    TabChanged 19206 _ -> writeIORef (gsPrefsActiveTab gs) 5

    -- MISC-1: Performance panel tabs — key on the tab ID. Drives body-gating in renderPerfPanel.
    TabChanged 13001 _ -> writeIORef (gsPerfActiveTab gs) 0
    TabChanged 13002 _ -> writeIORef (gsPerfActiveTab gs) 1
    TabChanged 13003 _ -> writeIORef (gsPerfActiveTab gs) 2

    -- #5 (2026-09-12): Escape game menu + log-out confirm dispatch (29000 band).
    -- Switch Account / Uploads (29002-29003) are intentionally inert "coming
    -- soon" placeholders — no handler, so clicks are no-ops. Ellie Controls
    -- (29004) became real on 2026-09-13: it opens the provider selector.
    ButtonClicked 29000 -> do          -- Log Out -> open the confirm, close the menu
      modifyIORef' (gsPanelOpen gs) (Map.insert "GameMenu" False)
      writeIORef (gsLogoutConfirmOpen gs) True
    ButtonClicked 29001 -> do          -- Graphics Settings -> docked Preferences, close the menu
      modifyIORef' (gsPanelOpen gs) (Map.insert "GameMenu" False)
      -- 2026-09-13 (ultra-review PR#1 finding): always OPEN, never toggle -- a
      -- toggle closed Preferences when it was already docked open.
      modifyIORef' (gsPanelOpen gs) (Map.insert "Preferences" True)
    ButtonClicked 29004 -> do          -- Ellie Controls -> provider selector, close the menu
      modifyIORef' (gsPanelOpen gs) (Map.insert "GameMenu" False)
      refreshEllieProviderMenu (gsEllie gs)
      modifyIORef' (gsPanelOpen gs) (Map.insert "EllieControls" True)

    -- 2026-09-13: Ellie provider selector. Shared by the Ellie panel, the
    -- Ellie Controls panel and the /ellie chat command, so all three switch
    -- through this one path.
    ButtonClicked bid
      | bid == fromIntegral W.ellieProviderRefresh -> do
          refreshEllieProviderMenu (gsEllie gs)
          -- [ELLIE-AUTH] Refresh is the "after Sign in" step: always re-probe.
          -- [K] and drop the turns' "auth" marks, so the probe decides again.
          clearEllieTurnAuth (gsEllie gs)
          kickEllieAuthProbe (gsEllie gs)
    ButtonClicked bid
      | bid >= fromIntegral W.ellieProviderUseBase
      , bid < fromIntegral (W.ellieProviderUseBase + W.ellieProviderSlots) -> do
          let idx = fromIntegral bid - W.ellieProviderUseBase
          entries <- readIORef (ellieProviderMenu (gsEllie gs))
          when (idx < length entries) $ do
            let entry = entries !! idx
            switched <- switchEllieProvider (gsEllie gs) (epeName entry)
            case switched of
              Right () -> guiLogInfo gs ("[Ellie] Provider: " ++ T.unpack (epeLabel entry))
              Left message -> guiLogWarn gs ("[Ellie] " ++ T.unpack message)
    ButtonClicked bid
      | bid >= fromIntegral W.ellieProviderSignInBase
      , bid < fromIntegral (W.ellieProviderSignInBase + W.ellieProviderSlots) -> do
          let idx = fromIntegral bid - W.ellieProviderSignInBase
          entries <- readIORef (ellieProviderMenu (gsEllie gs))
          when (idx < length entries) $ do
            let entry = entries !! idx
            launched <- launchEllieProviderSetup (gsEllie gs) (epeName entry)
            case launched of
              Right () -> guiLogInfo gs
                ("[Ellie] Browser sign-in opened for " ++ T.unpack (epeLabel entry))
              Left message -> guiLogWarn gs ("[Ellie] " ++ T.unpack message)

    ButtonClicked 29010 -> vaLogout va -- confirm Yes -> log out
    ButtonClicked 29011 -> do          -- confirm No / window [X] -> back to the menu
      writeIORef (gsLogoutConfirmOpen gs) False
      modifyIORef' (gsPanelOpen gs) (Map.insert "GameMenu" True)

    -- Unified Search: result click (23100-23199)
    ButtonClicked bid | bid >= 23100 && bid < 23200 -> do
      let idx = fromIntegral (bid - 23100) :: Int
          uss = gsUnifiedSearch gs
      activeTab <- readIORef (ussActiveTab uss)
      case activeTab of
        SearchPeople -> do
          results <- readIORef (pssResults (gsPeopleSearch gs))
          when (idx < Seq.length results) $ do
            writeIORef (pssSelectedIdx (gsPeopleSearch gs)) (Just idx)
            let psr = Seq.index results idx
            case uuidFromString (T.unpack (psrAgentID psr)) of
              Just uid -> vaRequestProfile va uid
              Nothing  -> pure ()
        SearchGroups -> do
          results <- readIORef (gssResults (gsGroupSearchSt gs))
          when (idx < Seq.length results) $ do
            writeIORef (gssSelectedIdx (gsGroupSearchSt gs)) (Just idx)
            let gsr = Seq.index results idx
            case uuidFromString (T.unpack (gsrGroupID gsr)) of
              Just uid -> vaRequestGroupProfile va uid
              Nothing  -> pure ()
        -- SEARCH-TP (owner 12-13): a click on a place or event NAME selects it and loads its details
        -- in the detail pane. It NEVER teleports; only the pane's Teleport button (23302) does. The
        -- click also cancels a Teleport pressed earlier on another row whose details had not come in.
        SearchPlaces -> do
          let pls = gsPlacesSearch gs
          results <- readIORef (plssResults pls)
          when (idx < Seq.length results) $ do
            writeIORef (plssSelectedIdx pls) (Just idx)
            writeIORef (plssAutoTeleport pls) False
            let psr = Seq.index results idx
            mDetail <- readIORef (plssPlaceDetail pls)
            case mDetail of
              Just pd | pdParcelID pd == plsrParcelID psr -> pure ()   -- details already shown
              _ -> do
                writeIORef (plssPlaceDetail pls) Nothing
                case uuidFromString (T.unpack (plsrParcelID psr)) of
                  Just uid -> vaRequestParcelInfo va uid `catch` \(_ :: SomeException) -> pure ()
                  Nothing  -> pure ()
        SearchEvents -> do
          let ess = gsEventSearch gs
          results <- readIORef (essResults ess)
          let resultList = toList results
          when (idx < length resultList) $ do
            let esr = resultList !! idx
            writeIORef (essSelectedEvent ess) (Just (esrEventID esr))
            writeIORef (essAutoTeleport ess) False
            mDetail <- readIORef (essEventDetail ess)
            case mDetail of
              Just ed | edEventID ed == esrEventID esr -> pure ()   -- details already shown
              _ -> do
                writeIORef (essEventDetail ess) Nothing
                vaRequestEventInfo va (esrEventID esr)

    -- Unified Search: next page (23200)
    ButtonClicked 23200 -> do
      let uss = gsUnifiedSearch gs
      activeTab <- readIORef (ussActiveTab uss)
      case activeTab of
        SearchPeople -> do
          let pss = gsPeopleSearch gs
          pageOff <- readIORef (pssPageOffset pss)
          let newOff = pageOff + 100
          writeIORef (pssPageOffset pss) newOff
          writeIORef (pssSearching pss) True
          q <- T.unpack <$> readIORef (pssSearchText pss)
          startPeoplePage gs va q newOff
        SearchGroups -> do
          let gss = gsGroupSearchSt gs
          pageOff <- readIORef (gssPageOffset gss)
          let newOff = pageOff + 100
          writeIORef (gssPageOffset gss) newOff
          writeIORef (gssSearching gss) True
          q <- T.unpack <$> readIORef (gssSearchText gss)
          qid <- case uuidFromString "00000000-0000-0000-0000-000000000004" of
                   Just uid -> return uid
                   Nothing  -> return (LLUUID BS.empty)
          vaSearchGroups va qid q newOff
        SearchPlaces -> do
          let pls = gsPlacesSearch gs
          pageOff <- readIORef (plssPageOffset pls)
          let newOff = pageOff + 100
          writeIORef (plssPageOffset pls) newOff
          writeIORef (plssSearching pls) True
          q <- T.unpack <$> readIORef (plssSearchText pls)
          vaSearchPlaces va q newOff
        SearchEvents -> do
          let ess = gsEventSearch gs
          pageOff <- readIORef (essPageOffset ess)
          let newOff = pageOff + 100
          writeIORef (essPageOffset ess) newOff
          writeIORef (essSearching ess) True
          q <- T.unpack <$> readIORef (essSearchText ess)
          catId <- readIORef (essCategory ess)
          vaSearchEvents va q catId newOff

    -- Unified Search: prev page (23201)
    ButtonClicked 23201 -> do
      let uss = gsUnifiedSearch gs
      activeTab <- readIORef (ussActiveTab uss)
      case activeTab of
        SearchPeople -> do
          let pss = gsPeopleSearch gs
          pageOff <- readIORef (pssPageOffset pss)
          let newOff = max 0 (pageOff - 100)
          writeIORef (pssPageOffset pss) newOff
          writeIORef (pssSearching pss) True
          q <- T.unpack <$> readIORef (pssSearchText pss)
          startPeoplePage gs va q newOff
        SearchGroups -> do
          let gss = gsGroupSearchSt gs
          pageOff <- readIORef (gssPageOffset gss)
          let newOff = max 0 (pageOff - 100)
          writeIORef (gssPageOffset gss) newOff
          writeIORef (gssSearching gss) True
          q <- T.unpack <$> readIORef (gssSearchText gss)
          qid <- case uuidFromString "00000000-0000-0000-0000-000000000004" of
                   Just uid -> return uid
                   Nothing  -> return (LLUUID BS.empty)
          vaSearchGroups va qid q newOff
        SearchPlaces -> do
          let pls = gsPlacesSearch gs
          pageOff <- readIORef (plssPageOffset pls)
          let newOff = max 0 (pageOff - 100)
          writeIORef (plssPageOffset pls) newOff
          writeIORef (plssSearching pls) True
          q <- T.unpack <$> readIORef (plssSearchText pls)
          vaSearchPlaces va q newOff
        SearchEvents -> do
          let ess = gsEventSearch gs
          pageOff <- readIORef (essPageOffset ess)
          let newOff = max 0 (pageOff - 100)
          writeIORef (essPageOffset ess) newOff
          writeIORef (essSearching ess) True
          q <- T.unpack <$> readIORef (essSearchText ess)
          catId <- readIORef (essCategory ess)
          vaSearchEvents va q catId newOff

    -- Unified Search: detail pane action 1 — View Profile (people) / View Info (groups)
    ButtonClicked 23300 -> do
      let uss = gsUnifiedSearch gs
      activeTab <- readIORef (ussActiveTab uss)
      case activeTab of
        SearchPeople -> do
          sel <- readIORef (pssSelectedIdx (gsPeopleSearch gs))
          results <- toList <$> readIORef (pssResults (gsPeopleSearch gs))
          case sel of
            Just idx | idx < length results -> do
              let psr = results !! idx
              case uuidFromString (T.unpack (psrAgentID psr)) of
                Just uid -> vaRequestProfile va uid
                Nothing  -> pure ()
            _ -> pure ()
        SearchGroups -> do
          sel <- readIORef (gssSelectedIdx (gsGroupSearchSt gs))
          results <- toList <$> readIORef (gssResults (gsGroupSearchSt gs))
          case sel of
            Just idx | idx < length results -> do
              let gsr = results !! idx
              case uuidFromString (T.unpack (gsrGroupID gsr)) of
                Just uid -> vaRequestGroupProfile va uid
                Nothing  -> pure ()
            _ -> pure ()
        _ -> pure ()

    -- Unified Search: detail pane action 2 — IM (people) / Join Group (groups)
    ButtonClicked 23301 -> do
      let uss = gsUnifiedSearch gs
      activeTab <- readIORef (ussActiveTab uss)
      case activeTab of
        SearchPeople -> do
          sel <- readIORef (pssSelectedIdx (gsPeopleSearch gs))
          results <- toList <$> readIORef (pssResults (gsPeopleSearch gs))
          case sel of
            Just idx | idx < length results -> do
              let psr = results !! idx
                  name = T.unpack (psrFirstName psr) ++ " " ++ T.unpack (psrLastName psr)
              case uuidFromString (T.unpack (psrAgentID psr)) of
                Just uid -> do
                  let partnerKey = uuidBytes uid
                  guiOpenIMSession gs partnerKey (T.pack name)
                Nothing  -> pure ()
            _ -> pure ()
        SearchGroups -> do
          sel <- readIORef (gssSelectedIdx (gsGroupSearchSt gs))
          results <- toList <$> readIORef (gssResults (gsGroupSearchSt gs))
          case sel of
            Just idx | idx < length results -> do
              let gsr = results !! idx
              case uuidFromString (T.unpack (gsrGroupID gsr)) of
                Just uid -> vaJoinGroup va uid
                Nothing  -> pure ()
            _ -> pure ()
        _ -> pure ()

    -- Unified Search: detail pane action 3 — Add Friend (people) / Teleport (places/events)
    ButtonClicked 23302 -> do
      let uss = gsUnifiedSearch gs
      activeTab <- readIORef (ussActiveTab uss)
      case activeTab of
        SearchPeople -> do
          sel <- readIORef (pssSelectedIdx (gsPeopleSearch gs))
          results <- toList <$> readIORef (pssResults (gsPeopleSearch gs))
          case sel of
            Just idx | idx < length results -> do
              let psr = results !! idx
              case uuidFromString (T.unpack (psrAgentID psr)) of
                Just uid -> vaOfferFriendship va uid myName
                Nothing  -> pure ()
            _ -> pure ()
        SearchPlaces -> do
          -- SEARCH-TP: teleport to the SELECTED place (the one the pane shows), never to a detail
          -- left over from another row.
          let pls = gsPlacesSearch gs
          maybeDetail <- readIORef (plssPlaceDetail pls)
          sel <- readIORef (plssSelectedIdx pls)
          results <- toList <$> readIORef (plssResults pls)
          let selected = case sel of
                Just idx | idx < length results -> Just (results !! idx)
                _ -> Nothing
          case (selected, maybeDetail) of
            (Just psr, Just pd) | pdParcelID pd == plsrParcelID psr -> do
              let gx = pdGlobalX pd
                  gy = pdGlobalY pd
                  gz = pdGlobalZ pd
                  gridX = floor (gx / 256) :: Int
                  gridY = floor (gy / 256) :: Int
                  rx = gx - fromIntegral (gridX * 256)
                  ry = gy - fromIntegral (gridY * 256)
                  handle = gridToRegionHandle (fromIntegral gridX) (fromIntegral gridY)
              vaTeleportToRegion va handle (realToFrac rx) (realToFrac ry) (realToFrac gz)
              guiLogInfo gs $ "[Search] Teleporting to " ++ T.unpack (pdSimName pd)
            (Just psr, _) -> do
              -- Details not in yet: ask for them; the reply teleports (this press asked for it).
              writeIORef (plssAutoTeleport pls) True
              case uuidFromString (T.unpack (plsrParcelID psr)) of
                Just uid -> vaRequestParcelInfo va uid `catch` \(_ :: SomeException) -> pure ()
                Nothing  -> pure ()
              guiLogInfo gs $ "[Search] Loading parcel info for " ++ T.unpack (plsrName psr)
            (Nothing, _) -> pure ()
        SearchEvents -> do
          maybeDetail <- readIORef (essEventDetail (gsEventSearch gs))
          case maybeDetail of
            Just ed -> do
              let gx = edGlobalX ed
                  gy = edGlobalY ed
                  gz = edGlobalZ ed
                  gridX = floor (gx / 256) :: Int
                  gridY = floor (gy / 256) :: Int
                  rx = gx - fromIntegral (gridX * 256)
                  ry = gy - fromIntegral (gridY * 256)
                  handle = gridToRegionHandle (fromIntegral gridX) (fromIntegral gridY)
              vaTeleportToRegion va handle (realToFrac rx) (realToFrac ry) (realToFrac gz)
              guiLogInfo gs $ "[Search] Teleporting to " ++ T.unpack (edSimName ed)
            Nothing -> do
              -- Detail not loaded — set auto-teleport for when it arrives
              let ess = gsEventSearch gs
              selEvt <- readIORef (essSelectedEvent ess)
              case selEvt of
                Just eid -> do
                  writeIORef (essAutoTeleport ess) True
                  vaRequestEventInfo va eid
                  guiLogInfo gs "[Search] Loading event info..."
                Nothing -> pure ()
        _ -> pure ()

    -- Unified Search: detail pane action 4 — Show on Map (places/events)
    ButtonClicked 23303 -> do
      let uss = gsUnifiedSearch gs
      activeTab <- readIORef (ussActiveTab uss)
      case activeTab of
        SearchPlaces -> do
          mDetail <- readIORef (plssPlaceDetail (gsPlacesSearch gs))
          case mDetail of
            Just pd -> do
              -- G5 M5b: open + centre + gold outline and dot (MAP-6's re-fetch is inside).
              let (gx, gy, lpos) = WM.mapTargetOf (pdGlobalX pd) (pdGlobalY pd)
              worldMapShowAt gs gx gy (Just lpos)
              guiLogInfo gs $ "[Search] Showing on map: " ++ T.unpack (pdSimName pd)
            Nothing -> guiLogInfo gs "[Search] Parcel detail not loaded yet"
        SearchEvents -> do
          mDetail <- readIORef (essEventDetail (gsEventSearch gs))
          case mDetail of
            Just ed -> do
              let (gx, gy, lpos) = WM.mapTargetOf (edGlobalX ed) (edGlobalY ed)
              worldMapShowAt gs gx gy (Just lpos)
              guiLogInfo gs $ "[Search] Showing on map: " ++ T.unpack (edSimName ed)
            Nothing -> guiLogInfo gs "[Search] Event detail not loaded yet"
        _ -> pure ()

    -- Unified Search: detail pane action 5 — Copy UUID
    ButtonClicked 23304 -> do
      let uss = gsUnifiedSearch gs
      activeTab <- readIORef (ussActiveTab uss)
      case activeTab of
        SearchPeople -> do
          sel <- readIORef (pssSelectedIdx (gsPeopleSearch gs))
          results <- toList <$> readIORef (pssResults (gsPeopleSearch gs))
          case sel of
            Just idx | idx < length results -> do
              let psr = results !! idx
              _ <- vaCopyToClipboard va (T.unpack (psrAgentID psr))
              guiLogInfo gs "[Search] UUID copied"
            _ -> pure ()
        SearchGroups -> do
          sel <- readIORef (gssSelectedIdx (gsGroupSearchSt gs))
          results <- toList <$> readIORef (gssResults (gsGroupSearchSt gs))
          case sel of
            Just idx | idx < length results -> do
              let gsr = results !! idx
              _ <- vaCopyToClipboard va (T.unpack (gsrGroupID gsr))
              guiLogInfo gs "[Search] UUID copied"
            _ -> pure ()
        SearchPlaces -> do
          sel <- readIORef (plssSelectedIdx (gsPlacesSearch gs))
          results <- toList <$> readIORef (plssResults (gsPlacesSearch gs))
          case sel of
            Just idx | idx < length results -> do
              let psr = results !! idx
              _ <- vaCopyToClipboard va (T.unpack (plsrParcelID psr))
              guiLogInfo gs "[Search] UUID copied"
            _ -> pure ()
        _ -> pure ()

    -- World Map: zoom in
    ButtonClicked 18000 -> do
      let wms = gsWorldMap gs
      modifyIORef' (wmsZoom wms) (\z -> min WM.mapZoomMax (z * 2))
      writeIORef (wmsNeedsFetch wms) True
    -- World Map: zoom out
    ButtonClicked 18001 -> do
      let wms = gsWorldMap gs
      modifyIORef' (wmsZoom wms) (\z -> max 4 (z `div` 2))
      writeIORef (wmsNeedsFetch wms) True
    -- World Map: center on current position
    ButtonClicked 18002 -> do
      let wms = gsWorldMap gs
      ourX <- readIORef (wmsOurGridX wms)
      ourY <- readIORef (wmsOurGridY wms)
      worldMapCentreOn wms ourX ourY
    -- World Map: reload tiles (clear cache, re-fetch)
    ButtonClicked 18012 -> do
      let wms = gsWorldMap gs
      writeIORef (wmsTileCache wms) Map.empty
      logConsole "[Map] Tile cache cleared"
    -- World Map: pan up
    ButtonClicked 18003 -> do
      let wms = gsWorldMap gs
      zoom <- readIORef (wmsZoom wms)
      modifyIORef' (wmsCenterY wms) (+ max 1 (256 `div` zoom))
      writeIORef (wmsNeedsFetch wms) True
    -- World Map: pan down
    ButtonClicked 18004 -> do
      let wms = gsWorldMap gs
      zoom <- readIORef (wmsZoom wms)
      modifyIORef' (wmsCenterY wms) (\y -> y - max 1 (256 `div` zoom))
      writeIORef (wmsNeedsFetch wms) True
    -- World Map: pan left
    ButtonClicked 18005 -> do
      let wms = gsWorldMap gs
      zoom <- readIORef (wmsZoom wms)
      modifyIORef' (wmsCenterX wms) (\x -> x - max 1 (256 `div` zoom))
      writeIORef (wmsNeedsFetch wms) True
    -- World Map: pan right
    ButtonClicked 18006 -> do
      let wms = gsWorldMap gs
      zoom <- readIORef (wmsZoom wms)
      modifyIORef' (wmsCenterX wms) (+ max 1 (256 `div` zoom))
      writeIORef (wmsNeedsFetch wms) True
    -- World Map: search text input
    -- A2 (alpha 11-10): Enter searches too (it used to only store the text, and the engine then
    -- blanks the box, so a later Search click found nothing new).
    TextChanged 18010 -> do
      text <- getLastInputText
      writeIORef (wmsSearchText (gsWorldMap gs)) (T.strip (T.pack text))
      worldMapSearch gs va
    -- World Map: search button — find region by name locally, then server-side. A2: it reads the
    -- box's LIVE text (the engine keeps typed text in its buffer until Enter); the text stored at
    -- the last Enter is only the fallback for an empty box.
    ButtonClicked 18011 -> do
      live <- T.strip . T.pack <$> getInputBuf 18010
      unless (T.null live) $ writeIORef (wmsSearchText (gsWorldMap gs)) live
      worldMapSearch gs va
    -- World Map: double-click to teleport
    MapDoubleClicked 18100 relX relY -> do
      let wms = gsWorldMap gs
      centerX <- readIORef (wmsCenterX wms)
      centerY <- readIORef (wmsCenterY wms)
      zoom <- readIORef (wmsZoom wms)
      -- G5 M1: the canvas the map was drawn with (no longer a fixed 500 x 500).
      (mapW, mapH) <- readIORef (wmsCanvasSize wms)
      let cellSize = fromIntegral zoom :: Float
          halfCellsX = ceiling (mapW / cellSize / 2) + 1 :: Int
          halfCellsY = ceiling (mapH / cellSize / 2) + 1 :: Int
          minGX = centerX - halfCellsX
          minGY = centerY - halfCellsY
          -- relX/relY are pixel coords within the MapClickArea (0..mapW/mapH)
          clickGX = minGX + floor (relX / cellSize)
          clickGY = minGY + floor ((mapH - relY) / cellSize)
      -- Cross-region teleport to center of clicked region
      let handle = gridToRegionHandle (fromIntegral clickGX) (fromIntegral clickGY)
      guiLogInfo gs $ "[Map] Teleporting to grid (" ++ show clickGX ++ ", " ++ show clickGY ++ ")"
      vaTeleportToRegion va handle 128 128 30
    -- World Map: scroll wheel to zoom
    MapScrolled 18100 delta -> do
      let wms = gsWorldMap gs
      zoom <- readIORef (wmsZoom wms)
      let zoomLevels = WM.mapZoomLevels
          newZoom | delta > 0 = min WM.mapZoomMax (nextUp zoom zoomLevels)
                  | delta < 0 = max 4  (nextDown zoom zoomLevels)
                  | otherwise = zoom
          nextUp z (a:b:rest) = if z >= a && z < b then b else nextUp z (b:rest)
          nextUp _ _ = WM.mapZoomMax
          nextDown z lvls = case reverse (filter (< z) lvls) of
            (x:_) -> x
            []    -> 4
      writeIORef (wmsZoom wms) newZoom
      writeIORef (wmsNeedsFetch wms) True
    -- Friends: search text input. [INVSEARCH] live filter box: every edit, read from the box itself.
    TextChanged 3003 -> readFilterBox 3003 >>= writeIORef (gsFriendsSearch gs)
    -- Friends: online-only filter toggle
    ButtonClicked 9950 -> do
      modifyIORef' (gsFriendsOnlineOnly gs) not
      onlyOnline <- readIORef (gsFriendsOnlineOnly gs)
      guiLogInfo gs $ "[Friends] Filter: " ++ if onlyOnline then "online only" else "all"
    -- Nearby: search text input
    TextChanged 3004 -> readFilterBox 3004 >>= writeIORef (gsNearbySearch gs)
    -- Groups: search text input
    TextChanged 3005 -> readFilterBox 3005 >>= writeIORef (gsGroupsSearch gs)
    -- IM panel: Request Teleport button (P2P only, dedicated ID band)
    ButtonClicked bid
      | bid >= fromIntegral W.imTpRequestBase
      && bid < fromIntegral (W.imTpRequestBase + W.tpRequestSpan) -> do
      sessions <- readIORef (gsIMSessions gs)
      let idx = fromIntegral bid - W.imTpRequestBase
      when (idx < Map.size sessions) $ do
        let (key, sess) = Map.elemAt idx sessions
        when (not (isGroup sess)) $ do
          let targetUUID = LLUUID key
          vaSendIM va targetUUID targetUUID myName "" 26
          guiLogInfo gs $ "[IM] Requested teleport from " ++ T.unpack (isPartnerName sess)
    -- IM panel: Offer Teleport button (P2P only, 8800-8899)
    ButtonClicked bid | bid >= 8800 && bid < 8900 -> do
      sessions <- readIORef (gsIMSessions gs)
      let idx = fromIntegral (bid - 8800) :: Int   -- H5: stable key-order slot
      when (idx < Map.size sessions) $ do
        let (key, sess) = Map.elemAt idx sessions
        when (not (isGroup sess)) $
          case uuidFromString (uuidToString (LLUUID key)) of
            Just targetUUID -> do
              vaOfferTeleport va targetUUID myName
              guiLogInfo gs $ "[IM] Offered teleport to " ++ T.unpack (isPartnerName sess)
            Nothing -> pure ()
    -- IM panel: "Camera" button (P2P only, 35300-35399) — orbit-focus the
    -- counterpart. yeuph 2026-09-13: "a 'Camera' button in the IM panel that
    -- sets the orbit position".
    ButtonClicked bid
      | bid >= fromIntegral W.imCameraBase
      && bid < fromIntegral (W.imCameraBase + W.imCameraSpan) ->
      focusIMPartnerSlot gs va (fromIntegral bid - W.imCameraBase)
    -- IM panel: DOUBLE-click on the partner's name (35400-35499) — same action.
    -- Only the double-click is bound; the single clicks that precede it carry the
    -- same id and are intentionally left to fall through, so one gesture = one
    -- camera move.
    ButtonDoubleClicked bid
      | bid >= fromIntegral W.imNameBase
      && bid < fromIntegral (W.imNameBase + W.imCameraSpan) ->
      focusIMPartnerSlot gs va (fromIntegral bid - W.imNameBase)
    -- IM panel: Profile button (P2P only, 8100-8199)
    ButtonClicked bid | bid >= 8100 && bid < 8200 -> do
      sessions <- readIORef (gsIMSessions gs)
      let idx = fromIntegral (bid - 8100) :: Int   -- H5: stable key-order slot
      when (idx < Map.size sessions) $ do
        let (key, _) = Map.elemAt idx sessions
        vaRequestProfile va (LLUUID key)
    -- Build Tools: deselect when panel closes (menu toggle or checkbox)
    MenuItemClicked 7133 -> do
      panels <- readIORef (gsPanelOpen gs)
      -- Panel is about to toggle — if it's currently open, it's closing
      case Map.lookup "BuildTools" panels of
        Just True -> do
          bs <- readIORef (gsBuildState gs)
          let ids = bsSelectedObjects bs
          when (not (null ids)) $ vaObjectDeselect va ids
          guiClearBuildSelection (gsBuildState gs)
        _ -> pure ()
      guiTogglePanel gs "BuildTools"

    -- Build Tools: Apply Position (5014)
    ButtonClicked 5014 -> do
      bs <- readIORef (gsBuildState gs)
      case bsSelectedObjects bs of
        (lid:_) -> do
          vaObjectUpdate va lid 0x01 [bsPosX bs, bsPosY bs, bsPosZ bs]
          guiLogInfo gs $ "[Build] Applied position to LocalID " ++ show lid
        [] -> pure ()

    -- Build Tools: Apply Rotation (5024)
    ButtonClicked 5024 -> do
      bs <- readIORef (gsBuildState gs)
      case bsSelectedObjects bs of
        (lid:_) -> do
          -- Convert euler degrees back to quaternion for the protocol
          let toRad d = d * pi / 180
              roll  = toRad (bsRotX bs)
              pitch = toRad (bsRotY bs)
              yaw   = toRad (bsRotZ bs)
              cr = cos (roll / 2);  sr = sin (roll / 2)
              cp = cos (pitch / 2); sp = sin (pitch / 2)
              cy = cos (yaw / 2);   sy = sin (yaw / 2)
              qw = cr * cp * cy + sr * sp * sy
              qx = sr * cp * cy - cr * sp * sy
              qy = cr * sp * cy + sr * cp * sy
              qz = cr * cp * sy - sr * sp * cy
          vaObjectUpdate va lid 0x02 [qx, qy, qz, qw]
          guiLogInfo gs $ "[Build] Applied rotation to LocalID " ++ show lid
        [] -> pure ()

    -- Build Tools: Apply Scale (5033)
    ButtonClicked 5033 -> do
      bs <- readIORef (gsBuildState gs)
      case bsSelectedObjects bs of
        (lid:_) -> do
          vaObjectUpdate va lid 0x04 [bsScaleX bs, bsScaleY bs, bsScaleZ bs]
          guiLogInfo gs $ "[Build] Applied scale to LocalID " ++ show lid
        [] -> pure ()

    -- Build Tools: Create Cube (5300; off the AreaSearch 5000-5099 band). A 0.3 m wooden cube,
    -- 2 m ahead of us; the region decides whether building is allowed here.
    ButtonClicked 5300 -> do
      placed <- vaCreateCube va
      case placed of
        Right _  -> guiLogInfo gs "[Build] Create Cube: sent (a 0.3 m cube, 2 m ahead)"
        Left why -> guiAddChat gs "[System]" why 0

    -- Build Tools: Position/Rotation/Scale slider changes
    SliderChanged 5010 v -> modifyIORef' (gsBuildState gs) $ \bs -> bs { bsPosX = v }
    SliderChanged 5011 v -> modifyIORef' (gsBuildState gs) $ \bs -> bs { bsPosY = v }
    SliderChanged 5012 v -> modifyIORef' (gsBuildState gs) $ \bs -> bs { bsPosZ = v }
    SliderChanged 5020 v -> modifyIORef' (gsBuildState gs) $ \bs -> bs { bsRotX = v }
    SliderChanged 5021 v -> modifyIORef' (gsBuildState gs) $ \bs -> bs { bsRotY = v }
    SliderChanged 5022 v -> modifyIORef' (gsBuildState gs) $ \bs -> bs { bsRotZ = v }
    SliderChanged 5030 v -> modifyIORef' (gsBuildState gs) $ \bs -> bs { bsScaleX = v }
    SliderChanged 5031 v -> modifyIORef' (gsBuildState gs) $ \bs -> bs { bsScaleY = v }
    SliderChanged 5032 v -> modifyIORef' (gsBuildState gs) $ \bs -> bs { bsScaleZ = v }

    _ -> pure ()
    ) events

-- | Handle chat input text (TextChanged 1001).
handleChatInput :: GUIState -> ViewerActions -> String -> String -> IO ()
handleChatInput gs va myName typed = do
  -- [CHATTX] Non-ASCII code points of what we send (U+hex, after the send-side :code: conversion), paired with
  -- [CHATRX]'s nonAscii= on the sim's echo: the UTF-8 round-trip witness (bug batch 2, section 6).
  let text = sendSideEmoji typed
      cps = [ showHex (fromEnum c) "" | c <- text, fromEnum c > 127 ]
  unless (null cps) $ putStrLn ("[CHATTX] len=" ++ show (length text) ++ " nonAscii=" ++ unwords (take 16 cps))
  handleChatInput' gs va myName text

-- | Emoji fix 0 (2026-11-07): ":smile:" becomes the emoji before it is sent, so other viewers see the emoji.
-- Plain chat and "/me" only: commands and "/<channel>" lines go through untouched (scripts may parse colons).
-- "/me " matches no command case below and reaches handleChatInput''s catch-all send (the "_ ->" case).
sendSideEmoji :: String -> String
sendSideEmoji text
  | "/me " `isPrefixOf` text = conv text
  | ('/':_) <- text          = text
  | otherwise                = conv text
  where conv = T.unpack . sendEmoji . T.pack

-- | Which ONE of the listed things a typed name means, for commands that spend money or can't be
-- undone (/pay name amount, /leave group). An exact name (any case) wins; otherwise the typed text
-- must be inside exactly one name. Both commands used to act on the FIRST name containing the text,
-- so "/pay al 100" paid whichever "Al..." was listed first (alpha triage A12, 2026-11-11).
data NameMatch a = NameNone | NameOne a | NameMany [a]

matchOneName :: (a -> String) -> String -> [a] -> NameMatch a
matchOneName nameOf typed xs
  | null q    = NameNone
  | otherwise = case filter ((== q) . key) xs of
      [x] -> NameOne x
      []  -> case filter ((q `isInfixOf`) . key) xs of
               []  -> NameNone
               [x] -> NameOne x
               ms  -> NameMany ms
      exact -> NameMany exact
  where
    norm = unwords . words . map toLower
    q = norm typed
    key = norm . nameOf

-- | The avatar on DISPLAY row @row@ of the Nearby panel (A9). Its buttons are numbered by display
-- row, since the list is sorted and searched; renderNearby records each row's avatar UUID in
-- gsNearbyRows and the click finds that UUID in the current list (Nothing if it has left).
nearbyAvatarAtRow :: GUIState -> Int -> IO (Maybe NearbyAvatar)
nearbyAvatarAtRow gs row = do
  rows <- readIORef (gsNearbyRows gs)
  avatars <- readIORef (gsNearby gs)
  pure $ case drop row rows of
    (u:_) | row >= 0 -> find ((== u) . naUUID) avatars
    _ -> Nothing

-- | "A, B, C" for a NameMany warning (first 6, then "...").
namesForWarning :: [String] -> String
namesForWarning ns = intercalate ", " (take 6 ns) ++ (if length ns > 6 then ", ..." else "")

handleChatInput' :: GUIState -> ViewerActions -> String -> String -> IO ()
handleChatInput' gs va myName text = case text of
  [] -> pure ()
  "/back" -> do
    -- Teleport to previous location from TP history
    tpHistory <- readIORef (gsTeleportHistory gs)
    let histList = toList tpHistory
    -- Skip the most recent entry (current location) and go to the one before
    case drop 1 (reverse histList) of
      [] -> guiAddChat gs "[Teleport]" "No previous location in history" 0
      (te:_) -> do
        currentRegion <- readIORef (gsRegionNameCache gs)
        if T.toLower (teRegion te) == T.toLower currentRegion
          then do
            vaTeleportLocal va (teX te) (teY te) (teZ te)
            guiLogInfo gs $ "[Back] Returning to " ++ T.unpack (teRegion te)
          else do
            regionMap <- readIORef (wmsRegions (gsWorldMap gs))
            let regionMatches = [ri | ri <- Map.elems regionMap
                                , T.toLower (mriName ri) == T.toLower (teRegion te)]
            case regionMatches of
              (ri:_) -> do
                let handle = gridToRegionHandle (fromIntegral (mriGridX ri))
                                                (fromIntegral (mriGridY ri))
                vaTeleportToRegion va handle (teX te) (teY te) (teZ te)
                guiLogInfo gs $ "[Back] Returning to " ++ T.unpack (teRegion te)
              [] -> do
                vaSearchMapName va (T.unpack (teRegion te))
                writeIORef (wmsPendingTeleport (gsWorldMap gs))
                  (Just (teRegion te, teX te, teY te, teZ te))
                guiLogInfo gs $ "[Back] Searching for " ++ T.unpack (teRegion te) ++ "..."
  "/tp home" -> do
    teleportHomeAction va
    guiLogInfo gs "[Teleport] Teleporting home..."
  "/tp" -> do
    teleportHomeAction va
    guiLogInfo gs "[Teleport] Teleporting home..."
  _ | Just (x,y,z) <- parseTpCoords text -> do
    vaTeleportLocal va x y z
    guiLogInfo gs $ "[Teleport] Teleporting to (" ++ show (round x :: Int)
      ++ ", " ++ show (round y :: Int) ++ ", " ++ show (round z :: Int) ++ ")"
  -- "/tp secondlife://..." is a SLURL, not a region named "secondlife:": let the SLURL branch below
  -- take it (this branch used to catch it first).
  _ | take 4 text == "/tp ", Nothing <- parseSLURL text -> do
    -- /tp regionname — teleport to a named region (local then server search)
    -- Multi-word region names supported (e.g. "/tp Babbage Palisade")
    -- c5 (lane-BUG 2026-11-23): an EXACT region name only (any case), through the shared body. The
    -- first known region whose name CONTAINED the text used to win: "/tp Dore" landed in DoReMiFaSoL.
    let regionQuery = T.strip (T.pack (drop 4 text))
    if T.null regionQuery
      then guiLogWarn gs "[Teleport] Usage: /tp <region name>"
      else teleportRegionAction gs va regionQuery 128 128 30
  _ | Just (regionName, sx, sy, sz) <- parseSLURL text -> do
    -- Handle SLURL (secondlife:// or maps.secondlife.com)
    let wms = gsWorldMap gs
    regions <- readIORef (wmsRegions wms)
    let matches = [ ri | ri <- Map.elems regions
                  , map toLower regionName == map toLower (T.unpack (mriName ri)) ]
    case matches of
      (ri:_) -> do
        let handle = gridToRegionHandle (fromIntegral (mriGridX ri))
                                        (fromIntegral (mriGridY ri))
        vaTeleportToRegion va handle sx sy sz
        guiLogInfo gs $ "[Teleport] SLURL → " ++ T.unpack (mriName ri)
                     ++ " (" ++ show (round sx :: Int) ++ "," ++ show (round sy :: Int) ++ "," ++ show (round sz :: Int) ++ ")"
      [] -> do
        -- Fall back to server-side search
        writeIORef (wmsPendingTeleport wms) (Just (T.pack regionName, sx, sy, sz))
        vaSearchMapName va regionName
        guiLogInfo gs $ "[Teleport] Searching grid for '" ++ regionName ++ "'..."
  "/fly" -> do
    fly <- toggleFlyAction va
    guiLogInfo gs $ "[Movement] " ++ (if fly then "Flying" else "Walking")
  "/stopanim" -> do
    vaStopAllAnims va
    guiLogInfo gs "[Animation] Stopping all animations"
  _ | take 6 text == "/anim " -> do
    let arg = drop 6 text
    case uuidFromString arg of
      Just animUUID -> do
        vaPlayAnimation va animUUID True
        guiLogInfo gs $ "[Animation] Playing: " ++ arg
      Nothing -> guiLogWarn gs "[Animation] Usage: /anim <uuid>"
  _ | take 10 text == "/stopanim " -> do
    let arg = drop 10 text
    case uuidFromString arg of
      Just animUUID -> do
        vaPlayAnimation va animUUID False
        guiLogInfo gs $ "[Animation] Stopped: " ++ arg
      Nothing -> guiLogWarn gs "[Animation] Usage: /stopanim <uuid>"
  _ | take 6 text == "/look " -> do
    let nameQuery = map toLower (drop 6 text)
    avatars <- readIORef (gsNearby gs)
    let matches = [ av | av <- avatars
                  , nameQuery `isInfixOf` map toLower (T.unpack (naName av)) ]
    case matches of
      (av:_) -> do
        focusCameraAction va (naX av, naY av, naZ av)
        camLogAv gs "[Camera] Looking at " (naName av) "" Nothing
      [] -> guiLogWarn gs $ "[Look] No nearby avatar matching '" ++ drop 6 text ++ "'"
  "/help" -> do
    writeIORef (gsCommandsOpen gs) True
    guiLogInfo gs "[Help] Commands reference opened — type /commands for same"
  -- 2026-09-13: Ellie's provider selector from chat. The same switch path the
  -- Ellie panel and the Esc-menu Ellie Controls panel use.
  _ | take 6 text == "/ellie" && (length text == 6 || text !! 6 == ' ') -> do
    let argument = words (drop 6 text)
    case argument of
      [] -> do
        refreshEllieProviderMenu (gsEllie gs)
        modifyIORef' (gsPanelOpen gs) (Map.insert "Ellie" True)
        guiLogInfo gs "[Ellie] Panel opened — /ellie providers lists the providers"
      ["providers"] -> do
        refreshEllieProviderMenu (gsEllie gs)
        entries <- readIORef (ellieProviderMenu (gsEllie gs))
        active <- readIORef (ellieActiveProvider (gsEllie gs))
        -- [ELLIE-AUTH K] the same overlay the panel's header and selector read
        probes <- ellieTurnAuthOverlay <$> readIORef (ellieTurnAuthRejected (gsEllie gs))
                    <*> readIORef (ellieAuthProbes (gsEllie gs))
        if null entries
          then guiAddChat gs "[Ellie]" "No providers are configured (ellie-providers.json)" 0
          else mapM_ (\line -> guiAddChat gs "[Ellie]" (T.unpack line) 0)
                 (ellieProvidersListing probes active entries)
      ["use", name] -> do
        switched <- switchEllieProvider (gsEllie gs) (T.pack name)
        case switched of
          Right () -> guiAddChat gs "[Ellie]" ("Now using " ++ name) 0
          Left message -> guiAddChat gs "[Ellie]" (T.unpack message) 0
      ["provider", name] -> do
        switched <- switchEllieProvider (gsEllie gs) (T.pack name)
        case switched of
          Right () -> guiAddChat gs "[Ellie]" ("Now using " ++ name) 0
          Left message -> guiAddChat gs "[Ellie]" (T.unpack message) 0
      ["signin", name] -> do
        launched <- launchEllieProviderSetup (gsEllie gs) (T.pack name)
        case launched of
          Right () -> guiAddChat gs "[Ellie]"
            ("Browser sign-in opened for " ++ name ++ " — /ellie providers when it finishes") 0
          Left message -> guiAddChat gs "[Ellie]" (T.unpack message) 0
      _ -> guiAddChat gs "[Ellie]"
        "Usage: /ellie | /ellie providers | /ellie use <name> | /ellie signin <name>" 0
  -- Landmarks S3: /landmark <name> and /lm <name> save a landmark HERE in the account's Landmarks
  -- folder (no name = the region's name). /rename stays coming soon (a row's Rename covers it).
  _ | text == "/landmark" || text == "/lm" -> guiLandmarkCreateHere gs ""
    | take 10 text == "/landmark " -> guiLandmarkCreateHere gs (drop 10 text)
    | take 4 text == "/lm " -> guiLandmarkCreateHere gs (drop 4 text)
  "/landmarks" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "Landmarks" True
    guiLogInfo gs "[Landmarks] Landmarks panel opened"
  _ | take 8 text == "/rename " ->
    guiLandmarkEditComingSoon gs "Renaming"
  _ | take 6 text == "/goto " -> do
    -- Teleport to a landmark of the account's Landmarks folder by name (or description).
    let query = T.strip (T.pack (drop 6 text))
    landmarks <- slmRows <$> readIORef (gsServerLandmarks gs)
    case (T.null query, filter (serverLandmarkMatches query) landmarks) of
      (True, _) -> guiAddChat gs "[Goto]" "Usage: /goto landmark name" 0
      (False, lm : _) -> teleportLandmarkAction gs va lm
      (False, []) -> guiLogWarn gs $ "[Goto] No landmark matching '" ++ drop 6 text ++ "'"
  _ | take 5 text == "/fav " -> do
    -- Pin the current location to favorites: /fav name. (Pinning one of your landmarks
    -- needs its region + position, which a server landmark has only after P4.)
    (cx, cy, cz) <- readIORef (gsCamPosCache gs)
    region <- readIORef (gsRegionNameCache gs)
    let name = T.pack (drop 5 text)
        lm = Landmark name region cx cy cz ""
    guiAddFavorite gs lm
    guiAddChat gs "[Favorites]" ("Pinned current location as: " ++ T.unpack name) 0
  _ | take 7 text == "/unfav " -> do
    -- Unpin a favorite: /unfav name
    let nameQuery = map toLower (drop 7 text)
    favs <- readIORef (gsFavorites gs)
    let matchIdx = [i | (i, lm) <- zip [0..] favs
                   , nameQuery `isInfixOf` map toLower (T.unpack (lmName lm))]
    case matchIdx of
      (i:_) -> do
        guiRemoveFavorite gs i
        guiAddChat gs "[Favorites]" "Removed from favorites bar" 0
      [] -> guiLogWarn gs $ "[Favorites] No favorite matching '" ++ drop 7 text ++ "'"
  "/favs" -> do
    favs <- readIORef (gsFavorites gs)
    if null favs
      then guiAddChat gs "[Favorites]" "No favorites pinned. Use /fav name to pin a landmark." 0
      else do
        guiAddChat gs "[Favorites]" (show (length favs) ++ " favorites:") 0
        mapM_ (\lm -> guiAddChat gs "" ("  " ++ T.unpack (lmName lm) ++ " - " ++ T.unpack (lmRegion lm)) 0) favs
  "/pos" -> do
    (cx, cy, cz) <- readIORef (gsCamPosCache gs)
    region <- readIORef (gsRegionNameCache gs)
    let posStr = T.unpack region ++ " (" ++ show (round cx :: Int)
              ++ ", " ++ show (round cy :: Int) ++ ", "
              ++ show (round cz :: Int) ++ ")"
    guiAddChat gs "[Position]" posStr 0
  "/balance" -> do
    bal <- readIORef (gsBalance gs)
    guiAddChat gs "[Balance]" ("L$" ++ show bal) 0
  "/land" -> do
    parcelName <- readIORef (gsParcelName gs)
    parcelDesc <- readIORef (gsParcelDesc gs)
    musicURL <- readIORef (gsParcelMusicURL gs)
    region <- readIORef (gsRegionNameCache gs)
    guiAddChat gs "[About Land]" ("Region: " ++ T.unpack region) 0
    guiAddChat gs "" ("Parcel: " ++ T.unpack parcelName) 0
    unless (T.null parcelDesc) $
      guiAddChat gs "" ("  " ++ T.unpack parcelDesc) 0
    unless (T.null musicURL) $
      guiAddChat gs "" ("Music: " ++ T.unpack musicURL) 0
  "/parcel" -> do  -- alias for /land
    parcelName <- readIORef (gsParcelName gs)
    parcelDesc <- readIORef (gsParcelDesc gs)
    musicURL <- readIORef (gsParcelMusicURL gs)
    region <- readIORef (gsRegionNameCache gs)
    guiAddChat gs "[About Land]" ("Region: " ++ T.unpack region) 0
    guiAddChat gs "" ("Parcel: " ++ T.unpack parcelName) 0
    unless (T.null parcelDesc) $
      guiAddChat gs "" ("  " ++ T.unpack parcelDesc) 0
    unless (T.null musicURL) $
      guiAddChat gs "" ("Music: " ++ T.unpack musicURL) 0
  _ | take 10 text == "/distance " -> do
    let nameQuery = map toLower (drop 10 text)
    avatars <- readIORef (gsNearby gs)
    youIdx <- readIORef (gsNearbyYouIdx gs)
    let myPos = if youIdx >= 0 && youIdx < length avatars
                then let a = avatars !! youIdx in Just (naX a, naY a, naZ a)
                else Nothing
        matches = [ (av, dist) | av <- avatars
                  , nameQuery `isInfixOf` map toLower (T.unpack (naName av))
                  , let dist = case myPos of
                          Just (mx, my, mz) ->
                            let dx = naX av - mx; dy = naY av - my; dz = naZ av - mz
                            in sqrt (dx*dx + dy*dy + dz*dz)
                          Nothing -> 0
                  ]
    case matches of
      ((av, dist):_) ->
        guiAddChat gs "[Distance]" (T.unpack (naName av) ++ ": "
          ++ show (round dist :: Int) ++ "m") 0
      [] -> guiLogWarn gs $ "[Distance] No nearby avatar matching '" ++ drop 10 text ++ "'"
  "/time" -> do
    now <- getCurrentTime
    let timeStr = formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S UTC" now
        -- SL time is Pacific Time (UTC-8 or UTC-7 DST)
        slOffset = -7 * 3600  -- approximate SLT as PDT
        slTime = addUTCTime (fromIntegral (slOffset :: Int)) now
        slStr = formatTime defaultTimeLocale "%H:%M SLT" slTime
    guiAddChat gs "[Time]" (slStr ++ " / " ++ timeStr) 0
  "/slurl" -> do
    (cx, cy, cz) <- readIORef (gsCamPosCache gs)
    region <- readIORef (gsRegionNameCache gs)
    let slurl = "secondlife://" ++ T.unpack region ++ "/"
             ++ show (round cx :: Int) ++ "/" ++ show (round cy :: Int) ++ "/" ++ show (round cz :: Int)
        mapsUrl = "https://maps.secondlife.com/secondlife/" ++ T.unpack region ++ "/"
               ++ show (round cx :: Int) ++ "/" ++ show (round cy :: Int) ++ "/" ++ show (round cz :: Int)
    _ <- vaCopyToClipboard va slurl
    guiAddChat gs "[SLURL]" (slurl ++ " (copied)") 0
    guiAddChat gs "" mapsUrl 0
  "/uuid" -> do
    ourId <- readIORef (gsOurAgentId gs)
    _ <- vaCopyToClipboard va ourId
    guiAddChat gs "[UUID]" ("Your UUID: " ++ ourId ++ " (copied)") 0
  _ | take 6 text == "/uuid " -> do
    let nameQuery = map toLower (drop 6 text)
    avatars <- readIORef (gsNearby gs)
    let matches = [ av | av <- avatars
                  , nameQuery `isInfixOf` map toLower (T.unpack (naName av)) ]
    case matches of
      (av:_) -> do
        let uid = T.unpack (naUUID av)
        _ <- vaCopyToClipboard va uid
        guiAddChat gs "[UUID]" (T.unpack (naName av) ++ ": " ++ uid ++ " (copied)") 0
      [] -> guiLogWarn gs $ "[UUID] No nearby avatar matching '" ++ drop 6 text ++ "'"
  "/about" -> do
    modifyIORef' (gsPanelOpen gs) (Map.insert "AboutLand" True)
    guiLogInfo gs "[UI] Opened About Land panel"
  _ | take 4 text == "/dd " -> do
    case readMaybe (drop 4 text) :: Maybe Float of
      Just dd | dd >= 16 && dd <= 512 -> do
        writeIORef (gsDrawDistance gs) dd
        guiLogInfo gs $ "[Settings] Draw distance set to " ++ show (round dd :: Int) ++ "m"
      _ -> guiLogWarn gs "[Settings] Invalid draw distance (16-512)"
  "/stand" -> rlvGuardStand gs $ do
    standUpAction va
    guiLogInfo gs "[Movement] Standing up..."
  -- r2 P4 (Envy READ 11-13): /pay N and /pay name N go through the one amount parser (1 .. 2^31-1; they used readMaybe,
  -- so -5, 0 and 2^32+1 went out, wrapped by the S32 packer) and OPEN the Pay window with N filled in. They never pay
  -- by themselves: the Pay button, which shows the exact amount, does.
  _ | Just parsed <- parsePayCommand text -> case parsed of
    Nothing -> guiLogWarn gs "[Pay] Paid nobody: the amount must be a whole number from 1 to 2147483647"
    Just amt -> do
      maybePick <- readIORef (gsPickedObject gs)
      case maybePick of
        Just po -> do
          openPayDialogWith gs va (poFullID po) (poName po) (poType po == "Avatar") (T.pack (show amt))
          guiLogInfo gs $ "[Pay] L$" ++ show amt ++ " for " ++ T.unpack (poName po) ++ ": check it and click Pay"
        Nothing ->
          guiLogWarn gs "[Pay] No object selected — click an object first"
  _ | take 5 text == "/pay " && length (words text) >= 3 -> do
    -- /pay name amount — open Pay for a nearby avatar by name (r2 P4: never a direct send)
    let ws = words (drop 5 text)
        amtStr = last ws
        typedName = unwords (init ws)
    case parsePayAmount (T.pack amtStr) of
      Just amt -> do
        avatars <- readIORef (gsNearby gs)
        case matchOneName (T.unpack . naName) typedName avatars of
          NameOne av -> case uuidFromString (T.unpack (naUUID av)) of
            Just uid -> do
              openPayDialogWith gs va uid (naName av) True (T.pack (show amt))
              guiLogInfo gs $ "[Pay] L$" ++ show amt ++ " for " ++ T.unpack (naName av) ++ ": check it and click Pay"
            Nothing -> guiLogWarn gs "[Pay] Invalid UUID"
          NameNone -> guiLogWarn gs $ "[Pay] No nearby avatar matching '" ++ typedName ++ "'"
          NameMany avs -> guiLogWarn gs $ "[Pay] Paid nobody: '" ++ typedName ++ "' fits "
            ++ show (length avs) ++ " people nearby (" ++ namesForWarning (map (T.unpack . naName) avs)
            ++ "). Type the full name."
      _ -> guiLogWarn gs "[Pay] Usage: /pay name amount (L$1 to L$2147483647)"
  "/sit" -> do
    maybePick <- readIORef (gsPickedObject gs)
    case maybePick of
      Just po -> rlvGuardSit gs $ do
        vaSitOnObject va (poFullID po)
        vaSendAgentSit va
        guiLogInfo gs $ "[Sit] Sitting on " ++ T.unpack (poName po)
      Nothing ->
        guiLogWarn gs "[Sit] No object selected — click an object first"
  _ | take 9 text == "/tpoffer " || take 8 text == "/tphere " -> do
    let cmdLen = if take 8 text == "/tphere " then 8 else 9
        nameQuery = map toLower (drop cmdLen text)
    avatars <- readIORef (gsNearby gs)
    friends <- readIORef (gsFriends gs)
    let nearbyMatch = find (\av ->
          nameQuery `isInfixOf` map toLower (T.unpack (naName av))) avatars
        friendMatch = find (\(_, fi) ->
          nameQuery `isInfixOf` map toLower (T.unpack (fiName fi)))
          (Map.toList friends)
    case nearbyMatch of
      Just av -> case uuidFromString (T.unpack (naUUID av)) of
        Just uid -> do
          vaOfferTeleport va uid myName
          guiLogInfo gs $ "[TP] Offered teleport to " ++ T.unpack (naName av)
        Nothing -> guiLogWarn gs "[TP] Invalid UUID"
      Nothing -> case friendMatch of
        Just (uuidStr, fi) -> case uuidFromString uuidStr of
          Just uid -> do
            vaOfferTeleport va uid myName
            guiLogInfo gs $ "[TP] Offered teleport to " ++ T.unpack (fiName fi)
          Nothing -> guiLogWarn gs "[TP] Invalid UUID"
        Nothing -> guiLogWarn gs $ "[TP] No avatar matching '" ++ drop cmdLen text ++ "'"
  _ | take 7 text == "/eject " -> do
    let nameQuery = map toLower (drop 7 text)
    avatars <- readIORef (gsNearby gs)
    let matches = [ av | av <- avatars
                  , nameQuery `isInfixOf` map toLower (T.unpack (naName av)) ]
    case matches of
      (av:_) -> case uuidFromString (T.unpack (naUUID av)) of
        Just uid -> do
          vaEjectUser va uid
          guiLogInfo gs $ "[Estate] Ejected " ++ T.unpack (naName av)
        Nothing -> guiLogWarn gs "[Estate] Invalid UUID"
      [] -> guiLogWarn gs $ "[Estate] No nearby avatar matching '" ++ drop 7 text ++ "'"
  _ | take 8 text == "/estban " -> do
    let nameQuery = map toLower (drop 8 text)
    avatars <- readIORef (gsNearby gs)
    let matches = [ av | av <- avatars
                  , nameQuery `isInfixOf` map toLower (T.unpack (naName av)) ]
    case matches of
      (av:_) -> case uuidFromString (T.unpack (naUUID av)) of
        Just uid -> do
          vaEstBan va uid
          guiLogInfo gs $ "[Estate] Banned " ++ T.unpack (naName av)
        Nothing -> guiLogWarn gs "[Estate] Invalid UUID"
      [] -> guiLogWarn gs $ "[Estate] No nearby avatar matching '" ++ drop 8 text ++ "'"
  _ | take 12 text == "/offerfriend " -> do
    let nameQuery = map toLower (drop 12 text)
    avatars <- readIORef (gsNearby gs)
    let matches = [ av | av <- avatars
                  , nameQuery `isInfixOf` map toLower (T.unpack (naName av)) ]
    case matches of
      (av:_) -> case uuidFromString (T.unpack (naUUID av)) of
        Just uid -> do
          vaOfferFriendship va uid myName
          guiLogInfo gs $ "[Friends] Offered friendship to " ++ T.unpack (naName av)
        Nothing -> guiLogWarn gs "[Friends] Invalid UUID"
      [] -> guiLogWarn gs $ "[Friends] No nearby avatar matching '" ++ drop 12 text ++ "'"
  _ | take 6 text == "/mute " || take 7 text == "/block " || take 8 text == "/ignore " -> do
    let nameQuery = if take 6 text == "/mute " then map toLower (drop 6 text)
                    else if take 7 text == "/block " then map toLower (drop 7 text)
                    else map toLower (drop 8 text)
    avatars <- readIORef (gsNearby gs)
    let matches = [ av | av <- avatars
                  , nameQuery `isInfixOf` map toLower (T.unpack (naName av)) ]
    case matches of
      (av:_) -> do
        let uuidStr = T.unpack (naUUID av)
        guiMuteAvatar gs uuidStr
        guiLogInfo gs $ "[Mute] Muted " ++ T.unpack (naName av)
      [] -> guiLogWarn gs $ "[Mute] No nearby avatar matching '" ++ nameQuery ++ "'"
  _ | take 8 text == "/unmute " || take 9 text == "/unblock " -> do
    let nameQuery = if take 8 text == "/unmute " then map toLower (drop 8 text)
                    else map toLower (drop 9 text)
    avatars <- readIORef (gsNearby gs)
    let matches = [ av | av <- avatars
                  , nameQuery `isInfixOf` map toLower (T.unpack (naName av)) ]
    case matches of
      (av:_) -> do
        let uuidStr = T.unpack (naUUID av)
        guiUnmuteAvatar gs uuidStr
        guiLogInfo gs $ "[Mute] Unmuted " ++ T.unpack (naName av)
      [] -> guiLogWarn gs $ "[Mute] No nearby avatar matching '" ++ nameQuery ++ "'"
  "/myprofile" -> do
    ourId <- readIORef (gsOurAgentId gs)
    case uuidFromString ourId of
      Just uid -> do
        vaRequestProfile va uid
        guiLogInfo gs "[Profile] Opening your profile"
      Nothing -> guiLogWarn gs "[Profile] Agent ID not set"
  _ | take 9 text == "/profile " -> do
    let nameQuery = map toLower (drop 9 text)
    avatars <- readIORef (gsNearby gs)
    friends <- readIORef (gsFriends gs)
    let nearbyMatch = find (\av ->
          nameQuery `isInfixOf` map toLower (T.unpack (naName av))) avatars
        friendMatch = find (\(_, fi) ->
          nameQuery `isInfixOf` map toLower (T.unpack (fiName fi)))
          (Map.toList friends)
    case nearbyMatch of
      Just av -> case uuidFromString (T.unpack (naUUID av)) of
        Just uid -> do
          vaRequestProfile va uid
          guiLogInfo gs $ "[Profile] Requesting: " ++ T.unpack (naName av)
        Nothing -> guiLogWarn gs "[Profile] Invalid UUID"
      Nothing -> case friendMatch of
        Just (uuidStr, fi) -> case uuidFromString uuidStr of
          Just uid -> do
            vaRequestProfile va uid
            guiLogInfo gs $ "[Profile] Requesting: " ++ T.unpack (fiName fi)
          Nothing -> guiLogWarn gs "[Profile] Invalid UUID"
        Nothing -> guiLogWarn gs $ "[Profile] No avatar matching '" ++ drop 9 text ++ "'"
  "/find" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "QuickSearch" True
    guiLogInfo gs "[Search] Quick Find opened"
  _ | take 6 text == "/find " -> do
    let searchText = T.pack (drop 6 text)
    setFilterBox 22000 (gsUniversalSearch gs) searchText   -- [INVSEARCH] the Quick Find box shows it too
    modifyIORef' (gsPanelOpen gs) $ Map.insert "QuickSearch" True
    guiLogInfo gs $ "[Search] Searching for: " ++ drop 6 text
  "/clear" -> do
    writeIORef (gsChatMessages gs) Seq.empty
    guiLogInfo gs "[Chat] Chat history cleared"
  "/clear console" -> do
    writeIORef (gsConsoleLog gs) Seq.empty
    guiLogInfo gs "[Console] Console cleared"
  "/clear im" -> do
    activeTab <- readIORef (gsActiveIMTab gs)
    case activeTab of
      Just key -> do
        modifyIORef' (gsIMSessions gs) $
          Map.adjust (\s -> s { isMessages = Seq.empty }) key
        guiLogInfo gs "[IM] Cleared active conversation"
      Nothing -> guiLogWarn gs "[IM] No active conversation"
  "/map" -> do
    isOpen <- Map.findWithDefault False "WorldMap" <$> readIORef (gsPanelOpen gs)
    unless isOpen $ guiTogglePanel gs "WorldMap"   -- G5 M5b: an open centres on our region
    guiLogInfo gs "[Map] World map opened"
  _ | take 5 text == "/map " && length text > 5 -> do
    let regionQuery = drop 5 text
    isOpen <- Map.findWithDefault False "WorldMap" <$> readIORef (gsPanelOpen gs)
    unless isOpen $ guiTogglePanel gs "WorldMap"   -- G5 M5b: on us until the region is found
    -- Try local search first, then server-side
    let wms = gsWorldMap gs
    regions <- readIORef (wmsRegions wms)
    -- c5: the exact name first, else the first name containing the text (it only centres the map).
    case pickRegionForMap (T.pack regionQuery) mriName (Map.elems regions) of
      Just ri -> do
        worldMapCentreOn wms (fromIntegral (mriGridX ri)) (fromIntegral (mriGridY ri))
        guiLogInfo gs $ "[Map] Found: " ++ T.unpack (mriName ri)
      Nothing -> do
        writeIORef (wmsPendingSearch wms) (Just (T.pack regionQuery))
        vaSearchMapName va regionQuery
        guiLogInfo gs $ "[Map] Searching grid for '" ++ regionQuery ++ "'..."
  "/mutelist" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "MuteList" True
    guiLogInfo gs "[Mute] Mute list opened"
  "/worn" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "Worn" True
    guiLogInfo gs "[Worn] Currently worn panel opened"
  "/inventory" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "Inventory" True
    guiLogInfo gs "[Inventory] Inventory panel opened"
  "/nearby" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "Nearby" True
    guiLogInfo gs "[Nearby] Nearby panel opened"
  "/friends" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "Friends" True
    guiLogInfo gs "[Friends] Friends panel opened"
  "/recent" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "RecentItems" True
    guiLogInfo gs "[Inventory] Recent items panel opened"
  "/groupsearch" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "GroupSearch" True
    guiLogInfo gs "[Groups] Group search panel opened"
  "/busy" -> do
    modifyIORef' (gsBusyMode gs) not
    isBusy <- readIORef (gsBusyMode gs)
    let status = if isBusy then "ON — auto-responding to IMs" else "OFF"
    guiAddChat gs "[System]" ("Busy mode: " ++ status) 0
  "/groups" -> do
    groups <- readIORef (gsGroups gs)
    if null groups
      then guiAddChat gs "[Groups]" "Not in any groups" 0
      else do
        guiAddChat gs "[Groups]" (show (length groups) ++ " groups:") 0
        mapM_ (\gi -> guiAddChat gs "" ("  " ++ giName gi) 0) groups
  "/region" -> do
    region <- readIORef (gsRegionNameCache gs)
    parcelName <- readIORef (gsParcelName gs)
    (cx, cy, cz) <- readIORef (gsCamPosCache gs)
    let posStr = show (round cx :: Int) ++ "," ++ show (round cy :: Int) ++ "," ++ show (round cz :: Int)
        slurl = "secondlife://" ++ T.unpack region ++ "/" ++ posStr
    guiAddChat gs "[Region]" (T.unpack region ++ " (" ++ posStr ++ ")") 0
    guiAddChat gs "" ("Parcel: " ++ T.unpack parcelName) 0
    guiAddChat gs "" ("SLURL: " ++ slurl) 0
  _ | take 10 text == "/activate " -> do
    let nameQuery = map toLower (drop 10 text)
    groups <- readIORef (gsGroups gs)
    let matches = [ gi | gi <- groups
                  , nameQuery `isInfixOf` map toLower (giName gi) ]
    case matches of
      (gi:_) -> case uuidFromString (giGroupId gi) of
        Just uid -> do
          vaActivateGroup va uid
          guiLogInfo gs $ "[Groups] Activated: " ++ giName gi
        Nothing -> guiLogWarn gs "[Groups] Invalid group UUID"
      [] -> guiLogWarn gs $ "[Groups] No group matching '" ++ drop 10 text ++ "'"
  _ | take 7 text == "/title " -> do
    let titleQuery = map toLower (drop 7 text)
    titles <- readIORef (gsGroupTitles gs)
    -- Search all groups' titles for a match
    let allTitles = [ (gid, ti) | (gid, ts) <- Map.toList titles
                    , ti <- ts
                    , titleQuery `isInfixOf` map toLower (T.unpack (gtiTitle ti)) ]
    case allTitles of
      ((gid, ti):_) -> case (uuidFromString gid, uuidFromString (gtiRoleId ti)) of
        (Just guid, Just rid) -> do
          vaSetGroupTitle va guid rid
          guiLogInfo gs $ "[Groups] Set title: " ++ T.unpack (gtiTitle ti)
        _ -> guiLogWarn gs "[Groups] Invalid UUID"
      [] -> guiLogWarn gs $ "[Groups] No title matching '" ++ drop 7 text ++ "'. Use /titles to list available titles."
  "/titles" -> do
    titles <- readIORef (gsGroupTitles gs)
    if Map.null titles
      then guiAddChat gs "[Groups]" "No titles loaded. View a group profile first." 0
      else do
        guiAddChat gs "[Groups]" "Available titles:" 0
        mapM_ (\(_, ts) -> mapM_ (\ti ->
          let mark = if gtiSelected ti then " *" else ""
          in guiAddChat gs "" ("  " ++ T.unpack (gtiTitle ti) ++ mark) 0
          ) ts) (Map.toList titles)
  _ | take 8 text == "/invite " -> do
    -- /invite groupname avatarname
    let rest = drop 8 text
        -- Split on last space: "group name avatar" → search both
        -- For simplicity: first word = avatar name fragment, rest = group name fragment
        -- Or: "groupname avatarname" where we match both
    -- Actually let's use: /invite avatar group (shorter name first)
    case words rest of
      (avQuery:gQuery) | not (null gQuery) -> do
        let avName = map toLower avQuery
            gName = map toLower (unwords gQuery)
        avatars <- readIORef (gsNearby gs)
        groups <- readIORef (gsGroups gs)
        let avMatch = find (\av -> avName `isInfixOf` map toLower (T.unpack (naName av))) avatars
            gMatch = find (\gi -> gName `isInfixOf` map toLower (giName gi)) groups
        case (avMatch, gMatch) of
          (Just av, Just gi) -> case (uuidFromString (T.unpack (naUUID av)), uuidFromString (giGroupId gi)) of
            (Just avUid, Just gUid) -> do
              let zeroUuid = LLUUID (BS.replicate 16 0)  -- Everyone role
              vaInviteToGroup va gUid avUid zeroUuid
              guiLogInfo gs $ "[Groups] Invited " ++ T.unpack (naName av) ++ " to " ++ giName gi
            _ -> guiLogWarn gs "[Groups] Invalid UUID"
          (Nothing, _) -> guiLogWarn gs $ "[Groups] No nearby avatar matching '" ++ avQuery ++ "'"
          (_, Nothing) -> guiLogWarn gs $ "[Groups] No group matching '" ++ unwords gQuery ++ "'"
      _ -> guiLogWarn gs "[Groups] Usage: /invite avatarname groupname"
  "/home" -> do
    teleportHomeAction va
    guiLogInfo gs "[Teleport] Teleporting home..."
  "/groundsit" -> rlvGuardSit gs $ do
    vaSendAgentSit va
    guiLogInfo gs "[Movement] Sitting on ground"
  "/gsit" -> rlvGuardSit gs $ do
    vaSendAgentSit va
    guiLogInfo gs "[Movement] Sitting on ground"
  "/away" -> do
    modifyIORef' (gsAwayMode gs) not
    isAway <- readIORef (gsAwayMode gs)
    let status = if isAway then "ON — you appear away" else "OFF"
    guiAddChat gs "[System]" ("Away mode: " ++ status) 0
  _ | take 9 text == "/autoafk " -> do
    let val = drop 9 text
    case readMaybe val :: Maybe Int of
      Just mins | mins >= 0 -> do
        writeIORef (gsAutoAfkMinutes gs) mins
        if mins == 0
          then guiAddChat gs "[System]" "Auto-AFK disabled" 0
          else guiAddChat gs "[System]" ("Auto-AFK set to " ++ show mins ++ " minutes") 0
      _ -> guiLogWarn gs "[System] Usage: /autoafk N (minutes, 0 to disable)"
  "/autoafk" -> do
    mins <- readIORef (gsAutoAfkMinutes gs)
    if mins == 0
      then guiAddChat gs "[System]" "Auto-AFK: disabled (set with /autoafk N)" 0
      else guiAddChat gs "[System]" ("Auto-AFK: " ++ show mins ++ " minutes") 0
  _ | take 4 text == "/re " -> do
    let msg = drop 4 text
    lastIM <- readIORef (gsLastIMFrom gs)
    case lastIM of
      Just (partnerKey, name) -> do
        let targetUUID = LLUUID partnerKey
        vaSendIM va targetUUID targetUUID myName msg 0
        guiAddIMMessage gs partnerKey (T.pack myName) (T.pack msg) True
        guiOpenIMSession gs partnerKey name
        modifyIORef' (gsPanelOpen gs) $ Map.insert "IM" True
        guiLogInfo gs $ "[IM] Reply to " ++ T.unpack name ++ ": " ++ msg
      Nothing -> guiLogWarn gs "[IM] No recent IM to reply to"
  "/re" -> do
    lastIM <- readIORef (gsLastIMFrom gs)
    case lastIM of
      Just (partnerKey, name) -> do
        guiOpenIMSession gs partnerKey name
        modifyIORef' (gsPanelOpen gs) $ Map.insert "IM" True
        guiLogInfo gs $ "[IM] Opened reply to " ++ T.unpack name
      Nothing -> guiLogWarn gs "[IM] No recent IM to reply to"
  "/savechat" -> do
    msgs <- readIORef (gsChatMessages gs)
    now <- getCurrentTime
    let filename = "chatlog_" ++ formatTime defaultTimeLocale "%Y%m%d_%H%M%S" now ++ ".txt"
    saveLines filename SFW.EncLocale SFW.NoMkDir $ \putL ->   -- [SMALLFILE-WRITER]
      mapM_ (\cm -> putL $ "[" ++ T.unpack (cmTime cm) ++ "] "
                                ++ T.unpack (cmFrom cm) ++ ": " ++ T.unpack (cmMessage cm)) (toList msgs)
    guiLogInfo gs $ "[Chat] Saved " ++ show (Seq.length msgs) ++ " messages to " ++ filename
  "/siminfo" -> do
    sfps <- readIORef (gsSimFPS gs)
    pfps <- readIORef (gsPhysFPS gs)
    tdil <- readIORef (gsTimeDilation gs)
    ascr <- readIORef (gsActiveScripts gs)
    aobj <- readIORef (gsActiveObjects gs)
    region <- readIORef (gsRegionNameCache gs)
    guiAddChat gs "[SimInfo]" (T.unpack region) 0
    guiAddChat gs "" ("  Sim FPS: " ++ show (round sfps :: Int)
                    ++ " | Phys FPS: " ++ show (round pfps :: Int)
                    ++ " | Dilation: " ++ show (round (tdil * 100) :: Int) ++ "%") 0
    guiAddChat gs "" ("  Active Scripts: " ++ show ascr
                    ++ " | Active Objects: " ++ show aobj) 0
  _ | take 7 text == "/leave " -> do
    let typedName = drop 7 text
    groups <- readIORef (gsGroups gs)
    case matchOneName giName typedName groups of
      NameOne gi -> case uuidFromString (giGroupId gi) of
        Just uid -> do
          vaLeaveGroup va uid
          modifyIORef' (gsGroups gs) (filter (\g -> giGroupId g /= giGroupId gi))
          guiLogInfo gs $ "[Groups] Left: " ++ giName gi
        Nothing -> guiLogWarn gs "[Groups] Invalid group UUID"
      NameNone -> guiLogWarn gs $ "[Groups] No group matching '" ++ typedName ++ "'"
      NameMany gis -> guiLogWarn gs $ "[Groups] Left no group: '" ++ typedName ++ "' fits "
        ++ show (length gis) ++ " groups (" ++ namesForWarning (map giName gis)
        ++ "). Type the full group name."
  -- /groupim takes the same exact-or-unique name as /leave (Envy's r4 READ note, post-alpha 11-11):
  -- it used to open the FIRST group containing the text, so "/groupim gate" picked whichever
  -- "Gate ..." group was listed first.
  _ | take 9 text == "/groupim " -> do
    let typedName = drop 9 text
    groups <- readIORef (gsGroups gs)
    case matchOneName giName typedName groups of
      NameOne gi -> case uuidFromString (giGroupId gi) of
        Just gid -> do
          let groupKey = uuidBytes gid
          guiOpenGroupIMSession gs groupKey (T.pack (giName gi))
          vaSendIM va gid gid myName "" 15  -- A4: IM_SESSION_GROUP_START (was 18 = SESSION_LEAVE)
          modifyIORef' (gsPanelOpen gs) $ Map.insert "IM" True
          guiLogInfo gs $ "[GroupIM] Opened chat: " ++ giName gi
        Nothing -> guiLogWarn gs "[GroupIM] Invalid group UUID"
      NameNone -> guiLogWarn gs $ "[GroupIM] No group matching '" ++ typedName ++ "'"
      NameMany gis -> guiLogWarn gs $ "[GroupIM] Opened no chat: '" ++ typedName ++ "' fits "
        ++ show (length gis) ++ " groups (" ++ namesForWarning (map giName gis)
        ++ "). Type the full group name."
  "/online" -> do
    friends <- readIORef (gsFriends gs)
    let onlineFriends = [(k, fi) | (k, fi) <- Map.toList friends, fiOnline fi]
    if null onlineFriends
      then guiAddChat gs "[Friends]" "No friends online" 0
      else do
        guiAddChat gs "[Friends]" (show (length onlineFriends) ++ " online:") 0
        mapM_ (\(_, fi) ->
          guiAddChat gs "" ("  " ++ T.unpack (fiName fi)) 0
          ) onlineFriends
  _ | take 4 text == "/im " -> do
    let rest = drop 4 text
        -- Find first space after the name to split name/message
        (nameQuery, rawMsg) = case break (== ' ') rest of
          (n, ' ':m) -> (n, m)
          (n, _)     -> (n, "")
    avatars <- readIORef (gsNearby gs)
    friends <- readIORef (gsFriends gs)
    -- Search nearby first, then friends
    let nearbyMatch = find (\av ->
          map toLower nameQuery `isInfixOf` map toLower (T.unpack (naName av))) avatars
        friendMatch = find (\(_, fi) ->
          map toLower nameQuery `isInfixOf` map toLower (T.unpack (fiName fi)))
          (Map.toList friends)
    case nearbyMatch of
      Just av -> case uuidFromString (T.unpack (naUUID av)) of
        Just uid -> do
          let targetKey = uuidBytes uid
          guiOpenIMSession gs targetKey (naName av)
          unless (null rawMsg) $ do
            vaSendIM va uid uid myName rawMsg 0
            guiAddIMMessage gs targetKey (T.pack myName) (T.pack rawMsg) True
          modifyIORef' (gsPanelOpen gs) $ Map.insert "IM" True
          guiLogInfo gs $ "[IM] Opened chat with " ++ T.unpack (naName av)
        Nothing -> guiLogWarn gs "[IM] Invalid UUID"
      Nothing -> case friendMatch of
        Just (uuidStr, fi) -> case uuidFromString uuidStr of
          Just uid -> do
            let targetKey = uuidBytes uid
            guiOpenIMSession gs targetKey (fiName fi)
            unless (null rawMsg) $ do
              vaSendIM va uid uid myName rawMsg 0
              guiAddIMMessage gs targetKey (T.pack myName) (T.pack rawMsg) True
            modifyIORef' (gsPanelOpen gs) $ Map.insert "IM" True
            guiLogInfo gs $ "[IM] Opened chat with " ++ T.unpack (fiName fi)
          Nothing -> guiLogWarn gs "[IM] Invalid UUID"
        Nothing -> guiLogWarn gs $ "[IM] No avatar found matching '" ++ nameQuery ++ "'"
  "/tphistory" -> do
    history <- readIORef (gsTeleportHistory gs)
    if Seq.null history
      then guiAddChat gs "[TP History]" "No teleport history" 0
      else do
        guiAddChat gs "[TP History]" (show (Seq.length history) ++ " entries:") 0
        mapM_ (\te ->
          guiAddChat gs "" ("  [" ++ T.unpack (teTime te) ++ "] "
            ++ T.unpack (teRegion te) ++ " ("
            ++ show (round (teX te) :: Int) ++ ","
            ++ show (round (teY te) :: Int) ++ ","
            ++ show (round (teZ te) :: Int) ++ ")") 0
          ) (toList $ Seq.take 20 history)
  "/whoami" -> do
    ourId <- readIORef (gsOurAgentId gs)
    region <- readIORef (gsRegionNameCache gs)
    (cx, cy, cz) <- readIORef (gsCamPosCache gs)
    bal <- readIORef (gsBalance gs)
    busy <- readIORef (gsBusyMode gs)
    away <- readIORef (gsAwayMode gs)
    friends <- readIORef (gsFriends gs)
    groups <- readIORef (gsGroups gs)
    derendered <- readIORef (gsDerendered gs)
    now <- getCurrentTime
    let onlineCt = length [() | (_, fi) <- Map.toList friends, fiOnline fi]
        sessionSecs = round (diffUTCTime now (gsSessionStart gs)) :: Int
        sessionStr = show (sessionSecs `div` 3600) ++ "h " ++ show ((sessionSecs `mod` 3600) `div` 60) ++ "m"
        derCt = Set.size derendered
    guiAddChat gs "[Identity]" ("Name: " ++ myName) 0
    guiAddChat gs "" ("  Region: " ++ T.unpack region ++ " ("
      ++ show (round cx :: Int) ++ "," ++ show (round cy :: Int) ++ "," ++ show (round cz :: Int) ++ ")") 0
    guiAddChat gs "" ("  Balance: L$" ++ show bal
      ++ " | Friends: " ++ show (Map.size friends) ++ " (" ++ show onlineCt ++ " online)"
      ++ " | Groups: " ++ show (length groups)) 0
    guiAddChat gs "" ("  Session: " ++ sessionStr
      ++ " | Busy: " ++ show busy ++ " | Away: " ++ show away
      ++ (if derCt > 0 then " | Derendered: " ++ show derCt else "")) 0
  "/clearchat" -> do
    writeIORef (gsChatMessages gs) Seq.empty
    guiLogInfo gs "[Chat] Chat history cleared"
  "/render" -> do
    -- Un-derender all objects (alias for clearing derender list)
    guiClearDerender gs
    guiLogInfo gs "[Render] Cleared derender list — all objects visible"
  "/outfits" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "Outfits" True
    guiLogInfo gs "[Outfits] Panel opened"
  "/worn" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "Worn" True
    guiLogInfo gs "[Worn] Panel opened"
  "/detachall" -> do
    guiLogInfo gs "[Worn] Use the Worn panel to detach items individually"
    modifyIORef' (gsPanelOpen gs) $ Map.insert "Worn" True
  "/commands" -> do
    writeIORef (gsCommandsOpen gs) True
    guiLogInfo gs "[Help] Commands reference opened"
  "/stats" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "Stats" True
    guiLogInfo gs "[UI] Stats panel opened"
  "/chat" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "Chat" True
    guiLogInfo gs "[UI] Chat panel opened"
  "/console" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "Console" True
    guiLogInfo gs "[UI] Console panel opened"
  "/notifications" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "Notifications" True
    guiLogInfo gs "[Notifications] History panel opened"
  "/nearbycount" -> do
    avatars <- readIORef (gsNearby gs)
    guiAddChat gs "[Radar]" (show (length avatars) ++ " avatars in range") 0
  "/nearbysort" -> do
    modifyIORef' (gsNearbySortMode gs) (\m -> if m == 0 then 1 else 0)
    mode <- readIORef (gsNearbySortMode gs)
    guiLogInfo gs $ "[Nearby] Sort: " ++ if mode == 1 then "Name" else "Distance"
  "/groups" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "Groups" True
    guiLogInfo gs "[UI] Groups panel opened"
  "/im" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "IM" True
    guiLogInfo gs "[UI] IM panel opened"
  "/landmarks" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "Landmarks" True
    guiLogInfo gs "[UI] Landmarks panel opened"
  "/cleartp" -> do
    writeIORef (gsTeleportHistory gs) Seq.empty
    guiLogInfo gs "[TP History] Cleared"
  "/clearim" -> do
    writeIORef (gsIMSessions gs) Map.empty
    writeIORef (gsActiveIMTab gs) Nothing
    guiLogInfo gs "[IM] All conversations cleared"
  "/closeall" -> do
    panels <- readIORef (gsPanelOpen gs)
    let closed = Map.map (const False) panels
    writeIORef (gsPanelOpen gs) closed
    guiLogInfo gs "[UI] All panels closed"
  "/openall" -> do
    guiLogInfo gs "[UI] Use /help to see all panel commands"
  "/nearby" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "Nearby" True
    guiLogInfo gs "[UI] Nearby panel opened"
  "/minimap" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "Minimap" True
    guiLogInfo gs "[UI] Minimap opened"
  "/derender" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "Derender" True
    guiLogInfo gs "[UI] Derender panel opened"
  "/areasearch" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "AreaSearch" True
    guiLogInfo gs "[UI] Area search opened"
  "/events" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "EventSearch" True
    guiLogInfo gs "[UI] Event search opened"
  "/regioninfo" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "RegionInfo" True
    guiLogInfo gs "[UI] Region info opened"
  "/count" -> do
    avatars <- readIORef (gsNearby gs)
    friends <- readIORef (gsFriends gs)
    groups <- readIORef (gsGroups gs)
    sessions <- readIORef (gsIMSessions gs)
    derendered <- readIORef (gsDerendered gs)
    muted <- readIORef (gsMuted gs)
    let onlineCount = length [() | fi <- Map.elems friends, fiOnline fi]
    guiAddChat gs "[Stats]" ("Nearby: " ++ show (length avatars)
      ++ " | Friends: " ++ show (Map.size friends) ++ " (" ++ show onlineCount ++ " online)"
      ++ " | Groups: " ++ show (length groups)
      ++ " | IMs: " ++ show (Map.size sessions)
      ++ " | Derendered: " ++ show (Set.size derendered)
      ++ " | Muted: " ++ show (Set.size muted)) 0
  "/status" -> do
    busy <- readIORef (gsBusyMode gs)
    away <- readIORef (gsAwayMode gs)
    chatLog <- readIORef (gsChatLogEnabled gs)
    autoDecObj <- readIORef (gsAutoDeclineObjects gs)
    autoDecGrp <- readIORef (gsAutoDeclineGroupInvites gs)
    drawDist <- readIORef (gsDrawDistance gs)
    guiAddChat gs "[Status]" ("Busy: " ++ show busy
      ++ " | Away: " ++ show away
      ++ " | Chat Log: " ++ show chatLog
      ++ " | Auto-decline objects: " ++ show autoDecObj
      ++ " | Auto-decline groups: " ++ show autoDecGrp
      ++ " | Draw distance: " ++ show (round drawDist :: Int) ++ "m") 0
  "/sethome" -> do
    vaSetHome va
    (cx, cy, cz) <- readIORef (gsCamPosCache gs)
    region <- readIORef (gsRegionNameCache gs)
    guiLogInfo gs $ "[Home] Set home to " ++ T.unpack region
      ++ " (" ++ show (round cx :: Int) ++ ", " ++ show (round cy :: Int) ++ ", " ++ show (round cz :: Int) ++ ")"
  "/scan" -> do
    avatars <- readIORef (gsNearby gs)
    youIdx <- readIORef (gsNearbyYouIdx gs)
    let myPos = if youIdx >= 0 && youIdx < length avatars
                then let a = avatars !! youIdx in Just (naX a, naY a, naZ a)
                else Nothing
        withDist = [ (av, dist) | (i, av) <- zip [0..] avatars
                   , i /= youIdx
                   , let dist = case myPos of
                           Just (mx, my, mz) ->
                             let dx = naX av - mx; dy = naY av - my; dz = naZ av - mz
                             in sqrt (dx*dx + dy*dy + dz*dz)
                           Nothing -> 0 ]
        close  = [(av, d) | (av, d) <- withDist, d <= 20]
        near   = [(av, d) | (av, d) <- withDist, d > 20 && d <= 50]
        mid    = [(av, d) | (av, d) <- withDist, d > 50 && d <= 100]
        far    = [(av, d) | (av, d) <- withDist, d > 100]
        total = length withDist
    guiAddChat gs "[Scan]" (show total ++ " avatars detected:") 0
    guiAddChat gs "" ("  Close (0-20m): " ++ show (length close)
      ++ concatMap (\(av, d) -> "\n    " ++ T.unpack (naName av)
                              ++ " (" ++ show (round d :: Int) ++ "m)") close) 0
    unless (null near) $
      guiAddChat gs "" ("  Near (20-50m): " ++ show (length near)
        ++ concatMap (\(av, d) -> "\n    " ++ T.unpack (naName av)
                                ++ " (" ++ show (round d :: Int) ++ "m)") near) 0
    unless (null mid) $
      guiAddChat gs "" ("  Mid (50-100m): " ++ show (length mid)) 0
    unless (null far) $
      guiAddChat gs "" ("  Far (100m+): " ++ show (length far)) 0
  _ | take 10 text == "/mapright " -> do
    -- Toggle map permission for a friend
    let nameQuery = map toLower (drop 10 text)
    friends <- readIORef (gsFriends gs)
    let matches = [ (k, fi) | (k, fi) <- Map.toList friends
                  , nameQuery `isInfixOf` map toLower (T.unpack (fiName fi)) ]
    case matches of
      ((uuidStr, fi):_) -> case uuidFromString uuidStr of
        Just uid -> do
          let curRights = fiRightsGiven fi
              newRights = if curRights .&. 1 /= 0 then curRights .&. complement 1
                          else curRights .|. 1
              action = if newRights .&. 1 /= 0 then "Granted" else "Revoked"
          vaGrantFriendRights va uid newRights
          guiSetFriendRightsGiven gs uuidStr newRights
          guiLogInfo gs $ "[Friends] " ++ action ++ " map rights for " ++ T.unpack (fiName fi)
        Nothing -> guiLogWarn gs "[Friends] Invalid UUID"
      [] -> guiLogWarn gs $ "[Friends] No friend matching '" ++ drop 10 text ++ "'"
  _ | take 11 text == "/editright " -> do
    -- Toggle object-edit permission for a friend
    let nameQuery = map toLower (drop 11 text)
    friends <- readIORef (gsFriends gs)
    let matches = [ (k, fi) | (k, fi) <- Map.toList friends
                  , nameQuery `isInfixOf` map toLower (T.unpack (fiName fi)) ]
    case matches of
      ((uuidStr, fi):_) -> case uuidFromString uuidStr of
        Just uid -> do
          let curRights = fiRightsGiven fi
              newRights = if curRights .&. 2 /= 0 then curRights .&. complement 2
                          else curRights .|. 2
              action = if newRights .&. 2 /= 0 then "Granted" else "Revoked"
          vaGrantFriendRights va uid newRights
          guiSetFriendRightsGiven gs uuidStr newRights
          guiLogInfo gs $ "[Friends] " ++ action ++ " edit rights for " ++ T.unpack (fiName fi)
        Nothing -> guiLogWarn gs "[Friends] Invalid UUID"
      [] -> guiLogWarn gs $ "[Friends] No friend matching '" ++ drop 11 text ++ "'"
  "/chatlog" -> do
    modifyIORef' (gsChatLogEnabled gs) not
    enabled <- readIORef (gsChatLogEnabled gs)
    let status = if enabled then "ON — logging to chat_YYYY-MM-DD.log" else "OFF"
    guiAddChat gs "[System]" ("Chat logging: " ++ status) 0
  "/saveims" -> do
    sessions <- readIORef (gsIMSessions gs)
    now <- getCurrentTime
    let dateStr = formatTime defaultTimeLocale "%Y%m%d_%H%M%S" now
    mapM_ (\(_, sess) -> do
      let name = T.unpack (isPartnerName sess)
          safeName = map (\c -> if c `elem` ("/\\:*?\"<>|" :: String) then '_' else c) name
          filename = "im_" ++ safeName ++ "_" ++ dateStr ++ ".txt"
          msgs = toList (isMessages sess)
      unless (null msgs) $
        saveLines filename SFW.EncLocale SFW.NoMkDir $ \putL -> do   -- [SMALLFILE-WRITER]
          putL $ "IM conversation with " ++ name
          putL $ "Saved: " ++ formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S" now
          putL "---"
          mapM_ (\im -> putL $ "[" ++ T.unpack (imTime im) ++ "] "
                                    ++ T.unpack (imFrom im) ++ ": "
                                    ++ T.unpack (imText im)) msgs
      ) (Map.toList sessions)
    guiLogInfo gs $ "[IM] Saved " ++ show (Map.size sessions) ++ " conversations"
  "/exportnearby" -> do
    avatars <- readIORef (gsNearby gs)
    youIdx <- readIORef (gsNearbyYouIdx gs)
    now <- getCurrentTime
    let dateStr = formatTime defaultTimeLocale "%Y%m%d_%H%M%S" now
        filename = "nearby_" ++ dateStr ++ ".txt"
        myPos = if youIdx >= 0 && youIdx < length avatars
                then let a = avatars !! youIdx in Just (naX a, naY a, naZ a)
                else Nothing
    saveLines filename SFW.EncLocale SFW.NoMkDir $ \putL -> do   -- [SMALLFILE-WRITER]
      putL $ "Nearby avatars export - " ++ formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S" now
      putL $ "Total: " ++ show (length avatars)
      putL "---"
      mapM_ (\(i, av) -> do
        let dist = case myPos of
              Just (mx, my, mz) ->
                let dx = naX av - mx; dy = naY av - my; dz = naZ av - mz
                in sqrt (dx*dx + dy*dy + dz*dz)
              Nothing -> 0 :: Float
            tag = if i == youIdx then " (you)" else ""
        putL $ T.unpack (naName av) ++ " - " ++ T.unpack (naUUID av)
                   ++ " - " ++ show (round dist :: Int) ++ "m" ++ tag
        ) (zip [0..] avatars)
    guiLogInfo gs $ "[Export] Saved " ++ show (length avatars) ++ " avatars to " ++ filename
  _ | take 9 text == "/savecam " -> do
    -- Save camera position as a named preset
    let presetName = T.pack (drop 9 text)
    (cx, cy, cz) <- readIORef (gsCamPosCache gs)
    modifyIORef' (gsCameraPresets gs) $ \presets ->
      (presetName, cx, cy, cz) : filter (\(n, _, _, _) -> n /= presetName) presets
    camLog gs $ "[Camera] Saved preset '" ++ drop 9 text ++ "' at ("
                 ++ show (round cx :: Int) ++ ", " ++ show (round cy :: Int)
                 ++ ", " ++ show (round cz :: Int) ++ ")"
  _ | take 9 text == "/loadcam " -> do
    -- Restore a saved camera preset
    let presetName = T.pack (drop 9 text)
    presets <- readIORef (gsCameraPresets gs)
    case find (\(n, _, _, _) -> T.toLower n == T.toLower presetName) presets of
      Just (_, cx, cy, cz) -> do
        focusCameraAction va (cx, cy, cz)
        camLog gs $ "[Camera] Loaded preset '" ++ drop 9 text ++ "'"
      Nothing -> guiLogWarn gs $ "[Camera] No preset named '" ++ drop 9 text ++ "'"
  "/listcam" -> do
    presets <- readIORef (gsCameraPresets gs)
    if null presets
      then guiAddChat gs "[Camera]" "No camera presets saved. Use /savecam name" 0
      else do
        guiAddChat gs "[Camera]" (show (length presets) ++ " saved presets:") 0
        mapM_ (\(n, cx, cy, cz) ->
          guiAddChat gs "" ("  " ++ T.unpack n ++ " (" ++ show (round cx :: Int)
                          ++ ", " ++ show (round cy :: Int)
                          ++ ", " ++ show (round cz :: Int) ++ ")") 0
          ) presets
  _ | take 8 text == "/delcam " -> do
    let presetName = T.pack (drop 8 text)
    modifyIORef' (gsCameraPresets gs) $ filter (\(n, _, _, _) -> T.toLower n /= T.toLower presetName)
    camLog gs $ "[Camera] Deleted preset '" ++ drop 8 text ++ "'"
  "/uptime" -> do
    now <- getCurrentTime
    let elapsed = diffUTCTime now (gsSessionStart gs)
        totalSecs = round elapsed :: Int
        hrs = totalSecs `div` 3600
        mins = (totalSecs `mod` 3600) `div` 60
        secs = totalSecs `mod` 60
        uptimeStr = show hrs ++ "h " ++ show mins ++ "m " ++ show secs ++ "s"
    guiAddChat gs "[System]" ("Session uptime: " ++ uptimeStr) 0
  _ | take 6 text == "/note " -> do
    -- Set a note on any avatar (friend or nearby): /note name Some note text here
    let rest = drop 6 text
    friends <- readIORef (gsFriends gs)
    avatars <- readIORef (gsNearby gs)
    -- Build a list of (uuid, displayName) from friends + nearby
    let candidates = [(k, T.unpack (fiName fi)) | (k, fi) <- Map.toList friends, not (T.null (fiName fi))]
                  ++ [(T.unpack (naUUID av), T.unpack (naName av)) | av <- avatars, not (T.null (naName av))]
        tryMatch [] = Nothing
        tryMatch ((k, name):cs) =
          let fname = map toLower name
              rLower = map toLower rest
          in if fname `isInfixOf` rLower
             then let nameLen = length fname
                      noteText = drop 1 (drop nameLen rest)
                  in Just (k, name, noteText)
             else tryMatch cs
    case tryMatch candidates of
      Just (k, name, noteText) -> do
        guiSetFriendNote gs k (T.pack noteText)
        if null noteText
          then guiLogInfo gs $ "[Notes] Cleared note for " ++ name
          else guiLogInfo gs $ "[Notes] Set note for " ++ name ++ ": " ++ noteText
      Nothing -> guiLogWarn gs "[Notes] Usage: /note name note text"
  _ | take 9 text == "/viewnote " -> do
    -- View an avatar's note: /viewnote name
    let nameQuery = map toLower (drop 9 text)
    friends <- readIORef (gsFriends gs)
    avatars <- readIORef (gsNearby gs)
    let candidates = [(k, T.unpack (fiName fi)) | (k, fi) <- Map.toList friends, not (T.null (fiName fi))]
                  ++ [(T.unpack (naUUID av), T.unpack (naName av)) | av <- avatars, not (T.null (naName av))]
        matches = [(k, name) | (k, name) <- candidates
                  , nameQuery `isInfixOf` map toLower name]
    case matches of
      ((k, name):_) -> do
        note <- guiGetFriendNote gs k
        if T.null note
          then guiAddChat gs "[Notes]" ("No note set for " ++ name) 0
          else guiAddChat gs "[Notes]" (name ++ ": " ++ T.unpack note) 0
      [] -> guiLogWarn gs $ "[Notes] No avatar matching '" ++ drop 9 text ++ "'"
  "/notes" -> do
    -- List all notes
    notes <- readIORef (gsFriendNotes gs)
    nameCache <- readIORef (gsNameCache gs)
    friends <- readIORef (gsFriends gs)
    if Map.null notes
      then guiAddChat gs "[Notes]" "No notes saved" 0
      else do
        guiAddChat gs "[Notes]" (show (Map.size notes) ++ " notes:") 0
        mapM_ (\(uuid, note) -> do
          let name = case Map.lookup uuid nameCache of
                Just n -> n
                Nothing -> case Map.lookup uuid friends of
                  Just fi | not (T.null (fiName fi)) -> T.unpack (fiName fi)
                  _ -> uuid
          guiAddChat gs "[Notes]" (name ++ ": " ++ T.unpack note) 0
          ) (Map.toList notes)
  "/parcelinfo" -> do
    parcel <- readIORef (gsParcelName gs)
    desc <- readIORef (gsParcelDesc gs)
    general <- readIORef (gsParcelGeneral gs)
    traffic <- readIORef (gsParcelTraffic gs)
    music <- readIORef (gsParcelMusicURL gs)
    -- The same fields and permission rows as About Land > General (Viewer.ParcelMusicCore).
    let known f = maybe "(unknown)" f
    guiAddChat gs "[Parcel]" (T.unpack parcel) 0
    unless (T.null desc) $ guiAddChat gs "" ("  Desc: " ++ T.unpack desc) 0
    guiAddChat gs "" ("  Owner: " ++ known uuidToString (PMC.pgOwner general)
                      ++ (if PMC.pgGroupOwned general == Just True then " (group)" else "")) 0
    guiAddChat gs "" ("  Group: " ++ known (\g -> if isNull g then "(none)" else uuidToString g) (PMC.pgGroup general)) 0
    guiAddChat gs "" ("  Area: " ++ known (\a -> show a ++ " sqm") (PMC.pgArea general)) 0
    guiAddChat gs "" ("  For sale: " ++ PMC.parcelForSaleText general) 0
    when (traffic > 0) $ guiAddChat gs "" ("  Traffic: " ++ show (round traffic :: Int)) 0
    unless (T.null music) $ guiAddChat gs "" ("  Music: " ++ T.unpack music) 0
    guiAddChat gs "" ("  " ++ intercalate ", " [ label ++ ": " ++ PMC.parcelPermAnswer (PMC.pgFlags general) r
                                              | r@(label, _, _, _) <- PMC.parcelPermRows ]) 0
  "/music" -> do
    music <- readIORef (gsParcelMusicURL gs)
    if T.null music
      then guiAddChat gs "[Music]" "No parcel music URL set" 0
      else do
        vol <- readIORef (gsMusicVolume gs)
        muted <- readIORef (gsParcelMusicMuted gs)
        playing <- readIORef (gsMusicPlaying gs)
        let status | muted = "MUTED"
                   | playing = "Playing"
                   | otherwise = "Stopped"
        guiAddChat gs "[Music]" (T.unpack music) 0
        guiAddChat gs "[Music]" ("Status: " ++ status ++ " | Volume: " ++ show (round (vol * 100) :: Int) ++ "%") 0
    modifyIORef' (gsPanelOpen gs) $ Map.insert "Music" True
  _ | take 5 text == "/vol " -> do
    let volStr = drop 5 text
    case readMaybe volStr :: Maybe Int of
      Just v | v >= 0 && v <= 100 -> do
        let vol = fromIntegral v / 100.0 :: Float
        writeIORef (gsMusicVolume gs) vol
        guiAddChat gs "[Music]" ("Volume set to " ++ show v ++ "%") 0
      _ -> guiAddChat gs "[Music]" "Usage: /vol 0-100" 0
  "/vol" -> do
    vol <- readIORef (gsMusicVolume gs)
    guiAddChat gs "[Music]" ("Volume: " ++ show (round (vol * 100) :: Int) ++ "%") 0
  _ | take 7 text == "/watch " -> do
    -- Add avatar to watchlist: /watch name
    let nameQuery = map toLower (drop 7 text)
    avatars <- readIORef (gsNearby gs)
    friends <- readIORef (gsFriends gs)
    let nearbyMatch = [(T.unpack (naUUID av), T.unpack (naName av)) | av <- avatars
                      , nameQuery `isInfixOf` map toLower (T.unpack (naName av))]
        friendMatch = [(k, T.unpack (fiName fi)) | (k, fi) <- Map.toList friends
                      , nameQuery `isInfixOf` map toLower (T.unpack (fiName fi))]
        matches = nearbyMatch ++ friendMatch
    case matches of
      ((uuid, name):_) -> do
        guiAddWatch gs uuid
        guiAddChat gs "[Watch]" ("Added " ++ name ++ " to watchlist") 0
      [] -> guiLogWarn gs $ "[Watch] No avatar matching '" ++ drop 7 text ++ "'"
  _ | take 9 text == "/unwatch " -> do
    let nameQuery = map toLower (drop 9 text)
    avatars <- readIORef (gsNearby gs)
    friends <- readIORef (gsFriends gs)
    nameCache <- readIORef (gsNameCache gs)
    watchlist <- readIORef (gsWatchlist gs)
    -- Match by name in nearby, friends, or name cache
    let nearbyMatch = [(T.unpack (naUUID av), T.unpack (naName av)) | av <- avatars
                      , nameQuery `isInfixOf` map toLower (T.unpack (naName av))]
        friendMatch = [(k, T.unpack (fiName fi)) | (k, fi) <- Map.toList friends
                      , nameQuery `isInfixOf` map toLower (T.unpack (fiName fi))]
        cacheMatch = [(k, n) | (k, n) <- Map.toList nameCache
                     , Set.member k watchlist
                     , nameQuery `isInfixOf` map toLower n]
        matches = nearbyMatch ++ friendMatch ++ cacheMatch
    case matches of
      ((uuid, name):_) -> do
        guiRemoveWatch gs uuid
        guiAddChat gs "[Watch]" ("Removed " ++ name ++ " from watchlist") 0
      [] -> guiLogWarn gs $ "[Watch] No avatar matching '" ++ drop 9 text ++ "'"
  "/watchlist" -> do
    watchlist <- readIORef (gsWatchlist gs)
    nameCache <- readIORef (gsNameCache gs)
    friends <- readIORef (gsFriends gs)
    if Set.null watchlist
      then guiAddChat gs "[Watch]" "Watchlist is empty" 0
      else do
        guiAddChat gs "[Watch]" (show (Set.size watchlist) ++ " watched:") 0
        mapM_ (\uuid -> do
          let name = case Map.lookup uuid nameCache of
                Just n -> n
                Nothing -> case Map.lookup uuid friends of
                  Just fi | not (T.null (fiName fi)) -> T.unpack (fiName fi)
                  _ -> uuid
          guiAddChat gs "" ("  " ++ name) 0
          ) (Set.toList watchlist)
  _ | take 8 text == "/ignore " -> do
    -- Alias for /mute
    let nameQuery = map toLower (drop 8 text)
    avatars <- readIORef (gsNearby gs)
    let matches = [ av | av <- avatars
                  , nameQuery `isInfixOf` map toLower (T.unpack (naName av)) ]
    case matches of
      (av:_) -> do
        let uuidStr = T.unpack (naUUID av)
        guiMuteAvatar gs uuidStr
        guiLogInfo gs $ "[Mute] Muted " ++ T.unpack (naName av)
      [] -> guiLogWarn gs $ "[Mute] No nearby avatar matching '" ++ drop 8 text ++ "'"
  _ | take 8 text == "/freeze " -> do
    -- Freeze an avatar (estate manager power)
    let nameQuery = map toLower (drop 8 text)
    avatars <- readIORef (gsNearby gs)
    let matches = [ av | av <- avatars
                  , nameQuery `isInfixOf` map toLower (T.unpack (naName av)) ]
    case matches of
      (av:_) -> case uuidFromString (T.unpack (naUUID av)) of
        Just uid -> do
          vaFreezeUser va uid True
          guiLogInfo gs $ "[Estate] Froze " ++ T.unpack (naName av)
        Nothing -> guiLogWarn gs "[Estate] Invalid avatar UUID"
      [] -> guiLogWarn gs $ "[Estate] No nearby avatar matching '" ++ drop 8 text ++ "'"
  _ | take 10 text == "/unfreeze " -> do
    -- Unfreeze an avatar
    let nameQuery = map toLower (drop 10 text)
    avatars <- readIORef (gsNearby gs)
    let matches = [ av | av <- avatars
                  , nameQuery `isInfixOf` map toLower (T.unpack (naName av)) ]
    case matches of
      (av:_) -> case uuidFromString (T.unpack (naUUID av)) of
        Just uid -> do
          vaFreezeUser va uid False
          guiLogInfo gs $ "[Estate] Unfroze " ++ T.unpack (naName av)
        Nothing -> guiLogWarn gs "[Estate] Invalid avatar UUID"
      [] -> guiLogWarn gs $ "[Estate] No nearby avatar matching '" ++ drop 10 text ++ "'"
  "/return" -> do
    -- Return picked object to owner
    maybePick <- readIORef (gsPickedObject gs)
    case maybePick of
      Just po -> do
        vaReturnObject va (poLocalID po)
        guiLogInfo gs $ "[Return] Returned object #" ++ show (poLocalID po)
                     ++ " (" ++ T.unpack (poName po) ++ ")"
      Nothing -> guiLogWarn gs "[Return] No object selected. Right-click an object first."
  _ | take 8 text == "/return " -> do
    -- Return object by name (search area search results)
    let nameQuery = map toLower (drop 8 text)
    derendered <- readIORef (gsDerenderedNames gs)
    -- Search picked object first
    maybePick <- readIORef (gsPickedObject gs)
    case maybePick of
      Just po | nameQuery `isInfixOf` map toLower (T.unpack (poName po)) -> do
        vaReturnObject va (poLocalID po)
        guiLogInfo gs $ "[Return] Returned '" ++ T.unpack (poName po) ++ "'"
      _ -> guiLogWarn gs $ "[Return] No matching object found. Select an object first with right-click."
  "/inspect" -> do
    maybePick <- readIORef (gsPickedObject gs)
    case maybePick of
      Just po -> do
        nameCache <- readIORef (gsNameCache gs)
        let ownerName = case Map.lookup (T.unpack (poOwnerUUID po)) nameCache of
              Just n  -> n; Nothing -> T.unpack (poOwnerUUID po)
            permC = if poNextOwnerMask po .&. 0x00008000 /= 0 then "C" else "-"
            permM = if poNextOwnerMask po .&. 0x00004000 /= 0 then "M" else "-"
            permT = if poNextOwnerMask po .&. 0x00002000 /= 0 then "T" else "-"
            saleStr = case poSaleType po of
              0 -> ""; 1 -> " FOR SALE L$" ++ show (poSalePrice po) ++ " (Original)"
              2 -> " FOR SALE L$" ++ show (poSalePrice po) ++ " (Copy)"
              3 -> " FOR SALE L$" ++ show (poSalePrice po) ++ " (Contents)"; _ -> ""
        guiAddChat gs "[Inspector]" (T.unpack (poType po) ++ ": " ++ T.unpack (poName po)) 0
        guiAddChat gs "[Inspector]" ("Owner: " ++ ownerName) 0
        guiAddChat gs "[Inspector]" ("Perms: " ++ permC ++ permM ++ permT ++ saleStr) 0
        when (not (T.null (poDescription po))) $
          guiAddChat gs "[Inspector]" ("Desc: " ++ T.unpack (poDescription po)) 0
      Nothing -> guiLogWarn gs "[Inspector] No object selected. Click an object first."
  _ | take 8 text == "/avatar " -> do
    -- Quick info about a nearby avatar
    let nameQuery = map toLower (drop 8 text)
    avatars <- readIORef (gsNearby gs)
    youIdx <- readIORef (gsNearbyYouIdx gs)
    friends <- readIORef (gsFriends gs)
    let matches = [(i, av) | (i, av) <- zip [0..] avatars
                  , nameQuery `isInfixOf` map toLower (T.unpack (naName av))]
    case matches of
      ((i, av):_) -> do
        let uuidStr = T.unpack (naUUID av)
            isFriend = Map.member uuidStr friends
            friendStr = if isFriend then " (Friend)" else ""
            myPos = if youIdx >= 0 && youIdx < length avatars
                    then let a = avatars !! youIdx in Just (naX a, naY a, naZ a)
                    else Nothing
            dist = case myPos of
              Just (mx, my, mz) ->
                let dx = naX av - mx; dy = naY av - my; dz = naZ av - mz
                in sqrt (dx*dx + dy*dy + dz*dz)
              Nothing -> 0
        note <- guiGetFriendNote gs uuidStr
        guiAddChat gs "[Avatar]" (T.unpack (naName av) ++ friendStr) 0
        guiAddChat gs "" ("  UUID: " ++ uuidStr) 0
        guiAddChat gs "" ("  Distance: " ++ show (round dist :: Int) ++ "m  Alt: " ++ show (round (naZ av) :: Int) ++ "m") 0
        unless (T.null note) $ guiAddChat gs "" ("  Note: " ++ T.unpack note) 0
      [] -> guiLogWarn gs $ "[Avatar] No nearby avatar matching '" ++ drop 8 text ++ "'"
  "/copyuuid" -> do
    maybePick <- readIORef (gsPickedObject gs)
    case maybePick of
      Just po -> guiAddChat gs "[System]" ("UUID: " ++ uuidToString (poFullID po)) 0
      Nothing -> guiLogWarn gs "[System] No object selected."
  "/perms" -> do
    maybePick <- readIORef (gsPickedObject gs)
    case maybePick of
      Just po -> do
        let showMask m = let c = if m .&. 0x00008000 /= 0 then "Copy " else ""
                             mo = if m .&. 0x00004000 /= 0 then "Modify " else ""
                             t = if m .&. 0x00002000 /= 0 then "Transfer " else ""
                             mv = if m .&. 0x00080000 /= 0 then "Move " else ""
                         in c ++ mo ++ t ++ mv
        guiAddChat gs "[Perms]" ("Object: " ++ T.unpack (poName po)) 0
        guiAddChat gs "[Perms]" ("Owner: " ++ showMask (poOwnerMask po)) 0
        guiAddChat gs "[Perms]" ("Next:  " ++ showMask (poNextOwnerMask po)) 0
      Nothing -> guiLogWarn gs "[Perms] No object selected."
  _ | take 7 text == "/hover " -> do
    case readMaybe (drop 7 text) :: Maybe Double of
      Just h | h >= -2.0 && h <= 2.0 -> do
        hoverHeightAction va h
        guiAddChat gs "[Hover]" ("Height set to " ++ show h ++ "m") 0
      _ -> guiLogWarn gs "[Hover] Usage: /hover <-2.0 to 2.0>"
  "/hover" -> guiAddChat gs "[Hover]" "Usage: /hover <-2.0 to 2.0>" 0
  "/copyurl" -> do
    chatMsgs <- readIORef (gsChatMessages gs)
    imSessions <- readIORef (gsIMSessions gs)
    let chatTexts = [cmMessage cm | cm <- toList chatMsgs]
        imTexts = [imText m | s <- Map.elems imSessions, m <- toList (isMessages s)]
        allTexts = chatTexts ++ imTexts
        -- Find URLs in all messages
        urls = concatMap extractURLs allTexts
    case urls of
      [] -> guiLogWarn gs "[URL] No URLs found in chat or IMs"
      _  -> do
        let url = last urls  -- most recent URL
        _ <- vaCopyToClipboard va (T.unpack url)
        guiAddChat gs "[System]" ("Copied URL: " ++ T.unpack url) 0
  _ | take 6 text == "/copy " -> do
    let content = drop 6 text
    _ <- vaCopyToClipboard va content
    guiAddChat gs "[System]" ("Copied to clipboard: " ++ content) 0
  -- Corner docking commands
  _ | take 6 text == "/dock " -> do
    let ws = words (drop 6 text)
    case ws of
      [pStr, sStr] -> case (canonPanelName pStr, parseDockSlot sStr) of
        (Just pn, Just slot)
          | PanelSpec.panelCanDock pn -> do
              dockPanel (gsDockLayout gs) pn slot
              -- QUARTER DOCKING (2026-09-14): the chat command must enqueue the
              -- native placement request too, exactly as the Dock Manager buttons
              -- and the command surface do.  b5c8ae1f gave those two paths the
              -- request and left /dock Haskell-only, so a panel the user had
              -- previously dragged into a real ImGui node stayed in that node and
              -- /dock could never pull it back down to a corner quarter.
              modifyIORef' (gsPanelPlacementRequests gs)
                (<> [RequestPanelDock pn slot False])
              modifyIORef' (gsPanelOpen gs) (Map.insert pn True)
              guiAddChat gs "[Dock]" (T.unpack pn ++ " → " ++ show slot) 0
          | otherwise ->
              guiLogWarn gs $ "[Dock] Panel is not dockable: " ++ T.unpack pn
        (Nothing, _) -> guiLogWarn gs $ "[Dock] Unknown panel: " ++ pStr
        (_, Nothing) -> guiLogWarn gs $ "[Dock] Unknown slot: " ++ sStr ++ " (use tl/tr/bl/br)"
      _ -> guiLogWarn gs "[Dock] Usage: /dock <panel> <tl|tr|bl|br>"
  _ | take 8 text == "/undock " -> do
    let pStr = drop 8 text
    case canonPanelName pStr of
      Just pn -> do
        -- R93 2026-09-19: route through floatNamedPanel, NOT undockPanel.  Editing our own
        -- DockLayout does not detach a panel that is living in an ImGui dock node: a
        -- node-owned window takes its rect from the node, so the panel stayed docked,
        -- unresizable and impossible to undock.  floatNamedPanel queues RequestPanelFloat
        -- -> FloatWindow (opcode 56), which is what actually pulls it out of the node.
        ok <- floatNamedPanel gs pn
        guiAddChat gs "[Dock]" (T.unpack pn ++ (if ok then " undocked" else " is not dockable")) 0
      Nothing -> guiLogWarn gs $ "[Dock] Unknown panel: " ++ pStr
  "/undockall" -> do
    n <- floatAllDockedPanels gs
    guiAddChat gs "[Dock]" ("Undocked " ++ show n ++ " panel(s)") 0
  "/dockmanager" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "DockManager" True
    guiLogInfo gs "[Dock] Dock manager opened"
  "/emoji" -> do
    modifyIORef' (gsPanelOpen gs) $ Map.insert "Emoji" True
    guiLogInfo gs "[Emoji] Emoji picker opened"
  "/actions" -> do
    guiTogglePanel gs "QuickActions"
    guiLogInfo gs "[Actions] Quick Actions panel toggled"
  "/overlay" -> do
    modifyIORef' (gsChatOverlay gs) not
    ovl <- readIORef (gsChatOverlay gs)
    guiAddChat gs "[Chat]" (if ovl then "Chat overlay enabled" else "Chat overlay disabled") 0
  "/chatbar" -> do
    modifyIORef' (gsChatOverlay gs) not
    ovl <- readIORef (gsChatOverlay gs)
    guiAddChat gs "[Chat]" (if ovl then "Chat overlay enabled" else "Chat overlay disabled") 0
  "/markread" -> do
    modifyIORef' (gsIMSessions gs) $ Map.map (\s -> s { isUnread = 0 })
    guiLogInfo gs "[IM] All conversations marked as read"
  "/scrolllock" -> do
    locked <- readIORef (gsChatScrollLock gs)
    if locked
      then do
        writeIORef (gsChatScrollLock gs) False
        writeIORef (gsChatNewSinceLock gs) 0
        writeIORef (gsChatScrollBottom gs) True
        guiAddChat gs "[Chat]" "Scroll lock OFF — auto-scrolling resumed" 0
      else do
        writeIORef (gsChatScrollLock gs) True
        guiAddChat gs "[Chat]" "Scroll lock ON — new messages won't auto-scroll" 0
  "/exportprefs" -> do
    -- [SMALLFILE-WRITER] 2026-11-05: both files are saved by the writer thread from the same in-memory settings.
    -- (This used to save preferences.txt and read it straight back, which a queued save would make stale.)
    let backupFile = "preferences_backup.txt"
    savePreferences gs "preferences.txt"
    savePreferences gs backupFile
    guiAddChat gs "[Prefs]" ("Preferences exported to " ++ backupFile) 0
  "/importprefs" -> do
    let backupFile = "preferences_backup.txt"
    -- read-through: a backup exported a moment ago may still be queued (loadPreferences reads through too)
    exists <- maybe False (const True) <$> SFW.swReadString backupFile
    if exists
      then do
        loadPreferences gs backupFile
        guiAddChat gs "[Prefs]" ("Preferences imported from " ++ backupFile) 0
      else guiAddChat gs "[Prefs]" ("No backup file found: " ++ backupFile) 0
  "/session" -> do
    now <- getCurrentTime
    let secs = round (diffUTCTime now (gsSessionStart gs)) :: Int
        hh = secs `div` 3600
        mm = (secs `mod` 3600) `div` 60
    chatCount <- Seq.length <$> readIORef (gsChatMessages gs)
    imSessions <- readIORef (gsIMSessions gs)
    let imMsgCount = sum [Seq.length (isMessages s) | s <- Map.elems imSessions]
        convCount = Map.size imSessions
        totalUnread = sum [isUnread s | s <- Map.elems imSessions]
    friends <- readIORef (gsFriends gs)
    let onlineCount = length [() | fi <- Map.elems friends, fiOnline fi]
    nearby <- readIORef (gsNearby gs)
    groups <- readIORef (gsGroups gs)
    bal <- readIORef (gsBalance gs)
    tpHistory <- readIORef (gsTeleportHistory gs)
    notifHist <- readIORef (gsNotifyHistory gs)
    guiAddChat gs "[Session]" ("Uptime: " ++ show hh ++ "h " ++ show mm ++ "m") 0
    guiAddChat gs "" ("  Chat: " ++ show chatCount ++ " messages") 0
    guiAddChat gs "" ("  IMs: " ++ show imMsgCount ++ " msgs in " ++ show convCount ++ " conversations (" ++ show totalUnread ++ " unread)") 0
    guiAddChat gs "" ("  Friends: " ++ show (Map.size friends) ++ " (" ++ show onlineCount ++ " online)") 0
    guiAddChat gs "" ("  Nearby: " ++ show (length nearby) ++ " avatars") 0
    guiAddChat gs "" ("  Groups: " ++ show (length groups)) 0
    guiAddChat gs "" ("  Balance: L$" ++ show bal) 0
    guiAddChat gs "" ("  Teleports: " ++ show (Seq.length tpHistory)) 0
    guiAddChat gs "" ("  Notifications: " ++ show (Seq.length notifHist)) 0
  "/docks" -> do
    dl <- readIORef (gsDockLayout gs)
    (winW, _) <- readIORef (gsWindowSize gs)
    userS <- readIORef (gsUiScale gs)
    let slotList = Map.toList (dlSlots dl)
    if null slotList
      then guiAddChat gs "[Dock]" "No panels docked" 0
      else do
        guiAddChat gs "[Dock]" (show (length slotList) ++ " docked:") 0
        mapM_ (\(slot, pn) ->
          -- (B) 2026-11-05: the px at this window (the 'dockSlotRect' rule) and the stored share.
          let share = Map.findWithDefault (pxToDockShare (panelDockWidth pn)) slot (dlSlotShares dl)
              w = show (round (dockSlotWidthPx winW userS share) :: Int)
          in guiAddChat gs "" ("  " ++ show slot ++ " = " ++ T.unpack pn ++ " (" ++ w ++ "px at "
                               ++ show (round winW :: Int) ++ " wide, share " ++ showDockShare share ++ ")") 0
          ) slotList
  _ | take 11 text == "/dockwidth " -> do
    let ws = words (drop 11 text)
    case ws of
      [sStr, wStr] -> case (parseDockSlot sStr, readMaybe wStr :: Maybe Float) of
        (Just slot, Just w) | w >= 200 && w <= 1200 -> do
          -- (B) 2026-11-05: stored as a share of THIS window, so the slot holds those px here and
          -- scales with the window; the 350 x scale floor and the half-window cap still apply.
          (winW, _) <- readIORef (gsWindowSize gs)
          userS <- readIORef (gsUiScale gs)
          let share = w / max 1 winW
          modifyIORef' (gsDockLayout gs) $ \dl ->
            dl { dlSlotShares = Map.insert slot share (dlSlotShares dl) }
          guiAddChat gs "[Dock]" (show slot ++ " width set to " ++ show (round w :: Int) ++ "px (share "
                                  ++ showDockShare share ++ "; " ++ show (round (dockSlotWidthPx winW userS share) :: Int)
                                  ++ "px at " ++ show (round winW :: Int) ++ " wide)") 0
        (Nothing, _) -> guiLogWarn gs $ "[Dock] Unknown slot: " ++ sStr ++ " (use tl/tr/bl/br)"
        (_, Nothing) -> guiLogWarn gs "[Dock] Invalid width"
        _ -> guiLogWarn gs "[Dock] Width must be 200-1200"
      _ -> guiLogWarn gs "[Dock] Usage: /dockwidth <tl|tr|bl|br> <pixels>"
  _ | take 13 text == "/layout save " && length text > 13 -> do
    let name = drop 13 text
    saveLayoutPreset (gsDockLayout gs) (gsPanelOpen gs) name
    guiAddChat gs "[Layout]" ("Saved layout: " ++ name) 0
  _ | take 13 text == "/layout load " && length text > 13 -> do
    let name = drop 13 text
    result <- loadLayoutPreset name
    case result of
      Just (dl, openPanels) -> do
        writeIORef (gsDockLayout gs) dl
        modifyIORef' (gsPanelOpen gs) $ Map.map (const False)
        mapM_ (\pn -> modifyIORef' (gsPanelOpen gs) $ Map.insert pn True) openPanels
        modifyIORef' (gsPanelOpen gs) $ Map.insert "StatsBar" True
        guiAddChat gs "[Layout]" ("Loaded layout: " ++ name) 0
      Nothing -> case builtinLayout (map toLower name) of
        Just (dl, openPanels) -> do
          writeIORef (gsDockLayout gs) dl
          modifyIORef' (gsPanelOpen gs) $ Map.map (const False)
          mapM_ (\pn -> modifyIORef' (gsPanelOpen gs) $ Map.insert pn True) openPanels
          modifyIORef' (gsPanelOpen gs) $ Map.insert "StatsBar" True
          guiAddChat gs "[Layout]" ("Loaded built-in layout: " ++ name) 0
        Nothing -> guiLogWarn gs $ "[Layout] No layout named '" ++ name ++ "'"
  "/layout list" -> do
    presets <- listLayoutPresets
    let builtins = ["social", "explore", "build", "minimal"]
    if null presets
      then do
        guiAddChat gs "[Layout]" "No saved layouts. Built-in presets:" 0
        mapM_ (\n -> guiAddChat gs "" ("  " ++ n ++ " (built-in)") 0) builtins
      else do
        guiAddChat gs "[Layout]" (show (length presets) ++ " saved + " ++ show (length builtins) ++ " built-in:") 0
        mapM_ (\n -> guiAddChat gs "" ("  " ++ n) 0) presets
        mapM_ (\n -> guiAddChat gs "" ("  " ++ n ++ " (built-in)") 0) builtins
  "/layouts" -> do
    presets <- listLayoutPresets
    let builtins = ["social", "explore", "build", "minimal"]
    if null presets
      then do
        guiAddChat gs "[Layout]" "No saved layouts. Built-in presets:" 0
        mapM_ (\n -> guiAddChat gs "" ("  " ++ n ++ " (built-in)") 0) builtins
      else do
        guiAddChat gs "[Layout]" (show (length presets) ++ " saved + " ++ show (length builtins) ++ " built-in:") 0
        mapM_ (\n -> guiAddChat gs "" ("  " ++ n) 0) presets
        mapM_ (\n -> guiAddChat gs "" ("  " ++ n ++ " (built-in)") 0) builtins
  _ | take 6 text == "/swap " -> do
    let ws = words (drop 6 text)
    case ws of
      [s1Str, s2Str] -> case (parseDockSlot s1Str, parseDockSlot s2Str) of
        (Just s1, Just s2) -> do
          modifyIORef' (gsDockLayout gs) $ \dl ->
            let p1 = Map.lookup s1 (dlSlots dl)
                p2 = Map.lookup s2 (dlSlots dl)
                newSlots = case (p1, p2) of
                  (Just a, Just b) -> Map.insert s1 b (Map.insert s2 a (dlSlots dl))
                  (Just a, Nothing) -> Map.insert s2 a (Map.delete s1 (dlSlots dl))
                  (Nothing, Just b) -> Map.insert s1 b (Map.delete s2 (dlSlots dl))
                  (Nothing, Nothing) -> dlSlots dl
            in dl { dlSlots = newSlots }
          guiAddChat gs "[Dock]" ("Swapped " ++ show s1Str ++ " <-> " ++ show s2Str) 0
        (Nothing, _) -> guiLogWarn gs $ "[Dock] Unknown slot: " ++ s1Str
        (_, Nothing) -> guiLogWarn gs $ "[Dock] Unknown slot: " ++ s2Str
      _ -> guiLogWarn gs "[Dock] Usage: /swap <slot1> <slot2>"
  _ | take 15 text == "/layout delete " && length text > 15 -> do
    let name = drop 15 text
    deleted <- deleteLayoutPreset name
    if deleted
      then guiAddChat gs "[Layout]" ("Deleted layout: " ++ name) 0
      else guiLogWarn gs $ "[Layout] No layout named '" ++ name ++ "'"
  _ -> do
    let (chatType, channel, msg) = parseChatCommand text
    -- RLV (job 9): blocked lines are not sent or echoed; changed lines echo as sent.
    sent <- rlvSendLocalChat gs va chatType channel msg
    forM_ sent $ \(chatType', channel') ->
      -- Handle /me emotes: display as "MyName action" instead of "(me): /me action"
      if take 4 msg == "/me " && channel' == 0
        then guiAddChat gs (myName ++ " " ++ drop 4 msg) "" chatType'
        else guiAddChat gs "(me)" msg chatType'

-- | Poll IM input buffers and send typing indicators.
-- Call this every ~30 frames.
handleTypingIndicators :: GUIState -> ViewerActions -> String -> IO ()
handleTypingIndicators gs va myName = do
  sessions <- readIORef (gsIMSessions gs)
  -- P2P typing indicators
  -- H5: index by stable ascending-key order (Map.toList), matching the render-side
  -- Map.findIndex, so getInputBuf reads the buffer for the SAME open window.
  let openP2P = [(idx, key, sess)
                | (idx, (key, sess)) <- zip [0..] (Map.toList sessions)
                , isWindowOpen sess
                , not (isGroup sess)]
  mapM_ (\(idx, key, sess) -> do
    buf <- getInputBuf (1100 + fromIntegral (idx :: Int))
    let hasText = not (null buf)
        wasTyping = isOurTyping sess
        targetUUID = LLUUID key
    when (hasText && not wasTyping) $ do
      vaSendTyping va targetUUID targetUUID myName 41
      guiSetOurTyping gs key True
    when (not hasText && wasTyping) $ do
      vaSendTyping va targetUUID targetUUID myName 42
      guiSetOurTyping gs key False
    ) openP2P
  -- Group chat typing indicators
  activeTab <- readIORef (gsGroupChatActiveTab gs)
  case activeTab of
    Nothing -> pure ()
    Just key -> case Map.lookup key sessions of
      Just sess | isGroup sess -> do
        -- Group input IDs: 9300 + index in Map.toList of group sessions
        let groupSessions = Map.toList (Map.filter isGroup sessions)
            mActiveIdx = lookup key [(k, i) | (i, (k, _)) <- zip [0::Int ..] groupSessions]
        case mActiveIdx of
          Just activeIdx -> do
            buf <- getInputBuf (9300 + fromIntegral activeIdx)
            let hasText = not (null buf)
                wasTyping = isOurTyping sess
                sessionUUID = LLUUID key
            when (hasText && not wasTyping) $ do
              vaSendTyping va sessionUUID sessionUUID myName 41
              guiSetOurTyping gs key True
            when (not hasText && wasTyping) $ do
              vaSendTyping va sessionUUID sessionUUID myName 42
              guiSetOurTyping gs key False
          Nothing -> pure ()
      _ -> pure ()

-- | Parse chat command prefix: /shout, /whisper, /N channel.
parseChatCommand :: String -> (Int, Int, String)
parseChatCommand text
  | take 7 text == "/shout " = (2, 0, drop 7 text)
  | take 3 text == "/s "     = (2, 0, drop 3 text)
  | take 9 text == "/whisper " = (3, 0, drop 9 text)
  | take 3 text == "/w "     = (3, 0, drop 3 text)
  | take 1 text == "/" && length text > 1 =
      let rest = drop 1 text
          (numStr, afterNum) = span (\c -> c >= '0' && c <= '9') rest
      in if not (null numStr) && not (null afterNum) && head afterNum == ' '
         then (1, read numStr, drop 1 afterNum)
         else (1, 0, text)
  | otherwise = (1, 0, text)

-- | Parse "/pay amount": Nothing = not this command; Just Nothing = this command with an amount outside 1 .. 2^31-1 or
-- not a number (refused, r2 P4); Just (Just n) = open Pay with n. Same parser as the Pay window ('parsePayAmount').
{-# INLINE parsePayCommand #-}
parsePayCommand :: String -> Maybe (Maybe Int)
parsePayCommand = payCommandAmount

-- | Parse "/tp x y z" coordinates.
parseTpCoords :: String -> Maybe (Float, Float, Float)
parseTpCoords text
  | take 4 text == "/tp " =
      let parts = words (drop 4 text)
      in case parts of
           [xs, ys, zs] -> do
             x <- readMaybe xs
             y <- readMaybe ys
             z <- readMaybe zs
             Just (x, y, z)
           _ -> Nothing
  | otherwise = Nothing

-- | Built-in layout presets: dock layout + list of panels to open.
-- (B) 2026-11-05: widths are their 1x px as shares of the 3840 base ('pxToDockShare').
builtinLayout :: String -> Maybe (DockLayout, [T.Text])
builtinLayout "social" = Just
  ( DockLayout
      (Map.fromList [(DockTL, "Chat"), (DockBL, "Friends"), (DockTR, "IM")])
      (pxToDockShare <$> Map.fromList [(DockTL, 350), (DockBL, 350), (DockTR, 525)])
  , ["Chat", "Friends", "IM", "Nearby"]
  )
builtinLayout "explore" = Just
  ( DockLayout
      (Map.fromList [(DockTL, "Chat"), (DockBR, "WorldMap")])
      (pxToDockShare <$> Map.fromList [(DockTL, 350), (DockBR, 700)])
  , ["Chat", "WorldMap", "Minimap"]
  )
builtinLayout "build" = Just
  ( DockLayout
      (Map.fromList [(DockTL, "Inventory"), (DockBL, "Chat"), (DockTR, "Console")])
      (pxToDockShare <$> Map.fromList [(DockTL, 525), (DockBL, 350), (DockTR, 525)])
  , ["Inventory", "Chat", "Console"]
  )
builtinLayout "minimal" = Just
  ( DockLayout
      (Map.fromList [(DockBL, "Chat")])
      (pxToDockShare <$> Map.fromList [(DockBL, 350)])
  , ["Chat"]
  )
builtinLayout _ = Nothing

-- | The AvatarPropertiesUpdate fields as last read from the server (AvatarPropertiesReply),
-- for profile Save; Nothing if a picture id does not parse (then nothing is sent).
profileFieldsOf :: AvatarProfile -> Maybe ProfileEdit.ProfileFields
profileFieldsOf p = do
  img   <- uuidFromString (apImageId p)
  flImg <- uuidFromString (apFLImageId p)
  let (allowPub, maturePub) = ProfileEdit.publishFlagsFromReply (apFlags p)
  pure ProfileEdit.ProfileFields
    { ProfileEdit.pfImage         = img
    , ProfileEdit.pfFLImage       = flImg
    , ProfileEdit.pfAbout         = T.pack (apAboutText p)
    , ProfileEdit.pfFLAbout       = T.pack (apFLAboutText p)
    , ProfileEdit.pfURL           = T.pack (apProfileURL p)
    , ProfileEdit.pfAllowPublish  = allowPub
    , ProfileEdit.pfMaturePublish = maturePub
    }

-- | [SLURL] A URL button in local chat or an IM was clicked (bug batch 2, section 1). The
-- candidates are rebuilt AT CLICK TIME from local chat's rendered URLs plus every IM session's
-- messages (IM windows render link buttons but never registered them, so an IM link matched
-- nothing), with the one shared hash 'W.urlId'. No per-frame work.
--   * a teleport SLURL ('parseSLURL') -> 'teleportRegionAction' (cached handle, or map-name search)
--   * @secondlife:///app/agent/<id>/...@ -> the avatar's profile
--   * other http(s) -> the system browser; any other secondlife:// app link -> clipboard + a notice
-- Under replay nothing leaves the process: the click is logged, not acted on.
urlClicked :: GUIState -> ViewerActions -> Word32 -> IO ()
urlClicked gs va bid = do
  chatURLs <- readIORef (gsRenderedURLs gs)
  sessions <- readIORef (gsIMSessions gs)
  let imURLs = concatMap extractMsgURLs
                 [ imText m | s <- Map.elems sessions, m <- toList (isMessages s) ]
      matches = [ u | u <- nub (chatURLs ++ imURLs), W.urlId (T.unpack u) == fromIntegral bid ]
  replayOn <- NetReplay.isReplayActive
  let note s = putStrLn ("[SLURL] click id=" ++ show bid ++ " " ++ s
                         ++ (if replayOn then " (replay: logged only)" else "")) >> hFlush stdout
  case matches of
    [] -> note "matched no rendered URL"
    (url : _) -> do
      let u = T.unpack url
          lower = map toLower u
      case parseSLURL u of
        Just (region, x, y, z) -> do
          note ("url=" ++ u ++ " parsed=" ++ region ++ "/" ++ show x ++ "/" ++ show y ++ "/" ++ show z)
          unless replayOn $ teleportRegionAction gs va (T.pack region) x y z
        Nothing
          | "secondlife:///app/agent/" `isPrefixOf` lower
          , Just agent <- uuidFromString (takeWhile (/= '/') (drop 24 u)) -> do
              note ("url=" ++ u ++ " -> profile")
              unless replayOn $ vaRequestProfile va agent
          | "http://" `isPrefixOf` lower || "https://" `isPrefixOf` lower -> do
              note ("url=" ++ u ++ " -> browser")
              unless replayOn $ do
                r <- openURLInBrowser u
                case r of
                  Right () -> guiAddChat gs "[URL]" ("Opening: " ++ u) 0
                  Left why -> do
                    note ("url=" ++ u ++ " -> browser FAILED: " ++ why)
                    copied <- vaCopyToClipboard va u
                    guiAddChat gs "[URL]" ("Could not open the browser (" ++ why ++ ")"
                                           ++ (if copied then "; the link is copied: " else ". The link: ") ++ u) 0
          | otherwise -> do
              note ("url=" ++ u ++ " -> clipboard")
              unless replayOn $ do
                _ <- vaCopyToClipboard va u
                guiAddChat gs "[URL]" ("Copied link: " ++ u) 0

-- | Parse a TELEPORT SLURL into (regionName, x, y, z). Accepted (bug batch 2, section 1):
--
-- >  secondlife://Region/x/y/z
-- >  secondlife:///app/{teleport,worldmap,region}/Region/x/y/z
-- >  http(s)://{maps.secondlife.com,slurl.com}/secondlife/Region/x/y/z
-- >  /tp <any of the above>
--
-- The region is percent-decoded as UTF-8 ("Firestorm%20Social%20Island"); a ?query or #fragment
-- is dropped; missing or unreadable coordinates default to 128/128/30. The old parser read
-- @secondlife:///app/teleport/R/..@ as a region named "app" and never percent-decoded. Other app
-- links (agent, group, ...) are not teleports and give Nothing.
parseSLURL :: String -> Maybe (String, Float, Float, Float)
parseSLURL text0 =
  let t0 = dropWhile (== ' ') text0
      t1 = if "/tp " `isPrefixOf` t0 then dropWhile (== ' ') (drop 4 t0) else t0
      text = takeWhile (\c -> c /= '?' && c /= '#' && c /= ' ') t1
      lower = map toLower text
      after pfx = if pfx `isPrefixOf` lower then Just (drop (length pfx) text) else Nothing
      appPath p = case wordsBy (== '/') p of
        ("app" : verb : rest) | map toLower verb `elem` ["teleport", "worldmap", "region"] -> Just rest
        ("app" : _) -> Nothing
        parts -> Just parts
      webPath p = Just (wordsBy (== '/') p)
      parts = case () of
        _ | Just p <- after "secondlife://" -> appPath p
          | Just p <- after "https://maps.secondlife.com/secondlife/" -> webPath p
          | Just p <- after "http://maps.secondlife.com/secondlife/" -> webPath p
          | Just p <- after "https://slurl.com/secondlife/" -> webPath p
          | Just p <- after "http://slurl.com/secondlife/" -> webPath p
          | otherwise -> Nothing
      num s d = maybe d id (readMaybe s)
  in case parts of
       Just (r : rest) | not (null r) ->
         let (xs, ys, zs) = case rest ++ repeat "" of
               (a : b : c : _) -> (a, b, c)
               _               -> ("", "", "")
         in Just (pctDecode r, num xs 128, num ys 128, num zs 30)
       _ -> Nothing
  where
    wordsBy :: (Char -> Bool) -> String -> [String]
    wordsBy p s = case dropWhile p s of
      "" -> []
      s' -> let (w, s'') = break p s' in w : wordsBy p s''
    pctDecode s = T.unpack (TE.decodeUtf8With TEE.lenientDecode
                    (BS.pack (unpct (BS.unpack (TE.encodeUtf8 (T.pack s))))))
    unpct (37 : a : b : xs) | Just h <- hexv a, Just l <- hexv b = (h * 16 + l) : unpct xs
    unpct (x : xs) = x : unpct xs
    unpct [] = []
    hexv :: Word8 -> Maybe Word8
    hexv w | w >= 48 && w <= 57  = Just (w - 48)
           | w >= 65 && w <= 70  = Just (w - 55)
           | w >= 97 && w <= 102 = Just (w - 87)
           | otherwise           = Nothing

-- | Extract all URLs from a text.
extractURLs :: T.Text -> [T.Text]
extractURLs txt
  | T.null txt = []
  | otherwise =
      let prefixes = ["https://", "http://", "secondlife://"]
          findFirst t = case [pfx | pfx <- prefixes, pfx `T.isInfixOf` t] of
            [] -> Nothing
            (pfx:_) -> case T.breakOn pfx t of
              (_, rest) | T.null rest -> Nothing
              (_, rest) ->
                let url = T.takeWhile (\c -> c /= ' ' && c /= '\n' && c /= '\r'
                                          && c /= '\t' && c /= '"' && c /= '<' && c /= '>') rest
                    after = T.drop (T.length url) rest
                in Just (url, after)
      in case findFirst txt of
        Nothing -> []
        Just (url, after) -> url : extractURLs after

-- | Sort IM sessions by message count descending (same order as renderIM).
imSessionsSorted :: Map.Map BS.ByteString IMSession -> [(BS.ByteString, IMSession)]
imSessionsSorted sessions = sortBy (\(_, a) (_, b) ->
  compare (Seq.length (isMessages b)) (Seq.length (isMessages a)))
  (Map.toList sessions)

-- | World Map search (button 18011 and Enter in the box 18010): the region named exactly the stored
-- search text, else the first whose name contains it (c5), else a grid name search. A2 (alpha 11-10):
-- one body for both entry points.
worldMapSearch :: GUIState -> ViewerActions -> IO ()
worldMapSearch gs va = do
  let wms = gsWorldMap gs
  searchTxt <- readIORef (wmsSearchText wms)
  unless (T.null searchTxt) $ do
    regions <- readIORef (wmsRegions wms)
    case pickRegionForMap searchTxt (\(_, _, n) -> n)
           [ (gx, gy, mriName ri) | ((gx, gy), ri) <- Map.toList regions ] of
      Just (gx, gy, name) -> do
        writeIORef (wmsPendingSearch wms) Nothing
        worldMapCentreOn wms (fromIntegral gx) (fromIntegral gy)   -- M5b: stays centred there
        -- G5 M5: the panel says what happened and outlines the region.
        writeIORef (wmsFoundRegion wms) (Just (fromIntegral gx, fromIntegral gy))
        writeIORef (wmsSearchNote wms) ("Found " <> name)
        guiLogInfo gs $ "[Map] Found: " ++ T.unpack name
      Nothing -> do
        guiLogInfo gs $ "[Map] Searching grid for '" ++ T.unpack searchTxt ++ "'..."
        -- G5 M5: the reply handler (CallbackWiring) clears this only on a MATCH; the panel's timeout
        -- (WorldMap.mapSearchTimeoutSecs) turns a search with no match into "not found".
        getMonotonicTime >>= writeIORef (wmsSearchStarted wms)
        writeIORef (wmsSearchNote wms) ("Searching for \"" <> searchTxt <> "\"...")
        writeIORef (wmsPendingSearch wms) (Just searchTxt)
        vaSearchMapName va (T.unpack searchTxt)